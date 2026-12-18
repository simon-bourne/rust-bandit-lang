use std::{cell::RefMut, fmt, ops::ControlFlow};

use clonelet::clone;
#[cfg(doc)]
use katexit::katexit;

use crate::{
    AddInferenceErrorContext, ArgumentStyle, InferenceErrorKind, Pretty, Result, SharedMut,
    Variable, VariableBinding,
    context::{Context, TermId},
    eval,
    sync::Latch,
};

mod pretty;

#[derive(Clone)]
pub struct Term<'src>(SharedMut<IndirectTerm<'src>>);

enum IndirectTerm<'src> {
    Target(TargetTerm<'src>),
    Link { target: Term<'src> },
}

struct TargetTerm<'src> {
    id: TermId,
    term: TermEnum<'src>,
}

impl<'src> Term<'src> {
    pub fn id(&self) -> TermId {
        self.clone().target().id.clone()
    }

    pub fn type_of_type(id: TermId) -> Self {
        Self::new(id, TermEnum::Type)
    }

    pub fn unknown_value(id: TermId) -> Self {
        Self::unknown(id.clone(), Self::unknown_type(id.typ()))
    }

    pub fn unknown_type(id: TermId) -> Self {
        Self::unknown(id.clone(), Self::type_of_type(id.typ()))
    }

    pub fn variable(
        ctx: &Context<'src>,
        id: TermId,
        name: Option<&'src str>,
        mut typ: Self,
    ) -> Result<Self> {
        typ.unify_type(ctx)?;
        Ok(Self::new(
            id,
            TermEnum::Variable {
                name,
                fresh: None,
                typ,
                scope: VariableScope::Unseen,
            },
        ))
    }

    pub fn constant(
        ctx: &Context<'src>,
        id: TermId,
        name: &'src str,
        mut typ: Self,
    ) -> Result<Self> {
        typ.unify_type(ctx)?;
        Ok(Self::new(id, TermEnum::Constant { name, typ }))
    }

    /// Apply typing rules between type and value constructors.
    pub fn type_constructor(
        mut self,
        ctx: &Context<'src>,
        value_constructors: impl IntoIterator<Item = Self>,
    ) -> Result<()> {
        assert!(matches!(&*self.value(), TermEnum::Constant { .. }));
        self.unify_type(ctx)?;

        ctx.constraint({
            let mut typ = self.typ();
            clone!(ctx);

            async move {
                Self::unify(
                    &ctx,
                    &mut typ.codomain().await?,
                    &mut Self::type_of_type(TermId::type_of_type()),
                )
            }
        });

        ctx.constraint({
            let mut type_constructor = self.clone();
            let value_constructors = Vec::from_iter(value_constructors);
            clone!(ctx);

            async move {
                for value_constructor in value_constructors {
                    let head = &mut value_constructor.typ().codomain().await?.head().await?;
                    Self::unify(&ctx, head, &mut type_constructor)?;
                }

                Ok(())
            }
        });

        Ok(())
    }

    #[cfg_attr(doc, katexit)]
    /// # Application
    ///
    /// This is the elimination rule for $\lambda$ abstraction:
    ///
    /// $$
    /// \dfrac{
    ///     \Gamma \vdash f : \Pi x : A . \\: B \qquad \Gamma \vdash a : A
    /// } {
    ///     \Gamma \vdash f \\: a : B[a/x]
    /// }
    /// $$
    ///
    /// The term $B[a/x]$ means replace $x$ with $a$ in $B$ (which is necessary
    /// as $B$ depends on $x$ in the premise).
    pub fn apply(
        ctx: &Context<'src>,
        id: TermId,
        function: Self,
        argument: Self,
        typ: Self,
        argument_style: ArgumentStyle,
    ) -> Self {
        ctx.constraint({
            clone!(ctx, function, argument, mut typ);

            async move {
                let function_typ_id = function.id().typ();
                typ.unify_type(&ctx)?;
                let variable =
                    Self::variable(&ctx, function_typ_id.domain(), None, argument.typ())?;
                let mut function_type = Self::pi_type(
                    function_typ_id.clone(),
                    variable,
                    Self::unknown_type(function_typ_id.range()),
                    argument_style,
                );
                Self::unify(&ctx, &mut function_type, &mut function.typ())?;
                // Wait for unknowns so `binding.apply` replaces all occurrences
                // of `variable`.
                function_type.await_all_unknowns().await?;

                let mut result_type =
                    if let TermEnum::Pi { binding, .. } = &mut *function_type.value() {
                        binding.apply(&argument)?
                    } else {
                        panic!("Expected a PI type")
                    };

                Self::unify(&ctx, &mut typ, &mut result_type)
            }
        });

        Self::new(
            id,
            TermEnum::Apply {
                function,
                argument,
                typ,
                argument_style,
            },
        )
    }

    pub fn has_type(self, ctx: &Context<'src>, mut typ: Self) -> Result<Self> {
        typ.unify_type(ctx)?;
        Self::unify(ctx, &mut self.typ(), &mut typ)?;
        Ok(self)
    }

    #[cfg_attr(doc, katexit)]
    /// # Let
    ///
    /// $$
    /// \dfrac{
    ///     \Gamma \vdash a : A \qquad \Gamma, x : A \vdash e : B
    /// }{
    ///     \Gamma \vdash \text{let } x : A = a \text{ in } e : B[a/x]
    /// }
    /// $$
    pub(crate) fn let_binding(
        ctx: &Context<'src>,
        id: TermId,
        value: Self,
        binding: VariableBinding<Self, ()>,
    ) -> Result<Self> {
        Self::unify(ctx, &mut value.typ(), &mut binding.variable.typ())?;
        Ok(Self::new(id, TermEnum::Let { value, binding }))
    }

    #[cfg_attr(doc, katexit)]
    /// # $\Pi$ Type Introduction
    ///
    /// $\Pi \\: Type$s are not analyzed in standard dependent type theory, so
    /// they don't have an elimination rule.
    ///
    /// $$
    /// \dfrac{
    ///     \Gamma \vdash A : \text{Type}_i \qquad \Gamma, x : A \vdash B :
    /// \text{Type}_i } {
    ///     \Gamma \vdash \Pi x : A . \\: B : \text{Type}_i
    /// }
    /// $$
    ///
    /// We don't use indexed type universes, as this isn't a theorem proving
    /// language.
    pub(crate) fn pi(
        ctx: &Context<'src>,
        id: TermId,
        mut binding: VariableBinding<Self, ArgumentStyle>,
    ) -> Result<Self> {
        binding.in_term.unify_type(ctx)?;
        let typ = Term::type_of_type(id.typ());
        Ok(Self::new(id, TermEnum::Pi { binding, typ }))
    }

    #[cfg_attr(doc, katexit)]
    /// # Abstraction
    ///
    /// The introduction rule for $\lambda$ abstractions:
    ///
    /// $$
    /// \dfrac{
    ///     \Gamma, x : A \vdash e : B
    /// } {
    ///     \Gamma \vdash \lambda x : A . \\: e : \Pi x : A . \\: B
    /// }
    /// $$
    pub(crate) fn lambda(id: TermId, binding: VariableBinding<Self, ArgumentStyle>) -> Self {
        let typ = Self::pi_type(
            id.typ(),
            binding.variable.clone(),
            binding.in_term.typ(),
            binding.discriminator,
        );
        Self::new(id, TermEnum::Lambda { binding, typ })
    }

    pub(crate) fn apply_implicits(&mut self, ctx: &Context<'src>) -> Self {
        let result_id = self.id().with_implicits();
        let mut result_type = Self::unknown_type(result_id.typ());
        let result = Self::unknown(result_id, result_type.clone());

        ctx.constraint({
            let mut function = self.clone();
            clone!(ctx, mut result);

            async move {
                let mut function_type = function.typ();
                function_type.evaluate_known(&ctx).await?;

                let mut stripped_function_type = function_type.strip_implicits()?;
                Self::unify(&ctx, &mut result_type, &mut stripped_function_type)?;
                let mut function_with_implicits =
                    function.add_implicit_arguments(&ctx, &mut function_type);
                Self::unify(&ctx, &mut result, &mut function_with_implicits)
            }
        });

        result
    }

    pub(crate) fn variable_name(&mut self) -> Option<&'src str> {
        let TermEnum::Variable { name, .. } = &*self.value() else {
            return None;
        };

        *name
    }

    fn unknown(id: TermId, typ: Self) -> Self {
        Self::new(
            id,
            TermEnum::Unknown {
                typ,
                inferred: Latch::closed(),
            },
        )
    }

    /// Create a copy of `self`, making a fresh variable for every binding.
    ///
    /// This allows us to modify the copy and substitute variables without
    /// affecting the original.
    ///
    /// We don't create copies of free variables, as substituting a bound
    /// variable in the type of a free variable would be out of scope.
    ///
    /// We replace the type of `Unknown`s with a fresh type, so variables can be
    /// substituted in their type.
    fn fresh_variables(&mut self) -> Result<Self> {
        let mut borrow = self.try_target()?;
        let TargetTerm { id, term } = &mut *borrow;

        Ok(Self::new(
            id.clone(),
            match term {
                TermEnum::Variable {
                    fresh: Some(fresh), ..
                } => {
                    return Ok(fresh.clone());
                }
                TermEnum::Variable { fresh: None, .. } => {
                    drop(borrow);
                    return Ok(self.clone());
                }
                TermEnum::Unknown { typ, .. } => {
                    // We create a fresh type so we can substitute variables
                    let fresh_type = &typ.fresh_variables()?;
                    typ.replace_with(fresh_type);
                    drop(borrow);
                    return Ok(self.clone());
                }
                TermEnum::Constant { name, typ } => TermEnum::Constant {
                    name,
                    typ: typ.fresh_variables()?,
                },
                TermEnum::Let { value, binding } => TermEnum::Let {
                    value: value.fresh_variables()?,
                    binding: binding.fresh_variables()?,
                },
                TermEnum::Pi { binding, typ } => TermEnum::Pi {
                    binding: binding.fresh_variables()?,
                    typ: typ.fresh_variables()?,
                },
                TermEnum::Lambda { binding, typ } => TermEnum::Lambda {
                    binding: binding.fresh_variables()?,
                    typ: typ.fresh_variables()?,
                },
                TermEnum::Type => TermEnum::Type,
                TermEnum::Apply {
                    function,
                    argument,
                    typ,
                    argument_style,
                } => TermEnum::Apply {
                    function: function.fresh_variables()?,
                    argument: argument.fresh_variables()?,
                    typ: typ.fresh_variables()?,
                    argument_style: *argument_style,
                },
            },
        ))
    }

    fn pi_type(
        id: TermId,
        variable: Self,
        result_type: Self,
        discriminator: ArgumentStyle,
    ) -> Self {
        let typ = Term::type_of_type(id.typ());
        Self::new(
            id,
            TermEnum::Pi {
                binding: VariableBinding {
                    variable,
                    in_term: result_type,
                    discriminator,
                },
                typ,
            },
        )
    }

    fn new(id: TermId, term: TermEnum<'src>) -> Self {
        Self(SharedMut::new(IndirectTerm::Target(TargetTerm {
            id,
            term,
        })))
    }

    fn for_each(&mut self, f: &mut impl FnMut(&mut Self) -> Result<()>) -> Result<()> {
        f(self)?;

        match &mut *self.try_value()? {
            TermEnum::Type => (),
            TermEnum::Apply {
                function,
                argument,
                typ,
                ..
            } => {
                function.for_each(f)?;
                argument.for_each(f)?;
                typ.for_each(f)?;
            }
            TermEnum::Variable { typ, .. }
            | TermEnum::Constant { typ, .. }
            | TermEnum::Unknown { typ, .. } => typ.for_each(f)?,
            TermEnum::Let { value, binding } => {
                value.for_each(f)?;
                binding.for_each(f)?;
            }
            TermEnum::Pi { binding, typ } | TermEnum::Lambda { binding, typ } => {
                binding.for_each(f)?;
                typ.for_each(f)?;
            }
        }

        Ok(())
    }

    pub fn check_scope(&mut self) -> Result<()> {
        self.check_scope_init()?;
        self.check_child_scope()
    }

    fn check_scope_init(&mut self) -> Result<()> {
        self.for_each(&mut |t| {
            if let TermEnum::Variable { scope, .. } = &mut *t.try_value()? {
                *scope = VariableScope::Unseen
            }

            Ok(())
        })
    }

    fn check_child_scope(&mut self) -> Result<()> {
        use VariableScope as Scope;

        match &mut *self.try_value()? {
            TermEnum::Variable { scope, typ, .. } => {
                match scope {
                    Scope::Unseen => *scope = Scope::Free,
                    Scope::OutOfScope => InferenceErrorKind::OutOfScope.result()?,
                    Scope::Free | Scope::Bound => (),
                }

                typ.check_child_scope()?;
            }
            TermEnum::Type => (),
            TermEnum::Apply {
                function,
                argument,
                typ,
                ..
            } => {
                function.check_child_scope()?;
                argument.check_child_scope()?;
                typ.check_child_scope()?;
            }
            TermEnum::Constant { .. } => (),
            TermEnum::Unknown { typ, .. } => typ.check_child_scope()?,
            TermEnum::Let { value, binding } => {
                value.check_child_scope()?;
                binding.check_scope()?
            }
            TermEnum::Lambda { binding, typ } | TermEnum::Pi { binding, typ } => {
                binding.check_scope()?;
                typ.check_scope()?
            }
        }

        Ok(())
    }

    fn is_reducible(&mut self) -> bool {
        match &*self.value() {
            // TODO: Apply isn't always reducible
            TermEnum::Apply { .. } => true,
            TermEnum::Let { .. } => true,
            // TODO: Constants are reducible
            _ => false,
        }
    }

    fn unify_type(&mut self, ctx: &Context<'src>) -> Result<()> {
        Self::unify(
            ctx,
            &mut self.typ(),
            &mut Self::type_of_type(TermId::type_of_type()),
        )
    }

    fn unify_unknown(&mut self, ctx: &Context<'src>, other: &mut Self) -> Result<ControlFlow<()>> {
        let (mut typ, infered) = if let TermEnum::Unknown {
            typ,
            inferred: infered,
            ..
        } = &mut *self.value()
        {
            (typ.clone(), infered.clone())
        } else {
            return Ok(ControlFlow::Continue(()));
        };

        self.replace_with(other);
        infered.open();
        Self::unify(ctx, &mut typ, &mut other.typ())?;
        Ok(ControlFlow::Break(()))
    }

    fn unify(ctx: &Context<'src>, x: &mut Self, y: &mut Self) -> Result<()> {
        if Self::is_same(x, y)
            || x.unify_unknown(ctx, y)?.is_break()
            || y.unify_unknown(ctx, x)?.is_break()
        {
            return Ok(());
        }

        Self::unify_known(ctx, x, y).when_unifying(x.id(), y.id())
    }

    async fn evaluate_known(&mut self, ctx: &Context<'src>) -> Result<()> {
        self.await_all_unknowns().await?;

        if self.is_reducible() {
            self.check_scope()?;
            self.evaluate(ctx)?;
        }

        Ok(())
    }

    fn evaluate(&mut self, ctx: &Context<'src>) -> Result<Self> {
        // TODO: This does evaluation by substitution, which is very
        // inefficient. We should use a stack and De Bruijn Indices.
        let reduced = match &mut *self.value() {
            TermEnum::Apply {
                function,
                argument,
                typ,
                ..
            } => function.evaluate_apply(ctx, argument, typ)?,
            TermEnum::Let { value, binding } => {
                Some(binding.apply(&value.evaluate(ctx)?)?.evaluate(ctx)?)
            }
            TermEnum::Constant { name, .. } => ctx.constant_value(name)?,
            _ => None,
        };

        if let Some(reduced) = reduced {
            self.replace_with(&reduced);
        }

        Ok(self.clone())
    }

    fn evaluate_apply(
        &mut self,
        ctx: &Context<'src>,
        argument: &mut Self,
        typ: &mut Self,
    ) -> Result<Option<Self>> {
        // TODO: Should we evalutate everything, or just the top level?
        self.evaluate(ctx)?;
        argument.evaluate(ctx)?;
        typ.evaluate(ctx)?;

        match &mut *self.value() {
            TermEnum::Lambda { binding, .. } => return Ok(Some(binding.apply(argument)?)),
            TermEnum::Let { .. }
            | TermEnum::Apply { .. }
            | TermEnum::Variable { .. }
            | TermEnum::Constant { .. }
            | TermEnum::Unknown { .. } => {}
            TermEnum::Pi { binding: _, typ: _ } | TermEnum::Type => {
                InferenceErrorKind::UnexpectedTypeDuringEval.result()?
            }
        }

        Ok(None)
    }

    fn add_implicit_arguments(&mut self, ctx: &Context<'src>, input_type: &mut Self) -> Self {
        if let TermEnum::Pi { binding, .. } = &mut *input_type.value()
            && binding.discriminator == ArgumentStyle::Implicit
        {
            let function = self.add_implicit_arguments(ctx, &mut binding.in_term);
            let function_id = function.id();
            let implicit_argument_id = function_id.implicit_argument();
            let implicit_argument = Self::unknown_value(implicit_argument_id.clone());

            Self::apply(
                ctx,
                function_id.apply(&implicit_argument_id),
                function,
                implicit_argument,
                Self::unknown_type(function_id.range()),
                ArgumentStyle::Implicit,
            )
        } else {
            self.clone()
        }
    }

    fn strip_implicits(&mut self) -> Result<Self> {
        if let TargetTerm {
            id,
            term: TermEnum::Pi { binding, .. },
        } = &mut *self.target()
            && binding.discriminator == ArgumentStyle::Implicit
        {
            binding
                .apply(&Self::unknown_value(id.implicit_argument()))?
                .strip_implicits()
        } else {
            Ok(self.clone())
        }
    }

    async fn head(&mut self) -> Result<Self> {
        self.await_unknown().await?;
        let mut function = {
            let TermEnum::Apply { function, .. } = &mut *self.try_value()? else {
                return Ok(self.clone());
            };

            function.clone()
        };

        Box::pin(function.head()).await
    }

    async fn codomain(&mut self) -> Result<Self> {
        self.await_unknown().await?;
        let mut in_term = {
            let TermEnum::Pi { binding, .. } = &mut *self.try_value()? else {
                return Ok(self.clone());
            };

            binding.in_term.clone()
        };

        Box::pin(in_term.codomain()).await
    }

    async fn await_unknown(&mut self) -> Result<()> {
        // TODO: We need a test for this
        let inferred = if let TermEnum::Unknown { inferred, .. } = &*self.try_value()? {
            Some(inferred.clone())
        } else {
            None
        };

        if let Some(inferred) = inferred {
            inferred.wait().await;
        }

        assert!(self.is_known());
        Ok(())
    }

    async fn await_all_unknowns(&mut self) -> Result<()> {
        let mut unknowns = vec![self.clone()];

        while let Some(mut term) = unknowns.pop() {
            term.await_unknown().await?;

            term.for_each(&mut |t| {
                if matches!(&*t.try_value()?, TermEnum::Unknown { .. }) {
                    unknowns.push(t.clone());
                }

                Ok(())
            })?;
        }

        Ok(())
    }

    fn unify_known(ctx: &Context<'src>, x: &mut Self, y: &mut Self) -> Result<()> {
        let mut x_ref = x.try_value()?;
        let mut y_ref = y.try_value()?;

        // TODO: This isn't enough to do an occurs check, as unification can
        // span several constraints. We need to do a separate occurs
        // check, one for each eval, and one at the end. This can use
        // `RefCell` mutable borrowing. We'll need to use a pool of
        // terms so we don't leak memory.
        match (&mut *x_ref, &mut *y_ref) {
            (TermEnum::Type, TermEnum::Type) => {}
            (
                TermEnum::Constant { name, typ },
                TermEnum::Constant {
                    name: name1,
                    typ: typ1,
                },
            ) if name == name1 => Self::unify(ctx, typ, typ1)?,
            (
                TermEnum::Apply {
                    function,
                    argument,
                    typ,
                    argument_style,
                },
                TermEnum::Apply {
                    function: function1,
                    argument: argument1,
                    typ: typ1,
                    argument_style: argument_style1,
                },
            ) if argument_style == argument_style1 => {
                Self::unify(ctx, function, function1)?;
                Self::unify(ctx, argument, argument1)?;
                Self::unify(ctx, typ, typ1)?;
            }
            (
                TermEnum::Let { value, binding },
                TermEnum::Let {
                    value: value1,
                    binding: binding1,
                },
            ) => {
                Self::unify(ctx, value, value1)?;
                VariableBinding::unify(ctx, binding, binding1)?
            }
            (
                TermEnum::Lambda {
                    binding: binding0,
                    typ: typ0,
                },
                TermEnum::Lambda {
                    binding: binding1,
                    typ: typ1,
                },
            )
            | (
                TermEnum::Pi {
                    binding: binding0,
                    typ: typ0,
                },
                TermEnum::Pi {
                    binding: binding1,
                    typ: typ1,
                },
            ) if binding0.discriminator == binding1.discriminator => {
                VariableBinding::unify(ctx, binding0, binding1)?;
                Self::unify(ctx, typ0, typ1)?;
            }
            // It's safer to explicitly ignore each variant
            (TermEnum::Type, _rhs)
            | (TermEnum::Apply { .. }, _rhs)
            | (TermEnum::Variable { .. }, _rhs)
            | (TermEnum::Constant { .. }, _rhs)
            | (TermEnum::Unknown { .. }, _rhs)
            | (TermEnum::Let { .. }, _rhs)
            | (TermEnum::Pi { .. }, _rhs)
            | (TermEnum::Lambda { .. }, _rhs) => {
                drop((x_ref, y_ref));

                if x.is_reducible() || y.is_reducible() {
                    Self::unify_evaluated(ctx, x, y);

                    return Ok(());
                } else {
                    return InferenceErrorKind::CouldntUnify.result();
                };
            }
        }

        drop((x_ref, y_ref));
        x.replace_with(y);

        Ok(())
    }

    fn unify_evaluated(ctx: &Context<'src>, x: &mut Self, y: &mut Self) {
        ctx.constraint({
            clone!(ctx, mut x, mut y);
            async move {
                x.evaluate_known(&ctx).await?;
                y.evaluate_known(&ctx).await?;
                Self::unify(&ctx.clone(), &mut x, &mut y)
            }
        });
    }

    fn is_same(x: &mut Self, y: &mut Self) -> bool {
        x.collapse_links();
        y.collapse_links();

        SharedMut::is_same(&x.0, &y.0)
    }

    fn replace_with(&mut self, other: &Self) {
        self.collapse_links();
        self.0.replace_with(IndirectTerm::Link {
            target: other.clone(),
        });
        *self = other.clone();
    }

    // TODO: Go through all uses of this and see if we should be using
    // `try_collapse_links`
    fn collapse_links(&mut self) {
        self.try_collapse_links().unwrap()
    }

    fn try_collapse_links(&mut self) -> Result<()> {
        // Collapse links from the bottom up so they are also collapsed for
        // other terms that reference this chain.

        *self = {
            let mut borrow = self
                .0
                .try_borrow_mut()
                .map_err(|_| InferenceErrorKind::InfiniteTerm.error())?;

            let IndirectTerm::Link { target } = &mut *borrow else {
                return Ok(());
            };
            target.try_collapse_links()?;
            target.clone()
        };

        Ok(())
    }

    // TODO: Go through all uses of this and see if we should be using
    // `try_value`
    fn value<'a>(&'a mut self) -> RefMut<'a, TermEnum<'src>> {
        self.try_value().unwrap()
    }

    fn try_value<'a>(&'a mut self) -> Result<RefMut<'a, TermEnum<'src>>> {
        Ok(RefMut::map(self.try_target()?, |x| &mut x.term))
    }

    fn target<'a>(&'a mut self) -> RefMut<'a, TargetTerm<'src>> {
        self.try_target().unwrap()
    }

    fn try_target<'a>(&'a mut self) -> Result<RefMut<'a, TargetTerm<'src>>> {
        self.try_collapse_links()?;
        let borrow = self
            .0
            .try_borrow_mut()
            .map_err(|_| InferenceErrorKind::InfiniteTerm.error())?;

        Ok(RefMut::map(borrow, |x| match x {
            IndirectTerm::Target(target) => target,
            IndirectTerm::Link { .. } => {
                unreachable!("Links should be collapsed at this point")
            }
        }))
    }

    fn is_known(&self) -> bool {
        !self.is_unknown()
    }

    fn is_unknown(&self) -> bool {
        matches!(&*self.clone().value(), TermEnum::Unknown { .. })
    }

    fn typ(&self) -> Self {
        match &self.clone().target().term {
            TermEnum::Type => self.clone(),
            TermEnum::Pi { typ, .. }
            | TermEnum::Lambda { typ, .. }
            | TermEnum::Apply { typ, .. }
            | TermEnum::Unknown { typ, .. }
            | TermEnum::Variable { typ, .. }
            | TermEnum::Constant { typ, .. } => typ.clone(),
            TermEnum::Let { binding, .. } => binding.in_term.typ(),
        }
    }

    async fn to_eval(&mut self) -> Result<eval::Term<'src>> {
        self.await_unknown().await?;
        let mut value = self.target();
        let id = value.id.clone();

        Ok(match &mut value.term {
            TermEnum::Type => eval::Term::typ(id),
            TermEnum::Constant { name, typ } => {
                eval::Term::constant(id, name, Box::pin(typ.to_eval()).await?)
            }
            TermEnum::Apply {
                function,
                argument,
                typ,
                argument_style,
            } => eval::Term::apply(
                id,
                Box::pin(function.to_eval()).await?,
                Box::pin(argument.to_eval()).await?,
                Box::pin(typ.to_eval()).await?,
                *argument_style,
            ),
            TermEnum::Variable {
                name,
                typ,
                fresh,
                scope,
            } => {
                // TODO: We need to replace fresh and scope with a slotmap index
                let free_variable = todo!();

                if free_variable {
                    eval::Term::free_variable(id, self.clone())
                } else {
                    let de_bruijn_index = todo!();
                    eval::Term::bound_variable(
                        id,
                        *name,
                        Box::pin(typ.to_eval()).await?,
                        de_bruijn_index,
                    )
                }
            }
            TermEnum::Unknown { typ, inferred } => {
                unreachable!("Unknown should have been resolved")
            }
            TermEnum::Let { value, binding } => eval::Term::let_binding(
                id,
                Box::pin(value.to_eval()).await?,
                Box::pin(binding.to_eval()).await?,
            ),
            TermEnum::Pi { binding, typ } => eval::Term::pi(
                id,
                Box::pin(binding.to_eval()).await?,
                Box::pin(typ.to_eval()).await?,
            ),
            TermEnum::Lambda { binding, typ } => eval::Term::lambda(
                id,
                Box::pin(binding.to_eval()).await?,
                Box::pin(typ.to_eval()).await?,
            ),
        })
    }
}

impl fmt::Debug for Term<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.debug(f)
    }
}

enum TermEnum<'src> {
    Type,
    Apply {
        function: Term<'src>,
        argument: Term<'src>,
        typ: Term<'src>,
        argument_style: ArgumentStyle,
    },
    Variable {
        name: Option<&'src str>,
        typ: Term<'src>,

        // TODO: Should `fresh` and `scope` be replaced with a slotmap index?
        // That way, we can lookup any extra data in a slotmap.
        fresh: Option<Term<'src>>,
        scope: VariableScope,
    },
    Constant {
        name: &'src str,
        // TODO: `typ` needs to be checked for scope
        typ: Term<'src>,
    },
    Unknown {
        typ: Term<'src>,
        inferred: Latch,
    },
    Let {
        value: Term<'src>,
        binding: VariableBinding<Term<'src>, ()>,
    },
    Pi {
        binding: VariableBinding<Term<'src>, ArgumentStyle>,
        typ: Term<'src>,
    },
    Lambda {
        binding: VariableBinding<Term<'src>, ArgumentStyle>,
        typ: Term<'src>,
    },
}

enum VariableScope {
    Unseen,
    OutOfScope,
    Free,
    Bound,
}

impl<'src> Variable for Term<'src> {
    type Declaration = Self;
}

impl<'src, Discriminator: Clone + Eq + PartialEq> VariableBinding<Term<'src>, Discriminator> {
    pub fn variable_name(&self) -> Option<&'src str> {
        self.variable.clone().variable_name()
    }

    fn apply(&mut self, argument: &Term<'src>) -> Result<Term<'src>> {
        // We need all bound variables to be fresh, as this variable might
        // appear in the type of other bound variables. e.g. `∀a. ∀b. b
        // : a`. Free variables don't need to be fresh, as this variable
        // would be out of scope. For example, `b` is out of scope when
        // used in the type of `a` here: `∀a : b. ∀b. a : b`.
        let Self {
            mut variable,
            in_term,
            ..
        } = self.fresh_variables()?;

        variable.replace_with(argument);
        Ok(in_term)
    }

    fn fresh_variables(&mut self) -> Result<Self> {
        let variable = self.allocate_fresh_variable()?;
        let in_term = self.in_term.fresh_variables()?;
        self.free_fresh_variable();

        Ok(Self {
            variable,
            in_term,
            discriminator: self.discriminator.clone(),
        })
    }

    fn allocate_fresh_variable(&mut self) -> Result<Term<'src>> {
        let TargetTerm {
            id,
            term: TermEnum::Variable {
                name, fresh, typ, ..
            },
        } = &mut *self.variable.target()
        else {
            return self.variable.fresh_variables();
        };

        let variable = Term::new(
            id.clone(),
            TermEnum::Variable {
                name: *name,
                fresh: None,
                typ: typ.fresh_variables()?,
                scope: VariableScope::Unseen,
            },
        );

        assert!(fresh.is_none());
        *fresh = Some(variable.clone());
        Ok(variable)
    }

    fn free_fresh_variable(&mut self) {
        if let TermEnum::Variable { fresh, .. } = &mut *self.variable.value() {
            *fresh = None;
        }
    }

    fn unify(ctx: &Context<'src>, binding0: &mut Self, binding1: &mut Self) -> Result<()> {
        if binding0.discriminator != binding1.discriminator {
            return InferenceErrorKind::CouldntUnify.result();
        }

        Term::unify(
            ctx,
            &mut binding0.variable.typ(),
            &mut binding1.variable.typ(),
        )?;

        // Keep the name if we can
        if binding0.variable_name().is_some() {
            binding1.variable.replace_with(&binding0.variable);
        } else {
            binding0.variable.replace_with(&binding1.variable);
        }

        Term::unify(ctx, &mut binding0.in_term, &mut binding1.in_term)
    }

    fn check_scope(&mut self) -> Result<()> {
        let mut borrow = self.variable.try_value()?;

        let TermEnum::Variable { scope, typ, .. } = &mut *borrow else {
            unreachable!("Expected a variable")
        };

        typ.check_child_scope()?;

        use VariableScope as Scope;

        match scope {
            Scope::Unseen | Scope::OutOfScope => {
                *scope = Scope::Bound;
                drop(borrow);
                self.in_term.check_child_scope()?;

                if let TermEnum::Variable { scope, .. } = &mut *self.variable.try_value()? {
                    *scope = Scope::OutOfScope;
                }
            }
            Scope::Free | Scope::Bound => InferenceErrorKind::OutOfScope.result()?,
        }

        Ok(())
    }

    fn for_each(&mut self, f: &mut impl FnMut(&mut Term<'src>) -> Result<()>) -> Result<()> {
        self.variable.for_each(f)?;
        self.in_term.for_each(f)
    }

    async fn to_eval(&mut self) -> Result<VariableBinding<eval::Term<'src>, Discriminator>> {
        Ok(VariableBinding {
            variable: self.variable.clone(),
            in_term: self.in_term.to_eval().await?,
            discriminator: self.discriminator.clone(),
        })
    }
}
