use crate::{
    ArgumentStyle, Result, Variable, VariableBinding,
    context::{Context, TermId},
    typed,
};

pub struct Term<'src> {
    id: TermId,
    term: Box<TermEnum<'src>>,
}

impl<'src> Term<'src> {
    fn new(id: TermId, term: TermEnum<'src>) -> Self {
        Self {
            id,
            term: Box::new(term),
        }
    }

    pub fn typ(id: TermId) -> Self {
        Self::new(id, TermEnum::Type)
    }

    pub fn apply(
        id: TermId,
        function: Self,
        argument: Self,
        typ: Self,
        argument_style: ArgumentStyle,
    ) -> Self {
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

    pub fn bound_variable(
        id: TermId,
        name: Option<&'src str>,
        typ: Self,
        de_bruijn_index: usize,
    ) -> Self {
        Self::new(
            id,
            TermEnum::BoundVariable {
                name,
                typ,
                de_bruijn_index,
            },
        )
    }

    pub fn free_variable(id: TermId, variable: typed::Term<'src>) -> Self {
        Self::new(id, TermEnum::FreeVariable(variable))
    }

    pub fn constant(id: TermId, name: &'src str, typ: Self) -> Self {
        Self::new(id, TermEnum::Constant { name, typ })
    }

    pub fn let_binding(
        id: TermId,
        variable: typed::Term<'src>,
        value: Self,
        in_term: Self,
    ) -> Self {
        Self::new(
            id,
            TermEnum::Let {
                value,
                binding: VariableBinding {
                    variable,
                    in_term,
                    discriminator: (),
                },
            },
        )
    }

    pub fn pi(
        id: TermId,
        variable: typed::Term<'src>,
        in_term: Self,
        typ: Self,
        discriminator: ArgumentStyle,
    ) -> Self {
        Self::new(
            id,
            TermEnum::Pi {
                binding: VariableBinding {
                    variable,
                    in_term,
                    discriminator,
                },
                typ,
            },
        )
    }

    pub fn lambda(
        id: TermId,
        variable: typed::Term<'src>,
        in_term: Self,
        typ: Self,
        discriminator: ArgumentStyle,
    ) -> Self {
        Self::new(
            id,
            TermEnum::Lambda {
                binding: VariableBinding {
                    variable,
                    in_term,
                    discriminator,
                },
                typ,
            },
        )
    }

    pub fn to_typed(&self, ctx: &Context<'src>) -> Result<typed::Term<'src>> {
        let id = self.id.clone();

        match self.term.as_ref() {
            TermEnum::Type => Ok(typed::Term::type_of_type(id)),
            TermEnum::Apply {
                function,
                argument,
                typ,
                argument_style,
            } => Ok(typed::Term::apply(
                ctx,
                id,
                function.to_typed(ctx)?,
                argument.to_typed(ctx)?,
                typ.to_typed(ctx)?,
                *argument_style,
            )),
            TermEnum::BoundVariable {
                name,
                typ,
                de_bruijn_index,
            } => {
                // Bound variables aren't evaluated away if they're in a type.
                todo!("Look up variable in a stack using it's De Bruijn index")
            }
            TermEnum::FreeVariable(term) => Ok(term.clone()),
            TermEnum::Constant { name, typ } => {
                typed::Term::constant(ctx, id, name, typ.to_typed(ctx)?)
            }
            TermEnum::Let { value, binding } => {
                typed::Term::let_binding(ctx, id, value.to_typed(ctx)?, binding.to_typed(ctx)?)
            }
            TermEnum::Pi { binding, typ } => typed::Term::pi(ctx, id, binding.to_typed(ctx)?),
            TermEnum::Lambda { binding, typ } => {
                Ok(typed::Term::lambda(id, binding.to_typed(ctx)?))
            }
        }
    }
}

impl<'src, Disciminator: Clone> VariableBinding<Term<'src>, Disciminator> {
    fn to_typed(
        &self,
        ctx: &Context<'src>,
    ) -> Result<VariableBinding<typed::Term<'src>, Disciminator>> {
        // TODO: Push the variable onto a stack, then pop it off after in_term
        // has been converted
        Ok(VariableBinding {
            variable: self.variable.clone(),
            in_term: self.in_term.to_typed(ctx)?,
            discriminator: self.discriminator.clone(),
        })
    }
}

impl<'src> Variable for Term<'src> {
    type Declaration = typed::Term<'src>;
}

enum TermEnum<'src> {
    Type,
    Apply {
        function: Term<'src>,
        argument: Term<'src>,
        typ: Term<'src>,
        argument_style: ArgumentStyle,
    },
    BoundVariable {
        name: Option<&'src str>,
        typ: Term<'src>,
        de_bruijn_index: usize,
    },
    FreeVariable(typed::Term<'src>),
    Constant {
        name: &'src str,
        typ: Term<'src>,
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
