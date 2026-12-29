//! Tipagem de `system-f` (TAPL, cap. 23) e de `f-sub` (cap. 26): `Γ; Δ ⊢ t : T`, com as
//! variáveis de tipo em escopo (Δ) e os seus limites. As regras de `stlc` mais
//! `T-TAbs` e `T-TApp` (ver [`crate::features::poly`]).
//!
//! Um tipo só pode usar variáveis de tipo que uma `ΛX` (ou um `∀X`) liga: `λx:Boool. x`
//! é o erro `unbound type variable`, e não um tipo base novo (diferente de `stlc`).
//!
//! As duas linguagens compartilham este módulo e diferem na [`Discipline`]:
//! [`SystemFTyping`] é `PolyTyping<Invariant>` e [`FSubTyping`], `PolyTyping<Kernel>`.
//! Em F<: a aplicação aceita um argumento de subtipo (T-App com T-Sub embutida) e
//! enxerga uma variável de tipo pelo seu limite.

use std::fmt;
use std::marker::PhantomData;

use crate::backbone::render::outline::Located;
use crate::backbone::semantics::{Order, Typing, TypingDerivation};
use crate::backbone::Context;
use crate::features::bools::{type_bools, BoolTypingRule};
use crate::features::core::TypeError as CoreTypeError;
use crate::features::lambda::{type_lambda, ArrowType, LamTypingRule, Lambda, LambdaTypeError};
use crate::features::poly::{type_poly, well_formed, Poly, PolyTypeError, PolyTypingRule, TypeSyntax};
use crate::backbone::semantics::{Derivation, Typed};

use super::bounds::{Discipline, Invariant, Kernel};
use super::terms::Term;
use super::types::Type;

crate::compose_rules! {
    pub enum TypingRule { Bool(BoolTypingRule), Lam(LamTypingRule), Poly(PolyTypingRule) }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeError {
    UnboundVariable { name: String },
    UnboundTypeVariable { name: String },
    NotAFunction { found: Type },
    NotPolymorphic { found: Type },
    /// `t [T]` com `T` fora do limite de `X`.
    BoundViolation { arg: Type, bound: Type },
    /// `Top` ou um limite em System F, que não os tem.
    OutsideTheLanguage { found: Type },
    ArgumentMismatch { expected: Type, found: Type },
    InvalidCondition { found: Type },
    BranchTypeMismatch { then_type: Type, else_type: Type },
}

impl fmt::Display for TypeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
            Self::UnboundTypeVariable { name } => write!(f, "unbound type variable `{name}`"),
            Self::NotAFunction { found } => {
                write!(f, "cannot apply a term of type `{found}`; expected a function type")
            }
            Self::NotPolymorphic { found } => {
                write!(f, "cannot apply a term of type `{found}` to a type; expected `∀X. T`")
            }
            Self::BoundViolation { arg, bound } => {
                write!(f, "type argument `{arg}` is not a subtype of the bound `{bound}`")
            }
            Self::OutsideTheLanguage { found } => write!(
                f,
                "`{found}` is not part of this language: `Top` and bounded quantification belong to f-sub"
            ),
            Self::ArgumentMismatch { expected, found } => {
                write!(f, "argument has type `{found}`, but the function expects `{expected}`")
            }
            Self::InvalidCondition { found } => write!(f, "if condition must have type Bool, found `{found}`"),
            Self::BranchTypeMismatch { then_type, else_type } => write!(
                f,
                "if branches must have the same type, found `{then_type}` and `{else_type}`"
            ),
        }
    }
}

impl std::error::Error for TypeError {}

impl From<CoreTypeError<Type>> for TypeError {
    fn from(error: CoreTypeError<Type>) -> Self {
        match error {
            CoreTypeError::InvalidCondition { found } => Self::InvalidCondition { found },
            CoreTypeError::BranchTypeMismatch { then_type, else_type } => {
                Self::BranchTypeMismatch { then_type, else_type }
            }
            CoreTypeError::ExpectedNat { .. } | CoreTypeError::OperandMismatch { .. } => {
                unreachable!("system-f has no Nat or operators")
            }
        }
    }
}

impl From<LambdaTypeError<Type>> for TypeError {
    fn from(error: LambdaTypeError<Type>) -> Self {
        match error {
            LambdaTypeError::UnboundVariable { name } => Self::UnboundVariable { name },
            LambdaTypeError::NotAFunction { found } => Self::NotAFunction { found },
            LambdaTypeError::ArgumentMismatch { expected, found } => Self::ArgumentMismatch { expected, found },
        }
    }
}

impl From<PolyTypeError<Type>> for TypeError {
    fn from(error: PolyTypeError<Type>) -> Self {
        match error {
            PolyTypeError::NotPolymorphic { found } => Self::NotPolymorphic { found },
            PolyTypeError::UnboundTypeVariable { name } => Self::UnboundTypeVariable { name },
            PolyTypeError::BoundViolation { arg, bound } => Self::BoundViolation { arg, bound },
        }
    }
}

/// A tipagem de uma linguagem com `Poly` sobre o [`Type`] compartilhado, para a
/// disciplina `D`.
pub struct PolyTyping<D: Discipline>(PhantomData<D>);

/// System F: tipos comparados módulo α, sem `Top` nem limites.
pub type SystemFTyping = PolyTyping<Invariant>;
/// F<: (kernel): subtipagem, `Top` e quantificação limitada.
pub type FSubTyping = PolyTyping<Kernel>;

impl<D: Discipline> PolyTyping<D> {
    /// `Γ; Δ ⊢ t : T`, com `env` = Δ, as variáveis de tipo em escopo e os seus limites.
    pub fn locate_in(
        ctx: &Context<Type>,
        env: &[(String, Type)],
        term: &Term,
    ) -> Result<TypingDerivation<Self>, Located<TypeError>> {
        // os tipos que o termo escreve precisam existir na disciplina
        let outside = |found: &Type| Located::at(TypeError::OutsideTheLanguage { found: found.clone() }, vec![]);
        for ty in term.own_types() {
            if !D::admits(ty) {
                return Err(outside(ty));
            }
        }
        if let Term::Poly(Poly::TyAbs { bound: Some(bound), .. }) = term {
            if !D::BOUNDED {
                return Err(outside(bound));
            }
        }
        match term {
            Term::Bool(node) => type_bools(
                term,
                ctx,
                node,
                Order::LeftToRight,
                &mut |child: &Term| Self::locate_in(ctx, env, child),
            ),
            // T-App com subsunção: o argumento só precisa ser subtipo do domínio, e o
            // tipo da função é visto pelo seu limite quando é uma variável de tipo
            Term::Lam(Lambda::App { func, arg }) => {
                let func_derivation = Self::locate_in(ctx, env, func).map_err(|e| e.under(0))?;
                let arg_derivation = Self::locate_in(ctx, env, arg).map_err(|e| e.under(1))?;
                let func_type = func_derivation.conclusion.ty.clone();
                let exposed = D::expose(env, &func_type);
                let Some((from, to)) = exposed.as_arrow() else {
                    return Err(Located::at(TypeError::NotAFunction { found: func_type }, vec![0]));
                };
                if !D::subtype(env, &arg_derivation.conclusion.ty, from) {
                    return Err(Located::at(
                        TypeError::ArgumentMismatch {
                            expected: from.clone(),
                            found: arg_derivation.conclusion.ty.clone(),
                        },
                        vec![1],
                    ));
                }
                Ok(Derivation::node(
                    Typed::new(ctx.clone(), term.clone(), to.clone()),
                    LamTypingRule::App.into(),
                    vec![func_derivation, arg_derivation],
                ))
            }
            Term::Lam(node) => {
                // a anotação de uma λ só pode usar variáveis de tipo em escopo
                if let Lambda::Abs { ann, .. } = node {
                    if let Err(name) = well_formed(ann, env) {
                        return Err(Located::at(TypeError::UnboundTypeVariable { name }, vec![]));
                    }
                }
                let mut sub = |inner: &Context<Type>, child: &Term| Self::locate_in(inner, env, child);
                type_lambda(term, ctx, node, true, &mut sub)
            }
            Term::Poly(node) => type_poly::<_, _, D, _, _>(
                term,
                ctx,
                env,
                node,
                &mut |inner: &[(String, Type)], child: &Term| Self::locate_in(ctx, inner, child),
            ),
        }
    }
}

impl<D: Discipline> Typing for PolyTyping<D> {
    type Term = Term;
    type Type = Type;
    type Rule = TypingRule;
    type Error = TypeError;

    fn check(term: &Term) -> Result<TypingDerivation<Self>, TypeError> {
        Self::locate_in(&Context::empty(), &[], term).map_err(|located| located.error)
    }

    fn error_path(term: &Term) -> Option<Vec<usize>> {
        Self::locate_in(&Context::empty(), &[], term).err().map(|located| located.path)
    }

    /// Com subtipos, o tipo depois de um passo é um subtipo do de antes.
    fn preserves(before: &Type, after: &Type) -> bool {
        D::subtype(&[], after, before)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::languages::lambda::system_f::testing::parse;

    fn ty(source: &str) -> Result<String, TypeError> {
        SystemFTyping::type_of(&parse(source)).map(|t| t.to_string())
    }

    #[test]
    fn the_polymorphic_identity() {
        assert_eq!(ty("ΛX. λx:X. x").unwrap(), "∀X. X->X");
    }

    #[test]
    fn instantiation_substitutes_the_type() {
        assert_eq!(ty("(ΛX. λx:X. x) [Bool]").unwrap(), "Bool->Bool");
        assert_eq!(ty("(ΛX. λx:X. x) [Bool] true").unwrap(), "Bool");
    }

    #[test]
    fn a_polymorphic_argument_is_used_at_two_types() {
        // λf:∀X. X->X. if f [Bool] true then f [Bool->Bool] (λb:Bool. b) true else false
        let source = "λf:∀X. X->X. if f [Bool] true then (f [Bool->Bool] (λb:Bool. b)) true else false";
        assert_eq!(ty(source).unwrap(), "(∀X. X->X)->Bool");
    }

    #[test]
    fn types_are_compared_up_to_alpha_equivalence() {
        // o argumento tem `∀Y. Y->Y`, o parâmetro pede `∀X. X->X`
        assert_eq!(ty("(λf:∀X. X->X. f [Bool] true) (ΛY. λy:Y. y)").unwrap(), "Bool");
    }

    #[test]
    fn unbound_type_variables_are_errors() {
        assert_eq!(ty("λx:Boool. x"), Err(TypeError::UnboundTypeVariable { name: "Boool".into() }));
        assert_eq!(ty("(ΛX. λx:X. x) [Y]"), Err(TypeError::UnboundTypeVariable { name: "Y".into() }));
        // a variável de tipo não escapa do escopo da ΛX
        assert_eq!(ty("(ΛX. λx:X. x) [Bool] (λy:X. y)").unwrap_err(), TypeError::UnboundTypeVariable { name: "X".into() });
    }

    #[test]
    fn applying_a_non_polymorphic_term_to_a_type() {
        assert!(matches!(ty("true [Bool]"), Err(TypeError::NotPolymorphic { .. })));
        assert_eq!(SystemFTyping::error_path(&parse("true [Bool]")), Some(vec![0]));
    }

    #[test]
    fn a_shadowing_type_abstraction_does_not_capture() {
        // λx:X. ΛX. x: o `x` tem o X de fora, e o resultado não é `∀X. X`
        let t = Term::ty_abs("X", parse("λx:X. ΛX. x"));
        let ty = SystemFTyping::type_of(&t).unwrap();
        assert_eq!(ty.to_string(), "∀X. X->∀X1. X");
    }

    #[test]
    fn the_wrong_instance_is_a_mismatch() {
        assert!(matches!(
            ty("(ΛX. λx:X. x) [Bool] (λb:Bool. b)"),
            Err(TypeError::ArgumentMismatch { .. })
        ));
    }

    #[test]
    fn church_booleans() {
        // CBool = ∀X. X -> X -> X
        assert_eq!(ty("ΛX. λt:X. λf:X. t").unwrap(), "∀X. X->X->X");
    }
}
