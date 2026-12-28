//! Tipagem de `system-f` (TAPL, cap. 23): `Γ ⊢ t : T`, com as variáveis de tipo em escopo.
//! As regras de `stlc` mais `T-TAbs` e `T-TApp` (ver [`crate::features::poly`]).
//!
//! Um tipo só pode usar variáveis de tipo que uma `ΛX` (ou um `∀X`) liga: `λx:Boool. x`
//! é o erro `unbound type variable`, e não um tipo base novo (diferente de `stlc`).

use std::fmt;

use crate::backbone::render::outline::Located;
use crate::backbone::semantics::{Order, Typing, TypingDerivation};
use crate::backbone::Context;
use crate::features::bools::{type_bools, BoolTypingRule};
use crate::features::core::TypeError as CoreTypeError;
use crate::features::lambda::{type_lambda, LamTypingRule, Lambda, LambdaTypeError};
use crate::features::poly::{type_poly, well_formed, PolyTypeError, PolyTypingRule};

use super::terms::Term;
use super::types::Type;

crate::rules! {
    pub enum TypingRule {
        True => "T-True" { [] => r"\Gamma \vdash \mathsf{true} : \mathsf{Bool}" },
        False => "T-False" { [] => r"\Gamma \vdash \mathsf{false} : \mathsf{Bool}" },
        If => "T-If" {
            [r"\Gamma \vdash t_1 : \mathsf{Bool}", r"\Gamma \vdash t_2 : T", r"\Gamma \vdash t_3 : T"]
                => r"\Gamma \vdash \mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 : T"
        },
        Var => "T-Var" { [r"x{:}T \in \Gamma"] => r"\Gamma \vdash x : T" },
        Abs => "T-Abs" {
            [r"\Gamma,\, x{:}T_1 \vdash t_2 : T_2"]
                => r"\Gamma \vdash \lambda x{:}T_1.\, t_2 : T_1 \to T_2"
        },
        App => "T-App" {
            [r"\Gamma \vdash t_1 : T_{11} \to T_{12}", r"\Gamma \vdash t_2 : T_{11}"]
                => r"\Gamma \vdash t_1\ t_2 : T_{12}"
        },
        TAbs => "T-TAbs" {
            [r"\Gamma \vdash t_2 : T_2"] => r"\Gamma \vdash \Lambda X.\, t_2 : \forall X.\, T_2"
        },
        TApp => "T-TApp" {
            [r"\Gamma \vdash t_1 : \forall X.\, T_{12}"]
                => r"\Gamma \vdash t_1\ [T_2] : [X \mapsto T_2]\, T_{12}"
        },
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeError {
    UnboundVariable { name: String },
    UnboundTypeVariable { name: String },
    NotAFunction { found: Type },
    NotPolymorphic { found: Type },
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

impl From<BoolTypingRule> for TypingRule {
    fn from(rule: BoolTypingRule) -> Self {
        match rule {
            BoolTypingRule::True => Self::True,
            BoolTypingRule::False => Self::False,
            BoolTypingRule::If => Self::If,
        }
    }
}

impl From<LamTypingRule> for TypingRule {
    fn from(rule: LamTypingRule) -> Self {
        match rule {
            LamTypingRule::Var => Self::Var,
            LamTypingRule::Abs => Self::Abs,
            LamTypingRule::App => Self::App,
        }
    }
}

impl From<PolyTypingRule> for TypingRule {
    fn from(rule: PolyTypingRule) -> Self {
        match rule {
            PolyTypingRule::TAbs => Self::TAbs,
            PolyTypingRule::TApp => Self::TApp,
        }
    }
}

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
        }
    }
}

pub struct SystemFTyping;

impl SystemFTyping {
    /// `Γ; Δ ⊢ t : T`, com `tyvars` = Δ, as variáveis de tipo em escopo.
    pub fn locate_in(
        ctx: &Context<Type>,
        tyvars: &[String],
        term: &Term,
    ) -> Result<TypingDerivation<Self>, Located<TypeError>> {
        match term {
            Term::Bool(node) => type_bools(
                term,
                ctx,
                node,
                Order::LeftToRight,
                &mut |child: &Term| Self::locate_in(ctx, tyvars, child),
            ),
            Term::Lam(node) => {
                // a anotação de uma λ só pode usar variáveis de tipo em escopo
                if let Lambda::Abs { ann, .. } = node {
                    if let Err(name) = well_formed(ann, tyvars) {
                        return Err(Located::at(TypeError::UnboundTypeVariable { name }, vec![]));
                    }
                }
                let mut sub = |inner: &Context<Type>, child: &Term| Self::locate_in(inner, tyvars, child);
                type_lambda(term, ctx, node, true, &mut sub)
            }
            Term::Poly(node) => type_poly(term, ctx, tyvars, node, &mut |vars: &[String], child: &Term| {
                Self::locate_in(ctx, vars, child)
            }),
        }
    }
}

impl Typing for SystemFTyping {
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
