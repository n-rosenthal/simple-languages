//! Semântica natural de `system-f`: `t ⇓ v` (CBV). As regras de `stlc` mais
//!
//! ```text
//!   ΛX. t ⇓ ΛX. t                                  (E-TAbs)
//!   t1 ⇓ ΛX. t12   [X ↦ T2] t12 ⇓ v   ⟹  t1 [T2] ⇓ v   (E-TApp)
//! ```

use std::fmt;

use crate::backbone::render::outline::Located;
use crate::backbone::semantics::{BigStep, Derivation, Eval, EvalDerivation};
use crate::features::bools::{eval_bools, BoolEvalRule, Bools};
use crate::features::core::{EvalError as CoreEvalError, ValueRule};
use crate::features::lambda::{eval_lambda, LamEvalRule, LambdaEvalError};
use crate::features::poly::{eval_poly, PolyEvalError, PolyEvalRule};

use super::terms::Term;

/// Profundidade máxima da derivação (protege da divergência e da pilha do WebAssembly).
pub const MAX_DEPTH: usize = 200;

crate::rules! {
    pub enum EvalRule {
        True => "E-True" { [] => r"\mathsf{true} \Downarrow \mathsf{true}" },
        False => "E-False" { [] => r"\mathsf{false} \Downarrow \mathsf{false}" },
        IfTrue => "E-IfTrue" {
            [r"t_1 \Downarrow \mathsf{true}", r"t_2 \Downarrow v"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \Downarrow v"
        },
        IfFalse => "E-IfFalse" {
            [r"t_1 \Downarrow \mathsf{false}", r"t_3 \Downarrow v"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \Downarrow v"
        },
        Abs => "E-Abs" { [] => r"\lambda x{:}T.\, t \Downarrow \lambda x{:}T.\, t" },
        App => "E-App" {
            [
                r"t_1 \Downarrow \lambda x{:}T.\, t_{12}",
                r"t_2 \Downarrow v_2",
                r"[x \mapsto v_2]\, t_{12} \Downarrow v"
            ] => r"t_1\ t_2 \Downarrow v"
        },
        TAbs => "E-TAbs" { [] => r"\Lambda X.\, t \Downarrow \Lambda X.\, t" },
        TApp => "E-TApp" {
            [r"t_1 \Downarrow \Lambda X.\, t_{12}", r"[X \mapsto T_2]\, t_{12} \Downarrow v"]
                => r"t_1\ [T_2] \Downarrow v"
        },
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EvalError {
    UnboundVariable { name: String },
    NotAFunction { found: Term },
    NotATypeAbstraction { found: Term },
    InvalidCondition { found: Term },
    TooDeep { limit: usize },
}

impl fmt::Display for EvalError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
            Self::NotAFunction { found } => write!(f, "cannot apply `{found}`: not a function"),
            Self::NotATypeAbstraction { found } => {
                write!(f, "cannot apply `{found}` to a type: not a type abstraction")
            }
            Self::InvalidCondition { found } => write!(f, "if condition must be a Bool, found `{found}`"),
            Self::TooDeep { limit } => {
                write!(f, "evaluation exceeded the depth limit of {limit} (diverges?)")
            }
        }
    }
}

impl std::error::Error for EvalError {}

pub struct SystemFBigStep;

impl SystemFBigStep {
    fn eval(term: &Term, depth: usize) -> Result<EvalDerivation<Self>, Located<EvalError>> {
        if depth > MAX_DEPTH {
            return Err(Located::at(EvalError::TooDeep { limit: MAX_DEPTH }, vec![]));
        }
        let mut sub = |child: &Term| Self::eval(child, depth + 1);
        match term {
            Term::Bool(Bools::True) => Ok(Derivation::axiom(
                Eval { term: term.clone(), value: term.clone() },
                EvalRule::True,
            )),
            Term::Bool(Bools::False) => Ok(Derivation::axiom(
                Eval { term: term.clone(), value: term.clone() },
                EvalRule::False,
            )),
            Term::Bool(node) => eval_bools(term, node, &mut sub),
            Term::Lam(node) => eval_lambda(term, node, true, &mut sub),
            Term::Poly(node) => eval_poly(term, node, &mut sub),
        }
    }
}

impl From<BoolEvalRule> for EvalRule {
    fn from(rule: BoolEvalRule) -> Self {
        match rule {
            BoolEvalRule::IfTrue => Self::IfTrue,
            BoolEvalRule::IfFalse => Self::IfFalse,
        }
    }
}

impl From<ValueRule> for EvalRule {
    fn from(_: ValueRule) -> Self {
        Self::True
    }
}

impl From<LamEvalRule> for EvalRule {
    fn from(rule: LamEvalRule) -> Self {
        match rule {
            LamEvalRule::Abs => Self::Abs,
            LamEvalRule::App => Self::App,
        }
    }
}

impl From<PolyEvalRule> for EvalRule {
    fn from(rule: PolyEvalRule) -> Self {
        match rule {
            PolyEvalRule::TAbs => Self::TAbs,
            PolyEvalRule::TApp => Self::TApp,
        }
    }
}

impl From<CoreEvalError<Term>> for EvalError {
    fn from(error: CoreEvalError<Term>) -> Self {
        match error {
            CoreEvalError::InvalidCondition { found } => Self::InvalidCondition { found },
            CoreEvalError::ExpectedNat { .. } | CoreEvalError::ExpectedBool { .. } => {
                unreachable!("system-f has no Nat or operators")
            }
        }
    }
}

impl From<LambdaEvalError<Term>> for EvalError {
    fn from(error: LambdaEvalError<Term>) -> Self {
        match error {
            LambdaEvalError::UnboundVariable { name } => Self::UnboundVariable { name },
            LambdaEvalError::NotAFunction { found } => Self::NotAFunction { found },
        }
    }
}

impl From<PolyEvalError<Term>> for EvalError {
    fn from(error: PolyEvalError<Term>) -> Self {
        let PolyEvalError::NotATypeAbstraction { found } = error;
        Self::NotATypeAbstraction { found }
    }
}

impl BigStep for SystemFBigStep {
    type Term = Term;
    type Value = Term;
    type Rule = EvalRule;
    type Error = EvalError;

    fn evaluate(term: &Term) -> Result<EvalDerivation<Self>, EvalError> {
        Self::eval(term, 0).map_err(|located| located.error)
    }

    fn error_path(term: &Term) -> Option<Vec<usize>> {
        Self::eval(term, 0).err().map(|located| located.path)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::languages::lambda::system_f::testing::parse;

    fn value(source: &str) -> Term {
        SystemFBigStep::value_of(&parse(source)).unwrap()
    }

    #[test]
    fn values_evaluate_to_themselves() {
        for source in ["true", "λx:Bool. x", "ΛX. λx:X. x"] {
            assert_eq!(value(source), parse(source), "{source}");
        }
    }

    #[test]
    fn polymorphic_identity_at_bool() {
        assert_eq!(value("(ΛX. λx:X. x) [Bool] true"), parse("true"));
    }

    #[test]
    fn a_type_application_has_two_premises() {
        let derivation = SystemFBigStep::evaluate(&parse("(ΛX. λx:X. x) [Bool]")).unwrap();
        assert_eq!(derivation.rule, EvalRule::TApp);
        assert_eq!(derivation.premises.len(), 2);
    }

    #[test]
    fn errors() {
        assert!(matches!(
            SystemFBigStep::evaluate(&parse("true [Bool]")),
            Err(EvalError::NotATypeAbstraction { .. })
        ));
        assert!(matches!(
            SystemFBigStep::evaluate(&parse("x [Bool]")),
            Err(EvalError::UnboundVariable { .. })
        ));
        assert_eq!(SystemFBigStep::error_path(&parse("true [Bool]")), Some(vec![0]));
    }
}
