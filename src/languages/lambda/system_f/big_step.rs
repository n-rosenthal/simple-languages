//! Semântica natural de `system-f`: `t ⇓ v` (CBV). As regras de `stlc` mais
//!
//! ```text
//!   ΛX. t ⇓ ΛX. t                                  (E-TAbs)
//!   t1 ⇓ ΛX. t12   [X ↦ T2] t12 ⇓ v   ⟹  t1 [T2] ⇓ v   (E-TApp)
//! ```
//!
//! e as dos existenciais (cap. 24): `E-Pack` e `E-Unpack`.

use std::fmt;

use crate::backbone::render::outline::Located;
use crate::backbone::semantics::{BigStep, Derivation, Eval, EvalDerivation};
use crate::features::bools::{eval_bools, BoolEvalRule, Bools};
use crate::features::core::{EvalError as CoreEvalError, ValueRule};
use crate::features::lambda::{eval_lambda, LamEvalRule, LambdaEvalError};
use crate::features::exist::{eval_exist, ExistEvalError, ExistEvalRule};
use crate::features::lists::{eval_lists, ListEvalError, ListEvalRule};
use crate::features::poly::{eval_poly, PolyEvalError, PolyEvalRule};

use super::terms::Term;

/// Profundidade máxima da derivação (protege da divergência e da pilha do WebAssembly).
pub const MAX_DEPTH: usize = 200;

crate::compose_rules! {
    pub enum EvalRule { Value(ValueRule), Bool(BoolEvalRule), Lam(LamEvalRule), Poly(PolyEvalRule), Exist(ExistEvalRule), List(ListEvalRule) }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EvalError {
    UnboundVariable { name: String },
    NotAFunction { found: Term },
    NotATypeAbstraction { found: Term },
    NotAPackage { found: Term },
    InvalidCondition { found: Term },
    /// `isnil`, `head` e `tail` de um valor que não é lista, ou `head`/`tail` da lista vazia.
    List(ListEvalError<Term>),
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
            Self::NotAPackage { found } => write!(f, "cannot open `{found}`: not a package"),
            Self::InvalidCondition { found } => write!(f, "if condition must be a Bool, found `{found}`"),
            Self::List(error) => write!(f, "{error}"),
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
                ValueRule::Value.into(),
            )),
            Term::Bool(Bools::False) => Ok(Derivation::axiom(
                Eval { term: term.clone(), value: term.clone() },
                ValueRule::Value.into(),
            )),
            Term::Bool(node) => eval_bools(term, node, &mut sub),
            Term::Lam(node) => eval_lambda(term, node, true, &mut sub),
            Term::Poly(node) => eval_poly(term, node, &mut sub),
            Term::Exist(node) => eval_exist(term, node, &mut sub),
            Term::Lst(node) => eval_lists(term, node, &mut sub),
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

impl From<ExistEvalError<Term>> for EvalError {
    fn from(error: ExistEvalError<Term>) -> Self {
        let ExistEvalError::NotAPackage { found } = error;
        Self::NotAPackage { found }
    }
}

impl From<ListEvalError<Term>> for EvalError {
    fn from(error: ListEvalError<Term>) -> Self {
        Self::List(error)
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
        assert_eq!(derivation.rule, EvalRule::Poly(PolyEvalRule::TApp));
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
