//! Semântica natural de `lambda`: `t ⇓ v` (call-by-value).
//!
//! ```text
//!                       t1 ⇓ λx. t12   t2 ⇓ v2   [x ↦ v2] t12 ⇓ v
//!   λx. t ⇓ λx. t       ----------------------------------------   (E-App)
//!      (E-Abs)                        t1 t2 ⇓ v
//! ```
//!
//! A ordem em que `t1` e `t2` são avaliados é a da política `O`
//! ([`OrderPolicy`]): só muda qual erro (ou qual divergência) vem primeiro. As
//! premissas da derivação ficam sempre na ordem do texto da regra.
//!
//! Termo travado e termo divergente não têm derivação. Para que a recursão
//! não estoure a pilha há um limite de profundidade ([`MAX_DEPTH`]).

use std::fmt;
use std::marker::PhantomData;

use crate::backbone::semantics::{BigStep, EvalDerivation, LeftToRight, OrderPolicy};

use crate::backbone::render::outline::Located;
use crate::features::lambda::{eval_lambda, LamEvalRule, LambdaEvalError};
use super::terms::{Construct, Term};

/// Profundidade máxima da derivação (protege contra ω e contra a pilha
/// pequena do WebAssembly).
pub const MAX_DEPTH: usize = 200;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EvalError {
    /// Variável livre: não há regra para ela.
    UnboundVariable { name: String },
    /// A função não avaliou para uma abstração (não acontece com termos
    /// fechados: todo valor é uma abstração).
    NotAFunction { found: Term },
    /// Limite de profundidade excedido (provável divergência).
    TooDeep { limit: usize },
}

impl fmt::Display for EvalError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
            Self::NotAFunction { found } => write!(f, "cannot apply `{found}`: not a function"),
            Self::TooDeep { limit } => {
                write!(f, "evaluation exceeded the depth limit of {limit} (diverges?)")
            }
        }
    }
}

impl std::error::Error for EvalError {}

impl From<LambdaEvalError<Term>> for EvalError {
    fn from(error: LambdaEvalError<Term>) -> Self {
        match error {
            LambdaEvalError::UnboundVariable { name } => Self::UnboundVariable { name },
            LambdaEvalError::NotAFunction { found } => Self::NotAFunction { found },
        }
    }
}

pub type EvalRule = LamEvalRule;

pub struct LambdaBigStep<O = LeftToRight>(PhantomData<fn() -> O>);

impl<O: OrderPolicy<Construct>> LambdaBigStep<O> {
    fn eval(term: &Term, depth: usize) -> Result<EvalDerivation<Self>, Located<EvalError>> {
        if depth > MAX_DEPTH {
            return Err(Located::at(EvalError::TooDeep { limit: MAX_DEPTH }, vec![]));
        }
        let left_first = O::order(&Construct::App).left_first();
        let mut sub = |child: &Term| Self::eval(child, depth + 1);
        eval_lambda(term, term.node(), left_first, &mut sub)
    }
}

impl<O: OrderPolicy<Construct>> BigStep for LambdaBigStep<O> {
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
