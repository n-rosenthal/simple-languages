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

use crate::backbone::semantics::{BigStep, Derivation, Eval, EvalDerivation, LeftToRight, OrderPolicy};

use crate::backbone::render::outline::{under, Located};
use super::terms::{Construct, Term};

/// Profundidade máxima da derivação (protege contra ω e contra a pilha
/// pequena do WebAssembly).
pub const MAX_DEPTH: usize = 200;

crate::rules! {
    pub enum EvalRule {
        Abs => "E-Abs" { [] => r"\lambda x.\, t \Downarrow \lambda x.\, t" },
        App => "E-App" {
            [
                r"t_1 \Downarrow \lambda x.\, t_{12}",
                r"t_2 \Downarrow v_2",
                r"[x \mapsto v_2]\, t_{12} \Downarrow v"
            ] => r"t_1\ t_2 \Downarrow v"
        },
    }
}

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

pub struct LambdaBigStep<O = LeftToRight>(PhantomData<fn() -> O>);

impl<O: OrderPolicy<Construct>> LambdaBigStep<O> {
    fn eval(term: &Term, depth: usize) -> Result<EvalDerivation<Self>, Located<EvalError>> {
        if depth > MAX_DEPTH {
            return Err(Located::at(EvalError::TooDeep { limit: MAX_DEPTH }, vec![]));
        }

        match term {
            Term::Var(name) => {
                Err(Located::at(EvalError::UnboundVariable { name: name.clone() }, vec![]))
            }

            Term::Lambda { .. } => Ok(Derivation::axiom(
                Eval { term: term.clone(), value: term.clone() },
                EvalRule::Abs,
            )),

            Term::App { func, arg } => {
                let (func_derivation, arg_derivation) = if O::order(&Construct::App).left_first() {
                    let func_derivation = under!(Self::eval(func, depth + 1), 0);
                    (func_derivation, under!(Self::eval(arg, depth + 1), 1))
                } else {
                    let arg_derivation = under!(Self::eval(arg, depth + 1), 1);
                    (under!(Self::eval(func, depth + 1), 0), arg_derivation)
                };

                let (param, body) = match &func_derivation.conclusion.value {
                    Term::Lambda { param, body } => (param.clone(), body.clone()),
                    other => {
                        return Err(Located::at(
                            EvalError::NotAFunction { found: other.clone() },
                            vec![0],
                        ))
                    }
                };

                // o corpo instanciado não existe no texto: o culpado é a aplicação
                let instantiated = body.substitute(&param, &arg_derivation.conclusion.value);
                let body_derivation = match Self::eval(&instantiated, depth + 1) {
                    Ok(derivation) => derivation,
                    Err(e) => return Err(Located::at(e.error, vec![])),
                };

                Ok(Derivation::node(
                    Eval { term: term.clone(), value: body_derivation.conclusion.value.clone() },
                    EvalRule::App,
                    vec![func_derivation, arg_derivation, body_derivation],
                ))
            }
        }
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
