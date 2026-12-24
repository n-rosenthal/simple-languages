//! Semântica natural de `typed-arith` e das suas extensões: `t ⇓ v`
//! (TAPL, exercício 3.5.17).
//!
//! ```text
//!   v ⇓ v   (B-Value, para true, false e 0)
//!
//!   t1 ⇓ true   t2 ⇓ v2              t1 ⇓ false   t3 ⇓ v3
//!   -------------------------        -------------------------
//!   if t1 then t2 else t3 ⇓ v2       if t1 then t2 else t3 ⇓ v3
//!
//!   t1 ⇓ nv1                t1 ⇓ 0              t1 ⇓ succ nv1
//!   ----------------        -----------         ------------------
//!   succ t1 ⇓ succ nv1      pred t1 ⇓ 0         pred t1 ⇓ nv1
//!
//!   t1 ⇓ 0                  t1 ⇓ succ nv1
//!   ------------------      ----------------------
//!   iszero t1 ⇓ true        iszero t1 ⇓ false
//! ```
//!
//! Nas extensões, os dois operandos de um operador binário são avaliados na
//! ordem da variante (`V::Eval`): o primeiro erro de avaliação é o do operando
//! visitado primeiro. As premissas da derivação ficam na ordem do texto.
//!
//! O valor de um termo é outro termo. Um termo travado não tem derivação:
//! é um erro de avaliação.

use crate::backbone::render::outline::Located;
use std::marker::PhantomData;

use crate::backbone::semantics::{BigStep, EvalDerivation};
use crate::features::bools::{eval_bools, BoolEvalRule};
use crate::features::core::ValueRule;
use crate::features::nats::{eval_nats, NatEvalRule};
use crate::features::operators::{eval_ops, OpEvalRule};

use super::terms::{order_of, Term};
use super::variant::{Typed, Variant};

crate::compose_rules! {
    pub enum EvalRule {
        Value(ValueRule),
        Bool(BoolEvalRule),
        Nat(NatEvalRule),
        Op(OpEvalRule),
    }
}

impl EvalRule {
    /// As regras do núcleo (sem as extensões).
    pub const CORE: &'static [EvalRule] = Self::ALL
        .split_at(ValueRule::ALL.len() + BoolEvalRule::ALL.len() + NatEvalRule::ALL.len())
        .0;
}

pub type EvalError = crate::features::core::EvalError<Term>;

pub struct TypedArithBigStep<V = Typed>(PhantomData<fn() -> V>);

impl<V: Variant> BigStep for TypedArithBigStep<V> {
    type Term = Term;
    type Value = Term;
    type Rule = EvalRule;
    type Error = EvalError;

    fn rules() -> &'static [EvalRule] {
        if V::EXTENDED {
            EvalRule::ALL
        } else {
            EvalRule::CORE
        }
    }

    fn evaluate(term: &Term) -> Result<EvalDerivation<Self>, EvalError> {
        // Os fragmentos localizam seus erros; este idioma só quer o erro.
        let mut sub = |child: &Term| Self::evaluate(child).map_err(|e| Located::at(e, Vec::new()));
        match term {
            Term::Bool(n) => eval_bools(term, n, &mut sub),
            Term::Nat(n) => eval_nats(term, n, &mut sub),
            Term::Op(n) => eval_ops(term, n, order_of::<V::Eval>, &mut sub),
        }
        .map_err(|located| located.error)
    }
}
