//! Semântica estrutural de `typed-arith` (TAPL, fig. 3-2) e das suas extensões.
//!
//! ```text
//!   if true then t2 else t3 → t2            (E-IfTrue)
//!   if false then t2 else t3 → t3           (E-IfFalse)
//!   t1 → t1'  ⟹  if t1 then t2 else t3 → if t1' then t2 else t3   (E-If)
//!   t1 → t1'  ⟹  succ t1 → succ t1'         (E-Succ)
//!   pred 0 → 0                               (E-PredZero)
//!   pred (succ nv1) → nv1                    (E-PredSucc)
//!   t1 → t1'  ⟹  pred t1 → pred t1'         (E-Pred)
//!   iszero 0 → true                          (E-IszeroZero)
//!   iszero (succ nv1) → false                (E-IszeroSucc)
//!   t1 → t1'  ⟹  iszero t1 → iszero t1'     (E-IsZero)
//! ```
//!
//! As extensões acrescentam `not` e os operadores binários. Num binário, o
//! operando que **a ordem de avaliação visita primeiro** é reduzido até virar
//! valor (`E-Op1`); só então o outro (`E-Op2`); com os dois valores, o
//! operador calcula (`E-Plus`, `E-Times`, ...). Com a ordem da esquerda para a
//! direita, `E-Op1` reduz o operando esquerdo; da direita para a esquerda, o
//! direito.
//!
//! Os valores são `true`, `false` e os valores numéricos. Um termo como
//! `succ true` ou `true + 1` é uma forma normal que não é valor: está travado.

use std::marker::PhantomData;

use crate::backbone::semantics::{Path, Step, Transition};
use crate::features::bools::{step_bools, BoolStepRule};
use crate::features::nats::{step_nats, NatStepRule};
use crate::features::operators::{step_ops, OpStepRule};
use crate::features::term::FamilyTerm;

use super::terms::{order_of, Term};
use super::variant::{Typed, Variant};

crate::compose_rules! {
    pub enum StepRule { Bool(BoolStepRule), Nat(NatStepRule), Op(OpStepRule) }
}

impl StepRule {
    /// As regras do núcleo (sem as extensões).
    pub const CORE: &'static [StepRule] =
        Self::ALL.split_at(BoolStepRule::ALL.len() + NatStepRule::ALL.len()).0;
}

pub struct TypedArithSmallStep<V = Typed>(PhantomData<fn() -> V>);

impl<V: Variant> TypedArithSmallStep<V> {
    /// A regra mais externa e o termo seguinte (sem montar a `Transition`
    /// a cada nível da congruência).
    fn reduce(term: &Term) -> Option<(StepRule, Term, Path)> {
        let mut sub = |child: &Term| Self::reduce(child).map(|(_, next, path)| (next, path));
        match term {
            Term::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Nat(n) => step_nats(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Op(n) => {
                step_ops(n, order_of::<V::Eval>, &mut sub).map(|(r, t, p)| (r.into(), t, p))
            }
        }
    }
}

impl<V: Variant> Step for TypedArithSmallStep<V> {
    type State = Term;
    type Rule = StepRule;

    fn rules() -> &'static [StepRule] {
        if V::EXTENDED {
            StepRule::ALL
        } else {
            StepRule::CORE
        }
    }

    fn is_final(term: &Term) -> bool {
        term.is_value()
    }

    fn step(term: &Term) -> Option<Transition<StepRule, Term>> {
        let (rule, next, path) = Self::reduce(term)?;
        Some(Transition::new(rule, term.clone(), next).at(path))
    }
}
