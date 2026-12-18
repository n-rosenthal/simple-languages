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

use crate::backbone::semantics::{OrderPolicy, Path, Step, Transition};

use super::terms::{BinaryOp, Term};
use super::variant::{Typed, Variant};

crate::rules! {
    pub enum StepRule {
        IfTrue => "E-IfTrue" {
            [] => r"\mathsf{if}\ \mathsf{true}\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to t_2"
        },
        IfFalse => "E-IfFalse" {
            [] => r"\mathsf{if}\ \mathsf{false}\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to t_3"
        },
        If => "E-If" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to \mathsf{if}\ t_1'\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3"
        },
        Succ => "E-Succ" { [r"t_1 \to t_1'"] => r"\mathsf{succ}\ t_1 \to \mathsf{succ}\ t_1'" },
        PredZero => "E-PredZero" { [] => r"\mathsf{pred}\ 0 \to 0" },
        PredSucc => "E-PredSucc" {
            [] => r"\mathsf{pred}\ (\mathsf{succ}\ nv_1) \to nv_1"
        },
        Pred => "E-Pred" { [r"t_1 \to t_1'"] => r"\mathsf{pred}\ t_1 \to \mathsf{pred}\ t_1'" },
        IsZeroZero => "E-IszeroZero" { [] => r"\mathsf{iszero}\ 0 \to \mathsf{true}" },
        IsZeroSucc => "E-IszeroSucc" {
            [] => r"\mathsf{iszero}\ (\mathsf{succ}\ nv_1) \to \mathsf{false}"
        },
        IsZero => "E-IsZero" {
            [r"t_1 \to t_1'"] => r"\mathsf{iszero}\ t_1 \to \mathsf{iszero}\ t_1'"
        },
        // --- extensões ---
        NotTrue => "E-NotTrue" { [] => r"\mathsf{not}\ \mathsf{true} \to \mathsf{false}" },
        NotFalse => "E-NotFalse" { [] => r"\mathsf{not}\ \mathsf{false} \to \mathsf{true}" },
        Not => "E-Not" { [r"t_1 \to t_1'"] => r"\mathsf{not}\ t_1 \to \mathsf{not}\ t_1'" },
        Op1 => "E-Op1" {
            [r"t \to t'", r"t\ \text{is the operand evaluated first}"]
                => r"\oplus(\ldots,\, t,\, \ldots) \to \oplus(\ldots,\, t',\, \ldots)"
        },
        Op2 => "E-Op2" {
            [r"t \to t'", r"v\ \text{(the operand evaluated first) is a value}"]
                => r"\oplus(\ldots,\, t,\, \ldots) \to \oplus(\ldots,\, t',\, \ldots)"
        },
        Add => "E-Plus" { [] => r"nv_1 + nv_2 \to nv_3" },
        Mul => "E-Times" { [] => r"nv_1 \times nv_2 \to nv_3" },
        Sub => "E-Minus" { [] => r"nv_1 - nv_2 \to nv_3" },
        Lt => "E-Lt" { [] => r"nv_1 < nv_2 \to b" },
        Eq => "E-EqNat" { [] => r"nv_1 = nv_2 \to b" },
        And => "E-And" { [] => r"b_1 \wedge b_2 \to b_3" },
        Or => "E-Or" { [] => r"b_1 \vee b_2 \to b_3" },
    }
}

impl StepRule {
    /// As regras do núcleo (sem as extensões).
    pub const CORE: &'static [StepRule] = &[
        Self::IfTrue,
        Self::IfFalse,
        Self::If,
        Self::Succ,
        Self::PredZero,
        Self::PredSucc,
        Self::Pred,
        Self::IsZeroZero,
        Self::IsZeroSucc,
        Self::IsZero,
    ];

    fn compute(op: BinaryOp) -> Self {
        match op {
            BinaryOp::Add => Self::Add,
            BinaryOp::Mul => Self::Mul,
            BinaryOp::Sub => Self::Sub,
            BinaryOp::LessThan => Self::Lt,
            BinaryOp::Equal => Self::Eq,
            BinaryOp::And => Self::And,
            BinaryOp::Or => Self::Or,
        }
    }
}

pub struct TypedArithSmallStep<V = Typed>(PhantomData<fn() -> V>);

impl<V: Variant> TypedArithSmallStep<V> {
    /// A regra mais externa e o termo seguinte (sem montar a `Transition`
    /// a cada nível da congruência).
    fn reduce(term: &Term) -> Option<(StepRule, Term, Path)> {
        // sob um construtor de um filho só (succ, pred, ...): o redex fica no
        // filho 0
        let under = |child: &Term, wrap: fn(Term) -> Term, rule: StepRule| {
            let (_, inner, mut path) = Self::reduce(child)?;
            path.insert(0, 0);
            Some((rule, wrap(inner), path))
        };

        match term {
            Term::True | Term::False | Term::Zero => None,

            Term::If { condition, then_branch, else_branch } => match **condition {
                Term::True => Some((StepRule::IfTrue, (**then_branch).clone(), vec![])),
                Term::False => Some((StepRule::IfFalse, (**else_branch).clone(), vec![])),
                _ => {
                    let (_, inner, mut path) = Self::reduce(condition)?;
                    path.insert(0, 0);
                    Some((
                        StepRule::If,
                        Term::if_then_else(inner, (**then_branch).clone(), (**else_branch).clone()),
                        path,
                    ))
                }
            },

            Term::Succ(t) => under(t, Term::succ, StepRule::Succ),

            Term::Pred(t) => match &**t {
                Term::Zero => Some((StepRule::PredZero, Term::Zero, vec![])),
                Term::Succ(nv) if nv.is_numeric_value() => {
                    Some((StepRule::PredSucc, (**nv).clone(), vec![]))
                }
                _ => under(t, Term::pred, StepRule::Pred),
            },

            Term::IsZero(t) => match &**t {
                Term::Zero => Some((StepRule::IsZeroZero, Term::True, vec![])),
                Term::Succ(nv) if nv.is_numeric_value() => {
                    Some((StepRule::IsZeroSucc, Term::False, vec![]))
                }
                _ => under(t, Term::is_zero, StepRule::IsZero),
            },

            Term::Not(t) => match &**t {
                Term::True => Some((StepRule::NotTrue, Term::False, vec![])),
                Term::False => Some((StepRule::NotFalse, Term::True, vec![])),
                _ => under(t, Term::not, StepRule::Not),
            },

            Term::Binary { op, lhs, rhs } => {
                // dois valores: calcula (ou trava, se não servem ao operador)
                if lhs.is_value() && rhs.is_value() {
                    return op
                        .apply(lhs, rhs)
                        .map(|result| (StepRule::compute(*op), result, vec![]));
                }

                let left_first = V::Eval::order(&op.construct()).left_first();
                let (first, second) = if left_first { (lhs, rhs) } else { (rhs, lhs) };

                // o operando visitado primeiro, até virar valor; depois o outro
                let (rule, reduced, mut path, is_first) = if !first.is_value() {
                    let (_, inner, path) = Self::reduce(first)?;
                    (StepRule::Op1, inner, path, true)
                } else {
                    let (_, inner, path) = Self::reduce(second)?;
                    (StepRule::Op2, inner, path, false)
                };

                let reduced_is_left = left_first == is_first;
                path.insert(0, if reduced_is_left { 0 } else { 1 });
                let next = if reduced_is_left {
                    Term::binary(*op, reduced, (**rhs).clone())
                } else {
                    Term::binary(*op, (**lhs).clone(), reduced)
                };
                Some((rule, next, path))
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
