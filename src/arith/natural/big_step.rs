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

use std::fmt;
use std::marker::PhantomData;

use crate::common::semantics::{BigStep, Derivation, Eval, EvalDerivation, OrderPolicy};

use crate::common::outline::{under, Located};
use super::terms::{BinaryOp, Term};
use super::variant::{Typed, Variant};

crate::rules! {
    pub enum EvalRule {
        Value => "B-Value" { [] => r"v \Downarrow v" },
        IfTrue => "B-IfTrue" {
            [r"t_1 \Downarrow \mathsf{true}", r"t_2 \Downarrow v_2"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \Downarrow v_2"
        },
        IfFalse => "B-IfFalse" {
            [r"t_1 \Downarrow \mathsf{false}", r"t_3 \Downarrow v_3"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \Downarrow v_3"
        },
        Succ => "B-Succ" {
            [r"t_1 \Downarrow nv_1"] => r"\mathsf{succ}\ t_1 \Downarrow \mathsf{succ}\ nv_1"
        },
        PredZero => "B-PredZero" {
            [r"t_1 \Downarrow 0"] => r"\mathsf{pred}\ t_1 \Downarrow 0"
        },
        PredSucc => "B-PredSucc" {
            [r"t_1 \Downarrow \mathsf{succ}\ nv_1"] => r"\mathsf{pred}\ t_1 \Downarrow nv_1"
        },
        IsZeroZero => "B-IszeroZero" {
            [r"t_1 \Downarrow 0"] => r"\mathsf{iszero}\ t_1 \Downarrow \mathsf{true}"
        },
        IsZeroSucc => "B-IszeroSucc" {
            [r"t_1 \Downarrow \mathsf{succ}\ nv_1"] => r"\mathsf{iszero}\ t_1 \Downarrow \mathsf{false}"
        },
        // --- extensões ---
        NotTrue => "B-NotTrue" {
            [r"t_1 \Downarrow \mathsf{true}"] => r"\mathsf{not}\ t_1 \Downarrow \mathsf{false}"
        },
        NotFalse => "B-NotFalse" {
            [r"t_1 \Downarrow \mathsf{false}"] => r"\mathsf{not}\ t_1 \Downarrow \mathsf{true}"
        },
        Add => "B-Plus" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 + t_2 \Downarrow nv_3"
        },
        Mul => "B-Times" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 \times t_2 \Downarrow nv_3"
        },
        Sub => "B-Minus" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 - t_2 \Downarrow nv_3"
        },
        Lt => "B-Lt" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 < t_2 \Downarrow b"
        },
        Eq => "B-EqNat" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 = t_2 \Downarrow b"
        },
        And => "B-And" {
            [r"t_1 \Downarrow b_1", r"t_2 \Downarrow b_2"] => r"t_1 \wedge t_2 \Downarrow b_3"
        },
        Or => "B-Or" {
            [r"t_1 \Downarrow b_1", r"t_2 \Downarrow b_2"] => r"t_1 \vee t_2 \Downarrow b_3"
        },
    }
}

impl EvalRule {
    /// As regras do núcleo (sem as extensões).
    pub const CORE: &'static [EvalRule] = &[
        Self::Value,
        Self::IfTrue,
        Self::IfFalse,
        Self::Succ,
        Self::PredZero,
        Self::PredSucc,
        Self::IsZeroZero,
        Self::IsZeroSucc,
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

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EvalError {
    /// A condição de um `if` não avaliou para um booleano.
    InvalidCondition { found: Term },
    /// O argumento de `succ`, `pred` ou `iszero` (ou um operando numérico)
    /// não avaliou para um número.
    ExpectedNat { operator: &'static str, found: Term },
    /// O argumento de `not` (ou um operando booleano) não avaliou para um booleano.
    ExpectedBool { operator: &'static str, found: Term },
}

impl fmt::Display for EvalError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidCondition { found } => {
                write!(f, "if condition must be a Bool, found `{found}`")
            }
            Self::ExpectedNat { operator, found } => {
                write!(f, "`{operator}` expects a number, found `{found}`")
            }
            Self::ExpectedBool { operator, found } => {
                write!(f, "`{operator}` expects a Bool, found `{found}`")
            }
        }
    }
}

impl std::error::Error for EvalError {}

pub struct TypedArithBigStep<V = Typed>(PhantomData<fn() -> V>);

fn axiom<V: Variant>(term: &Term) -> EvalDerivation<TypedArithBigStep<V>> {
    Derivation::axiom(Eval { term: term.clone(), value: term.clone() }, EvalRule::Value)
}

impl<V: Variant> TypedArithBigStep<V> {
    /// O operando de um operador unário, avaliado para um valor numérico.
    fn numeric(
        operand: &Term,
        operator: &'static str,
    ) -> Result<(EvalDerivation<Self>, usize), Located<EvalError>> {
        let derivation = under!(Self::locate(operand), 0);
        match derivation.conclusion.value.numeral_value() {
            Some(n) => Ok((derivation, n)),
            // o operando avaliou para o valor errado: o culpado é ele
            None => Err(Located::at(
                EvalError::ExpectedNat { operator, found: derivation.conclusion.value },
                vec![0],
            )),
        }
    }
}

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
        Self::locate(term).map_err(|located| located.error)
    }

    fn error_path(term: &Term) -> Option<Vec<usize>> {
        Self::locate(term).err().map(|located| located.path)
    }
}

impl<V: Variant> TypedArithBigStep<V> {
    /// Como `evaluate`, mas o erro diz em qual subtermo ele aconteceu.
    fn locate(term: &Term) -> Result<EvalDerivation<Self>, Located<EvalError>> {
        match term {
            Term::True | Term::False | Term::Zero => Ok(axiom::<V>(term)),

            Term::If { condition, then_branch, else_branch } => {
                let condition = under!(Self::locate(condition), 0);
                let (rule, branch, index) = match &condition.conclusion.value {
                    Term::True => (EvalRule::IfTrue, then_branch, 1),
                    Term::False => (EvalRule::IfFalse, else_branch, 2),
                    other => {
                        return Err(Located::at(
                            EvalError::InvalidCondition { found: other.clone() },
                            vec![0],
                        ))
                    }
                };
                let branch = under!(Self::locate(branch), index);
                let value = branch.conclusion.value.clone();
                Ok(Derivation::node(Eval { term: term.clone(), value }, rule, vec![condition, branch]))
            }

            Term::Succ(t) => {
                let (inner, n) = Self::numeric(t, "succ")?;
                Ok(Derivation::node(
                    Eval { term: term.clone(), value: Term::numeral(n + 1) },
                    EvalRule::Succ,
                    vec![inner],
                ))
            }

            Term::Pred(t) => {
                let (inner, n) = Self::numeric(t, "pred")?;
                let (rule, value) = match n {
                    0 => (EvalRule::PredZero, Term::Zero),
                    _ => (EvalRule::PredSucc, Term::numeral(n - 1)),
                };
                Ok(Derivation::node(Eval { term: term.clone(), value }, rule, vec![inner]))
            }

            Term::IsZero(t) => {
                let (inner, n) = Self::numeric(t, "iszero")?;
                let (rule, value) = match n {
                    0 => (EvalRule::IsZeroZero, Term::True),
                    _ => (EvalRule::IsZeroSucc, Term::False),
                };
                Ok(Derivation::node(Eval { term: term.clone(), value }, rule, vec![inner]))
            }

            Term::Not(t) => {
                let inner = under!(Self::locate(t), 0);
                let (rule, value) = match inner.conclusion.value.bool_value() {
                    Some(true) => (EvalRule::NotTrue, Term::False),
                    Some(false) => (EvalRule::NotFalse, Term::True),
                    None => {
                        return Err(Located::at(
                            EvalError::ExpectedBool {
                                operator: "not",
                                found: inner.conclusion.value,
                            },
                            vec![0],
                        ))
                    }
                };
                Ok(Derivation::node(Eval { term: term.clone(), value }, rule, vec![inner]))
            }

            Term::Binary { op, lhs, rhs } => {
                let children = [&**lhs, &**rhs];
                let mut slots: Vec<Option<EvalDerivation<Self>>> = vec![None, None];

                // avalia na ordem da variante; o primeiro erro é o do primeiro visitado
                for i in V::Eval::order(&op.construct()).visit(2) {
                    let derivation = under!(Self::locate(children[i]), i);
                    let value = &derivation.conclusion.value;
                    let fits = match op.operand_type() {
                        super::types::Type::Nat => value.is_numeric_value(),
                        super::types::Type::Bool => value.bool_value().is_some(),
                    };
                    if !fits {
                        let found = value.clone();
                        let error = match op.operand_type() {
                            super::types::Type::Nat => {
                                EvalError::ExpectedNat { operator: op.symbol(), found }
                            }
                            super::types::Type::Bool => {
                                EvalError::ExpectedBool { operator: op.symbol(), found }
                            }
                        };
                        // o culpado é o operando que avaliou para o valor errado
                        return Err(Located::at(error, vec![i]));
                    }
                    slots[i] = Some(derivation);
                }

                let [Some(left), Some(right)] = <[_; 2]>::try_from(slots)
                    .unwrap_or_else(|_| unreachable!("two slots"))
                else {
                    unreachable!("every child was visited")
                };

                let value = op
                    .apply(&left.conclusion.value, &right.conclusion.value)
                    .expect("operands were checked against the operator");
                Ok(Derivation::node(
                    Eval { term: term.clone(), value },
                    EvalRule::compute(*op),
                    vec![left, right],
                ))
            }
        }
    }
}
