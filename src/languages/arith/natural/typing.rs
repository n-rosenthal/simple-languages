//! Tipagem de `typed-arith` (TAPL, fig. 8-2) e das suas extensões: `⊢ t : T`.
//!
//! A ordem em que os subtermos são examinados é a `V::Check` da variante:
//! o primeiro erro de tipo encontrado é o reportado. Só isso muda; um termo é
//! bem tipado, com o mesmo tipo, em qualquer ordem.

use std::fmt;
use std::marker::PhantomData;

use crate::backbone::semantics::{Derivation, OrderPolicy, Typed as TypedJudgment, Typing, TypingDerivation};

use crate::backbone::render::outline::Located;

use super::terms::Term;
use super::types::Type;
use super::variant::{Typed, Variant};

crate::rules! {
    pub enum TypingRule {
        True => "T-True" { [] => r"\vdash \mathsf{true} : \mathsf{Bool}" },
        False => "T-False" { [] => r"\vdash \mathsf{false} : \mathsf{Bool}" },
        If => "T-If" {
            [r"\vdash t_1 : \mathsf{Bool}", r"\vdash t_2 : T", r"\vdash t_3 : T"]
                => r"\vdash \mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 : T"
        },
        Zero => "T-Zero" { [] => r"\vdash 0 : \mathsf{Nat}" },
        Succ => "T-Succ" {
            [r"\vdash t_1 : \mathsf{Nat}"] => r"\vdash \mathsf{succ}\ t_1 : \mathsf{Nat}"
        },
        Pred => "T-Pred" {
            [r"\vdash t_1 : \mathsf{Nat}"] => r"\vdash \mathsf{pred}\ t_1 : \mathsf{Nat}"
        },
        IsZero => "T-IsZero" {
            [r"\vdash t_1 : \mathsf{Nat}"] => r"\vdash \mathsf{iszero}\ t_1 : \mathsf{Bool}"
        },
        // --- extensões ---
        Not => "T-Not" {
            [r"\vdash t_1 : \mathsf{Bool}"] => r"\vdash \mathsf{not}\ t_1 : \mathsf{Bool}"
        },
        Add => "T-Plus" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 + t_2 : \mathsf{Nat}"
        },
        Mul => "T-Times" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 \times t_2 : \mathsf{Nat}"
        },
        Sub => "T-Minus" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 - t_2 : \mathsf{Nat}"
        },
        Lt => "T-Lt" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 < t_2 : \mathsf{Bool}"
        },
        Eq => "T-EqNat" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 = t_2 : \mathsf{Bool}"
        },
        And => "T-And" {
            [r"\vdash t_1 : \mathsf{Bool}", r"\vdash t_2 : \mathsf{Bool}"]
                => r"\vdash t_1 \wedge t_2 : \mathsf{Bool}"
        },
        Or => "T-Or" {
            [r"\vdash t_1 : \mathsf{Bool}", r"\vdash t_2 : \mathsf{Bool}"]
                => r"\vdash t_1 \vee t_2 : \mathsf{Bool}"
        },
    }
}

impl TypingRule {
    /// As regras do núcleo (sem as extensões).
    pub const CORE: &'static [TypingRule] = &[
        Self::True,
        Self::False,
        Self::If,
        Self::Zero,
        Self::Succ,
        Self::Pred,
        Self::IsZero,
    ];
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeError {
    /// A condição de um `if` não é `Bool`.
    InvalidCondition { found: Type },
    /// Os ramos de um `if` têm tipos diferentes.
    BranchTypeMismatch { then_type: Type, else_type: Type },
    /// O argumento de `succ`, `pred` ou `iszero` não é `Nat`.
    ExpectedNat { operator: &'static str, found: Type },
    /// Um operando de `not` ou de um operador binário tem o tipo errado.
    OperandMismatch { operator: &'static str, expected: Type, found: Type },
}

impl fmt::Display for TypeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidCondition { found } => {
                write!(f, "if condition must have type Bool, found `{found}`")
            }
            Self::BranchTypeMismatch { then_type, else_type } => write!(
                f,
                "if branches must have the same type, found `{then_type}` and `{else_type}`"
            ),
            Self::ExpectedNat { operator, found } => {
                write!(f, "`{operator}` expects a Nat, found `{found}`")
            }
            Self::OperandMismatch { operator, expected, found } => {
                write!(f, "`{operator}` expects a {expected} operand, found `{found}`")
            }
        }
    }
}

impl std::error::Error for TypeError {}

pub struct TypedArithTyping<V = Typed>(PhantomData<fn() -> V>);

impl<V: Variant> TypedArithTyping<V> {
    fn unary(
        term: &Term,
        operand: &Term,
        operator: &'static str,
        expected: Type,
        rule: TypingRule,
        result: Type,
    ) -> Result<TypingDerivation<Self>, Located<TypeError>> {
        let inner = Self::locate(operand).map_err(|e| e.under(0))?;
        if inner.conclusion.ty != expected {
            let error = if expected == Type::Nat {
                TypeError::ExpectedNat { operator, found: inner.conclusion.ty }
            } else {
                TypeError::OperandMismatch { operator, expected, found: inner.conclusion.ty }
            };
            return Err(Located::at(error, vec![0]));
        }
        Ok(Derivation::node(TypedJudgment::closed(term.clone(), result), rule, vec![inner]))
    }
}

impl<V: Variant> Typing for TypedArithTyping<V> {
    fn error_path(term: &Term) -> Option<Vec<usize>> {
        Self::locate(term).err().map(|located| located.path)
    }

    type Term = Term;
    type Type = Type;
    type Rule = TypingRule;
    type Error = TypeError;

    fn rules() -> &'static [TypingRule] {
        if V::EXTENDED {
            TypingRule::ALL
        } else {
            TypingRule::CORE
        }
    }

    fn check(term: &Term) -> Result<TypingDerivation<Self>, TypeError> {
        Self::locate(term).map_err(|located| located.error)
    }
}

impl<V: Variant> TypedArithTyping<V> {
    /// `check`, mas o erro diz qual subtermo é o culpado (caminho de filhos).
    fn locate(term: &Term) -> Result<TypingDerivation<Self>, Located<TypeError>> {
        let closed = |ty| TypedJudgment::closed(term.clone(), ty);

        match term {
            Term::True => Ok(Derivation::axiom(closed(Type::Bool), TypingRule::True)),
            Term::False => Ok(Derivation::axiom(closed(Type::Bool), TypingRule::False)),
            Term::Zero => Ok(Derivation::axiom(closed(Type::Nat), TypingRule::Zero)),

            Term::If { condition, then_branch, else_branch } => {
                let children = [&**condition, &**then_branch, &**else_branch];
                let mut slots: Vec<Option<TypingDerivation<Self>>> = vec![None, None, None];

                for i in V::Check::order(&super::terms::Construct::If).visit(3) {
                    let derivation = Self::locate(children[i]).map_err(|e| e.under(i))?;
                    if i == 0 && derivation.conclusion.ty != Type::Bool {
                        return Err(Located::at(
                            TypeError::InvalidCondition { found: derivation.conclusion.ty },
                            vec![0],
                        ));
                    }
                    slots[i] = Some(derivation);
                }

                let [Some(condition), Some(then_branch), Some(else_branch)] = <[_; 3]>::try_from(slots)
                    .unwrap_or_else(|_| unreachable!("three slots"))
                else {
                    unreachable!("every child was visited")
                };

                if then_branch.conclusion.ty != else_branch.conclusion.ty {
                    return Err(Located::at(
                        TypeError::BranchTypeMismatch {
                            then_type: then_branch.conclusion.ty,
                            else_type: else_branch.conclusion.ty,
                        },
                        vec![2],
                    ));
                }

                let ty = then_branch.conclusion.ty;
                Ok(Derivation::node(
                    closed(ty),
                    TypingRule::If,
                    vec![condition, then_branch, else_branch],
                ))
            }

            Term::Succ(t) => Self::unary(term, t, "succ", Type::Nat, TypingRule::Succ, Type::Nat),
            Term::Pred(t) => Self::unary(term, t, "pred", Type::Nat, TypingRule::Pred, Type::Nat),
            Term::IsZero(t) => Self::unary(term, t, "iszero", Type::Nat, TypingRule::IsZero, Type::Bool),
            Term::Not(t) => Self::unary(term, t, "not", Type::Bool, TypingRule::Not, Type::Bool),

            Term::Binary { op, lhs, rhs } => {
                let children = [&**lhs, &**rhs];
                let mut slots: Vec<Option<TypingDerivation<Self>>> = vec![None, None];

                for i in V::Check::order(&op.construct()).visit(2) {
                    let derivation = Self::locate(children[i]).map_err(|e| e.under(i))?;
                    if derivation.conclusion.ty != op.operand_type() {
                        return Err(Located::at(
                            TypeError::OperandMismatch {
                                operator: op.symbol(),
                                expected: op.operand_type(),
                                found: derivation.conclusion.ty,
                            },
                            vec![i],
                        ));
                    }
                    slots[i] = Some(derivation);
                }

                let [Some(left), Some(right)] = <[_; 2]>::try_from(slots)
                    .unwrap_or_else(|_| unreachable!("two slots"))
                else {
                    unreachable!("every child was visited")
                };

                use super::terms::BinaryOp as B;
                let rule = match op {
                    B::Add => TypingRule::Add,
                    B::Mul => TypingRule::Mul,
                    B::Sub => TypingRule::Sub,
                    B::LessThan => TypingRule::Lt,
                    B::Equal => TypingRule::Eq,
                    B::And => TypingRule::And,
                    B::Or => TypingRule::Or,
                };
                Ok(Derivation::node(closed(op.result_type()), rule, vec![left, right]))
            }
        }
    }
}
