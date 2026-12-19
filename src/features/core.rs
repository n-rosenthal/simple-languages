//! O que os fragmentos compartilham: erros, o alias de derivação de tipos e
//! a regra `B-Value`.

use std::fmt;

use crate::backbone::semantics::{Derivation, Typed};

pub type TypingDer<T, Ty, R> = Derivation<Typed<T, Ty>, R>;

crate::rules! {
    pub enum ValueRule {
        Value => "B-Value" { [] => r"v \Downarrow v" },
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EvalError<T> {
    /// A condição de um `if` não avaliou para um booleano.
    InvalidCondition { found: T },
    /// O argumento de `succ`, `pred` ou `iszero` (ou um operando numérico)
    /// não avaliou para um número.
    ExpectedNat { operator: &'static str, found: T },
    /// O argumento de `not` (ou um operando booleano) não avaliou para um booleano.
    ExpectedBool { operator: &'static str, found: T },
}

impl<T: fmt::Display> fmt::Display for EvalError<T> {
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

impl<T: fmt::Debug + fmt::Display> std::error::Error for EvalError<T> {}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeError<Ty> {
    /// A condição de um `if` não é `Bool`.
    InvalidCondition { found: Ty },
    /// Os ramos de um `if` têm tipos diferentes.
    BranchTypeMismatch { then_type: Ty, else_type: Ty },
    /// O argumento de `succ`, `pred` ou `iszero` não é `Nat`.
    ExpectedNat { operator: &'static str, found: Ty },
    /// Um operando de `not` ou de um operador binário tem o tipo errado.
    OperandMismatch { operator: &'static str, expected: Ty, found: Ty },
}

impl<Ty: fmt::Display> fmt::Display for TypeError<Ty> {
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

impl<Ty: fmt::Debug + fmt::Display> std::error::Error for TypeError<Ty> {}
