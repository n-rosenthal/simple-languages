//! Tipos de `typed-arith`: `Bool` e `Nat`.

use std::fmt;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Type {
    Bool,
    Nat,
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Bool => write!(f, "Bool"),
            Self::Nat => write!(f, "Nat"),
        }
    }
}

impl crate::features::types::Subtyping for Type {}
impl crate::features::types::BoolType for Type {
    fn bool() -> Self {
        Type::Bool
    }
}

impl crate::features::types::NatType for Type {
    fn nat() -> Self {
        Type::Nat
    }
}
