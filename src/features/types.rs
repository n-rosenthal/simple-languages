//! O que um fragmento exige do tipo da linguagem.

use std::fmt::Display;

pub trait BoolType: Clone + PartialEq + Display {
    fn bool() -> Self;

    /// `actual` serve onde `expected` é esperado? Igualdade; uma linguagem
    /// com subtipos sobrescreve.
    fn fits(actual: &Self, expected: &Self) -> bool {
        actual == expected
    }
}

pub trait NatType: BoolType {
    fn nat() -> Self;
}

pub trait UnitType: Clone + PartialEq + Display {
    fn unit() -> Self;
}
