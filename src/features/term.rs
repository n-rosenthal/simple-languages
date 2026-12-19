//! O que um fragmento exige do termo da linguagem que o contém.

use std::fmt::Display;

use crate::backbone::render::latex::ToLatex;

pub trait FamilyTerm: Clone + PartialEq + Display + ToLatex {
    /// `v ::= ...`: o termo é um valor?
    fn is_value(&self) -> bool;

    /// Cabe como operando de um operador prefixo sem parênteses?
    fn is_atom(&self) -> bool;
}
