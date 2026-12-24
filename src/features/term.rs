//! O que um fragmento exige do termo da linguagem que o contém.

use std::fmt::Display;

use crate::backbone::render::latex::ToLatex;

pub trait FamilyTerm: Clone + PartialEq + Display + ToLatex {
    /// `v ::= ...`: o termo é um valor?
    fn is_value(&self) -> bool;

    /// Cabe como operando de um operador prefixo sem parênteses?
    fn is_atom(&self) -> bool;

    /// O termo se estende o mais à direita possível (`λx. t`, `if … else t`)?
    /// Então precisa de parênteses à esquerda de uma aplicação.
    fn is_open(&self) -> bool {
        false
    }
}

/// O que o parser faz com `( ... )`: um termo não guarda os parênteses; uma
/// árvore de spans amplia o span do grupo até eles.
pub trait Grouped: Sized {
    fn grouped(self, open: usize, close: usize) -> Self;
}
