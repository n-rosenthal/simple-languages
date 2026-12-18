//! Os operadores binários, compartilhados pelas duas linguagens de `arith`.
//!
//! Os inteiros de 64 bits ([`integer`](super::integer)) e os naturais do
//! livro ([`natural`](super::natural)) têm os mesmos sete operadores, com o
//! mesmo símbolo, a mesma notação em LaTeX e a mesma precedência. O que muda
//! é o *significado*: a soma de inteiros dá a volta em 64 bits, a de naturais
//! satura. Por isso o enum e o que é só sintaxe moram aqui, e cada linguagem
//! acrescenta a sua tabela de casos (`impl BinaryOp` em `values.rs` e em
//! `natural/terms.rs`).

use std::fmt;

use crate::backbone::ToLatex;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BinaryOp {
    Add,
    Sub,
    Mul,
    LessThan,
    Equal,
    And,
    Or,
}

impl BinaryOp {
    pub const fn precedence(self) -> u8 {
        match self {
            Self::Or => 1,
            Self::And => 2,
            Self::Equal => 3,
            Self::LessThan => 4,
            Self::Add | Self::Sub => 5,
            Self::Mul => 6,
        }
    }

    pub const fn assoc(self) -> crate::backbone::syntax::frontend::Assoc {
        crate::backbone::syntax::frontend::Assoc::Left
    }

    pub const fn latex_str(self) -> &'static str {
        match self {
            Self::Add => "+",
            Self::Sub => "-",
            Self::Mul => r"\times",
            Self::LessThan => "<",
            Self::Equal => "=",
            Self::And => r"\wedge",
            Self::Or => r"\vee",
        }
    }

    /// Todos os operadores, na ordem em que aparecem na gramática.
    pub const ALL: [BinaryOp; 7] = [
        Self::Add,
        Self::Sub,
        Self::Mul,
        Self::LessThan,
        Self::Equal,
        Self::And,
        Self::Or,
    ];

    pub fn symbol(self) -> &'static str {
        match self {
            Self::Add => "+",
            Self::Sub => "-",
            Self::Mul => "*",
            Self::LessThan => "<",
            Self::Equal => "==",
            Self::And => "&&",
            Self::Or => "||",
        }
    }
}

impl fmt::Display for BinaryOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.symbol())
    }
}

impl ToLatex for BinaryOp {
    fn to_latex(&self) -> String {
        match self {
            Self::Add => "+".to_string(),
            Self::Sub => "-".to_string(),
            Self::Mul => r"\times".to_string(),
            Self::LessThan => "<".to_string(),
            Self::Equal => "=".to_string(),
            Self::And => r"\wedge".to_string(),
            Self::Or => r"\vee".to_string(),
        }
    }
}
