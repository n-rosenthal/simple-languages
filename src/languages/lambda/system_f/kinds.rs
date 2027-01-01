//! Os *kinds* de Fω (TAPL, cap. 29): `K ::= * | K => K`.
//!
//! `*` é o kind dos tipos próprios (os que têm valores); `K1 => K2` o dos
//! operadores de tipo, as funções de tipos em tipos. Escreve-se `*->*` no texto.
//! O kind `*` é o padrão de toda variável de tipo, então um programa de System F
//! é um programa de Fω.

use std::fmt;

use crate::backbone::ToLatex;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Kind {
    Star,
    Arrow(Box<Kind>, Box<Kind>),
}

impl Kind {
    pub fn arrow(from: Kind, to: Kind) -> Self {
        Self::Arrow(Box::new(from), Box::new(to))
    }
}

impl fmt::Display for Kind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Star => write!(f, "*"),
            // `->` associa à direita
            Self::Arrow(from, to) => match **from {
                Kind::Arrow(..) => write!(f, "({from})->{to}"),
                Kind::Star => write!(f, "*->{to}"),
            },
        }
    }
}

impl ToLatex for Kind {
    fn to_latex(&self) -> String {
        match self {
            Self::Star => r"\star".to_string(),
            Self::Arrow(from, to) => match **from {
                Kind::Arrow(..) => format!(r"({}) \Rightarrow {}", from.to_latex(), to.to_latex()),
                Kind::Star => format!(r"\star \Rightarrow {}", to.to_latex()),
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn kinds_print_with_the_arrow_to_the_right() {
        let star = Kind::Star;
        let op = Kind::arrow(Kind::Star, Kind::Star);
        assert_eq!(op.to_string(), "*->*");
        assert_eq!(Kind::arrow(op.clone(), Kind::Star).to_string(), "(*->*)->*");
        assert_eq!(Kind::arrow(star.clone(), op.clone()).to_string(), "*->*->*");
        assert_eq!(op.to_latex(), r"\star \Rightarrow \star");
    }
}
