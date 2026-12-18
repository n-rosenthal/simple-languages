//! Tokens de `typed-arith` e das suas extensões.

use crate::backbone::syntax::frontend::Token;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TypedArithTokenType {
    /// Um numeral: `0`, `3` (açúcar para `succ (succ (succ 0))`).
    Integer,
    True,
    False,
    If,
    Then,
    Else,
    Succ,
    Pred,
    IsZero,
    LParen,
    RParen,
    // --- extensões ---
    /// `not`
    Not,
    /// `+`
    Plus,
    /// `-` (subtração truncada em zero)
    Minus,
    /// `*`
    Star,
    /// `<`
    Less,
    /// `==`
    EqEq,
    /// `&&`
    AndAnd,
    /// `||`
    OrOr,
}

pub type TypedArithToken = Token<TypedArithTokenType>;
