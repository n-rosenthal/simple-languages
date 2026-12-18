//! Tokens de `arith`.

use crate::backbone::syntax::frontend::Token;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ArithTokenType {
    Integer,
    Boolean,
    If,
    Then,
    Else,
    Plus,
    Minus,
    Star,
    LessThan,
    /// `==`
    Equal,
    /// `&&`
    And,
    /// `||`
    Or,
    LeftParen,
    RightParen,
}

pub type ArithToken = Token<ArithTokenType>;
