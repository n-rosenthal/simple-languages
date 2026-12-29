//! Tokens de `system-f`.

use crate::backbone::syntax::frontend::Token;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SfTokenType {
    /// `λ` ou `\`
    Lambda,
    /// `Λ` ou `/\`
    BigLambda,
    /// `∀` ou `forall`
    Forall,
    Dot,
    Colon,
    /// `<:`
    Subtype,
    Arrow,
    LParen,
    RParen,
    LBracket,
    RBracket,
    Identifier,
    True,
    False,
    If,
    Then,
    Else,
}

pub type SfToken = Token<SfTokenType>;
