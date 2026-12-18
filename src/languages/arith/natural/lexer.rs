//! Lexers de `typed-arith` e das suas extensões: duas tabelas para o lexer
//! genérico. A base conhece numerais, `true`/`false`, `if`/`then`/`else`,
//! `succ`/`pred`/`iszero` e parênteses; a estendida acrescenta `not`,
//! `+ - * < == && ||`. Qualquer outra palavra é um erro: a linguagem não tem
//! variáveis. Uma linguagem *sem* a extensão rejeita `+` já no lexer.

use crate::backbone::syntax::frontend::{lex, LexSpec, Words};
use crate::backbone::{Lexer, SourceLine};

use super::token::{TypedArithToken, TypedArithTokenType};

pub use crate::backbone::syntax::frontend::LexError;

use TypedArithTokenType as T;

const BASE: LexSpec<TypedArithTokenType> = LexSpec {
    keywords: &[
        ("true", T::True),
        ("false", T::False),
        ("if", T::If),
        ("then", T::Then),
        ("else", T::Else),
        ("succ", T::Succ),
        ("pred", T::Pred),
        ("iszero", T::IsZero),
    ],
    symbols: &[("(", T::LParen), (")", T::RParen)],
    integer: Some(T::Integer),
    words: Words::Reject("this language has no variables"),
    ..LexSpec::EMPTY
};

const EXTENDED: LexSpec<TypedArithTokenType> = LexSpec {
    keywords: &[
        ("true", T::True),
        ("false", T::False),
        ("if", T::If),
        ("then", T::Then),
        ("else", T::Else),
        ("succ", T::Succ),
        ("pred", T::Pred),
        ("iszero", T::IsZero),
        ("not", T::Not),
    ],
    symbols: &[
        ("(", T::LParen),
        (")", T::RParen),
        ("+", T::Plus),
        ("-", T::Minus),
        ("*", T::Star),
        ("<", T::Less),
        ("==", T::EqEq),
        ("&&", T::AndAnd),
        ("||", T::OrOr),
    ],
    ..BASE
};

pub struct TypedArithLexer;

impl TypedArithLexer {
    pub fn new() -> Self {
        Self
    }
}

impl Default for TypedArithLexer {
    fn default() -> Self {
        Self::new()
    }
}

impl Lexer for TypedArithLexer {
    type Token = TypedArithToken;
    type Error = LexError;

    fn analyze(input: &[SourceLine]) -> Result<Vec<TypedArithToken>, LexError> {
        lex(&BASE, input)
    }
}

/// O lexer das linguagens com as extensões.
pub struct ExtendedLexer;

impl Lexer for ExtendedLexer {
    type Token = TypedArithToken;
    type Error = LexError;

    fn analyze(input: &[SourceLine]) -> Result<Vec<TypedArithToken>, LexError> {
        lex(&EXTENDED, input)
    }
}
