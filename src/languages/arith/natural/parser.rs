//! Parser de `typed-arith` e das suas extensões.
//!
//! ```text
//! term     ::= binary(0)
//! binary(n) ::= binary(n+1) (OP_n binary(n+1))*        (assoc. à esquerda)
//! prefixed ::= prefix* atom                            (prefix: succ | pred | iszero | not)
//! atom     ::= NUMERAL | "true" | "false" | "(" term ")"
//!            | "if" term "then" term "else" term
//! ```
//!
//! Níveis de precedência, do mais fraco para o mais forte: `||`, `&&`,
//! `== <`, `+ -`, `*`. Os operadores binários só aparecem se o lexer os produzir
//! (linguagens com a extensão). Um numeral `n` é açúcar para `succ^n 0`.

use crate::backbone::syntax::frontend::{
    delimited, parse_binary, parse_complete, parse_integer, parse_prefix, Level, ParseError as Error,
};
use crate::backbone::Parser;

use super::terms::{BinaryOp, Term};
use super::token::{TypedArithToken, TypedArithTokenType};

use TypedArithTokenType as T;

pub type TokenStream<'a> = crate::backbone::syntax::frontend::TokenStream<'a, TypedArithTokenType>;
pub type ParseError = Error<TypedArithTokenType>;

/// O maior numeral aceito: `n` vira `n` nós `succ`, e termos muito
/// profundos estouram a pilha de qualquer avaliador recursivo.
pub const MAX_NUMERAL: i64 = 100;

#[derive(Debug, Clone, Copy)]
enum Prefix {
    Succ,
    Pred,
    IsZero,
    Not,
}

const PREFIXES: &[(TypedArithTokenType, Prefix)] = &[
    (T::Succ, Prefix::Succ),
    (T::Pred, Prefix::Pred),
    (T::IsZero, Prefix::IsZero),
    (T::Not, Prefix::Not),
];

pub(super) const LEVELS: &[Level<TypedArithTokenType, BinaryOp>] = &[
    Level::left(&[(T::OrOr, BinaryOp::Or)]),
    Level::left(&[(T::AndAnd, BinaryOp::And)]),
    Level::left(&[(T::EqEq, BinaryOp::Equal), (T::Less, BinaryOp::LessThan)]),
    Level::left(&[(T::Plus, BinaryOp::Add), (T::Minus, BinaryOp::Sub)]),
    Level::left(&[(T::Star, BinaryOp::Mul)]),
];

pub struct TypedArithParser;

impl TypedArithParser {
    pub fn new() -> Self {
        Self
    }

    /// term ::= binary(0)
    fn parse_term(stream: &mut TokenStream<'_>) -> Result<Term, ParseError> {
        parse_binary(stream, LEVELS, &Self::parse_prefixed, &Term::binary)
    }

    /// prefixed ::= prefix* atom
    fn parse_prefixed(stream: &mut TokenStream<'_>) -> Result<Term, ParseError> {
        parse_prefix(stream, PREFIXES, &Self::parse_atom, &|op, term| match op {
            Prefix::Succ => Term::succ(term),
            Prefix::Pred => Term::pred(term),
            Prefix::IsZero => Term::is_zero(term),
            Prefix::Not => Term::not(term),
        })
    }

    fn parse_atom(stream: &mut TokenStream<'_>) -> Result<Term, ParseError> {
        match stream.peek_kind() {
            Some(T::Integer) => {
                let token = stream.advance()?;
                let n = parse_integer(&token)?;
                if n > MAX_NUMERAL {
                    return Err(ParseError::IntegerTooLarge {
                        lexeme: token.lexeme,
                        span: token.span,
                        max: MAX_NUMERAL,
                    });
                }
                Ok(Term::numeral(n as usize))
            }
            Some(T::True) => stream.advance().map(|_| Term::True),
            Some(T::False) => stream.advance().map(|_| Term::False),
            Some(T::If) => {
                stream.next();
                let condition = Self::parse_term(stream)?;
                stream.expect(T::Then)?;
                let then_branch = Self::parse_term(stream)?;
                stream.expect(T::Else)?;
                let else_branch = Self::parse_term(stream)?;
                Ok(Term::if_then_else(condition, then_branch, else_branch))
            }
            Some(T::LParen) => delimited(stream, T::LParen, T::RParen, Self::parse_term),
            _ => Err(stream.unexpected()),
        }
    }

    pub fn parse_tokens(&self, tokens: &[TypedArithToken]) -> Result<Term, ParseError> {
        parse_complete(tokens, Self::parse_term)
    }
}

impl Default for TypedArithParser {
    fn default() -> Self {
        Self::new()
    }
}

impl Parser for TypedArithParser {
    type Token = TypedArithToken;
    type Term = Term;
    type Error = ParseError;

    fn parse(input: &[Self::Token]) -> Result<Self::Term, Self::Error> {
        Self::new().parse_tokens(input)
    }
}
