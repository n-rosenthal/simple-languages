//! Parser de `lambda`.
//!
//! ```text
//! term        ::= atom atom*                (aplicação, assoc. à esquerda)
//! atom        ::= IDENT | "(" term ")" | abstraction
//! abstraction ::= "λ" IDENT "." term        (o corpo vai o mais à direita possível)
//! ```

use crate::backbone::syntax::frontend::parse_complete;
use crate::backbone::syntax::source::Span;
use crate::backbone::Parser;
use crate::features::lambda::{
    application_starts, parse_lambda_atom, parse_lambda_term, LambdaNode, LambdaTokens,
};
use crate::features::term::Grouped;

use super::terms::Term;
use super::token::{LambdaToken, LambdaTokenType};

use LambdaTokenType as T;

pub type TokenStream<'a> = crate::backbone::syntax::frontend::TokenStream<'a, LambdaTokenType>;
pub type ParseError = crate::backbone::syntax::frontend::ParseError<LambdaTokenType>;

impl LambdaTokens for T {
    const LAMBDA: Self = T::Lambda;
    const DOT: Self = T::Dot;
    const IDENT: Self = T::Identifier;
    const LPAREN: Self = T::LParen;
    const RPAREN: Self = T::RParen;
}

impl Grouped for Term {
    fn grouped(self, _: usize, _: usize) -> Self {
        self
    }
}

impl LambdaNode for Term {
    fn var(name: String, _: Span) -> Self {
        Term::variable(name)
    }
    fn abs(param: String, body: Self, _: Span) -> Self {
        Term::lambda(param, body)
    }
    fn app(func: Self, arg: Self) -> Self {
        Term::app(func, arg)
    }
}

/// A gramática, para qualquer nó que o fragmento saiba construir: `Term` ou
/// `SpanTree` (as posições dos subtermos).
///
/// ```text
/// term ::= atom atom*                     (associa à esquerda)
/// atom ::= x | λx. term | ( term )
/// ```
pub(super) fn term<N: LambdaNode>(stream: &mut TokenStream<'_>) -> Result<N, ParseError> {
    parse_lambda_term(stream, &application_starts::<T>(), &atom::<N>)
}

fn atom<N: LambdaNode>(stream: &mut TokenStream<'_>) -> Result<N, ParseError> {
    parse_lambda_atom(stream, &term::<N>).unwrap_or_else(|| Err(stream.unexpected()))
}

pub struct LambdaParser;

impl LambdaParser {
    pub fn new() -> Self {
        Self
    }

    pub fn parse_tokens(&self, tokens: &[LambdaToken]) -> Result<Term, ParseError> {
        parse_complete(tokens, term::<Term>)
    }
}

impl Default for LambdaParser {
    fn default() -> Self {
        Self::new()
    }
}

impl Parser for LambdaParser {
    type Token = LambdaToken;
    type Term = Term;
    type Error = ParseError;

    fn parse(input: &[Self::Token]) -> Result<Self::Term, Self::Error> {
        Self::new().parse_tokens(input)
    }
}
