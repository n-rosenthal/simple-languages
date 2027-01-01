//! O que `stlc` e `system-f` (e, portanto, `f-sub`) compartilham da sintaxe: os
//! tokens e a gramática dos termos λ tipados,
//!
//! ```text
//! term ::= atom ( atom | POSTFIX )*          (aplicação, associa à esquerda)
//! atom ::= IDENT | "true" | "false" | "(" term ")"
//!        | "λ" IDENT ":" type "." term       (o corpo vai o mais à direita possível)
//!        | "if" term "then" term "else" term
//!        | EXTRA
//! ```
//!
//! A gramática é escrita uma vez, sobre um [`Grammar`] que diz o que construir: o
//! parser de cada linguagem constrói `Term`, o de posições constrói `SpanTree`, e
//! são os mesmos passos. O que muda de uma linguagem para outra é só o tipo
//! (`type`) e os ganchos: `EXTRA` (um átomo a mais, como `ΛX. t`) e `POSTFIX` (como
//! `t [T]`).

use crate::backbone::syntax::frontend::{Token, TokenStream as Stream};

/// Os tokens de todas as linguagens λ tipadas; o léxico de cada uma produz os seus.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LamTokenType {
    /// `λ` ou `\`
    Lambda,
    /// `Λ` ou `/\` (abstração de tipo)
    BigLambda,
    /// `∀` ou `forall`
    Forall,
    /// `∃` ou `exists`
    Exists,
    /// `::`, o kind de uma variável de tipo (Fω)
    ColonColon,
    /// `{`
    LBrace,
    /// `}`
    RBrace,
    /// `,`
    Comma,
    /// `*`
    Star,
    /// `=`
    Equals,
    /// `let`
    Let,
    /// `in`
    In,
    /// `as`
    As,
    /// `.`
    Dot,
    /// `:`
    Colon,
    /// `<:`
    Subtype,
    /// `->`
    Arrow,
    /// `(`
    LParen,
    /// `)`
    RParen,
    /// `[`
    LBracket,
    /// `]`
    RBracket,
    /// Variáveis e nomes de tipos (`x`, `f1`, `Bool`, `A`).
    Identifier,
    True,
    False,
    If,
    Then,
    Else,
}

pub type LamToken = Token<LamTokenType>;
pub type TokenStream<'a> = Stream<'a, LamTokenType>;
pub type ParseError = crate::backbone::syntax::frontend::ParseError<LamTokenType>;

use LamTokenType as T;

/// O que a gramática constrói e o que cada linguagem acrescenta a ela.
pub trait Grammar {
    /// O que se constrói: `Term`, `SpanTree`…
    type Out;
    /// O que o parser de tipos devolve (`()` quando o tipo só é lido).
    type Ty;

    /// Os tokens que começam um átomo, e portanto continuam uma aplicação.
    const STARTS: &'static [LamTokenType];

    fn parse_type(stream: &mut TokenStream<'_>) -> Result<Self::Ty, ParseError>;

    fn variable(token: LamToken) -> Self::Out;
    fn boolean(token: LamToken) -> Self::Out;
    fn if_then_else(start: usize, condition: Self::Out, then_branch: Self::Out, else_branch: Self::Out) -> Self::Out;
    fn lambda(start: usize, param: LamToken, ty: Self::Ty, body: Self::Out) -> Self::Out;
    fn apply(func: Self::Out, arg: Self::Out) -> Self::Out;
    /// `( inner )`, com as posições dos parênteses.
    fn group(open: usize, inner: Self::Out, close: usize) -> Self::Out;

    /// Um identificador que começa um átomo a mais (`nil [T]`), e não uma variável.
    fn at_named_atom(_stream: &mut TokenStream<'_>) -> bool {
        false
    }

    /// Um átomo a mais (começa por um token de [`Grammar::STARTS`]).
    fn at_extra_atom(_stream: &mut TokenStream<'_>) -> bool {
        false
    }
    fn extra_atom(stream: &mut TokenStream<'_>) -> Result<Self::Out, ParseError> {
        Err(stream.unexpected())
    }

    /// Um sufixo a mais, que se aplica ao termo já lido (`t [T]`).
    fn at_postfix(_stream: &mut TokenStream<'_>) -> bool {
        false
    }
    fn postfix(_stream: &mut TokenStream<'_>, lhs: Self::Out) -> Result<Self::Out, ParseError> {
        Ok(lhs)
    }
}

/// term ::= atom ( atom | POSTFIX )*
pub fn term<G: Grammar>(stream: &mut TokenStream<'_>) -> Result<G::Out, ParseError> {
    let mut lhs = atom::<G>(stream)?;
    loop {
        if G::at_postfix(stream) {
            lhs = G::postfix(stream, lhs)?;
        } else if stream.at_any(G::STARTS) {
            let rhs = atom::<G>(stream)?;
            lhs = G::apply(lhs, rhs);
        } else {
            return Ok(lhs);
        }
    }
}

pub fn atom<G: Grammar>(stream: &mut TokenStream<'_>) -> Result<G::Out, ParseError> {
    match stream.peek_kind() {
        Some(T::Lambda) => {
            let start = stream.expect(T::Lambda)?.span.start;
            let param = stream.expect(T::Identifier)?;
            stream.expect(T::Colon)?;
            let ty = G::parse_type(stream)?;
            stream.expect(T::Dot)?;
            let body = term::<G>(stream)?;
            Ok(G::lambda(start, param, ty, body))
        }
        Some(T::If) => {
            let start = stream.expect(T::If)?.span.start;
            let condition = term::<G>(stream)?;
            stream.expect(T::Then)?;
            let then_branch = term::<G>(stream)?;
            stream.expect(T::Else)?;
            let else_branch = term::<G>(stream)?;
            Ok(G::if_then_else(start, condition, then_branch, else_branch))
        }
        Some(T::LParen) => {
            let open = stream.expect(T::LParen)?.span.start;
            let inner = term::<G>(stream)?;
            let close = stream.expect(T::RParen)?.span.end;
            Ok(G::group(open, inner, close))
        }
        Some(T::True | T::False) => Ok(G::boolean(stream.advance()?)),
        Some(T::Identifier) if G::at_named_atom(stream) => G::extra_atom(stream),
        Some(T::Identifier) => Ok(G::variable(stream.advance()?)),
        _ if G::at_extra_atom(stream) => G::extra_atom(stream),
        _ => Err(stream.unexpected()),
    }
}
