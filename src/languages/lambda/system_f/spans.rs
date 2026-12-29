//! Posições dos subtermos de `system-f`: o parser com [`SpanTree`] no lugar de
//! `Term`, na mesma forma que `Term::outline`.

use crate::backbone::render::outline::{Highlight, SpanTree, TokenClass as C};
use crate::backbone::syntax::source::Span;

use super::lexer::SfLexer;
use super::parser::{ParseError, SfParser, TokenStream, APPLICATION_STARTS};
use super::token::SfTokenType as T;

fn term(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    let mut lhs = atom(stream)?;
    loop {
        if stream.peek_kind() == Some(T::LBracket) {
            stream.advance()?;
            SfParser::parse_type(stream)?;
            let close = stream.expect(T::RBracket)?.span.end;
            // `t [T]`: um filho (o `t`), e o span vai até o `]`
            lhs = SpanTree::new(Span::new(lhs.span.start, close), vec![lhs]);
        } else if stream.at_any(APPLICATION_STARTS) {
            let rhs = atom(stream)?;
            lhs = SpanTree::covering(lhs.span.start, vec![lhs, rhs]);
        } else {
            return Ok(lhs);
        }
    }
}

fn atom(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    match stream.peek_kind() {
        Some(T::Lambda) => {
            let start = stream.next().map_or(0, |t| t.span.start);
            stream.expect(T::Identifier)?;
            stream.expect(T::Colon)?;
            SfParser::parse_type(stream)?;
            stream.expect(T::Dot)?;
            let body = term(stream)?;
            Ok(SpanTree::covering(start, vec![body]))
        }
        Some(T::BigLambda) => {
            let start = stream.next().map_or(0, |t| t.span.start);
            stream.expect(T::Identifier)?;
            SfParser::parse_bound(stream)?;
            stream.expect(T::Dot)?;
            let body = term(stream)?;
            Ok(SpanTree::covering(start, vec![body]))
        }
        Some(T::If) => {
            let start = stream.next().map_or(0, |t| t.span.start);
            let condition = term(stream)?;
            stream.expect(T::Then)?;
            let then_branch = term(stream)?;
            stream.expect(T::Else)?;
            let else_branch = term(stream)?;
            Ok(SpanTree::covering(start, vec![condition, then_branch, else_branch]))
        }
        Some(T::LParen) => {
            let open = stream.expect(T::LParen)?.span.start;
            let inner = term(stream)?;
            let close = stream.expect(T::RParen)?.span.end;
            Ok(inner.grouped(open, close))
        }
        Some(T::True | T::False | T::Identifier) => stream.advance().map(|t| SpanTree::leaf(t.span)),
        _ => Err(stream.unexpected()),
    }
}

/// Um tipo aberto à esquerda do token: a anotação de uma λ (`:` até o seu ponto), o
/// argumento `[T]` ou o limite (`<:` até o ponto da `ΛX` ou do `∀X`). O ponto de
/// um `∀X.` pertence ao tipo, então cada `∀` aberto consome um ponto antes que a
/// anotação possa fechar.
struct Open {
    close: Option<T>,
    foralls: usize,
}

fn in_type(tokens: &[crate::backbone::syntax::frontend::Token<T>], i: usize) -> bool {
    let mut stack: Vec<Open> = Vec::new();
    for token in &tokens[..i] {
        match token.kind {
            T::Colon => stack.push(Open { close: None, foralls: 0 }),
            T::Subtype => stack.push(Open { close: Some(T::Subtype), foralls: 0 }),
            T::LBracket => stack.push(Open { close: Some(T::RBracket), foralls: 0 }),
            T::Forall => {
                if let Some(top) = stack.last_mut() {
                    top.foralls += 1;
                }
            }
            T::RBracket => {
                if stack.last().is_some_and(|top| top.close == Some(T::RBracket)) {
                    stack.pop();
                }
            }
            T::Dot => match stack.last_mut() {
                Some(top) if top.foralls > 0 => top.foralls -= 1,
                Some(top) if top.close == Some(T::RBracket) => {}
                Some(_) => {
                    let closed = stack.pop();
                    // o ponto que fecha um limite é o do `∀X<:B.` de fora, se houver
                    if closed.is_some_and(|open| open.close == Some(T::Subtype)) {
                        if let Some(outer) = stack.last_mut() {
                            outer.foralls = outer.foralls.saturating_sub(1);
                        }
                    }
                }
                None => {}
            },
            _ => {}
        }
    }
    !stack.is_empty()
}

pub fn highlights(source: &str) -> Option<Vec<Highlight>> {
    use crate::backbone::syntax::source::LineScanner;
    crate::backbone::render::outline::highlights_of::<LineScanner, SfLexer, T>(source, |tokens, i| {
        match tokens[i].kind {
            T::Lambda | T::BigLambda | T::Forall => C::Binder,
            T::Dot | T::Colon | T::LParen | T::RParen | T::LBracket | T::RBracket => C::Punct,
            T::Subtype => C::Operator,
            T::Arrow => C::Operator,
            T::True | T::False => C::Literal,
            T::If | T::Then | T::Else => C::Keyword,
            T::Identifier if i > 0 && matches!(tokens[i - 1].kind, T::Lambda | T::BigLambda | T::Forall) => C::Param,
            T::Identifier if in_type(tokens, i) => C::Type,
            T::Identifier => C::Variable,
        }
    })
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use crate::backbone::syntax::source::LineScanner;
    crate::backbone::render::outline::spans_of::<LineScanner, SfLexer, T>(source, term)
}
