//! Posições dos subtermos de `arith`: o parser de [`super::parser`] com
//! [`SpanTree`] no lugar de `Term` (mesma forma que `Term::outline`).

use crate::backbone::syntax::frontend::parse_binary;
use crate::backbone::render::outline::SpanTree;

use super::parser::{LEVELS, ParseError, TokenStream};
use super::token::ArithTokenType as T;

fn term(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    if stream.peek_kind() != Some(T::If) {
        return parse_binary(stream, LEVELS, &primary, &|_, lhs, rhs| {
            SpanTree::covering(lhs.span.start, vec![lhs, rhs])
        });
    }
    let start = stream.next().map_or(0, |t| t.span.start);
    let condition = term(stream)?;
    stream.expect(T::Then)?;
    let then_branch = term(stream)?;
    stream.expect(T::Else)?;
    let else_branch = term(stream)?;
    Ok(SpanTree::covering(start, vec![condition, then_branch, else_branch]))
}

fn primary(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    match stream.peek_kind() {
        Some(T::Integer | T::Boolean) => stream.advance().map(|t| SpanTree::leaf(t.span)),
        Some(T::LeftParen) => group(stream, term),
        _ => Err(stream.unexpected()),
    }
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use super::lexer::ArithLexer;
    use super::ArithScanner;
    crate::backbone::render::outline::spans_of::<ArithScanner, ArithLexer, T>(source, term)
}

/// `( termo )`, com o span do grupo incluindo os parênteses.
fn group(
    stream: &mut TokenStream<'_>,
    term: fn(&mut TokenStream<'_>) -> Result<SpanTree, ParseError>,
) -> Result<SpanTree, ParseError> {
    let open = stream.expect(T::LeftParen)?.span.start;
    let inner = term(stream)?;
    let close = stream.expect(T::RightParen)?.span.end;
    Ok(inner.grouped(open, close))
}
