//! Posições dos subtermos de `arith`: o parser de [`super::parser`] com
//! [`SpanTree`] no lugar de `Term` (mesma forma que `Term::outline`).

use crate::common::frontend::parse_binary;
use crate::common::outline::SpanTree;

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

/// Os trechos de `source` com o seu papel, para colorir o texto.
pub fn highlights(source: &str) -> Option<Vec<crate::common::outline::Highlight>> {
    use super::lexer::ArithLexer;
    use super::ArithScanner;
    use crate::common::outline::TokenClass as C;
    crate::common::outline::highlights_of::<ArithScanner, ArithLexer, T>(source, |tokens, i| {
        match tokens[i].kind {
            T::Integer | T::Boolean => C::Literal,
            T::If | T::Then | T::Else => C::Keyword,
            T::LeftParen | T::RightParen => C::Punct,
            T::Plus | T::Minus | T::Star | T::LessThan | T::Equal | T::And | T::Or => C::Operator,
        }
    })
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use super::lexer::ArithLexer;
    use super::ArithScanner;
    crate::common::outline::spans_of::<ArithScanner, ArithLexer, T>(source, term)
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
