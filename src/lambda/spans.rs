//! Posições dos subtermos de `lambda`: o parser de [`super::parser`] com
//! [`SpanTree`] no lugar de `Term` (mesma forma que `Term::outline`).

use crate::common::frontend::left_chain;
use crate::common::outline::SpanTree;

use super::parser::{ParseError, TokenStream, APPLICATION_STARTS};
use super::token::LambdaTokenType as T;

fn term(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    left_chain(stream, APPLICATION_STARTS, &atom, &|f, x| {
        SpanTree::covering(f.span.start, vec![f, x])
    })
}

fn atom(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    match stream.peek_kind() {
        Some(T::Lambda) => {
            let start = stream.next().map_or(0, |t| t.span.start);
            stream.expect(T::Identifier)?;
            stream.expect(T::Dot)?;
            let body = term(stream)?;
            Ok(SpanTree::covering(start, vec![body]))
        }
        Some(T::LParen) => group(stream, term),
        Some(T::Identifier) => stream.advance().map(|t| SpanTree::leaf(t.span)),
        _ => Err(stream.unexpected()),
    }
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use super::lexer::LambdaLexer;
    use super::LambdaScanner;
    crate::common::outline::spans_of::<LambdaScanner, LambdaLexer, T>(source, term)
}

/// `( termo )`, com o span do grupo incluindo os parênteses.
fn group(
    stream: &mut TokenStream<'_>,
    term: fn(&mut TokenStream<'_>) -> Result<SpanTree, ParseError>,
) -> Result<SpanTree, ParseError> {
    let open = stream.expect(T::LParen)?.span.start;
    let inner = term(stream)?;
    let close = stream.expect(T::RParen)?.span.end;
    Ok(inner.grouped(open, close))
}
