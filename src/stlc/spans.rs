//! Posições dos subtermos de `stlc`: o parser de [`super::parser`] com
//! [`SpanTree`] no lugar de `Term` (mesma forma que `Term::outline`). O tipo
//! de uma abstração é lido (e descartado) pelo parser de tipos de verdade.

use crate::common::frontend::left_chain;
use crate::common::outline::SpanTree;

use super::parser::{ParseError, StlcParser, TokenStream, APPLICATION_STARTS};
use super::token::StlcTokenType as T;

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
            stream.expect(T::Colon)?;
            StlcParser::parse_type(stream)?;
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
        Some(T::LParen) => group(stream),
        Some(T::True | T::False | T::Identifier) => stream.advance().map(|t| SpanTree::leaf(t.span)),
        _ => Err(stream.unexpected()),
    }
}

/// `( termo )`, com o span do grupo incluindo os parênteses.
fn group(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    let open = stream.expect(T::LParen)?.span.start;
    let inner = term(stream)?;
    let close = stream.expect(T::RParen)?.span.end;
    Ok(inner.grouped(open, close))
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use super::lexer::StlcLexer;
    use super::scanner::StlcScanner;
    crate::common::outline::spans_of::<StlcScanner, StlcLexer, T>(source, term)
}
