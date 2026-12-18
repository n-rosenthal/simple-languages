//! Posições dos subtermos de `stlc`: o parser de [`super::parser`] com
//! [`SpanTree`] no lugar de `Term` (mesma forma que `Term::outline`). O tipo
//! de uma abstração é lido (e descartado) pelo parser de tipos de verdade.

use crate::backbone::syntax::frontend::left_chain;
use crate::backbone::render::outline::SpanTree;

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

/// Está dentro da anotação de tipo de uma abstração (entre `:` e `.`)?
fn in_annotation(tokens: &[crate::backbone::syntax::frontend::Token<T>], i: usize) -> bool {
    for token in tokens[..i].iter().rev() {
        match token.kind {
            T::Colon => return true,
            T::Dot | T::Lambda => return false,
            _ => {}
        }
    }
    false
}

/// Os trechos de `source` com o seu papel, para colorir o texto.
pub fn highlights(source: &str) -> Option<Vec<crate::backbone::render::outline::Highlight>> {
    use super::lexer::StlcLexer;
    use super::scanner::StlcScanner;
    use crate::backbone::render::outline::TokenClass as C;
    crate::backbone::render::outline::highlights_of::<StlcScanner, StlcLexer, T>(source, |tokens, i| {
        match tokens[i].kind {
            T::Lambda => C::Binder,
            T::Dot | T::Colon | T::LParen | T::RParen => C::Punct,
            T::Arrow => C::Operator,
            T::True | T::False => C::Literal,
            T::If | T::Then | T::Else => C::Keyword,
            T::Identifier if i > 0 && tokens[i - 1].kind == T::Lambda => C::Param,
            T::Identifier if in_annotation(tokens, i) => C::Type,
            T::Identifier => C::Variable,
        }
    })
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use super::lexer::StlcLexer;
    use super::scanner::StlcScanner;
    crate::backbone::render::outline::spans_of::<StlcScanner, StlcLexer, T>(source, term)
}
