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

/// Está dentro de um tipo: entre `:` e o `.` da λ, entre `[` e `]`, ou depois de `∀`?
/// O ponto de um `∀X.` pertence ao tipo; o que fecha a anotação de uma λ é o outro.
fn in_type(tokens: &[crate::backbone::syntax::frontend::Token<T>], i: usize) -> bool {
    let mut open_foralls = 0usize; // `∀X.` vistos de trás para frente, cujo ponto já passou
    for j in (0..i).rev() {
        match tokens[j].kind {
            T::LBracket | T::Colon => return true,
            T::RBracket | T::Lambda | T::BigLambda => return false,
            T::Forall => open_foralls = open_foralls.saturating_sub(1),
            T::Dot if j >= 2 && tokens[j - 2].kind == T::Forall => open_foralls += 1,
            T::Dot => return false,
            _ => {}
        }
    }
    false
}

pub fn highlights(source: &str) -> Option<Vec<Highlight>> {
    use crate::backbone::syntax::source::LineScanner;
    crate::backbone::render::outline::highlights_of::<LineScanner, SfLexer, T>(source, |tokens, i| {
        match tokens[i].kind {
            T::Lambda | T::BigLambda | T::Forall => C::Binder,
            T::Dot | T::Colon | T::LParen | T::RParen | T::LBracket | T::RBracket => C::Punct,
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
