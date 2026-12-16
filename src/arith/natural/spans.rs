//! Posições dos subtermos de `typed-arith`: o mesmo parser de [`super::parser`],
//! com [`SpanTree`] no lugar de `Term`. A forma da árvore é a de
//! [`Term::outline`](super::terms::Term::outline); um numeral `n` vira a
//! cadeia `succ^n 0`, todos os nós com o span do numeral.

use crate::common::frontend::{parse_binary, parse_integer};
use crate::common::outline::SpanTree;

use super::parser::{ParseError, TokenStream, LEVELS, MAX_NUMERAL};
use super::token::TypedArithTokenType as T;

const PREFIXES: &[T] = &[T::Succ, T::Pred, T::IsZero, T::Not];

fn term(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    parse_binary(stream, LEVELS, &prefixed, &|_, lhs, rhs| {
        SpanTree::covering(lhs.span.start, vec![lhs, rhs])
    })
}

fn prefixed(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    let mut starts = Vec::new();
    while stream.peek_kind().is_some_and(|k| PREFIXES.contains(&k)) {
        starts.push(stream.next().map_or(0, |t| t.span.start));
    }
    let mut value = atom(stream)?;
    for start in starts.into_iter().rev() {
        value = SpanTree::covering(start, vec![value]);
    }
    Ok(value)
}

fn atom(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    match stream.peek_kind() {
        Some(T::Integer) => {
            let token = stream.advance()?;
            let n = parse_integer(&token)?;
            if n > MAX_NUMERAL {
                return Err(stream.unexpected());
            }
            // succ^n 0: n+1 nós com o span do numeral
            let mut node = SpanTree::leaf(token.span);
            for _ in 0..n {
                node = SpanTree::new(token.span, vec![node]);
            }
            Ok(node)
        }
        Some(T::True | T::False) => stream.advance().map(|t| SpanTree::leaf(t.span)),
        Some(T::If) => {
            let start = stream.next().map_or(0, |t| t.span.start);
            let condition = term(stream)?;
            stream.expect(T::Then)?;
            let then_branch = term(stream)?;
            stream.expect(T::Else)?;
            let else_branch = term(stream)?;
            Ok(SpanTree::covering(start, vec![condition, then_branch, else_branch]))
        }
        Some(T::LParen) => group(stream, term),
        _ => Err(stream.unexpected()),
    }
}

/// Os trechos de `source` com o seu papel, para colorir o texto.
pub fn highlights(source: &str, extended: bool) -> Option<Vec<crate::common::outline::Highlight>> {
    use super::lexer::{ExtendedLexer, TypedArithLexer};
    use super::TypedArithScanner;
    use crate::common::outline::{highlights_of, TokenClass as C};
    let class = |tokens: &[crate::common::frontend::Token<T>], i: usize| match tokens[i].kind {
        T::Integer | T::True | T::False => C::Literal,
        T::If | T::Then | T::Else | T::Succ | T::Pred | T::IsZero | T::Not => C::Keyword,
        T::LParen | T::RParen => C::Punct,
        T::Plus | T::Minus | T::Star | T::Less | T::EqEq | T::AndAnd | T::OrOr => C::Operator,
    };
    if extended {
        highlights_of::<TypedArithScanner, ExtendedLexer, T>(source, class)
    } else {
        highlights_of::<TypedArithScanner, TypedArithLexer, T>(source, class)
    }
}

/// As posições dos subtermos de `source`, com ou sem as extensões.
pub fn spans(source: &str, extended: bool) -> Option<SpanTree> {
    use super::lexer::{ExtendedLexer, TypedArithLexer};
    use super::TypedArithScanner;
    if extended {
        crate::common::outline::spans_of::<TypedArithScanner, ExtendedLexer, T>(source, term)
    } else {
        crate::common::outline::spans_of::<TypedArithScanner, TypedArithLexer, T>(source, term)
    }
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
