//! Posições dos subtermos de `stlc`: o parser de [`super::parser`] com
//! [`SpanTree`] no lugar de `Term` (mesma forma que `Term::outline`). O tipo
//! de uma abstração é lido (e descartado) pelo parser de tipos de verdade.

use crate::backbone::render::outline::SpanTree;

use super::parser::{ParseError, StlcParser, TokenStream, APPLICATION_STARTS};
use super::token::StlcTokenType as T;
use crate::languages::lambda::typed_syntax::{self as syntax, Grammar, LamToken, LamTokenType};

/// A gramática compartilhada ([`syntax`]) construindo posições em vez de termos.
struct Spans;

impl Grammar for Spans {
    type Out = SpanTree;
    type Ty = ();
    const STARTS: &'static [LamTokenType] = APPLICATION_STARTS;

    fn parse_type(stream: &mut TokenStream<'_>) -> Result<(), ParseError> {
        StlcParser::parse_type(stream).map(|_| ())
    }
    fn variable(token: LamToken) -> SpanTree {
        SpanTree::leaf(token.span)
    }
    fn boolean(token: LamToken) -> SpanTree {
        SpanTree::leaf(token.span)
    }
    fn if_then_else(start: usize, condition: SpanTree, then_branch: SpanTree, else_branch: SpanTree) -> SpanTree {
        SpanTree::covering(start, vec![condition, then_branch, else_branch])
    }
    fn lambda(start: usize, _: LamToken, _: (), body: SpanTree) -> SpanTree {
        SpanTree::covering(start, vec![body])
    }
    fn apply(func: SpanTree, arg: SpanTree) -> SpanTree {
        SpanTree::covering(func.span.start, vec![func, arg])
    }
    fn group(open: usize, inner: SpanTree, close: usize) -> SpanTree {
        inner.grouped(open, close)
    }
}

fn term(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    syntax::term::<Spans>(stream)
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
            // tokens de outras linguagens λ: o léxico de `stlc` não os produz
            _ => C::Punct,
        }
    })
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use super::lexer::StlcLexer;
    use super::scanner::StlcScanner;
    crate::backbone::render::outline::spans_of::<StlcScanner, StlcLexer, T>(source, term)
}
