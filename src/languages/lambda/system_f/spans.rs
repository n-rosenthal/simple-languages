//! Posições dos subtermos de `system-f`: o parser com [`SpanTree`] no lugar de
//! `Term`, na mesma forma que `Term::outline`.

use crate::backbone::render::outline::{Highlight, SpanTree, TokenClass as C};
use crate::backbone::syntax::source::Span;

use super::lexer::SfLexer;
use super::parser::{ParseError, SfParser, TokenStream, APPLICATION_STARTS};
use super::token::SfTokenType as T;
use crate::languages::lambda::typed_syntax::{self as syntax, Grammar, LamToken};

/// A gramática compartilhada ([`syntax`]) construindo posições em vez de termos.
struct Spans;

impl Grammar for Spans {
    type Out = SpanTree;
    type Ty = ();
    const STARTS: &'static [T] = APPLICATION_STARTS;

    fn parse_type(stream: &mut TokenStream<'_>) -> Result<(), ParseError> {
        SfParser::parse_type(stream).map(|_| ())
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

    fn at_named_atom(stream: &mut TokenStream<'_>) -> bool {
        SfParser::at_list_operation(stream).is_some()
    }
    fn at_extra_atom(stream: &mut TokenStream<'_>) -> bool {
        stream.at_any(&[T::BigLambda, T::LBrace, T::Let])
    }
    fn extra_atom(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
        let first = stream.peek().map(|token| token.span.start).unwrap_or(0);
        if let Some(operation) = SfParser::at_list_operation(stream) {
            SfParser::parse_list_head(stream)?;
            let count = match operation {
                "nil" => 0,
                "cons" => 2,
                _ => 1,
            };
            let mut operands = vec![];
            for _ in 0..count {
                operands.push(syntax::atom::<Self>(stream)?);
            }
            // `op [T] a b`: um filho por operando, e o span vai até o fim do último
            let end = stream.previous().map_or(first, |token| token.span.end);
            return Ok(SpanTree::new(Span::new(first, end), operands));
        }
        match stream.peek_kind() {
            Some(T::LBrace) => {
                let (_, body) = SfParser::parse_package(stream, syntax::term::<Self>)?;
                stream.expect(T::As)?;
                SfParser::parse_type(stream)?;
                // `{*S, t} as T`: um filho (o `t`), e o span vai até o fim do tipo
                let end = stream.previous().map_or(first, |token| token.span.end);
                return Ok(SpanTree::new(Span::new(first, end), vec![body]));
            }
            Some(T::Let) => {
                SfParser::parse_unpack_head(stream)?;
                let scrutinee = syntax::term::<Self>(stream)?;
                stream.expect(T::In)?;
                let body = syntax::term::<Self>(stream)?;
                return Ok(SpanTree::covering(first, vec![scrutinee, body]));
            }
            _ => {}
        }
        let start = stream.expect(T::BigLambda)?.span.start;
        stream.expect(T::Identifier)?;
        SfParser::parse_bound(stream)?;
        stream.expect(T::Dot)?;
        let body = syntax::term::<Self>(stream)?;
        Ok(SpanTree::covering(start, vec![body]))
    }

    fn at_postfix(stream: &mut TokenStream<'_>) -> bool {
        stream.peek_kind() == Some(T::LBracket)
    }
    fn postfix(stream: &mut TokenStream<'_>, lhs: SpanTree) -> Result<SpanTree, ParseError> {
        stream.expect(T::LBracket)?;
        SfParser::parse_type(stream)?;
        let close = stream.expect(T::RBracket)?.span.end;
        // `t [T]`: um filho (o `t`), e o span vai até o `]`
        Ok(SpanTree::new(Span::new(lhs.span.start, close), vec![lhs]))
    }
}

fn term(stream: &mut TokenStream<'_>) -> Result<SpanTree, ParseError> {
    syntax::term::<Spans>(stream)
}

/// Um tipo aberto à esquerda do token: a anotação de uma λ (`:` até o seu ponto), o
/// argumento `[T]`, a testemunha `{*T,` ou o limite (`<:` até o ponto da `ΛX` ou do
/// `∀X`). O tipo depois de `as` não tem terminador: o próprio parser de tipos diz
/// onde ele acaba (ver [`in_as_type`]). O ponto de
/// um `∀X.` pertence ao tipo, então cada `∀` aberto consome um ponto antes que a
/// anotação possa fechar.
struct Open {
    close: Option<T>,
    foralls: usize,
}

fn in_type(tokens: &[crate::backbone::syntax::frontend::Token<T>], i: usize) -> bool {
    let mut stack: Vec<Open> = Vec::new();
    for (k, token) in tokens[..i].iter().enumerate() {
        match token.kind {
            T::Colon => stack.push(Open { close: None, foralls: 0 }),
            T::Subtype => stack.push(Open { close: Some(T::Subtype), foralls: 0 }),
            T::LBracket => stack.push(Open { close: Some(T::RBracket), foralls: 0 }),
            // `{*T,`: a testemunha de um pacote; um `*` em outro lugar é o kind `*`
            T::Star if k > 0 && tokens[k - 1].kind == T::LBrace => {
                stack.push(Open { close: Some(T::Comma), foralls: 0 })
            }
            T::ColonColon => stack.push(Open { close: Some(T::Dot), foralls: 0 }),
            T::Comma => {
                if stack.last().is_some_and(|top| top.close == Some(T::Comma)) {
                    stack.pop();
                }
            }
            // `λ` dentro de um tipo é um operador de tipo (Fω), com o seu próprio ponto
            T::Forall | T::Exists | T::Lambda => {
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
                Some(top) if top.close == Some(T::RBracket) || top.close == Some(T::Comma) => {}
                Some(_) => {
                    let closed = stack.pop();
                    // o ponto que fecha um limite é o do `∀X<:B.` de fora, se houver
                    if closed.is_some_and(|open| matches!(open.close, Some(T::Subtype | T::Dot))) {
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
    !stack.is_empty() || in_as_type(tokens, i)
}

/// O token `i` está no tipo que segue um `as`? O tipo acaba onde o parser de tipos para.
fn in_as_type(tokens: &[crate::backbone::syntax::frontend::Token<T>], i: usize) -> bool {
    (0..i).filter(|&j| tokens[j].kind == T::As).any(|j| {
        let mut stream = TokenStream::new(&tokens[j + 1..]);
        SfParser::parse_type(&mut stream).is_ok() && i <= j + stream.position()
    })
}

pub fn highlights(source: &str) -> Option<Vec<Highlight>> {
    use crate::backbone::syntax::source::LineScanner;
    crate::backbone::render::outline::highlights_of::<LineScanner, SfLexer, T>(source, |tokens, i| {
        match tokens[i].kind {
            T::Lambda | T::BigLambda | T::Forall | T::Exists => C::Binder,
            T::Dot
            | T::Colon
            | T::LParen
            | T::RParen
            | T::LBracket
            | T::RBracket
            | T::LBrace
            | T::RBrace
            | T::Comma
            | T::Star
            | T::ColonColon
            | T::Equals => C::Punct,
            T::Subtype => C::Operator,
            T::Arrow => C::Operator,
            T::True | T::False => C::Literal,
            T::If | T::Then | T::Else | T::Let | T::In | T::As => C::Keyword,
            T::Identifier
                if i > 0
                    && matches!(tokens[i - 1].kind, T::Lambda | T::BigLambda | T::Forall | T::Exists) =>
            {
                C::Param
            }
            // `let {X, x} = …`: os dois nomes que o `unpack` liga
            T::Identifier if i >= 2 && tokens[i - 1].kind == T::LBrace && tokens[i - 2].kind == T::Let => C::Param,
            T::Identifier if i >= 4 && tokens[i - 1].kind == T::Comma && tokens[i - 4].kind == T::Let => C::Param,
            // `nil [T]`, `cons [T] …`: a operação de lista é uma palavra-chave
            T::Identifier
                if tokens.get(i + 1).is_some_and(|next| next.kind == T::LBracket)
                    && super::parser::LIST_OPERATIONS.contains(&tokens[i].lexeme.as_str())
                    && !in_type(tokens, i) =>
            {
                C::Keyword
            }
            T::Identifier if in_type(tokens, i) => C::Type,
            T::Identifier => C::Variable,
        }
    })
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use crate::backbone::syntax::source::LineScanner;
    crate::backbone::render::outline::spans_of::<LineScanner, SfLexer, T>(source, term)
}
