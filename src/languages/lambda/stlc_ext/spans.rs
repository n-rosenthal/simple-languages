//! Posições dos subtermos de `stlc-ext`: o parser de [`super::syntax`] com
//! [`SpanTree`] no lugar de `Term` (mesma forma que `Term::outline`), mais o
//! realce do texto. Quando a forma dos spans diverge do `outline` do termo,
//! quem usa descarta os spans em vez de apontar o lugar errado.

use crate::backbone::render::outline::{highlights_of, spans_of, Highlight, SpanTree, TokenClass as C};
use crate::backbone::syntax::frontend::{ParseError, TokenStream};
use crate::backbone::syntax::source::{LineScanner, Span};

use super::syntax::{ExtLexer, ExtParser, ExtToken, ExtTokenType as T};

type Stream<'a> = TokenStream<'a, T>;
type Parsed<X> = Result<X, ParseError<T>>;

fn start_of(stream: &mut Stream<'_>) -> usize {
    stream.next().map_or(0, |t| t.span.start)
}

/// O fim do último token consumido.
fn end_of(stream: &Stream<'_>) -> usize {
    stream.previous().map_or(0, |t| t.span.end)
}

fn term(stream: &mut Stream<'_>) -> Parsed<SpanTree> {
    Ok(term_flagged(stream)?.0)
}

/// O termo, e se ele é só uma etiqueta `<l = t>` (o que `(…) as T` precisa saber).
fn term_flagged(stream: &mut Stream<'_>) -> Parsed<(SpanTree, bool)> {
    let (mut lhs, mut is_tag) = match stream.peek_kind() {
        Some(T::LetKw) => {
            let start = start_of(stream);
            if stream.at(T::Ident) || stream.at(T::Underscore) || stream.at(T::UnitKw) {
                stream.advance()?;
            } else {
                return Err(stream.unexpected());
            }
            stream.expect(T::Eq)?;
            let bound = term(stream)?;
            stream.expect(T::InKw)?;
            let body = term(stream)?;
            return Ok((SpanTree::covering(start, vec![bound, body]), false));
        }
        Some(T::LetrecKw) => {
            // o termo é `let f = fix (λf:T. t1) in t2`: o `fix` e a `λ` cobrem `f : T = t1`
            let start = start_of(stream);
            let name = stream.expect(T::Ident)?.span.start;
            stream.expect(T::Colon)?;
            ExtParser::parse_type_stream(stream)?;
            stream.expect(T::Eq)?;
            let bound = term(stream)?;
            let end = bound.span.end;
            stream.expect(T::InKw)?;
            let body = term(stream)?;
            let span = Span::new(name, end);
            let abs = SpanTree::new(span, vec![bound]);
            return Ok((SpanTree::covering(start, vec![SpanTree::new(span, vec![abs]), body]), false));
        }
        Some(T::FixKw) => {
            let start = start_of(stream);
            return Ok((SpanTree::covering(start, vec![term(stream)?]), false));
        }
        Some(T::TryKw) => {
            let start = start_of(stream);
            let body = term(stream)?;
            stream.expect(T::CatchKw)?;
            let handler = term(stream)?;
            return Ok((SpanTree::covering(start, vec![body, handler]), false));
        }
        Some(T::IfKw) => {
            let start = start_of(stream);
            let cond = term(stream)?;
            stream.expect(T::ThenKw)?;
            let then_branch = term(stream)?;
            stream.expect(T::ElseKw)?;
            let else_branch = term(stream)?;
            return Ok((SpanTree::covering(start, vec![cond, then_branch, else_branch]), false));
        }
        Some(T::Lambda) => {
            let start = start_of(stream);
            stream.expect(T::Ident)?;
            stream.expect(T::Colon)?;
            ExtParser::parse_type_stream(stream)?;
            stream.expect(T::Dot)?;
            let body = term(stream)?;
            return Ok((SpanTree::covering(start, vec![body]), false));
        }
        Some(T::CaseKw) => {
            let start = start_of(stream);
            let scrutinee = term(stream)?;
            stream.expect(T::OfKw)?;
            let mut children = vec![scrutinee];
            loop {
                let arm_start = stream.expect(T::LAngle)?.span.start;
                stream.expect(T::Ident)?;
                stream.expect(T::Eq)?;
                if stream.at(T::Underscore) {
                    stream.advance()?;
                } else {
                    stream.expect(T::Ident)?;
                }
                stream.expect(T::RAngle)?;
                stream.expect(T::FatArrow)?;
                children.push(SpanTree::covering(arm_start, vec![term(stream)?]));
                if stream.eat(T::Pipe).is_none() {
                    break;
                }
            }
            return Ok((SpanTree::covering(start, children), false));
        }
        Some(T::FoldKw | T::UnfoldKw) => {
            let start = start_of(stream);
            stream.expect(T::LBracket)?;
            ExtParser::parse_type_stream(stream)?;
            stream.expect(T::RBracket)?;
            return Ok((SpanTree::covering(start, vec![term(stream)?]), false));
        }
        Some(T::RefKw | T::Bang | T::RaiseKw) => {
            let start = start_of(stream);
            return Ok((SpanTree::covering(start, vec![term(stream)?]), false));
        }
        _ => application(stream)?,
    };

    if stream.eat(T::ColonEq).is_some() {
        let rhs = term(stream)?;
        lhs = SpanTree::covering(lhs.span.start, vec![lhs, rhs]);
        is_tag = false;
    }

    // `a ; b` é açúcar para `let _ = a in b`
    while stream.eat(T::Semi).is_some() {
        let rest = term(stream)?;
        lhs = SpanTree::covering(lhs.span.start, vec![lhs, rest]);
        is_tag = false;
    }

    Ok((lhs, is_tag))
}

fn starts_atom(stream: &Stream<'_>) -> bool {
    matches!(
        stream.peek_kind(),
        Some(T::Ident | T::UnitKw | T::TrueKw | T::FalseKw | T::LParen | T::LBrace | T::LAngle)
    )
}

fn application(stream: &mut Stream<'_>) -> Parsed<(SpanTree, bool)> {
    let (mut func, mut is_tag) = postfix(stream)?;
    while starts_atom(stream) {
        let (arg, _) = postfix(stream)?;
        func = SpanTree::covering(func.span.start, vec![func, arg]);
        is_tag = false;
    }
    Ok((func, is_tag))
}

/// `.1`, `.2`, `.l` e `as T`; um `as` sobre uma etiqueta anota a própria
/// etiqueta, sobre outro termo cria a etiqueta `val`.
fn postfix(stream: &mut Stream<'_>) -> Parsed<(SpanTree, bool)> {
    let (mut cur, mut is_tag) = atom(stream)?;
    loop {
        if stream.eat(T::Dot).is_some() {
            let end = stream.advance()?.span.end;
            cur = SpanTree::new(Span::new(cur.span.start, end), vec![cur]);
            is_tag = false;
        } else if stream.eat(T::AsKw).is_some() {
            ExtParser::parse_type_stream(stream)?;
            let end = end_of(stream);
            cur = if is_tag {
                SpanTree::new(Span::new(cur.span.start, end), cur.children)
            } else {
                SpanTree::new(Span::new(cur.span.start, end), vec![cur])
            };
            is_tag = true;
        } else {
            return Ok((cur, is_tag));
        }
    }
}

/// O átomo, e se ele é uma etiqueta `<l = t>`.
fn atom(stream: &mut Stream<'_>) -> Parsed<(SpanTree, bool)> {
    match stream.peek_kind() {
        Some(T::Ident) if ExtParser::at_list_operation(stream).is_some() => {
            let op = ExtParser::at_list_operation(stream).expect("checked above");
            let start = start_of(stream); // consome a palavra
            stream.expect(T::LBracket)?;
            ExtParser::parse_type_stream(stream)?;
            stream.expect(T::RBracket)?;
            let operands = match op {
                "nil" => vec![],
                "cons" => {
                    let head = postfix(stream)?.0;
                    vec![head, postfix(stream)?.0]
                }
                _ => vec![postfix(stream)?.0],
            };
            // o span vai até o fim do último token lido (`nil [T]` não tem filhos)
            Ok((SpanTree::new(Span::new(start, end_of(stream)), operands), false))
        }
        Some(T::UnitKw | T::TrueKw | T::FalseKw | T::Ident) => {
            Ok((SpanTree::leaf(stream.advance()?.span), false))
        }
        Some(T::LParen) => {
            let open = stream.expect(T::LParen)?.span.start;
            if let Some(close) = stream.eat(T::RParen) {
                return Ok((SpanTree::leaf(Span::new(open, close.span.end)), false));
            }
            let (first, is_tag) = term_flagged(stream)?;
            if stream.eat(T::Comma).is_some() {
                let second = term(stream)?;
                let close = stream.expect(T::RParen)?.span.end;
                Ok((SpanTree::new(Span::new(open, close), vec![first, second]), false))
            } else {
                let close = stream.expect(T::RParen)?.span.end;
                // `(<l = t>) as T` ainda é uma etiqueta para o `as`
                Ok((first.grouped(open, close), is_tag))
            }
        }
        Some(T::LBrace) => {
            let open = stream.expect(T::LBrace)?.span.start;
            let mut fields = Vec::new();
            if stream.eat(T::RBrace).is_none() {
                loop {
                    let key = stream.expect(T::Ident)?.span.start;
                    stream.expect(T::Eq)?;
                    let _ = key;
                    fields.push(term(stream)?);
                    if stream.eat(T::Comma).is_none() {
                        break;
                    }
                }
                stream.expect(T::RBrace)?;
            }
            let close = end_of(stream);
            Ok((SpanTree::new(Span::new(open, close), fields), false))
        }
        Some(T::LAngle) => {
            let open = stream.expect(T::LAngle)?.span.start;
            stream.expect(T::Ident)?;
            stream.expect(T::Eq)?;
            let payload = term(stream)?;
            stream.expect(T::RAngle)?;
            if stream.eat(T::AsKw).is_some() {
                ExtParser::parse_type_stream(stream)?;
            }
            let end = end_of(stream);
            Ok((SpanTree::new(Span::new(open, end), vec![payload]), true))
        }
        _ => Err(stream.unexpected()),
    }
}

/// A árvore de spans do texto, se ele for um termo.
pub fn spans(source: &str) -> Option<SpanTree> {
    spans_of::<LineScanner, ExtLexer, T>(source, term)
}

fn is_type_name(token: &ExtToken) -> bool {
    matches!(token.lexeme.as_str(), "Unit" | "Bool" | "Top" | "Bot" | "List")
}

const LIST_WORDS: [&str; 5] = ["nil", "cons", "isnil", "head", "tail"];

/// Os trechos de `source` com o seu papel, para colorir o texto.
pub fn highlights(source: &str) -> Option<Vec<Highlight>> {
    highlights_of::<LineScanner, ExtLexer, T>(source, |tokens, i| {
        let kind = |j: usize| tokens.get(j).map(|t| t.kind);
        let before = |n: usize| i.checked_sub(n).and_then(kind);
        match tokens[i].kind {
            T::Lambda => C::Binder,
            T::LetKw | T::InKw | T::CaseKw | T::OfKw | T::AsKw | T::RefKw | T::RaiseKw
            | T::TryKw | T::CatchKw | T::IfKw | T::ThenKw | T::ElseKw | T::FoldKw | T::UnfoldKw | T::FixKw | T::LetrecKw => C::Keyword,
            // `nil [T]`, `cons [T]`…: palavras contextuais, antes de `[`
            T::Ident if kind(i + 1) == Some(T::LBracket) && LIST_WORDS.contains(&tokens[i].lexeme.as_str()) => C::Keyword,
            T::Mu => C::Binder,
            T::TrueKw | T::FalseKw | T::UnitKw | T::Int => C::Literal,
            T::Arrow | T::FatArrow | T::ColonEq | T::Bang | T::Star => C::Operator,
            T::Underscore => C::Param,
            T::Ident if is_type_name(&tokens[i]) => C::Type,
            // `λx`, `let x`
            T::Ident if matches!(before(1), Some(T::Lambda | T::LetKw | T::LetrecKw | T::Mu)) => C::Param,
            // `X` dentro do `μX` que a liga
            T::Ident if (0..i).any(|j| kind(j) == Some(T::Mu) && tokens.get(j + 1).is_some_and(|t| t.lexeme == tokens[i].lexeme)) => C::Type,
            // o `x` de `<l = x> =>` (e não o de uma etiqueta `<l = x>`)
            T::Ident
                if before(1) == Some(T::Eq)
                    && kind(i + 1) == Some(T::RAngle)
                    && kind(i + 2) == Some(T::FatArrow) =>
            {
                C::Param
            }
            T::Ident => C::Variable,
            _ => C::Punct,
        }
    })
}

/// A árvore de spans tem a forma dos filhos do termo (os caminhos dos erros
/// contam filhos como `Syntax::children`)?
pub fn shape_matches(tree: &SpanTree, term: &super::term::Term) -> bool {
    use crate::backbone::syntax::binders::Syntax;
    let children = term.children();
    tree.children.len() == children.len()
        && tree.children.iter().zip(children).all(|(s, t)| shape_matches(s, t))
}

struct At(String, Span);

impl crate::backbone::render::diagnostic::Diagnostic for At {
    fn message(&self) -> String {
        self.0.clone()
    }
    fn position(&self) -> crate::backbone::render::diagnostic::Position {
        crate::backbone::render::diagnostic::Position::Span(self.1)
    }
}

/// `message` com o trecho de `source` em `path` marcado por `^`; `None` se o
/// parser com spans não concorda com `term` (então quem chama mostra o subtermo).
pub fn locate(source: &str, term: &super::term::Term, path: &[usize], message: &str) -> Option<String> {
    let tree = spans(source).filter(|tree| shape_matches(tree, term))?;
    let span = tree.at(path)?;
    Some(crate::backbone::render::diagnostic::render(source, 0, &At(message.to_string(), span)))
}
