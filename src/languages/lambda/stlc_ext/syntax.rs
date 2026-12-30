//! A sintaxe concreta do `stlc-ext`: léxico e parser sobre o `frontend` genérico,
//! construindo o termo composto dos fragmentos.
//!
//! ```text
//! t ::= unit | x | true | false | λx:T. t | t t | if t then t else t
//!     | let x = t in t | t ; t | (t, t) | t.1 | t.2 | {l = t, ...} | t.l
//!     | <l = t> as T | case t of <l = x> => t | ...
//!     | ref t | !t | t := t | raise t | try t catch t
//!     | fold [T] t | unfold [T] t | fix t | letrec f : T = t in t
//!     | nil [T] | cons [T] a b | isnil [T] a | head [T] a | tail [T] a
//! T ::= Unit | Bool | Top | Bot | T -> T | T * T | {l: T, ...} | <l: T, ...> | ref T
//!     | μX. T | X          (`mu X. T` também; `X` só dentro do `μX` que a liga)
//!     | List T
//!
//! As operações de lista (`nil`, `cons`, `isnil`, `head`, `tail`) são palavras
//! *contextuais*: só valem antes de `[`, então continuam livres como identificadores
//! (`s.head` é um campo). Os operandos de `cons`, `isnil`, `head` e `tail` são termos
//! "pós-fixos" (um átomo com `.1`, `.l`, `as T`): uma aplicação precisa de parênteses,
//! `head [Bool] (f x)`.
//! ```

use std::cell::RefCell;
use std::collections::BTreeMap;

use crate::backbone::syntax::frontend::{
    delimited, delimited_list, lex, parse_binary, parse_complete, separated, Assoc, LexError,
    LexSpec, Level, ParseError, Token, TokenStream, Words,
};
use crate::backbone::syntax::source::LineScanner;
use crate::backbone::{Lexer, Parser, Scanner};
use crate::features::records::Records;
use crate::features::variants::Variants;

use super::term::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ExtTokenType {
    Ident,
    Int,
    Underscore,
    UnitKw,
    LetKw,
    InKw,
    CaseKw,
    OfKw,
    AsKw,
    RefKw,
    RaiseKw,
    TryKw,
    CatchKw,
    TrueKw,
    FalseKw,
    IfKw,
    ThenKw,
    ElseKw,
    Lambda,
    LParen,
    RParen,
    LBrace,
    RBrace,
    LAngle,
    RAngle,
    Colon,
    Comma,
    Semi,
    Dot,
    Pipe,
    Eq,
    Arrow,
    FatArrow,
    Bang,
    ColonEq,
    Star,
    Mu,
    LBracket,
    RBracket,
    FoldKw,
    UnfoldKw,
    FixKw,
    LetrecKw,
}

pub type ExtToken = Token<ExtTokenType>;

use ExtTokenType as T;

const SPEC: LexSpec<ExtTokenType> = LexSpec {
    keywords: &[
        ("unit", T::UnitKw),
        ("let", T::LetKw),
        ("in", T::InKw),
        ("case", T::CaseKw),
        ("of", T::OfKw),
        ("as", T::AsKw),
        ("ref", T::RefKw),
        ("raise", T::RaiseKw),
        ("fix", T::FixKw),
        ("letrec", T::LetrecKw),
        ("fold", T::FoldKw),
        ("unfold", T::UnfoldKw),
        ("mu", T::Mu),
        ("try", T::TryKw),
        ("catch", T::CatchKw),
        ("true", T::TrueKw),
        ("false", T::FalseKw),
        ("if", T::IfKw),
        ("then", T::ThenKw),
        ("else", T::ElseKw),
    ],
    symbols: &[
        (":=", T::ColonEq),
        ("=>", T::FatArrow),
        ("->", T::Arrow),
        ("λ", T::Lambda),
        ("μ", T::Mu),
        ("\\", T::Lambda),
        ("(", T::LParen),
        (")", T::RParen),
        ("[", T::LBracket),
        ("]", T::RBracket),
        ("{", T::LBrace),
        ("}", T::RBrace),
        ("<", T::LAngle),
        (">", T::RAngle),
        (":", T::Colon),
        (",", T::Comma),
        (";", T::Semi),
        (".", T::Dot),
        ("|", T::Pipe),
        ("=", T::Eq),
        ("!", T::Bang),
        ("*", T::Star),
        ("_", T::Underscore),
    ],
    integer: Some(T::Int),
    words: Words::Identifier(T::Ident),
    line_comment: Some("--"),
    ..LexSpec::EMPTY
};

pub struct ExtLexer;

impl Lexer for ExtLexer {
    type Token = ExtToken;
    type Error = LexError;

    fn analyze(input: &[crate::backbone::SourceLine]) -> Result<Vec<Self::Token>, Self::Error> {
        lex(&SPEC, input)
    }
}

#[derive(Debug, Clone, Copy)]
enum TypeBinOp {
    Arrow,
    Prod,
}

const TYPE_LEVELS: &[Level<ExtTokenType, TypeBinOp>] = &[
    Level { operators: &[(T::Arrow, TypeBinOp::Arrow)], assoc: Assoc::Right },
    Level { operators: &[(T::Star, TypeBinOp::Prod)], assoc: Assoc::Left },
];

const LIST_OPERATIONS: [&str; 5] = ["nil", "cons", "isnil", "head", "tail"];

type Stream<'a> = TokenStream<'a, ExtTokenType>;
type Parsed<X> = Result<X, ParseError<ExtTokenType>>;

pub struct ExtParser;

impl ExtParser {
    pub fn parse_type_stream(stream: &mut Stream<'_>) -> Parsed<Ty> {
        Self::parse_type_in(stream, &RefCell::new(Vec::new()))
    }

    /// `bound` são as variáveis de tipo que os `μ` em volta ligam: só elas valem como tipo.
    fn parse_type_in(stream: &mut Stream<'_>, bound: &RefCell<Vec<String>>) -> Parsed<Ty> {
        parse_binary(stream, TYPE_LEVELS, &|s| Self::parse_atomic_type(s, bound), &|op, lhs, rhs| match op {
            TypeBinOp::Arrow => Ty::Arrow(Box::new(lhs), Box::new(rhs)),
            TypeBinOp::Prod => Ty::Prod(Box::new(lhs), Box::new(rhs)),
        })
    }

    fn labelled_types(
        stream: &mut Stream<'_>,
        open: ExtTokenType,
        close: ExtTokenType,
        bound: &RefCell<Vec<String>>,
    ) -> Parsed<Vec<(String, Ty)>> {
        let entries = delimited_list(stream, open, close, T::Comma, |s| {
            let label = s.expect(T::Ident)?.lexeme;
            s.expect(T::Colon)?;
            Ok((label, Self::parse_type_in(s, bound)?))
        })?;
        // o último rótulo repetido vale; a ordem escrita não importa
        let map: BTreeMap<String, Ty> = entries.into_iter().collect();
        Ok(map.into_iter().collect())
    }

    fn parse_atomic_type(stream: &mut Stream<'_>, bound: &RefCell<Vec<String>>) -> Parsed<Ty> {
        match stream.peek_kind() {
            Some(T::Mu) => {
                stream.next();
                let name = stream.expect(T::Ident)?.lexeme;
                stream.expect(T::Dot)?;
                bound.borrow_mut().push(name.clone());
                let body = Self::parse_type_in(stream, bound)?;
                bound.borrow_mut().pop();
                Ok(Ty::Mu(name, Box::new(body)))
            }
            Some(T::RefKw) => {
                stream.next();
                Ok(Ty::Ref(Box::new(Self::parse_atomic_type(stream, bound)?)))
            }
            // `List T`, a menos que `List` seja uma variável de tipo ligada por um `μ`
            Some(T::Ident)
                if stream.peek().is_some_and(|t| t.lexeme == "List")
                    && !bound.borrow().iter().any(|b| b == "List") =>
            {
                stream.next();
                Ok(Ty::List(Box::new(Self::parse_atomic_type(stream, bound)?)))
            }
            Some(T::LBrace) => Ok(Ty::Record(Self::labelled_types(stream, T::LBrace, T::RBrace, bound)?)),
            Some(T::LAngle) => Ok(Ty::Variant(Self::labelled_types(stream, T::LAngle, T::RAngle, bound)?)),
            Some(T::LParen) => delimited(stream, T::LParen, T::RParen, |s| Self::parse_type_in(s, bound)),
            Some(T::Ident) => {
                let known = match stream.peek().map(|t| t.lexeme.as_str()) {
                    Some("Unit") => Some(Ty::Unit),
                    Some("Bool") => Some(Ty::Bool),
                    Some("Top") => Some(Ty::Top),
                    Some("Bot") => Some(Ty::Bot),
                    Some(name) if bound.borrow().iter().any(|b| b == name) => Some(Ty::Var(name.to_string())),
                    _ => None,
                };
                match known {
                    Some(ty) => {
                        stream.next();
                        Ok(ty)
                    }
                    None => Err(stream.unexpected()),
                }
            }
            _ => Err(stream.unexpected()),
        }
    }

    pub fn parse_term_stream(stream: &mut Stream<'_>) -> Parsed<Term> {
        let mut lhs = match stream.peek_kind() {
            Some(T::LetKw) => {
                stream.next();
                let binder = if stream.at(T::Ident) {
                    stream.advance()?.lexeme
                } else if stream.at(T::Underscore) || stream.at(T::UnitKw) {
                    stream.advance()?;
                    "_".to_string()
                } else {
                    return Err(stream.unexpected());
                };
                stream.expect(T::Eq)?;
                let bound = Self::parse_term_stream(stream)?;
                stream.expect(T::InKw)?;
                let body = Self::parse_term_stream(stream)?;
                return Ok(let_in(&binder, bound, body));
            }
            Some(T::LetrecKw) => {
                // `letrec f : T = t1 in t2` é `let f = fix (λf:T. t1) in t2`
                stream.next();
                let name = stream.expect(T::Ident)?.lexeme;
                stream.expect(T::Colon)?;
                let ty = Self::parse_type_stream(stream)?;
                stream.expect(T::Eq)?;
                let bound = Self::parse_term_stream(stream)?;
                stream.expect(T::InKw)?;
                let body = Self::parse_term_stream(stream)?;
                return Ok(let_in(&name, fix(abs(&name, ty, bound)), body));
            }
            Some(T::FixKw) => {
                stream.next();
                return Ok(fix(Self::parse_term_stream(stream)?));
            }
            Some(T::TryKw) => {
                stream.next();
                let body = Self::parse_term_stream(stream)?;
                stream.expect(T::CatchKw)?;
                let handler = Self::parse_term_stream(stream)?;
                return Ok(try_catch(body, handler));
            }
            Some(T::IfKw) => {
                stream.next();
                let cond = Self::parse_term_stream(stream)?;
                stream.expect(T::ThenKw)?;
                let then_branch = Self::parse_term_stream(stream)?;
                stream.expect(T::ElseKw)?;
                let else_branch = Self::parse_term_stream(stream)?;
                return Ok(if_(cond, then_branch, else_branch));
            }
            Some(T::Lambda) => {
                stream.next();
                let param = stream.expect(T::Ident)?.lexeme;
                stream.expect(T::Colon)?;
                let ty = Self::parse_type_stream(stream)?;
                stream.expect(T::Dot)?;
                let body = Self::parse_term_stream(stream)?;
                return Ok(abs(&param, ty, body));
            }
            Some(T::CaseKw) => {
                stream.next();
                let scrutinee = Self::parse_term_stream(stream)?;
                stream.expect(T::OfKw)?;
                let arms = separated(stream, T::Pipe, |s| {
                    s.expect(T::LAngle)?;
                    let label = s.expect(T::Ident)?.lexeme;
                    s.expect(T::Eq)?;
                    let binder = if s.at(T::Underscore) { s.advance()?.lexeme } else { s.expect(T::Ident)?.lexeme };
                    s.expect(T::RAngle)?;
                    s.expect(T::FatArrow)?;
                    Ok(arm(&label, &binder, Self::parse_term_stream(s)?))
                })?;
                return Ok(case(scrutinee, arms));
            }
            Some(T::RefKw) => {
                stream.next();
                return Ok(new_ref(Self::parse_term_stream(stream)?));
            }
            Some(T::Bang) => {
                stream.next();
                return Ok(deref(Self::parse_term_stream(stream)?));
            }
            Some(T::RaiseKw) => {
                stream.next();
                return Ok(raise(Self::parse_term_stream(stream)?));
            }
            Some(kind @ (T::FoldKw | T::UnfoldKw)) => {
                stream.next();
                stream.expect(T::LBracket)?;
                let ann = Self::parse_type_stream(stream)?;
                stream.expect(T::RBracket)?;
                let body = Self::parse_term_stream(stream)?;
                return Ok(if kind == T::FoldKw { fold(ann, body) } else { unfold(ann, body) });
            }
            _ => Self::parse_application(stream)?,
        };

        if stream.eat(T::ColonEq).is_some() {
            lhs = assign(lhs, Self::parse_term_stream(stream)?);
        }

        // `a ; b` é açúcar para `let _ = a in b`
        while stream.eat(T::Semi).is_some() {
            lhs = let_in("_", lhs, Self::parse_term_stream(stream)?);
        }

        Ok(lhs)
    }

    fn starts_atom(stream: &Stream<'_>) -> bool {
        matches!(
            stream.peek_kind(),
            Some(T::Ident | T::UnitKw | T::TrueKw | T::FalseKw | T::LParen | T::LBrace | T::LAngle)
        )
    }

    /// O próximo token é `nil`, `cons`, `isnil`, `head` ou `tail` seguido de `[`?
    pub(super) fn at_list_operation(stream: &Stream<'_>) -> Option<&'static str> {
        let word = stream.peek().filter(|t| t.kind == T::Ident)?;
        if stream.peek_nth(1).map(|t| t.kind) != Some(T::LBracket) {
            return None;
        }
        LIST_OPERATIONS.iter().copied().find(|name| *name == word.lexeme)
    }

    /// `op [T] operandos…`, com os operandos lidos por `operand`.
    fn parse_list_operation(stream: &mut Stream<'_>, op: &'static str) -> Parsed<Term> {
        stream.expect(T::Ident)?;
        stream.expect(T::LBracket)?;
        let elem = Self::parse_type_stream(stream)?;
        stream.expect(T::RBracket)?;
        Ok(match op {
            "nil" => nil(elem),
            "cons" => {
                let head = Self::parse_postfix(stream)?;
                cons(elem, head, Self::parse_postfix(stream)?)
            }
            "isnil" => isnil(elem, Self::parse_postfix(stream)?),
            "head" => head(elem, Self::parse_postfix(stream)?),
            _ => tail(elem, Self::parse_postfix(stream)?),
        })
    }

    fn parse_application(stream: &mut Stream<'_>) -> Parsed<Term> {
        let mut func = Self::parse_postfix(stream)?;
        while Self::starts_atom(stream) {
            func = app(func, Self::parse_postfix(stream)?);
        }
        Ok(func)
    }

    fn parse_postfix(stream: &mut Stream<'_>) -> Parsed<Term> {
        let mut cur = Self::parse_atom(stream)?;
        loop {
            if stream.eat(T::Dot).is_some() {
                let tok = stream.advance()?;
                cur = match tok.lexeme.as_str() {
                    "1" => fst(cur),
                    "2" => snd(cur),
                    label => proj(cur, label),
                };
            } else if stream.eat(T::AsKw).is_some() {
                let ann = Self::parse_type_stream(stream)?;
                cur = match cur {
                    Term::Var(Variants::Tag { label, payload, .. }) => {
                        Term::Var(Variants::Tag { label, payload, ann })
                    }
                    // `t as T` sem etiqueta: a etiqueta é `val`
                    other => tag("val", other, ann),
                };
            } else {
                return Ok(cur);
            }
        }
    }

    fn parse_atom(stream: &mut Stream<'_>) -> Parsed<Term> {
        match stream.peek_kind() {
            Some(T::UnitKw) => {
                stream.next();
                Ok(unit())
            }
            Some(T::TrueKw) => {
                stream.next();
                Ok(tru())
            }
            Some(T::FalseKw) => {
                stream.next();
                Ok(fls())
            }
            Some(T::Ident) if Self::at_list_operation(stream).is_some() => {
                let op = Self::at_list_operation(stream).expect("checked above");
                Self::parse_list_operation(stream, op)
            }
            Some(T::Ident) => Ok(var(&stream.advance()?.lexeme)),
            Some(T::LParen) => {
                stream.expect(T::LParen)?;
                if stream.eat(T::RParen).is_some() {
                    return Ok(unit());
                }
                let first = Self::parse_term_stream(stream)?;
                if stream.eat(T::Comma).is_some() {
                    let second = Self::parse_term_stream(stream)?;
                    stream.expect(T::RParen)?;
                    Ok(pair(first, second))
                } else {
                    stream.expect(T::RParen)?;
                    Ok(first)
                }
            }
            Some(T::LBrace) => {
                let fields = delimited_list(stream, T::LBrace, T::RBrace, T::Comma, |s| {
                    let key = s.expect(T::Ident)?.lexeme;
                    s.expect(T::Eq)?;
                    Ok((key, Self::parse_term_stream(s)?))
                })?;
                Ok(Term::Rec(Records::Record(fields)))
            }
            Some(T::LAngle) => {
                stream.expect(T::LAngle)?;
                let label = stream.expect(T::Ident)?.lexeme;
                stream.expect(T::Eq)?;
                let payload = Self::parse_term_stream(stream)?;
                stream.expect(T::RAngle)?;
                let ann = if stream.eat(T::AsKw).is_some() {
                    Self::parse_type_stream(stream)?
                } else {
                    // sem `as`: a variante de uma só alternativa, com payload `Unit`
                    Ty::Variant(vec![(label.clone(), Ty::Unit)])
                };
                Ok(tag(&label, payload, ann))
            }
            _ => Err(stream.unexpected()),
        }
    }
}

impl Parser for ExtParser {
    type Token = ExtToken;
    type Term = Term;
    type Error = ParseError<ExtTokenType>;

    fn parse(input: &[Self::Token]) -> Result<Self::Term, Self::Error> {
        parse_complete(input, Self::parse_term_stream)
    }
}

/// Texto → termo, com a mensagem de erro pronta para mostrar.
pub fn parse_ext_source(source: &str) -> Result<Term, String> {
    let lines = LineScanner::scan(source).map_err(|e| e.to_string())?;
    let tokens = ExtLexer::analyze(&lines).map_err(|e| e.to_string())?;
    ExtParser::parse(&tokens).map_err(|e| e.to_string())
}
