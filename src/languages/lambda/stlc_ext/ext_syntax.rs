use std::collections::BTreeMap;

use crate::backbone::syntax::frontend::{
    delimited, delimited_list, lex, parse_binary, parse_complete, separated, Assoc, LexError,
    LexSpec, Level, ParseError, Token, TokenStream, Words,
};
use crate::backbone::syntax::source::LineScanner;
use crate::backbone::{Lexer, Parser, Scanner};
use crate::languages::lambda::stlc_ext::extensions::{ExtTerm, ExtType};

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
        ("try", T::TryKw),
        ("catch", T::CatchKw),
    ],
    symbols: &[
        (":=", T::ColonEq),
        ("=>", T::FatArrow),
        ("->", T::Arrow),
        ("(", T::LParen),
        (")", T::RParen),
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

const TYPE_LEVELS: &[Level<ExtTokenType, TypeBinOp>] = &[
    Level {
        operators: &[(T::Arrow, TypeBinOp::Arrow)],
        assoc: Assoc::Right,
    },
    Level {
        operators: &[(T::Star, TypeBinOp::Prod)],
        assoc: Assoc::Left,
    },
];

#[derive(Debug, Clone, Copy)]
enum TypeBinOp {
    Arrow,
    Prod,
}

pub struct ExtParser;

impl ExtParser {
    pub fn new() -> Self {
        Self
    }

    pub fn parse_type_stream(stream: &mut TokenStream<'_, ExtTokenType>) -> Result<ExtType, ParseError<ExtTokenType>> {
        parse_binary(
            stream,
            TYPE_LEVELS,
            &Self::parse_atomic_type,
            &|op, lhs, rhs| match op {
                TypeBinOp::Arrow => ExtType::Arr(Box::new(lhs), Box::new(rhs)),
                TypeBinOp::Prod => ExtType::Prod(Box::new(lhs), Box::new(rhs)),
            },
        )
    }

    fn parse_atomic_type(stream: &mut TokenStream<'_, ExtTokenType>) -> Result<ExtType, ParseError<ExtTokenType>> {
        match stream.peek_kind() {
            Some(T::RefKw) => {
                stream.next();
                let inner = Self::parse_atomic_type(stream)?;
                Ok(ExtType::Ref(Box::new(inner)))
            }
            Some(T::LBrace) => {
                let entries = delimited_list(stream, T::LBrace, T::RBrace, T::Comma, |s| {
                    let label = s.expect(T::Ident)?.lexeme;
                    s.expect(T::Colon)?;
                    let ty = Self::parse_type_stream(s)?;
                    Ok((label, ty))
                })?;
                let mut map = BTreeMap::new();
                for (k, v) in entries {
                    map.insert(k, v);
                }
                Ok(ExtType::Record(map))
            }
            Some(T::LAngle) => {
                let entries = delimited_list(stream, T::LAngle, T::RAngle, T::Comma, |s| {
                    let label = s.expect(T::Ident)?.lexeme;
                    s.expect(T::Colon)?;
                    let ty = Self::parse_type_stream(s)?;
                    Ok((label, ty))
                })?;
                let mut map = BTreeMap::new();
                for (k, v) in entries {
                    map.insert(k, v);
                }
                Ok(ExtType::Variant(map))
            }
            Some(T::LParen) => delimited(stream, T::LParen, T::RParen, Self::parse_type_stream),
            Some(T::Ident) => {
                let name = stream.advance()?.lexeme;
                match name.as_str() {
                    "Unit" => Ok(ExtType::Unit),
                    "Bool" => Ok(ExtType::Bool),
                    "Top" => Ok(ExtType::Top),
                    "Bot" => Ok(ExtType::Bot),
                    _ => Ok(ExtType::Record(BTreeMap::new())),
                }
            }
            _ => Err(stream.unexpected()),
        }
    }

    pub fn parse_term_stream(stream: &mut TokenStream<'_, ExtTokenType>) -> Result<ExtTerm, ParseError<ExtTokenType>> {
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
                return Ok(ExtTerm::Let {
                    binder,
                    bound: Box::new(bound),
                    body: Box::new(body),
                });
            }
            Some(T::TryKw) => {
                stream.next();
                let body = Self::parse_term_stream(stream)?;
                stream.expect(T::CatchKw)?;
                let handler = Self::parse_term_stream(stream)?;
                return Ok(ExtTerm::TryCatch {
                    body: Box::new(body),
                    handler: Box::new(handler),
                });
            }
            Some(T::CaseKw) => {
                stream.next();
                let scrutinee = Self::parse_term_stream(stream)?;
                stream.expect(T::OfKw)?;
                let branches = separated(stream, T::Pipe, |s| {
                    s.expect(T::LAngle)?;
                    let label = s.expect(T::Ident)?.lexeme;
                    s.expect(T::Eq)?;
                    let binder = s.expect(T::Ident)?.lexeme;
                    s.expect(T::RAngle)?;
                    s.expect(T::FatArrow)?;
                    let arm = Self::parse_term_stream(s)?;
                    Ok((label, binder, arm))
                })?;
                return Ok(ExtTerm::Case {
                    scrutinee: Box::new(scrutinee),
                    branches,
                });
            }
            Some(T::RefKw) => {
                stream.next();
                let inner = Self::parse_term_stream(stream)?;
                return Ok(ExtTerm::Ref(Box::new(inner)));
            }
            Some(T::Bang) => {
                stream.next();
                let inner = Self::parse_term_stream(stream)?;
                return Ok(ExtTerm::Deref(Box::new(inner)));
            }
            Some(T::RaiseKw) => {
                stream.next();
                let payload = Self::parse_term_stream(stream)?;
                return Ok(ExtTerm::Raise(Box::new(payload)));
            }
            _ => Self::parse_postfix(stream)?,
        };

        // Atribuição `lhs := rhs`
        if stream.eat(T::ColonEq).is_some() {
            let rhs = Self::parse_term_stream(stream)?;
            lhs = ExtTerm::Assign(Box::new(lhs), Box::new(rhs));
        }

        // Sequência opcional `lhs ; rhs` açucarada como `let _ = lhs in rhs`
        while stream.eat(T::Semi).is_some() {
            let rhs = Self::parse_term_stream(stream)?;
            lhs = ExtTerm::Let {
                binder: "_".to_string(),
                bound: Box::new(lhs),
                body: Box::new(rhs),
            };
        }

        Ok(lhs)
    }

    fn parse_postfix(stream: &mut TokenStream<'_, ExtTokenType>) -> Result<ExtTerm, ParseError<ExtTokenType>> {
        let mut cur = Self::parse_atom(stream)?;
        loop {
            if stream.eat(T::Dot).is_some() {
                let tok = stream.advance()?;
                match tok.lexeme.as_str() {
                    "1" => cur = ExtTerm::Fst(Box::new(cur)),
                    "2" => cur = ExtTerm::Snd(Box::new(cur)),
                    label => cur = ExtTerm::Proj(Box::new(cur), label.to_string()),
                }
            } else if stream.eat(T::AsKw).is_some() {
                let as_type = Self::parse_type_stream(stream)?;
                match cur {
                    ExtTerm::Variant { label, payload, .. } => {
                        cur = ExtTerm::Variant {
                            label,
                            payload,
                            as_type,
                        };
                    }
                    other => {
                        cur = ExtTerm::Variant {
                            label: "val".to_string(),
                            payload: Box::new(other),
                            as_type,
                        };
                    }
                }
            } else {
                break;
            }
        }
        Ok(cur)
    }

    fn parse_atom(stream: &mut TokenStream<'_, ExtTokenType>) -> Result<ExtTerm, ParseError<ExtTokenType>> {
        match stream.peek_kind() {
            Some(T::UnitKw) => {
                stream.next();
                Ok(ExtTerm::Unit)
            }
            Some(T::Ident) => {
                let name = stream.advance()?.lexeme;
                Ok(ExtTerm::Var(name))
            }
            Some(T::LParen) => {
                stream.expect(T::LParen)?;
                if stream.eat(T::RParen).is_some() {
                    return Ok(ExtTerm::Unit);
                }
                let first = Self::parse_term_stream(stream)?;
                if stream.eat(T::Comma).is_some() {
                    let second = Self::parse_term_stream(stream)?;
                    stream.expect(T::RParen)?;
                    Ok(ExtTerm::Pair(Box::new(first), Box::new(second)))
                } else {
                    stream.expect(T::RParen)?;
                    Ok(first)
                }
            }
            Some(T::LBrace) => {
                let fields = delimited_list(stream, T::LBrace, T::RBrace, T::Comma, |s| {
                    let key = s.expect(T::Ident)?.lexeme;
                    s.expect(T::Eq)?;
                    let val = Self::parse_term_stream(s)?;
                    Ok((key, val))
                })?;
                Ok(ExtTerm::Record(fields))
            }
            Some(T::LAngle) => {
                stream.expect(T::LAngle)?;
                let label = stream.expect(T::Ident)?.lexeme;
                stream.expect(T::Eq)?;
                let payload = Self::parse_term_stream(stream)?;
                stream.expect(T::RAngle)?;
                let as_type = if stream.eat(T::AsKw).is_some() {
                    Self::parse_type_stream(stream)?
                } else {
                    let mut map = BTreeMap::new();
                    map.insert(label.clone(), ExtType::Unit);
                    ExtType::Variant(map)
                };
                Ok(ExtTerm::Variant {
                    label,
                    payload: Box::new(payload),
                    as_type,
                })
            }
            _ => Err(stream.unexpected()),
        }
    }
}

impl Default for ExtParser {
    fn default() -> Self {
        Self::new()
    }
}

impl Parser for ExtParser {
    type Token = ExtToken;
    type Term = ExtTerm;
    type Error = ParseError<ExtTokenType>;

    fn parse(input: &[Self::Token]) -> Result<Self::Term, Self::Error> {
        parse_complete(input, Self::parse_term_stream)
    }
}

pub fn parse_ext_source(source: &str) -> Result<ExtTerm, String> {
    let lines = LineScanner::scan(source).map_err(|e| e.to_string())?;
    let tokens = ExtLexer::analyze(&lines).map_err(|e| e.to_string())?;
    ExtParser::parse(&tokens).map_err(|e| e.to_string())
}
