//! Parser de `typed-arith` e das suas extensões.
//!
//! ```text
//! term     ::= binary(0)
//! binary(n) ::= binary(n+1) (OP_n binary(n+1))*        (assoc. à esquerda)
//! prefixed ::= prefix* atom                            (prefix: succ | pred | iszero | not)
//! atom     ::= NUMERAL | "true" | "false" | "(" term ")"
//!            | "if" term "then" term "else" term
//! ```
//!
//! Níveis de precedência, do mais fraco para o mais forte: `||`, `&&`,
//! `== <`, `+ -`, `*`. Os operadores binários só aparecem se o lexer os produzir
//! (linguagens com a extensão). Um numeral `n` é açúcar para `succ^n 0`.

use crate::backbone::syntax::frontend::{parse_complete, ParseError as Error};
use crate::backbone::syntax::source::Span;
use crate::backbone::Parser;
use crate::features::bools::{parse_bool_atom, BoolNode, BoolTokens};
use crate::features::nats::{parse_nat_atom, parse_nat_prefixed, NatNode, NatTokens};
use crate::features::operators::{parse_op_binary, parse_op_prefixed, OpNode, OpTokens};
use crate::features::term::Grouped;

use super::terms::{BinaryOp, Term};
use super::token::{TypedArithToken, TypedArithTokenType};

use crate::backbone::syntax::frontend::Level;
use TypedArithTokenType as T;

pub type TokenStream<'a> = crate::backbone::syntax::frontend::TokenStream<'a, TypedArithTokenType>;
pub type ParseError = Error<TypedArithTokenType>;

/// O maior numeral aceito: `n` vira `n` nós `succ`, e termos muito
/// profundos estouram a pilha de qualquer avaliador recursivo.
pub use crate::features::nats::MAX_NUMERAL;

impl BoolTokens for T {
    const TRUE: Self = T::True;
    const FALSE: Self = T::False;
    const IF: Self = T::If;
    const THEN: Self = T::Then;
    const ELSE: Self = T::Else;
}

impl NatTokens for T {
    const INTEGER: Self = T::Integer;
    const SUCC: Self = T::Succ;
    const PRED: Self = T::Pred;
    const ISZERO: Self = T::IsZero;
}

impl OpTokens for T {
    const NOT: Self = T::Not;
    const LEVELS: &'static [Level<T, BinaryOp>] = &[
        Level::left(&[(T::OrOr, BinaryOp::Or)]),
        Level::left(&[(T::AndAnd, BinaryOp::And)]),
        Level::left(&[(T::EqEq, BinaryOp::Equal), (T::Less, BinaryOp::LessThan)]),
        Level::left(&[(T::Plus, BinaryOp::Add), (T::Minus, BinaryOp::Sub)]),
        Level::left(&[(T::Star, BinaryOp::Mul)]),
    ];
}

impl BoolNode for Term {
    fn bools(node: crate::features::bools::Bools<Self>, _: Span) -> Self {
        Term::Bool(node)
    }
}

impl NatNode for Term {
    fn nats(node: crate::features::nats::Nats<Self>, _: Span) -> Self {
        Term::Nat(node)
    }
}

impl OpNode for Term {
    fn not(inner: Self, _: Span) -> Self {
        Term::not(inner)
    }
    fn binary(op: BinaryOp, lhs: Self, rhs: Self) -> Self {
        Term::binary(op, lhs, rhs)
    }
}

impl Grouped for Term {
    fn grouped(self, _: usize, _: usize) -> Self {
        self
    }
}

/// A gramática, para qualquer nó que os fragmentos saibam construir: `Term`
/// ou `SpanTree` (as posições dos subtermos).
///
/// ```text
/// term     ::= binary(0)
/// prefixed ::= (succ | pred | iszero | not) prefixed | atom
/// ```
pub(super) fn term<N>(stream: &mut TokenStream<'_>) -> Result<N, ParseError>
where
    N: BoolNode + NatNode + OpNode + Grouped,
{
    parse_op_binary(stream, &prefixed::<N>)
}

fn prefixed<N>(stream: &mut TokenStream<'_>) -> Result<N, ParseError>
where
    N: BoolNode + NatNode + OpNode + Grouped,
{
    if let Some(parsed) = parse_nat_prefixed(stream, &prefixed::<N>) {
        return parsed;
    }
    if let Some(parsed) = parse_op_prefixed(stream, &prefixed::<N>) {
        return parsed;
    }
    atom(stream)
}

fn atom<N>(stream: &mut TokenStream<'_>) -> Result<N, ParseError>
where
    N: BoolNode + NatNode + OpNode + Grouped,
{
    if let Some(parsed) = parse_bool_atom(stream, &term::<N>) {
        return parsed;
    }
    if let Some(parsed) = parse_nat_atom(stream) {
        return parsed;
    }
    match stream.peek_kind() {
        Some(T::LParen) => {
            let open = stream.expect(T::LParen)?.span.start;
            let inner = term::<N>(stream)?;
            let close = stream.expect(T::RParen)?.span.end;
            Ok(inner.grouped(open, close))
        }
        _ => Err(stream.unexpected()),
    }
}

pub struct TypedArithParser;

impl TypedArithParser {
    pub fn new() -> Self {
        Self
    }

    pub fn parse_tokens(&self, tokens: &[TypedArithToken]) -> Result<Term, ParseError> {
        parse_complete(tokens, term::<Term>)
    }
}

impl Default for TypedArithParser {
    fn default() -> Self {
        Self::new()
    }
}

impl Parser for TypedArithParser {
    type Token = TypedArithToken;
    type Term = Term;
    type Error = ParseError;

    fn parse(input: &[Self::Token]) -> Result<Self::Term, Self::Error> {
        Self::new().parse_tokens(input)
    }
}

/// As posições dos subtermos de `source`, com ou sem as extensões.
pub fn spans(source: &str, extended: bool) -> Option<crate::backbone::render::outline::SpanTree> {
    use super::lexer::{ExtendedLexer, TypedArithLexer};
    use super::TypedArithScanner;
    use crate::backbone::render::outline::{spans_of, SpanTree};
    if extended {
        spans_of::<TypedArithScanner, ExtendedLexer, T>(source, term::<SpanTree>)
    } else {
        spans_of::<TypedArithScanner, TypedArithLexer, T>(source, term::<SpanTree>)
    }
}
