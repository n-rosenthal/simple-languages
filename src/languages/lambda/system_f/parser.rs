//! Parser de `system-f`.
//!
//! ```text
//! term        ::= atom ( atom | "[" type "]" )*        (esquerda: `f [T] x` é `(f [T]) x`)
//! atom        ::= IDENT | "true" | "false" | "(" term ")" | abstraction | tyabs | conditional
//! abstraction ::= "λ" IDENT ":" type "." term
//! tyabs       ::= "Λ" IDENT ("<:" type)? "." term                    (o corpo vai o mais à direita possível)
//! conditional ::= "if" term "then" term "else" term
//! type        ::= "∀" IDENT ("<:" type)? "." type | atype ("->" type)?
//! atype       ::= IDENT | "(" type ")"
//! ```
//!
//! Um identificador de tipo é uma variável de tipo, exceto `Bool` e `Top`.

use crate::backbone::syntax::frontend::{delimited, parse_complete};
use crate::backbone::Parser;

use super::terms::Term;
use super::token::{SfToken, SfTokenType};
use super::types::Type;

pub type TokenStream<'a> = crate::backbone::syntax::frontend::TokenStream<'a, SfTokenType>;
pub type ParseError = crate::backbone::syntax::frontend::ParseError<SfTokenType>;

use SfTokenType as T;

/// Os tokens que começam um átomo, e portanto continuam uma aplicação.
pub(super) const APPLICATION_STARTS: &[SfTokenType] =
    &[T::Identifier, T::LParen, T::Lambda, T::BigLambda, T::True, T::False, T::If];

pub struct SfParser;

impl SfParser {
    fn parse_term(stream: &mut TokenStream<'_>) -> Result<Term, ParseError> {
        let mut lhs = Self::parse_atom(stream)?;
        loop {
            if stream.peek_kind() == Some(T::LBracket) {
                stream.advance()?;
                let arg = Self::parse_type(stream)?;
                stream.expect(T::RBracket)?;
                lhs = Term::ty_app(lhs, arg);
            } else if stream.at_any(APPLICATION_STARTS) {
                lhs = Term::app(lhs, Self::parse_atom(stream)?);
            } else {
                return Ok(lhs);
            }
        }
    }

    fn parse_atom(stream: &mut TokenStream<'_>) -> Result<Term, ParseError> {
        match stream.peek_kind() {
            Some(T::Lambda) => {
                stream.advance()?;
                let param = stream.expect(T::Identifier)?;
                stream.expect(T::Colon)?;
                let ty = Self::parse_type(stream)?;
                stream.expect(T::Dot)?;
                Ok(Term::lambda(param.lexeme, ty, Self::parse_term(stream)?))
            }
            Some(T::BigLambda) => {
                stream.advance()?;
                let param = stream.expect(T::Identifier)?;
                let bound = Self::parse_bound(stream)?;
                stream.expect(T::Dot)?;
                let body = Self::parse_term(stream)?;
                Ok(match bound {
                    Some(bound) => Term::ty_abs_bounded(param.lexeme, bound, body),
                    None => Term::ty_abs(param.lexeme, body),
                })
            }
            Some(T::If) => {
                stream.advance()?;
                let condition = Self::parse_term(stream)?;
                stream.expect(T::Then)?;
                let then_branch = Self::parse_term(stream)?;
                stream.expect(T::Else)?;
                let else_branch = Self::parse_term(stream)?;
                Ok(Term::if_then_else(condition, then_branch, else_branch))
            }
            Some(T::LParen) => delimited(stream, T::LParen, T::RParen, Self::parse_term),
            Some(T::True | T::False) => Ok(Term::boolean(stream.advance()?.kind == T::True)),
            Some(T::Identifier) => Ok(Term::variable(stream.advance()?.lexeme)),
            _ => Err(stream.unexpected()),
        }
    }

    /// ("<:" type)?
    pub(super) fn parse_bound(stream: &mut TokenStream<'_>) -> Result<Option<Type>, ParseError> {
        if stream.peek_kind() == Some(T::Subtype) {
            stream.advance()?;
            return Ok(Some(Self::parse_type(stream)?));
        }
        Ok(None)
    }

    /// type ::= "∀" IDENT ("<:" type)? "." type | atype ("->" type)?
    pub(super) fn parse_type(stream: &mut TokenStream<'_>) -> Result<Type, ParseError> {
        if stream.peek_kind() == Some(T::Forall) {
            stream.advance()?;
            let param = stream.expect(T::Identifier)?;
            let bound = Self::parse_bound(stream)?.unwrap_or(Type::Top);
            stream.expect(T::Dot)?;
            return Ok(Type::forall_bounded(param.lexeme, bound, Self::parse_type(stream)?));
        }
        let from = Self::parse_atomic_type(stream)?;
        if stream.peek_kind() == Some(T::Arrow) {
            stream.advance()?;
            return Ok(Type::arrow(from, Self::parse_type(stream)?));
        }
        Ok(from)
    }

    fn parse_atomic_type(stream: &mut TokenStream<'_>) -> Result<Type, ParseError> {
        match stream.peek_kind() {
            Some(T::Identifier) => Ok(Type::named(stream.advance()?.lexeme)),
            Some(T::LParen) => delimited(stream, T::LParen, T::RParen, Self::parse_type),
            _ => Err(stream.unexpected()),
        }
    }
}

impl Parser for SfParser {
    type Token = SfToken;
    type Term = Term;
    type Error = ParseError;

    fn parse(input: &[SfToken]) -> Result<Term, ParseError> {
        parse_complete(input, Self::parse_term)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::{Lexer, Scanner};
    use crate::languages::lambda::system_f::lexer::SfLexer;

    fn parse_str(src: &str) -> Result<Term, ParseError> {
        SfParser::parse(&SfLexer::analyze(&LineScanner::scan(src).unwrap()).unwrap())
    }

    fn var(s: &str) -> Term {
        Term::variable(s)
    }

    #[test]
    fn type_abstraction_and_application() {
        assert_eq!(
            parse_str("ΛX. λx:X. x").unwrap(),
            Term::ty_abs("X", Term::lambda("x", Type::named("X"), var("x")))
        );
        assert_eq!(parse_str("f [Bool]").unwrap(), Term::ty_app(var("f"), Type::Bool));
    }

    #[test]
    fn type_application_and_application_associate_to_the_left() {
        assert_eq!(
            parse_str("f [Bool] x [X] y").unwrap(),
            Term::app(
                Term::ty_app(Term::app(Term::ty_app(var("f"), Type::Bool), var("x")), Type::named("X")),
                var("y")
            )
        );
    }

    #[test]
    fn a_type_abstraction_extends_to_the_right() {
        // o `[Bool]` fica dentro do corpo de ΛX, e não aplica a abstração
        assert_eq!(
            parse_str("ΛX. f [Bool]").unwrap(),
            Term::ty_abs("X", Term::ty_app(var("f"), Type::Bool))
        );
        assert_eq!(
            parse_str("(ΛX. f) [Bool]").unwrap(),
            Term::ty_app(Term::ty_abs("X", var("f")), Type::Bool)
        );
    }

    #[test]
    fn forall_types() {
        let id = Type::forall("X", Type::arrow(Type::named("X"), Type::named("X")));
        assert_eq!(parse_str("λf:∀X. X->X. f").unwrap(), Term::lambda("f", id.clone(), var("f")));
        // o ∀ se estende o mais à direita possível; do lado esquerdo da seta precisa de parênteses
        assert_eq!(
            parse_str("λf:(∀X. X->X)->Bool. f").unwrap(),
            Term::lambda("f", Type::arrow(id.clone(), Type::Bool), var("f"))
        );
        assert_eq!(
            parse_str("λf:Bool->∀X. X->X. f").unwrap(),
            Term::lambda("f", Type::arrow(Type::Bool, id), var("f"))
        );
    }

    #[test]
    fn a_forall_inside_an_annotation_leaves_the_lambda_dot_alone() {
        // `λx:∀X. X. x`: o primeiro ponto é do ∀ e o segundo, da λ
        assert_eq!(
            parse_str("λx:∀X. X. x").unwrap(),
            Term::lambda("x", Type::forall("X", Type::named("X")), var("x"))
        );
    }

    #[test]
    fn bounded_quantification() {
        assert_eq!(
            parse_str("ΛX<:Bool. λx:X. x").unwrap(),
            Term::ty_abs_bounded("X", Type::Bool, Term::lambda("x", Type::named("X"), var("x")))
        );
        // o corpo do ∀ não confunde o ponto do limite com o do λ
        assert_eq!(
            parse_str("λf:∀X<:Bool->Bool. X->X. f").unwrap(),
            Term::lambda(
                "f",
                Type::forall_bounded("X", Type::arrow(Type::Bool, Type::Bool), Type::arrow(Type::named("X"), Type::named("X"))),
                var("f")
            )
        );
        assert_eq!(parse_str("f [Top]").unwrap(), Term::ty_app(var("f"), Type::Top));
        // `∀X<:Top. T` é `∀X. T`
        assert_eq!(parse_str("λf:∀X<:Top. X. f").unwrap(), parse_str("λf:∀X. X. f").unwrap());
    }

    #[test]
    fn errors() {
        assert!(parse_str("ΛX<:. x").is_err());
        assert!(parse_str("λx:∀X<:Bool X. x").is_err());
        assert!(parse_str("f [").is_err());
        assert!(parse_str("f []").is_err());
        assert!(parse_str("ΛX x").is_err());
        assert!(parse_str("λx:∀. x").is_err());
    }
}
