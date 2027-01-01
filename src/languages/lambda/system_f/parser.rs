//! Parser de `system-f`.
//!
//! ```text
//! term        ::= atom ( atom | "[" type "]" )*        (esquerda: `f [T] x` é `(f [T]) x`)
//! atom        ::= IDENT | list | "true" | "false" | "(" term ")" | abstraction | tyabs | conditional | pack | unpack
//! list        ::= ("nil" | "cons" | "isnil" | "head" | "tail") "[" type "]" atom*   (`cons` leva dois operandos, `nil` nenhum)
//! abstraction ::= "λ" IDENT ":" type "." term
//! tyabs       ::= "Λ" IDENT ("<:" type)? "." term                    (o corpo vai o mais à direita possível)
//! conditional ::= "if" term "then" term "else" term
//! pack        ::= "{" "*" type "," term "}" "as" type            (o tipo vai o mais à direita possível)
//! unpack      ::= "let" "{" IDENT "," IDENT "}" "=" term "in" term
//! type        ::= ("∀" | "∃") IDENT ("<:" type)? "." type | atype ("->" type)?
//! atype       ::= IDENT | "(" type ")"           (`List T` é o tipo das listas)
//! ```
//!
//! Um identificador de tipo é uma variável de tipo, exceto `Bool` e `Top`.

use crate::backbone::syntax::frontend::{delimited, parse_complete};
use crate::backbone::Parser;

use super::kinds::Kind;
use super::terms::Term;
use super::token::{SfToken, SfTokenType};
use super::types::Type;
use crate::languages::lambda::typed_syntax::{self as syntax, Grammar, LamToken};

pub type TokenStream<'a> = syntax::TokenStream<'a>;
pub type ParseError = syntax::ParseError;

use SfTokenType as T;

/// Os tokens que começam um átomo, e portanto continuam uma aplicação.
pub(super) const APPLICATION_STARTS: &[SfTokenType] =
    &[
    T::Identifier,
    T::LParen,
    T::Lambda,
    T::BigLambda,
    T::True,
    T::False,
    T::If,
    T::LBrace,
    T::Let,
];

/// A gramática dos termos é a compartilhada ([`syntax`]); aqui o que ela constrói,
/// mais `ΛX. t` e `t [T]`.
pub(super) struct Build;

impl Grammar for Build {
    type Out = Term;
    type Ty = Type;
    const STARTS: &'static [SfTokenType] = APPLICATION_STARTS;

    fn parse_type(stream: &mut TokenStream<'_>) -> Result<Type, ParseError> {
        SfParser::parse_type(stream)
    }
    fn variable(token: LamToken) -> Term {
        Term::variable(token.lexeme)
    }
    fn boolean(token: LamToken) -> Term {
        Term::boolean(token.kind == T::True)
    }
    fn if_then_else(_: usize, condition: Term, then_branch: Term, else_branch: Term) -> Term {
        Term::if_then_else(condition, then_branch, else_branch)
    }
    fn lambda(_: usize, param: LamToken, ty: Type, body: Term) -> Term {
        Term::lambda(param.lexeme, ty, body)
    }
    fn apply(func: Term, arg: Term) -> Term {
        Term::app(func, arg)
    }
    fn group(_: usize, inner: Term, _: usize) -> Term {
        inner
    }

    fn at_named_atom(stream: &mut TokenStream<'_>) -> bool {
        SfParser::at_list_operation(stream).is_some()
    }
    fn at_extra_atom(stream: &mut TokenStream<'_>) -> bool {
        stream.at_any(&[T::BigLambda, T::LBrace, T::Let])
    }
    fn extra_atom(stream: &mut TokenStream<'_>) -> Result<Term, ParseError> {
        if let Some(operation) = SfParser::at_list_operation(stream) {
            let elem = SfParser::parse_list_head(stream)?;
            let mut operand = || syntax::atom::<Self>(stream);
            return Ok(match operation {
                "nil" => Term::nil(elem),
                "cons" => {
                    let head = operand()?;
                    Term::cons(elem, head, operand()?)
                }
                "isnil" => Term::isnil(elem, operand()?),
                "head" => Term::head(elem, operand()?),
                _ => Term::tail(elem, operand()?),
            });
        }
        match stream.peek_kind() {
            Some(T::LBrace) => {
                let (witness, body) = SfParser::parse_package(stream, syntax::term::<Self>)?;
                stream.expect(T::As)?;
                let ann = SfParser::parse_type(stream)?;
                return Ok(Term::pack(witness, body, ann));
            }
            Some(T::Let) => {
                let (ty_param, param) = SfParser::parse_unpack_head(stream)?;
                let scrutinee = syntax::term::<Self>(stream)?;
                stream.expect(T::In)?;
                let body = syntax::term::<Self>(stream)?;
                return Ok(Term::unpack(ty_param, param, scrutinee, body));
            }
            _ => {}
        }
        stream.expect(T::BigLambda)?;
        let param = stream.expect(T::Identifier)?;
        let bound = SfParser::parse_bound(stream)?;
        stream.expect(T::Dot)?;
        let body = syntax::term::<Self>(stream)?;
        Ok(match bound {
            Some(bound) => Term::ty_abs_bounded(param.lexeme, bound, body),
            None => Term::ty_abs(param.lexeme, body),
        })
    }

    fn at_postfix(stream: &mut TokenStream<'_>) -> bool {
        stream.peek_kind() == Some(T::LBracket)
    }
    fn postfix(stream: &mut TokenStream<'_>, lhs: Term) -> Result<Term, ParseError> {
        stream.expect(T::LBracket)?;
        let arg = SfParser::parse_type(stream)?;
        stream.expect(T::RBracket)?;
        Ok(Term::ty_app(lhs, arg))
    }
}

pub struct SfParser;

/// As operações de lista: um desses nomes seguido de `[` é a operação, e não uma variável.
pub(super) const LIST_OPERATIONS: [&str; 5] = ["nil", "cons", "isnil", "head", "tail"];

impl SfParser {
    /// O próximo token é `nil`, `cons`, `isnil`, `head` ou `tail` seguido de `[`?
    pub(super) fn at_list_operation(stream: &TokenStream<'_>) -> Option<&'static str> {
        let word = stream.peek().filter(|t| t.kind == T::Identifier)?;
        if stream.peek_nth(1).map(|t| t.kind) != Some(T::LBracket) {
            return None;
        }
        LIST_OPERATIONS.iter().copied().find(|name| *name == word.lexeme)
    }

    /// `op "[" type "]"`: devolve o tipo dos elementos.
    pub(super) fn parse_list_head(stream: &mut TokenStream<'_>) -> Result<Type, ParseError> {
        stream.expect(T::Identifier)?;
        stream.expect(T::LBracket)?;
        let elem = Self::parse_type(stream)?;
        stream.expect(T::RBracket)?;
        Ok(elem)
    }

    /// ("<:" type | "::" kind)?   (o kind `*` é o padrão, o mesmo que não escrever nada)
    pub(super) fn parse_bound(stream: &mut TokenStream<'_>) -> Result<Option<Type>, ParseError> {
        match stream.peek_kind() {
            Some(T::Subtype) => {
                stream.advance()?;
                Ok(Some(Self::parse_type(stream)?))
            }
            Some(T::ColonColon) => {
                stream.advance()?;
                // `::*` é o kind padrão: o mesmo que não escrever nada
                Ok(match Self::parse_kind(stream)? {
                    Kind::Star => None,
                    other => Some(Type::Kind(other)),
                })
            }
            _ => Ok(None),
        }
    }

    /// kind ::= katom ("->" kind)?      katom ::= "*" | "(" kind ")"
    pub(super) fn parse_kind(stream: &mut TokenStream<'_>) -> Result<Kind, ParseError> {
        let from = match stream.peek_kind() {
            Some(T::Star) => {
                stream.advance()?;
                Kind::Star
            }
            Some(T::LParen) => delimited(stream, T::LParen, T::RParen, Self::parse_kind)?,
            _ => return Err(stream.unexpected()),
        };
        if stream.peek_kind() == Some(T::Arrow) {
            stream.advance()?;
            return Ok(Kind::arrow(from, Self::parse_kind(stream)?));
        }
        Ok(from)
    }

    /// "{" "*" type "," term "}"  (a testemunha e o valor de um pacote)
    pub(super) fn parse_package<R>(
        stream: &mut TokenStream<'_>,
        term: fn(&mut TokenStream<'_>) -> Result<R, ParseError>,
    ) -> Result<(Type, R), ParseError> {
        stream.expect(T::LBrace)?;
        stream.expect(T::Star)?;
        let witness = Self::parse_type(stream)?;
        stream.expect(T::Comma)?;
        let body = term(stream)?;
        stream.expect(T::RBrace)?;
        Ok((witness, body))
    }

    /// "let" "{" IDENT "," IDENT "}" "="
    pub(super) fn parse_unpack_head(stream: &mut TokenStream<'_>) -> Result<(String, String), ParseError> {
        stream.expect(T::Let)?;
        stream.expect(T::LBrace)?;
        let ty_param = stream.expect(T::Identifier)?;
        stream.expect(T::Comma)?;
        let param = stream.expect(T::Identifier)?;
        stream.expect(T::RBrace)?;
        stream.expect(T::Equals)?;
        Ok((ty_param.lexeme, param.lexeme))
    }

    /// type ::= ("∀" | "∃") IDENT bound? "." type | "λ" IDENT ("::" kind)? "." type
    ///        | apptype ("->" type)?       apptype ::= atype atype*
    pub(super) fn parse_type(stream: &mut TokenStream<'_>) -> Result<Type, ParseError> {
        if let Some(quantifier @ (T::Forall | T::Exists)) = stream.peek_kind() {
            stream.advance()?;
            let param = stream.expect(T::Identifier)?;
            let bound = Self::parse_bound(stream)?.unwrap_or(Type::Top);
            stream.expect(T::Dot)?;
            let body = Self::parse_type(stream)?;
            return Ok(if quantifier == T::Forall {
                Type::forall_bounded(param.lexeme, bound, body)
            } else {
                Type::exists_bounded(param.lexeme, bound, body)
            });
        }
        if stream.peek_kind() == Some(T::Lambda) {
            // um operador de tipo (Fω)
            stream.advance()?;
            let param = stream.expect(T::Identifier)?;
            let bound = Self::parse_bound(stream)?.unwrap_or(Type::Top);
            stream.expect(T::Dot)?;
            let body = Self::parse_type(stream)?;
            return Ok(Type::Lam(param.lexeme, Box::new(bound), Box::new(body)));
        }
        let mut from = Self::parse_atomic_type(stream)?;
        // a aplicação de operadores (`F Bool`) associa à esquerda
        while stream.at_any(&[T::Identifier, T::LParen]) {
            let argument = Self::parse_atomic_type(stream)?;
            // `List T` é o tipo das listas; `List` sozinho é só um nome
            from = match &from {
                Type::Var(name) if name == "List" => Type::list(argument),
                _ => Type::app(from, argument),
            };
        }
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
        parse_complete(input, syntax::term::<Build>)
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
    fn packages_and_unpacking() {
        let ex = Type::exists("X", Type::named("X"));
        assert_eq!(
            parse_str("{*Bool, true} as ∃X. X").unwrap(),
            Term::pack(Type::Bool, Term::boolean(true), ex.clone())
        );
        assert_eq!(
            parse_str("let {X, x} = p in x").unwrap(),
            Term::unpack("X", "x", var("p"), var("x"))
        );
        // o tipo do pacote e o corpo do `let` vão o mais à direita possível
        assert_eq!(
            parse_str("λp:∃X. X. let {X, x} = p in λy:Bool. y").unwrap(),
            Term::lambda(
                "p",
                ex,
                Term::unpack("X", "x", var("p"), Term::lambda("y", Type::Bool, var("y")))
            )
        );
        // um pacote aplicado ou instanciado precisa de parênteses
        assert_eq!(
            parse_str("({*Bool, f} as ∃X. X->X) [Bool]").unwrap(),
            Term::ty_app(
                Term::pack(
                    Type::Bool,
                    var("f"),
                    Type::exists("X", Type::arrow(Type::named("X"), Type::named("X")))
                ),
                Type::Bool
            )
        );
    }

    #[test]
    fn existential_types_nest_and_bound() {
        assert_eq!(
            parse_str("λx:∃X<:Bool. X->Bool. x").unwrap(),
            Term::lambda(
                "x",
                Type::exists_bounded("X", Type::Bool, Type::arrow(Type::named("X"), Type::Bool)),
                var("x")
            )
        );
        assert_eq!(parse_str("λx:∃X<:Top. X. x").unwrap(), parse_str("λx:∃X. X. x").unwrap());
        assert_eq!(parse_str("λx:exists X. X. x").unwrap(), parse_str("λx:∃X. X. x").unwrap());
    }

    #[test]
    fn errors() {
        assert!(parse_str("{Bool, true} as ∃X. X").is_err());
        assert!(parse_str("{*Bool true} as ∃X. X").is_err());
        assert!(parse_str("{*Bool, true}").is_err());
        assert!(parse_str("let {X} = p in x").is_err());
        assert!(parse_str("let {X, x} p in x").is_err());
        assert!(parse_str("let {X, x} = p x").is_err());
        assert!(parse_str("λx:∃. x").is_err());
        assert!(parse_str("ΛX<:. x").is_err());
        assert!(parse_str("λx:∀X<:Bool X. x").is_err());
        assert!(parse_str("f [").is_err());
        assert!(parse_str("f []").is_err());
        assert!(parse_str("ΛX x").is_err());
        assert!(parse_str("λx:∀. x").is_err());
    }
}
