//! Lexer de `system-f`: uma tabela para o lexer genérico.
//!
//! Além dos tokens de `stlc`: `Λ` (ou `/\`) abre uma abstração de tipo, `∀` (ou
//! `forall`) um quantificador, `[` `]` cercam o argumento de tipo e `<:` escreve
//! o limite de uma variável de tipo (só F<: o aceita na tipagem). Os existenciais
//! (cap. 24) trazem `∃` (ou `exists`), as chaves, `*`, `,`, `=` e as palavras `let`, `in` e `as`.

use crate::backbone::syntax::frontend::{lex, LexSpec, Words};
use crate::backbone::{Lexer, SourceLine};

use super::token::{SfToken, SfTokenType};

pub use crate::backbone::syntax::frontend::LexError;

use SfTokenType as T;

const SPEC: LexSpec<SfTokenType> = LexSpec {
    keywords: &[
        ("true", T::True),
        ("false", T::False),
        ("if", T::If),
        ("then", T::Then),
        ("else", T::Else),
        ("forall", T::Forall),
        ("exists", T::Exists),
        ("let", T::Let),
        ("in", T::In),
        ("as", T::As),
    ],
    symbols: &[
        ("λ", T::Lambda),
        ("Λ", T::BigLambda),
        ("∀", T::Forall),
        ("∃", T::Exists),
        ("/\\", T::BigLambda),
        ("\\", T::Lambda),
        (".", T::Dot),
        ("<:", T::Subtype),
        ("::", T::ColonColon),
        (":", T::Colon),
        ("->", T::Arrow),
        ("(", T::LParen),
        (")", T::RParen),
        ("[", T::LBracket),
        ("]", T::RBracket),
        ("{", T::LBrace),
        ("}", T::RBrace),
        (",", T::Comma),
        ("*", T::Star),
        ("=", T::Equals),
    ],
    integer: None,
    words: Words::Identifier(T::Identifier),
    ..LexSpec::EMPTY
};

pub struct SfLexer;

impl Lexer for SfLexer {
    type Token = SfToken;
    type Error = LexError;

    fn analyze(input: &[SourceLine]) -> Result<Vec<SfToken>, LexError> {
        lex(&SPEC, input)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::Scanner;

    fn kinds(source: &str) -> Vec<SfTokenType> {
        SfLexer::analyze(&LineScanner::scan(source).unwrap()).unwrap().iter().map(|t| t.kind).collect()
    }

    #[test]
    fn type_abstraction_application_and_quantifier() {
        use SfTokenType::*;
        assert_eq!(kinds("ΛX. f [X]"), vec![BigLambda, Identifier, Dot, Identifier, LBracket, Identifier, RBracket]);
        assert_eq!(kinds("∀X. X"), vec![Forall, Identifier, Dot, Identifier]);
    }

    #[test]
    fn bounds() {
        use SfTokenType::*;
        assert_eq!(kinds("ΛX<:Bool. x"), vec![BigLambda, Identifier, Subtype, Identifier, Dot, Identifier]);
        assert_eq!(kinds("∀X <: Top. X"), vec![Forall, Identifier, Subtype, Identifier, Dot, Identifier]);
    }

    #[test]
    fn ascii_alternatives() {
        assert_eq!(kinds("/\\X. x"), kinds("ΛX. x"));
        assert_eq!(kinds("forall X. X"), kinds("∀X. X"));
        assert_eq!(kinds("\\x:A. x"), kinds("λx:A. x"));
    }

    #[test]
    fn existential_packages() {
        use SfTokenType::*;
        assert_eq!(
            kinds("{*Bool, x} as ∃X. X"),
            vec![LBrace, Star, Identifier, Comma, Identifier, RBrace, As, Exists, Identifier, Dot, Identifier]
        );
        assert_eq!(
            kinds("let {X, x} = p in x"),
            vec![Let, LBrace, Identifier, Comma, Identifier, RBrace, Equals, Identifier, In, Identifier]
        );
        assert_eq!(kinds("exists X. X"), kinds("∃X. X"));
    }

    #[test]
    fn a_big_lambda_is_not_a_lambda() {
        use SfTokenType::*;
        assert_eq!(kinds("λΛ"), vec![Lambda, BigLambda]);
    }
}
