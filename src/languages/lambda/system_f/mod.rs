//! System F (TAPL, cap. 23): o cálculo λ simplesmente tipado com booleanos e
//! polimorfismo universal. Uma linguagem nova da família `lambda`, composta dos
//! fragmentos `Bools`, `Lambda` e `Polymorphism`, com o seu próprio tipo `Type`.

pub mod token;
pub mod lexer;
pub mod types;
pub mod bounds;
pub mod terms;
pub mod parser;
pub mod spans;
pub mod typing;
pub mod small_step;
pub mod big_step;
pub mod language;

pub use language::{SyntaxError, SystemF};
pub use terms::Term;
pub use types::Type;

#[cfg(test)]
pub(crate) mod testing {
    use super::lexer::SfLexer;
    use super::parser::SfParser;
    use super::terms::Term;
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::{Lexer, Parser, Scanner};

    pub fn parse(source: &str) -> Term {
        let lines = LineScanner::scan(source).expect("scan");
        let tokens = SfLexer::analyze(&lines).expect("lex");
        SfParser::parse(&tokens).expect("parse")
    }

    pub const WELL_TYPED: &[&str] = &[
        "true",
        "λx:Bool. x",
        "ΛX. λx:X. x",
        "(ΛX. λx:X. x) [Bool]",
        "(ΛX. λx:X. x) [Bool] true",
        "(ΛX. λx:X. x) [Bool->Bool] (λb:Bool. if b then false else true) true",
        "ΛX. λt:X. λf:X. t",
        "(ΛX. λt:X. λf:X. t) [Bool] true false",
        "λf:∀X. X->X. f [Bool] true",
        "(λf:∀X. X->X. f [Bool] true) (ΛX. λx:X. x)",
        "(λf:∀X. X->X. if f [Bool] true then (f [Bool->Bool] (λb:Bool. b)) true else false) (ΛX. λx:X. x)",
        "(ΛA. ΛB. λx:A. λy:B. x) [Bool] [Bool->Bool] true (λb:Bool. b)",
        "ΛX. (λx:X->X. x) (λy:X. y)",
        "ΛX. ΛY. λx:X. λy:Y. x",
        "(ΛX. ΛY. λx:X. λy:Y. x) [Bool] [Bool] true false",
        "(λx:Bool. ΛX. λy:X. x) true",
    ];

    pub const OTHERS: &[&str] = &[
        "true [Bool]",
        "x [Bool]",
        "x",
        "(λx:Bool. x) [Bool]",
        "λx:X. x",
        "(ΛX. λx:X. x) [Y]",
        "(ΛX. λx:X. x) [Bool] (λb:Bool. b)",
        "if (ΛX. x) then true else false",
        "(ΛX. ΛY. λx:X. λy:Y. x) [Bool] [Y]",
    ];

    pub fn all() -> Vec<Term> {
        WELL_TYPED.iter().chain(OTHERS).map(|s| parse(s)).collect()
    }
}

#[cfg(test)]
mod laws {
    use super::testing::{all, parse, WELL_TYPED};
    use super::*;
    use crate::backbone::runtime::language::{law_violations, Language};
    use crate::backbone::semantics::{run, Typing};
    use crate::backbone::ToLatex;
    use crate::features::term::FamilyTerm;
    use typing::SystemFTyping;

    #[test]
    fn the_examples_all_parse() {
        for example in SystemF::examples() {
            for statement in example.source.split(";;") {
                let term = statement.split_once(" = ").map_or(statement, |(_, rhs)| rhs);
                assert!(SystemF::parse(term.trim()).is_ok(), "{}: {statement}", example.title);
            }
        }
    }

    #[test]
    fn the_well_typed_samples_are_well_typed() {
        for source in WELL_TYPED {
            assert!(SystemFTyping::is_well_typed(&parse(source)), "{source}");
        }
    }

    /// Preservação, aplicada até o fim: o valor tem o tipo do termo (módulo α).
    #[test]
    fn evaluation_preserves_the_type() {
        use crate::features::poly::PolyType;
        for source in WELL_TYPED {
            let term = parse(source);
            let before = SystemFTyping::type_of(&term).unwrap();
            let trace = run::<small_step::SystemFSmallStep>(term);
            assert!(trace.is_final(), "{source}");
            let after = SystemFTyping::type_of(&trace.final_state).unwrap();
            assert!(PolyType::alpha_eq(&before, &after), "{source}: {before} vs {after}");
        }
    }

    /// Formas canônicas: um valor fechado de tipo `∀X. T` é uma abstração de tipo.
    #[test]
    fn canonical_forms() {
        use crate::features::poly::{Poly, PolyType};
        for source in WELL_TYPED {
            let term = parse(source);
            if !FamilyTerm::is_value(&term) {
                continue;
            }
            let ty = SystemFTyping::type_of(&term).unwrap();
            if ty.as_forall().is_some() {
                assert!(matches!(term, Term::Poly(Poly::TyAbs { .. })), "{source}");
            }
        }
    }

    #[test]
    fn every_law_holds_on_every_sample() {
        for t in all() {
            let violated = law_violations::<SystemF>(&t);
            assert!(violated.is_empty(), "{t}: {violated:?}");
        }
    }

    /// O que se imprime se lê de volta no mesmo termo.
    #[test]
    fn printing_round_trips() {
        for t in all() {
            let again = SystemF::parse(&t.to_string()).unwrap_or_else(|e| panic!("{t}: {e}"));
            assert_eq!(again, t, "{t}");
        }
    }

    #[test]
    fn latex() {
        assert_eq!(parse("ΛX. λx:X. x").to_latex(), r"\Lambda X.\, \lambda x{:}X.\, x");
        assert_eq!(parse("f [Bool->Bool]").to_latex(), r"f\ [\mathsf{Bool} \to \mathsf{Bool}]");
    }

    /// `[X ↦ T] t` respeita sombra e captura.
    #[test]
    fn type_substitution_in_terms() {
        let t = parse("λx:X. ΛX. λy:X. x");
        // o X de fora é trocado, o de dentro (ligado pela ΛX) não
        assert_eq!(t.substitute_type("X", &Type::Bool).to_string(), "λx:Bool. ΛX. λy:X. x");
        // [X ↦ Y] sob `ΛY` renomeia o binder
        let t = parse("ΛY. λx:X. λy:Y. x");
        assert_eq!(t.substitute_type("X", &Type::named("Y")).to_string(), "ΛY1. λx:Y. λy:Y1. x");
    }
}
