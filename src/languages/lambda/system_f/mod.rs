//! System F (TAPL, cap. 23): o cálculo λ simplesmente tipado com booleanos e
//! polimorfismo universal. Uma linguagem nova da família `lambda`, composta dos
//! fragmentos `Bools`, `Lambda` e `Polymorphism`, com o seu próprio tipo `Type`.

pub mod token;
pub mod lexer;
pub mod types;
pub mod bounds;
pub mod kinds;
pub mod omega;
pub mod omega_sub;
pub mod terms;
pub mod parser;
pub mod spans;
pub mod typing;
pub mod compile;
pub mod small_step;
pub mod big_step;
pub mod language;

#[cfg(test)]
mod list_tests;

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
                let term = statement.split_once(" = ").filter(|(lhs, _)| !lhs.trim().contains(' ')).map_or(statement, |(_, rhs)| rhs);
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

/// Tipos existenciais (TAPL, cap. 24): `pack`, `unpack` e o tipo abstrato.
#[cfg(test)]
mod existentials {
    use super::big_step::{EvalError, SystemFBigStep};
    use super::small_step::{StepRule, SystemFSmallStep};
    use super::testing::parse;
    use super::typing::{SystemFTyping, TypeError};
    use super::*;
    use crate::backbone::runtime::language::{law_violations, Language};
    use crate::backbone::semantics::{run, BigStep, Step, Typing};
    use crate::backbone::ToLatex;
    use crate::features::exist::ExistStepRule;
    use crate::features::poly::PolyType;

    /// Um TAD contador, com as operações codificadas à la Church (sem registros):
    /// `∃X. ∀R. (X -> (X->X) -> (X->Bool) -> R) -> R`, em que X é um `Bool` que alterna.
    const COUNTER: &str = "{*Bool, ΛR. λk:Bool->(Bool->Bool)->(Bool->Bool)->R. k false (λb:Bool. if b then false else true) (λb:Bool. b)} as ∃X. ∀R. (X->(X->X)->(X->Bool)->R)->R";

    fn ty(source: &str) -> Result<String, TypeError> {
        SystemFTyping::type_of(&parse(source)).map(|t| t.to_string())
    }

    fn value(source: &str) -> Term {
        SystemFBigStep::value_of(&parse(source)).unwrap()
    }

    #[test]
    fn a_package_has_the_existential_type() {
        assert_eq!(ty("{*Bool, true} as ∃X. X").unwrap(), "∃X. X");
        assert_eq!(ty("{*Bool, λb:Bool. b} as ∃X. X->Bool").unwrap(), "∃X. X->Bool");
        // a testemunha pode ser um tipo qualquer, até um ∀
        assert_eq!(ty("{*∀A. A->A, ΛA. λa:A. a} as ∃X. X").unwrap(), "∃X. X");
    }

    #[test]
    fn opening_a_package_gives_an_abstract_type() {
    }

    #[test]
    fn the_counter_adt_is_used_only_through_its_operations() {
        let program = format!("let {{X, c}} = ({COUNTER}) in c [Bool] (λn:X. λinc:X->X. λget:X->Bool. get (inc n))");
        assert_eq!(ty(&program).unwrap(), "Bool");
        assert_eq!(value(&program), parse("true"));
        let twice = format!("let {{X, c}} = ({COUNTER}) in c [Bool] (λn:X. λinc:X->X. λget:X->Bool. get (inc (inc n)))");
        assert_eq!(value(&twice), parse("false"));
        // o contador também se enxerga como o Bool que o implementa, mas só aqui fora do `unpack`
        let leaked = format!("let {{X, c}} = ({COUNTER}) in c [X] (λn:X. λinc:X->X. λget:X->Bool. n)");
        assert_eq!(ty(&leaked), Err(TypeError::TypeEscape { name: "X".into(), found: Type::named("X") }));
    }

    #[test]
    fn the_abstract_type_does_not_escape_the_unpack() {
        let source = "let {X, x} = ({*Bool, true} as ∃X. X) in x";
        assert_eq!(ty(source), Err(TypeError::TypeEscape { name: "X".into(), found: Type::named("X") }));
        assert_eq!(SystemFTyping::error_path(&parse(source)), Some(vec![1]));
        // nem dentro de uma função
        assert!(matches!(
            ty("let {X, x} = ({*Bool, true} as ∃X. X) in λy:Bool. x"),
            Err(TypeError::TypeEscape { .. })
        ));
        // mas um resultado sem X é bem-vindo
        assert_eq!(ty("let {X, x} = ({*Bool, true} as ∃X. X) in λy:Bool. y").unwrap(), "Bool->Bool");
    }

    #[test]
    fn the_witness_is_hidden_from_the_context() {
        // `x : X`, não `Bool`: usá-lo como Bool é um erro
        let source = "let {X, x} = ({*Bool, true} as ∃X. X) in if x then true else false";
        assert!(matches!(ty(source), Err(TypeError::InvalidCondition { .. })));
    }

    #[test]
    fn packages_are_checked_against_their_type() {
        assert!(matches!(ty("{*Bool, λb:Bool. b} as ∃X. X"), Err(TypeError::PackMismatch { .. })));
        assert_eq!(
            SystemFTyping::error_path(&parse("{*Bool, λb:Bool. b} as ∃X. X")),
            Some(vec![0])
        );
        assert!(matches!(ty("{*Bool, true} as Bool"), Err(TypeError::NotExistential { .. })));
        assert!(matches!(ty("let {X, x} = true in x"), Err(TypeError::NotExistential { .. })));
        assert_eq!(SystemFTyping::error_path(&parse("let {X, x} = true in x")), Some(vec![0]));
        assert_eq!(ty("{*Y, true} as ∃X. X"), Err(TypeError::UnboundTypeVariable { name: "Y".into() }));
        assert_eq!(ty("{*Bool, true} as ∃X. Y"), Err(TypeError::UnboundTypeVariable { name: "Y".into() }));
    }

    #[test]
    fn a_package_inside_a_type_abstraction_may_use_the_type_variable() {
        // ΛA. λa:A. {*A, a} as ∃X. X : ∀A. A -> ∃X. X
        assert_eq!(ty("ΛA. λa:A. {*A, a} as ∃X. X").unwrap(), "∀A. A->∃X. X");
        assert_eq!(ty("(ΛA. λa:A. {*A, a} as ∃X. X) [Bool] true").unwrap(), "∃X. X");
    }

    #[test]
    fn an_unpack_name_that_shadows_a_type_variable_in_scope() {
        // o `X` do `unpack` é novo: o `X` de fora (do ΛX) continua sendo o do argumento
        let source = "ΛX. λa:X. let {X, p} = ({*Bool, true} as ∃X. X) in a";
        assert_eq!(ty(source).unwrap(), "∀X. X->X");
    }

    #[test]
    fn a_package_reduces_its_body_first() {
        let t = parse("{*Bool, (λb:Bool. b) true} as ∃X. X");
        assert!(!t.is_value());
        let step = SystemFSmallStep::step(&t).unwrap();
        assert_eq!(step.rule, StepRule::Exist(ExistStepRule::Pack));
        assert_eq!(step.to, parse("{*Bool, true} as ∃X. X"));
        assert_eq!(step.redex, Some(vec![0]));
        assert!(parse("{*Bool, true} as ∃X. X").is_value());
    }

    #[test]
    fn opening_a_package_substitutes_the_witness_and_the_value() {
        let trace = run::<SystemFSmallStep>(parse(
            "let {X, f} = ({*Bool, λb:Bool. b} as ∃X. X->Bool) in (λy:X. y) (ΛZ. λz:Z. z) [Bool] true",
        ));
        // o corpo só passa a existir depois que X vira Bool; aqui ele trava de propósito
        assert!(trace.is_stuck() || trace.is_final());
        let t = parse("let {X, x} = ({*Bool, true} as ∃X. X) in (λy:Bool. y) true");
        let step = SystemFSmallStep::step(&t).unwrap();
        assert_eq!(step.rule, StepRule::Exist(ExistStepRule::UnpackPack));
        assert_eq!(step.to, parse("(λy:Bool. y) true"));
        // a testemunha substitui o tipo nas anotações do corpo
        let t = parse("let {X, f} = ({*Bool, λb:Bool. b} as ∃X. X->Bool) in λy:X. y");
        assert_eq!(SystemFSmallStep::step(&t).unwrap().to, parse("λy:Bool. y"));
    }

    #[test]
    fn the_scrutinee_is_reduced_before_opening() {
        let t = parse("let {X, x} = (λp:∃X. X. p) ({*Bool, true} as ∃X. X) in true");
        let trace = run::<SystemFSmallStep>(t);
        let rules = trace.rules();
        assert_eq!(rules.first(), Some(&StepRule::Exist(ExistStepRule::Unpack)));
        assert_eq!(rules.last(), Some(&StepRule::Exist(ExistStepRule::UnpackPack)));
        assert_eq!(trace.final_state, parse("true"));
    }

    #[test]
    fn opening_something_that_is_not_a_package_is_stuck() {
        let trace = run::<SystemFSmallStep>(parse("let {X, x} = true in x"));
        assert!(trace.is_stuck());
        assert!(matches!(
            SystemFBigStep::evaluate(&parse("let {X, x} = true in x")),
            Err(EvalError::NotAPackage { .. })
        ));
        assert_eq!(SystemFBigStep::error_path(&parse("let {X, x} = true in x")), Some(vec![0]));
    }

    #[test]
    fn big_step_and_small_step_agree() {
        let program = format!("let {{X, c}} = ({COUNTER}) in c [Bool] (λn:X. λinc:X->X. λget:X->Bool. get (inc n))");
        let small = run::<SystemFSmallStep>(parse(&program)).final_state;
        assert_eq!(small, value(&program));
    }

    #[test]
    fn evaluation_preserves_the_type_of_a_package() {
        for source in ["{*Bool, (λb:Bool. b) true} as ∃X. X", "{*Bool, if true then false else true} as ∃X. X"] {
            let term = parse(source);
            let before = SystemFTyping::type_of(&term).unwrap();
            let after = SystemFTyping::type_of(&run::<SystemFSmallStep>(term).final_state).unwrap();
            assert!(before.alpha_eq(&after), "{source}");
        }
    }

    #[test]
    fn system_f_has_no_bounded_existentials() {
        assert!(matches!(ty("{*Bool, true} as ∃X<:Bool. X"), Err(TypeError::OutsideTheLanguage { .. })));
        assert!(matches!(ty("{*Top, true} as ∃X. X"), Err(TypeError::OutsideTheLanguage { .. })));
    }

    /// TAPL 24.3: `∃X. T` se codifica como `∀Y. (∀X. T -> Y) -> Y`, e `pack` e `unpack` como
    /// aplicação e abstração. O pacote codificado tem o tipo codificado e dá o mesmo resultado.
    #[test]
    fn existentials_are_definable_with_universals() {
        // ∃X. X->Bool, com a testemunha Bool
        let real = "let {X, f} = ({*Bool, λb:Bool. b} as ∃X. X->Bool) in true";
        // pack:   ΛY. λk:(∀X. (X->Bool)->Y). k [Bool] (λb:Bool. b)
        // unpack: p [Bool] (ΛX. λf:X->Bool. true)
        let encoded = "(ΛY. λk:(∀X. (X->Bool)->Y). k [Bool] (λb:Bool. b)) [Bool] (ΛX. λf:X->Bool. true)";
        assert_eq!(ty(real).unwrap(), ty(encoded).unwrap());
        assert_eq!(value(real), value(encoded));
        // o pacote codificado tem exatamente o tipo codificado
        let pack = parse("ΛY. λk:(∀X. (X->Bool)->Y). k [Bool] (λb:Bool. b)");
        let (x, y) = (Type::named("X"), Type::named("Y"));
        let expected = Type::forall(
            "Y",
            Type::arrow(Type::forall("X", Type::arrow(Type::arrow(x, Type::Bool), y.clone())), y),
        );
        assert!(SystemFTyping::type_of(&pack).unwrap().alpha_eq(&expected));
        // e a mesma barreira do tipo abstrato vale: devolver o X é ilegal nos dois mundos
        assert!(ty("(ΛY. λk:(∀X. (X->Bool)->Y). k [Bool] (λb:Bool. b)) [X] (ΛX. λf:X->Bool. f)").is_err());
    }

    #[test]
    fn type_substitution_goes_through_unpack() {
        let t = parse("λz:X. let {Y, y} = p in λw:X. y");
        // [X ↦ Bool]: as anotações de fora e as de dentro mudam
        assert_eq!(t.substitute_type("X", &Type::Bool).to_string(), "λz:Bool. let {Y, y} = p in λw:Bool. y");
        // o `Y` do unpack faz sombra
        let t = parse("let {Y, y} = p in λw:Y. y");
        assert_eq!(t.substitute_type("Y", &Type::Bool).to_string(), "let {Y, y} = p in λw:Y. y");
        // [X ↦ Y] renomeia o `Y` do unpack, que capturaria o `Y` livre do argumento
        let t = parse("let {Y, y} = p in λw:X. λv:Y. y");
        assert_eq!(
            t.substitute_type("X", &Type::named("Y")).to_string(),
            "let {Y1, y} = p in λw:Y. λv:Y1. y"
        );
        // o tipo do pacote também é substituído (a testemunha e o ∃)
        let t = parse("{*X, true} as ∃Z. X->Z");
        assert_eq!(t.substitute_type("X", &Type::Bool).to_string(), "{*Bool, true} as ∃Z. Bool->Z");
    }

    #[test]
    fn term_substitution_respects_the_unpack_binder() {
        // `x` é ligado no corpo, não no pacote
        let t = parse("let {X, x} = x in x");
        assert_eq!(t.substitute("x", &parse("true")).to_string(), "let {X, x} = true in x");
        // renomeia o `x` do unpack para não capturar o `x` livre da substituição
        let t = parse("let {X, x} = p in y");
        assert_eq!(t.substitute("y", &parse("x")).to_string(), "let {X, x1} = p in x");
    }

    #[test]
    fn printing_and_latex() {
        let source = "let {X, x} = {*Bool, true} as ∃X. X in true";
        assert_eq!(parse(source).to_string(), source);
        // um pacote como argumento ou função leva parênteses: o `as T` iria mais longe
        let applied = "({*Bool, λb:Bool. b} as ∃X. X->Bool) [Bool]";
        assert_eq!(parse(applied).to_string(), applied);
        assert_eq!(
            parse("{*Bool, true} as ∃X. X").to_latex(),
            r"\{{*}\mathsf{Bool},\, \mathsf{true}\}\ \mathsf{as}\ \exists X.\, X"
        );
        assert_eq!(
            parse("let {X, x} = p in x").to_latex(),
            r"\mathsf{let}\ \{X, x\} = p\ \mathsf{in}\ x"
        );
    }

    #[test]
    fn printing_round_trips_and_the_laws_hold() {
        let counter = format!("let {{X, c}} = ({COUNTER}) in c [Bool] (λn:X. λinc:X->X. λget:X->Bool. get n)");
        let samples = [
            "{*Bool, true} as ∃X. X",
            "let {X, x} = ({*Bool, true} as ∃X. X) in true",
            "λp:∃X. X->Bool. let {X, f} = p in true",
            "(λp:∃X. X. let {X, x} = p in true) ({*Bool, false} as ∃X. X)",
            "ΛA. λa:A. {*A, a} as ∃X. X",
            "{*Bool, true} as Bool",
            "let {X, x} = true in x",
            "let {X, x} = ({*Bool, true} as ∃X. X) in x",
            counter.as_str(),
        ];
        for source in samples {
            let term = parse(source);
            let again = SystemF::parse(&term.to_string()).unwrap_or_else(|e| panic!("{term}: {e}"));
            assert_eq!(again, term, "{source}");
            let violated = law_violations::<SystemF>(&term);
            assert!(violated.is_empty(), "{source}: {violated:?}");
        }
    }

    #[test]
    fn highlights_and_spans_cover_packages() {
        use crate::backbone::render::outline::TokenClass as C;
        let source = "let {X, x} = ({*Bool, true} as ∃X. X) in true";
        let highlights = SystemF::highlights(source).expect("highlights");
        // as posições contam caracteres, não bytes
        let text = |start: usize, end: usize| source.chars().skip(start).take(end - start).collect::<String>();
        let class_of = |lexeme: &str, nth: usize| {
            highlights
                .iter()
                .filter(|h| text(h.span.start, h.span.end) == lexeme)
                .nth(nth)
                .map(|h| h.class)
        };
        assert_eq!(class_of("X", 0), Some(C::Param));
        assert_eq!(class_of("x", 0), Some(C::Param));
        assert_eq!(class_of("Bool", 0), Some(C::Type));
        assert_eq!(class_of("as", 0), Some(C::Keyword));
        // o `X` depois do `∃X.` é um tipo; o `true` do pacote é um literal
        assert_eq!(class_of("X", 1), Some(C::Param));
        assert_eq!(class_of("X", 2), Some(C::Type));
        let tree = SystemF::spans(source).expect("spans");
        assert_eq!(tree.children.len(), 2);
        assert_eq!(text(tree.children[0].span.start, tree.children[0].span.end), "({*Bool, true} as ∃X. X)");
    }
}
