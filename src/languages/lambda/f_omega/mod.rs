//! Fω (TAPL, cap. 29): System F com operadores de tipo.
//!
//! Como [`f_sub`](super::f_sub), não há termos, léxico, parser nem semântica operacional
//! novos: os kinds não afetam a execução, então `f-omega` reaproveita os de
//! [`system_f`](super::system_f) e traz só a sua *disciplina de tipos*
//! ([`Omega`](super::system_f::omega::Omega)): kinding e igualdade módulo β.

pub mod language;

pub use language::FOmega;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::runtime::language::{law_violations, Language};
    use crate::backbone::semantics::{run, BigStep, Typing};
    use crate::backbone::ToLatex;
    use crate::features::poly::PolyType;
    use crate::languages::lambda::system_f::big_step::SystemFBigStep;
    use crate::languages::lambda::system_f::kinds::Kind;
    use crate::languages::lambda::system_f::omega::{KindError, Omega};
    use crate::languages::lambda::system_f::small_step::SystemFSmallStep;
    use crate::languages::lambda::system_f::typing::{FOmegaTyping, FSubTyping, SystemFTyping, TypeError};
    use crate::languages::lambda::system_f::{Term, Type};

    fn parse(source: &str) -> Term {
        FOmega::parse(source).unwrap_or_else(|e| panic!("{source}: {e}"))
    }

    fn ty(source: &str) -> Result<Type, TypeError> {
        FOmegaTyping::type_of(&parse(source))
    }

    /// `Pair A B = ∀R. (A -> B -> R) -> R`, o par de Church, como operador de tipo.
    const PAIR: &str = "(λA::*. λB::*. ∀R. (A->B->R)->R)";

    const WELL_TYPED: &[&str] = &[
        "ΛX. λx:X. x",
        "ΛX::*. λx:X. x",
        "λf:(λX::*. X->X) Bool. f true",
        "ΛF::*->*. λx:F Bool. x",
        "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)",
        "(ΛF::*->*. λx:F Bool. x) [λX::*. X] true",
        "ΛF::(*->*)->*. ΛG::*->*. λx:F G. x",
        "(λid:∀F::*->*. ∀X. F X->F X. id [λY::*. Y] [Bool] true) (ΛF::*->*. ΛX. λx:F X. x)",
        "let {F, x} = ({*λX::*. X->X, λb:Bool. b} as ∃F::*->*. F Bool) in true",
        "(ΛR. λk:Bool->Bool->R. k true false) [Bool] (λa:Bool. λb:Bool. a)",
    ];

    const ILL_KINDED: &[&str] = &[
        "(ΛF::*->*. λx:F Bool. x) [Bool]",
        "λx:(λX::*. X). x",
        "ΛX. λx:X Bool. x",
        "λx:Bool Bool. x",
        "ΛF::*->*. λx:F. x",
        "ΛF::*->*. λx:F F. x",
        "λx:Y. x",
    ];

    #[test]
    fn well_kinded_programs_are_typed() {
        for source in WELL_TYPED {
            let t = parse(source);
            assert!(FOmegaTyping::type_of(&t).is_ok(), "{source}: {:?}", FOmegaTyping::type_of(&t));
        }
    }

    #[test]
    fn ill_kinded_programs_are_rejected() {
        for source in ILL_KINDED {
            assert!(ty(source).is_err(), "{source}");
        }
        assert!(matches!(
            ty("λx:(λX::*. X). x"),
            Err(TypeError::IllKinded { error: KindError::Mismatch { found, .. } }) if found == Kind::arrow(Kind::Star, Kind::Star)
        ));
        assert!(matches!(
            ty("ΛX. λx:X Bool. x"),
            Err(TypeError::IllKinded { error: KindError::NotAnOperator { .. } })
        ));
        assert!(matches!(
            ty("(ΛF::*->*. λx:F Bool. x) [Bool]"),
            Err(TypeError::BoundViolation { .. })
        ));
        assert_eq!(
            ty("(ΛF::*->*. λx:F Bool. x) [Bool]").unwrap_err().to_string(),
            "type argument `Bool` does not have kind `*->*`"
        );
        assert_eq!(
            FOmegaTyping::error_path(&parse("(ΛF::*->*. λx:F Bool. x) [Bool]")),
            Some(vec![])
        );
    }

    #[test]
    fn a_type_operator_is_applied_by_beta() {
        // `(λX. X->X) Bool` é `Bool->Bool`: a função é aplicável a `true`
        let t = ty("λf:(λX::*. X->X) Bool. f true").unwrap();
        assert!(t.alpha_eq(&Type::arrow(
            Type::app(Type::lam("X", Kind::Star, Type::arrow(Type::named("X"), Type::named("X"))), Type::Bool),
            Type::Bool
        )));
        let value = SystemFBigStep::value_of(&parse("(λf:(λX::*. X->X) Bool. f true) (λb:Bool. b)")).unwrap();
        assert_eq!(value, parse("true"));
        // tipos de argumento equivalentes módulo β
        assert!(ty("(λf:(λX::*. X->X) Bool. f) (λb:Bool. b)").is_ok());
        assert!(ty("(λf:Bool->Bool. f) ((λg:(λX::*. X) Bool->Bool. g) (λb:Bool. b))").is_ok());
        assert!(ty("(λf:Bool->Bool. f) ((λg:(λX::*. X->X) (Bool->Bool). g) (λb:Bool. b))").is_err());
    }

    #[test]
    fn church_pairs_as_a_type_operator() {
        // fst : Pair Bool Bool -> Bool
        let fst = format!("λp:{PAIR} Bool Bool. p [Bool] (λa:Bool. λb:Bool. a)");
        assert_eq!(Omega::normalize(&ty(&fst).unwrap()).to_string(), "(∀R. (Bool->Bool->R)->R)->Bool");
        let program = format!("({fst}) (ΛR. λk:Bool->Bool->R. k false true)");
        assert!(ty(&program).unwrap().alpha_eq(&Type::Bool));
        assert_eq!(SystemFBigStep::value_of(&parse(&program)).unwrap(), parse("false"));
    }

    #[test]
    fn evaluation_preserves_types_up_to_beta() {
        for source in [
            "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)",
            "(ΛF::*->*. λx:F Bool. x) [λX::*. X] true",
            "(ΛR. λk:Bool->Bool->R. k true false) [Bool] (λa:Bool. λb:Bool. a)",
        ] {
            let term = parse(source);
            let before = FOmegaTyping::type_of(&term).unwrap();
            let after = FOmegaTyping::type_of(&run::<SystemFSmallStep>(term).final_state).unwrap();
            assert!(Omega::equivalent(&before, &after), "{source}: {before} vs {after}");
        }
    }

    #[test]
    fn fomega_has_no_top_and_no_subtype_bounds() {
        assert!(matches!(ty("ΛX<:Bool. λx:X. x"), Err(TypeError::OutsideTheLanguage { .. })));
        assert!(matches!(ty("λx:Top. x"), Err(TypeError::OutsideTheLanguage { .. })));
        // …e System F e F<: não têm operadores nem kinds
        for source in ["λf:(λX::*. X) Bool. f", "ΛF::*->*. λx:F Bool. x"] {
            let t = parse(source);
            assert!(matches!(SystemFTyping::type_of(&t), Err(TypeError::OutsideTheLanguage { .. })), "{source}");
            assert!(matches!(FSubTyping::type_of(&t), Err(TypeError::OutsideTheLanguage { .. })), "{source}");
        }
    }

    #[test]
    fn kinds_and_operators_parse() {
        assert_eq!(parse("ΛF::*->*->*. λx:F Bool Bool. x").to_string(), "ΛF::*->*->*. λx:F Bool Bool. x");
        assert_eq!(
            parse("ΛF::(*->*)->*. ΛG::*->*. λx:F G. x").to_string(),
            "ΛF::(*->*)->*. ΛG::*->*. λx:F G. x"
        );
        // `::*` é o kind padrão: o mesmo que não escrever
        assert_eq!(parse("ΛX::*. λx:X. x"), parse("ΛX. λx:X. x"));
        // a aplicação associa à esquerda e vale mais que a seta
        assert_eq!(parse("λx:F A->G B. x"), parse("λx:(F A)->(G B). x"));
        assert_eq!(parse("λx:F A B. x"), parse("λx:((F A) B). x"));
        for bad in ["ΛF::. x", "ΛF::*->. x", "ΛF::(*. x", "λx:(λX::. X). x"] {
            assert!(FOmega::parse(bad).is_err(), "{bad}");
        }
    }

    #[test]
    fn printing_round_trips_and_the_laws_hold() {
        for source in WELL_TYPED.iter().chain(ILL_KINDED) {
            let term = parse(source);
            let again = FOmega::parse(&term.to_string()).unwrap_or_else(|e| panic!("{term}: {e}"));
            assert_eq!(again, term, "{source}");
            let violated = law_violations::<FOmega>(&term);
            assert!(violated.is_empty(), "{source}: {violated:?}");
        }
    }

    #[test]
    fn latex() {
        assert_eq!(
            parse("ΛF::*->*. λx:F Bool. x").to_latex(),
            r"\Lambda F{::}\star \Rightarrow \star.\, \lambda x{:}F\ \mathsf{Bool}.\, x"
        );
    }

    #[test]
    fn highlights_a_kind_as_punctuation_and_a_type_as_a_type() {
        use crate::backbone::render::outline::TokenClass as C;
        let source = "ΛF::*->*. λx:F Bool. x";
        let highlights = FOmega::highlights(source).expect("highlights");
        let text = |h: &crate::backbone::render::outline::Highlight| {
            source.chars().skip(h.span.start).take(h.span.end - h.span.start).collect::<String>()
        };
        let class_of = |lexeme: &str, nth: usize| {
            highlights.iter().filter(|h| text(h) == lexeme).nth(nth).map(|h| h.class)
        };
        assert_eq!(class_of("F", 0), Some(C::Param));
        assert_eq!(class_of("*", 0), Some(C::Punct));
        assert_eq!(class_of("F", 1), Some(C::Type));
        assert_eq!(class_of("Bool", 0), Some(C::Type));
        // a variável do corpo continua sendo variável
        assert_eq!(class_of("x", 1), Some(C::Variable));
    }
}
