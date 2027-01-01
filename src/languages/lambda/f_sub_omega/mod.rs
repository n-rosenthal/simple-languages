//! F<:ω (TAPL, cap. 31): Fω com subtipagem e quantificação limitada.
//!
//! Como [`f_omega`](super::f_omega) e [`f_sub`](super::f_sub), não há termos, léxico, parser
//! nem semântica operacional novos: `f-sub-omega` reaproveita os de
//! [`system_f`](super::system_f) e traz só a sua *disciplina de tipos*
//! ([`OmegaSub`](super::system_f::omega_sub::OmegaSub)): kinding, equivalência módulo β e
//! subtipagem, com limites de qualquer kind.

pub mod language;

pub use language::FSubOmega;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::runtime::language::{law_violations, Language};
    use crate::backbone::semantics::{run, BigStep, Typing};
    use crate::backbone::ToLatex;
    use crate::features::poly::PolyType;
    use crate::languages::lambda::f_omega::FOmega;
    use crate::languages::lambda::f_sub::FSub;
    use crate::languages::lambda::system_f::big_step::SystemFBigStep;
    use crate::languages::lambda::system_f::omega::{KindError, Omega};
    use crate::languages::lambda::system_f::small_step::SystemFSmallStep;
    use crate::languages::lambda::system_f::typing::{FOmegaTyping, FSubOmegaTyping, FSubTyping, TypeError};
    use crate::languages::lambda::system_f::{Term, Type};

    fn parse(source: &str) -> Term {
        FSubOmega::parse(source).unwrap_or_else(|e| panic!("{source}: {e}"))
    }

    fn ty(source: &str) -> Result<Type, TypeError> {
        FSubOmegaTyping::type_of(&parse(source))
    }

    const OPERATOR: &str = "(λX::*. X->X)";

    const WELL_TYPED: &[&str] = &[
        "ΛX<:Bool. λx:X. if x then false else true",
        "ΛF<:(λX::*. X->X). λf:F Bool. f true",
        "(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. X->X] (λb:Bool. b)",
        "(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. Top->X] (λb:Top. true)",
        "ΛG::*->*. ΛF<:G. λf:F Bool. (λg:G Bool. g) f",
        "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)",
        "ΛF<:(λX::*. X->X). ΛG<:F. λx:G Bool. x",
        "let {F, x} = ({*λX::*. X->X, λb:Bool. b} as ∃F<:(λX::*. X->X). F Bool) in true",
        "(λx:Top. x) true",
    ];

    const ILL_TYPED: &[&str] = &[
        "(ΛF<:(λX::*. X->X). λx:F Bool. x) [Bool]",
        "(ΛF<:(λX::*. X->X). λx:F Bool. x) [λX::*. Bool]",
        "(ΛF<:(λX::*. X->X). λx:F Bool. x) [λX::*. (X->X)->X]",
        "ΛX<:(λY::*. Y). λx:X. x",
        "ΛX<:Y. λx:X. x",
        "ΛX<:(Bool Bool). λx:X. x",
        "ΛF<:(λX::*. X->X). λf:F Bool. f (λb:Bool. b)",
        "ΛG::*->*. ΛF<:G. λf:F Bool. (λg:G Bool. g) f f",
        "ΛG::*->*. ΛF<:G. λf:G Bool. (λg:F Bool. g) f",
    ];

    #[test]
    fn well_typed_programs_are_typed() {
        for source in WELL_TYPED {
            let t = parse(source);
            assert!(FSubOmegaTyping::type_of(&t).is_ok(), "{source}: {:?}", FSubOmegaTyping::type_of(&t));
        }
    }

    #[test]
    fn ill_typed_programs_are_rejected() {
        for source in ILL_TYPED {
            assert!(ty(source).is_err(), "{source}");
        }
    }

    #[test]
    fn bounds_and_kinds_are_checked_where_they_are_written() {
        assert_eq!(
            ty("(ΛF<:(λX::*. X->X). λx:F Bool. x) [Bool]").unwrap_err().to_string(),
            "type argument `Bool` is not a subtype of the bound `λX. X->X`"
        );
        // o limite tem kind `*->*`, então `X` não é um tipo de variável: `x:X` é mal-kindado
        assert!(matches!(
            ty("ΛX<:(λY::*. Y). λx:X. x"),
            Err(TypeError::IllKinded { error: KindError::Mismatch { .. } })
        ));
        // um limite que não existe, ou que não é um tipo, é um erro de kind já na abstração
        assert!(matches!(ty("ΛX<:Y. λx:X. x"), Err(TypeError::IllKinded { error: KindError::Unbound(_) })));
        assert!(matches!(
            ty("ΛX<:(Bool Bool). λx:X. x"),
            Err(TypeError::IllKinded { error: KindError::NotAnOperator { .. } })
        ));
    }

    #[test]
    fn an_operator_bound_makes_the_application_a_function() {
        let t = ty("ΛF<:(λX::*. X->X). λf:F Bool. f true").unwrap();
        assert_eq!(t.to_string(), "∀F<:λX. X->X. F Bool->Bool");
        // …e `F Bool` é o domínio de uma função que aceita `Bool->Bool`, mas não `Bool`
        assert!(ty("ΛF<:(λX::*. X->X). λf:F Bool. (λg:Bool->Bool. g) f").is_ok());
        assert!(ty("ΛF<:(λX::*. X->X). λf:F Bool. (λg:Bool. g) f").is_err());
    }

    #[test]
    fn an_operator_instance_only_needs_to_be_a_smaller_operator() {
        let generic = format!("ΛF<:{OPERATOR}. λf:F Bool. f true");
        assert!(ty(&format!("({generic}) [λX::*. Top->X] (λb:Top. true)")).unwrap().alpha_eq(&Type::Bool));
        assert!(ty(&format!("({generic}) [λX::*. X->Top]")).is_err());
        let value = SystemFBigStep::value_of(&parse(&format!("({generic}) [{OPERATOR}] (λb:Bool. b)"))).unwrap();
        assert_eq!(value, parse("true"));
    }

    #[test]
    fn evaluation_preserves_types_up_to_subtyping() {
        for source in [
            "(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. X->X] (λb:Bool. b)",
            "(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. Top->X] (λb:Top. true)",
            "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)",
            "(λx:Top. x) true",
        ] {
            let term = parse(source);
            let before = FSubOmegaTyping::type_of(&term).unwrap();
            let after = FSubOmegaTyping::type_of(&run::<SystemFSmallStep>(term).final_state).unwrap();
            assert!(FSubOmegaTyping::preserves(&before, &after), "{source}: {before} vs {after}");
        }
    }

    #[test]
    fn it_contains_f_sub_and_f_omega() {
        // os programas de F<: e de Fω têm o mesmo tipo (módulo β) em F<:ω
        for source in [
            "ΛX. λx:X. x",
            "ΛX<:Bool. λx:X. if x then false else true",
            "(λf:Bool->Top. f true) (λb:Bool. b)",
            "ΛF::*->*. λx:F Bool. x",
            "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)",
            "let {F, x} = ({*λX::*. X->X, λb:Bool. b} as ∃F::*->*. F Bool) in true",
        ] {
            let t = parse(source);
            let ours = FSubOmegaTyping::type_of(&t).unwrap_or_else(|e| panic!("{source}: {e}"));
            if let Ok(theirs) = FSubTyping::type_of(&t) {
                assert!(ours.alpha_eq(&theirs), "{source}");
            }
            if let Ok(theirs) = FOmegaTyping::type_of(&t) {
                assert!(Omega::equivalent(&ours, &theirs), "{source}");
            }
        }
        // ao contrário, o que F<:ω aceita e as outras não
        let t = parse("ΛF<:(λX::*. X->X). λf:F Bool. f true");
        assert!(FSubTyping::type_of(&t).is_err());
        assert!(FOmegaTyping::type_of(&t).is_err());
    }

    #[test]
    fn the_languages_are_registered_side_by_side() {
        assert_eq!(FSubOmega::NAME, "f-sub-omega");
        let names = crate::registry::names();
        for name in [FSub::NAME, FOmega::NAME, FSubOmega::NAME] {
            assert!(names.contains(&name), "{name}");
        }
    }

    #[test]
    fn bounds_and_kinds_parse() {
        assert_eq!(
            parse("ΛF<:(λX::*. X->X). λf:F Bool. f true").to_string(),
            "ΛF<:λX. X->X. λf:F Bool. f true"
        );
        assert_eq!(parse("ΛG::*->*. ΛF<:G. λf:F Bool. f").to_string(), "ΛG::*->*. ΛF<:G. λf:F Bool. f");
        for bad in ["ΛF<:. x", "ΛF<:(λX::*. X. x"] {
            assert!(FSubOmega::parse(bad).is_err(), "{bad}");
        }
    }

    #[test]
    fn printing_round_trips_and_the_laws_hold() {
        for source in WELL_TYPED.iter().chain(ILL_TYPED) {
            let term = parse(source);
            let again = FSubOmega::parse(&term.to_string()).unwrap_or_else(|e| panic!("{term}: {e}"));
            assert_eq!(again, term, "{source}");
            let violated = law_violations::<FSubOmega>(&term);
            assert!(violated.is_empty(), "{source}: {violated:?}");
        }
    }

    #[test]
    fn latex() {
        assert_eq!(
            parse("ΛG::*->*. ΛF<:G. λf:F Bool. f").to_latex(),
            r"\Lambda G{::}\star \Rightarrow \star.\, \Lambda F{<:}G.\, \lambda f{:}F\ \mathsf{Bool}.\, f"
        );
    }

    #[test]
    fn highlights_a_bound_as_a_type() {
        use crate::backbone::render::outline::TokenClass as C;
        let source = "ΛG::*->*. ΛF<:G. λf:F Bool. f";
        let highlights = FSubOmega::highlights(source).expect("highlights");
        let text = |h: &crate::backbone::render::outline::Highlight| {
            source.chars().skip(h.span.start).take(h.span.end - h.span.start).collect::<String>()
        };
        let class_of = |lexeme: &str, nth: usize| {
            highlights.iter().filter(|h| text(h) == lexeme).nth(nth).map(|h| h.class)
        };
        assert_eq!(class_of("G", 0), Some(C::Param));
        assert_eq!(class_of("F", 0), Some(C::Param));
        // `G` no limite de `F` é um uso de tipo, e `F` no `λf:F Bool` também
        assert_eq!(class_of("G", 1), Some(C::Type));
        assert_eq!(class_of("F", 1), Some(C::Type));
        assert_eq!(class_of("f", 1), Some(C::Variable));
    }
}
