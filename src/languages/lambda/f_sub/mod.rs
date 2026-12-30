//! F<: (TAPL, cap. 26): System F com subtipagem e quantificação limitada.
//!
//! Não há termos, léxico, parser nem semântica operacional novos: os limites
//! `ΛX<:B` não afetam a execução, de modo que `f-sub` reaproveita os de
//! [`system_f`](super::system_f) e traz só a sua *disciplina de tipos*
//! ([`Kernel`](super::system_f::bounds::Kernel)).

pub mod language;

pub use language::FSub;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::runtime::language::{law_violations, Language};
    use crate::backbone::semantics::{run, Typing};
    use crate::backbone::ToLatex;
    use crate::languages::lambda::system_f::small_step::SystemFSmallStep;
    use crate::languages::lambda::system_f::typing::{FSubTyping, SystemFTyping, TypeError};
    use crate::languages::lambda::system_f::{Term, Type};

    fn parse(source: &str) -> Term {
        FSub::parse(source).unwrap_or_else(|e| panic!("{source}: {e}"))
    }

    fn ty(source: &str) -> Result<String, TypeError> {
        FSubTyping::type_of(&parse(source)).map(|t| t.to_string())
    }

    const WELL_TYPED: &[&str] = &[
        "ΛX<:Bool. λx:X. x",
        "(ΛX<:Bool. λx:X. x) [Bool]",
        "(ΛX<:Bool. λx:X. x) [Bool] true",
        "(ΛX. λx:X. x) [Top]",
        "(λf:Bool->Top. f true) (λx:Top. x)",
        "(λx:Top. x) true",
        "ΛX<:Bool->Bool. λf:X. f true",
        "(ΛX<:Bool->Bool. λf:X. f true) [Bool->Bool] (λb:Bool. b)",
        "(ΛX. ΛY<:X. λy:Y. y) [Top] [Bool] true",
        "(ΛX<:Top. λx:X. x) [Bool->Bool]",
        "λf:∀X<:Bool. X->X. f [Bool] true",
        "(λf:∀X<:Bool. X->X. f [Bool] true) (ΛX<:Bool. λx:X. x)",
        // ∀X<:Top. X->X <: ∀X<:Top. X->Top (bodies, same bound)
        "(λf:∀X. X->Top. f [Bool] true) (ΛX. λx:X. x)",
        "ΛX. ΛY. λx:X. λy:Y. x",
        "(ΛX<:Bool. λx:X. if x then false else x) [Bool] true",
        "ΛX<:Bool. λx:X. if x then x else true",
    ];

    const OTHERS: &[&str] = &[
        "(ΛX<:Bool->Bool. λf:X. f) [Bool]",
        "(λx:Bool. x) ((λy:Top. y) true)",
        "ΛX. λx:X. (λb:Bool. b) x",
        "(λx:Top. x) true true",
        "true [Bool]",
        "λx:Y. x",
        "ΛX<:Y. λx:X. x",
        "(ΛX<:Bool. λx:X. x) [Top]",
    ];

    fn all() -> Vec<Term> {
        WELL_TYPED.iter().chain(OTHERS).map(|s| parse(s)).collect()
    }

    #[test]
    fn the_examples_all_parse() {
        for example in FSub::examples() {
            for statement in example.source.split(";;") {
                let term = statement.split_once(" = ").filter(|(lhs, _)| !lhs.trim().contains(' ')).map_or(statement, |(_, rhs)| rhs);
                assert!(FSub::parse(term.trim()).is_ok(), "{}: {statement}", example.title);
            }
        }
    }

    #[test]
    fn the_samples_split_into_typed_and_untyped() {
        for source in WELL_TYPED {
            assert!(FSubTyping::is_well_typed(&parse(source)), "{source}: {:?}", ty(source));
        }
        for source in OTHERS {
            assert!(!FSubTyping::is_well_typed(&parse(source)), "{source}");
        }
    }

    #[test]
    fn a_bounded_identity_keeps_its_bound_in_the_type() {
        assert_eq!(ty("ΛX<:Bool. λx:X. x").unwrap(), "∀X<:Bool. X->X");
        assert_eq!(ty("ΛX. λx:X. x").unwrap(), "∀X. X->X");
        assert_eq!(ty("(ΛX<:Bool. λx:X. x) [Bool]").unwrap(), "Bool->Bool");
    }

    #[test]
    fn instantiation_must_stay_inside_the_bound() {
        assert_eq!(
            ty("(ΛX<:Bool->Bool. λf:X. f) [Bool]"),
            Err(TypeError::BoundViolation { arg: Type::Bool, bound: Type::arrow(Type::Bool, Type::Bool) })
        );
        assert!(ty("(ΛX<:Bool->Bool. λf:X. f) [Bool->Bool]").is_ok());
        // `Bool` é subtipo de `Top`, não o contrário
        assert!(ty("(ΛX<:Bool. λx:X. x) [Top]").is_err());
    }

    #[test]
    fn application_accepts_a_subtype_of_the_domain() {
        // Top->Top <: Bool->Top
        assert_eq!(ty("(λf:Bool->Top. f true) (λx:Top. x)").unwrap(), "Top");
        // …mas não o contrário: Bool->Top não serve onde se espera Top->Top
        assert!(matches!(
            ty("(λf:Top->Top. f true) (λx:Bool. x)"),
            Err(TypeError::ArgumentMismatch { .. })
        ));
    }

    #[test]
    fn a_variable_is_applied_through_its_bound() {
        assert_eq!(ty("ΛX<:Bool->Bool. λf:X. f true").unwrap(), "∀X<:Bool->Bool. X->Bool");
        // sem limite, `X` não é função
        assert!(matches!(ty("ΛX. λf:X. f true"), Err(TypeError::NotAFunction { .. })));
        // …nem um `Bool` onde `X` é esperado: o limite não vale ao contrário
        assert!(matches!(
            ty("ΛX<:Bool. λx:X. (λy:X. y) true"),
            Err(TypeError::ArgumentMismatch { .. })
        ));
    }

    #[test]
    fn an_if_sees_a_variable_through_its_bound() {
        // a condição é `X <: Bool`; os ramos `X` e `Bool` se juntam em `Bool`
        assert_eq!(ty("ΛX<:Bool. λx:X. if x then x else true").unwrap(), "∀X<:Bool. X->Bool");
        assert!(matches!(
            ty("ΛX. λx:X. if x then true else false"),
            Err(TypeError::InvalidCondition { .. })
        ));
    }

    #[test]
    fn a_type_variable_without_a_bound_is_only_below_top() {
        assert!(matches!(ty("ΛX. λx:X. (λb:Bool. b) x"), Err(TypeError::ArgumentMismatch { .. })));
        assert!(ty("ΛX. λx:X. (λt:Top. t) x").is_ok());
    }

    #[test]
    fn a_bound_may_mention_an_earlier_variable_only() {
        assert!(ty("ΛX. ΛY<:X. λy:Y. y").is_ok());
        assert_eq!(ty("ΛX<:Y. λx:X. x"), Err(TypeError::UnboundTypeVariable { name: "Y".into() }));
        // `ΛX<:X`: o `X` do limite é o de fora, que não existe
        assert_eq!(ty("ΛX<:X. λx:X. x"), Err(TypeError::UnboundTypeVariable { name: "X".into() }));
    }

    #[test]
    fn the_kernel_rule_asks_for_equal_bounds() {
        // ∀X<:Bool. X vs ∀X. X: limites diferentes, nenhum é subtipo do outro
        assert!(ty("(λf:∀X. X. f) (ΛX<:Bool. λx:X. x)").is_err());
        assert!(matches!(
            ty("(λf:∀X<:Bool. X. f) (ΛX. λx:X. x)"),
            Err(TypeError::ArgumentMismatch { .. })
        ));
    }

    #[test]
    fn error_locations() {
        use crate::backbone::semantics::Typing;
        assert_eq!(FSubTyping::error_path(&parse("(ΛX<:Bool->Bool. λf:X. f) [Bool]")), Some(vec![]));
        assert_eq!(FSubTyping::error_path(&parse("(λx:Bool. x) ((λy:Top. y) true)")), Some(vec![1]));
    }

    #[test]
    fn system_f_has_neither_top_nor_bounds() {
        for source in ["ΛX<:Bool. λx:X. x", "λx:Top. x", "(ΛX. λx:X. x) [Top]"] {
            let term = parse(source);
            assert!(matches!(
                SystemFTyping::type_of(&term),
                Err(TypeError::OutsideTheLanguage { .. })
            ), "{source}");
        }
        // e o que é de System F continua valendo nas duas
        for source in ["ΛX. λx:X. x", "(ΛX. λx:X. x) [Bool] true", "(λf:∀X. X->X. f [Bool] true) (ΛY. λy:Y. y)"] {
            let term = parse(source);
            assert_eq!(SystemFTyping::type_of(&term), FSubTyping::type_of(&term), "{source}");
        }
    }

    #[test]
    fn evaluation_ignores_the_bounds() {
        let trace = run::<SystemFSmallStep>(parse("(ΛX<:Bool. λx:X. x) [Bool] true"));
        assert_eq!(trace.final_state.to_string(), "true");
        // um valor ΛX<:B. t não se reduz, com ou sem limite
        assert!(<SystemFSmallStep as crate::backbone::semantics::Step>::is_final(&parse("ΛX<:Bool. (λf:X->X. f) (λy:X. y)")));
    }

    #[test]
    fn evaluation_preserves_the_type_up_to_subtyping() {
        for source in WELL_TYPED {
            let term = parse(source);
            let before = FSubTyping::type_of(&term).unwrap();
            let trace = run::<SystemFSmallStep>(term);
            assert!(trace.is_final(), "{source}");
            let after = FSubTyping::type_of(&trace.final_state).unwrap();
            assert!(FSubTyping::preserves(&before, &after), "{source}: {before} vs {after}");
        }
    }

    #[test]
    fn every_law_holds_on_every_sample() {
        for t in all() {
            let violated = law_violations::<FSub>(&t);
            assert!(violated.is_empty(), "{t}: {violated:?}");
        }
    }

    #[test]
    fn printing_round_trips() {
        for t in all() {
            let again = FSub::parse(&t.to_string()).unwrap_or_else(|e| panic!("{t}: {e}"));
            assert_eq!(again, t, "{t}");
        }
    }

    #[test]
    fn latex() {
        assert_eq!(parse("ΛX<:Bool. x").to_latex(), r"\Lambda X{<:}\mathsf{Bool}.\, x");
        assert_eq!(
            parse("λf:∀X<:Bool. X. f").to_string(),
            "λf:∀X<:Bool. X. f"
        );
        assert_eq!(parse("f [Top]").to_latex(), r"f\ [\top]");
    }

    /// `[X ↦ T]` também troca o `X` do limite, mesmo sob um `ΛX` que faz sombra.
    #[test]
    fn type_substitution_reaches_the_bounds() {
        let t = parse("ΛY<:X. λy:Y. y");
        assert_eq!(t.substitute_type("X", &Type::Bool).to_string(), "ΛY<:Bool. λy:Y. y");
        let shadowing = parse("ΛX<:X. λx:X. x");
        assert_eq!(shadowing.substitute_type("X", &Type::Bool).to_string(), "ΛX<:Bool. λx:X. x");
    }

    /// Existenciais limitados: `∃X<:B. T` (TAPL, cap. 24 sobre o cap. 26).
    #[test]
    fn bounded_existentials() {
        assert_eq!(ty("{*Bool, true} as ∃X<:Bool. X").unwrap(), "∃X<:Bool. X");
        // a testemunha respeita o limite
        assert!(matches!(
            ty("{*Bool->Bool, λb:Bool. b} as ∃X<:Bool. X"),
            Err(TypeError::BoundViolation { .. })
        ));
        // o tipo escondido é visto pelo limite: `x : X <: Bool` serve de condição
        assert_eq!(
            ty("let {X, x} = ({*Bool, true} as ∃X<:Bool. X) in if x then false else true").unwrap(),
            "Bool"
        );
        // sem limite, o tipo escondido é só um `Top`
        assert!(matches!(
            ty("let {X, x} = ({*Bool, true} as ∃X. X) in if x then false else true"),
            Err(TypeError::InvalidCondition { .. })
        ));
        // e, como em System F, o tipo abstrato não escapa
        assert!(matches!(
            ty("let {X, x} = ({*Bool, true} as ∃X<:Bool. X) in x"),
            Err(TypeError::TypeEscape { .. })
        ));
    }

    #[test]
    fn a_package_is_checked_with_subsumption() {
        // a testemunha pode ser um subtipo do limite, e o valor, um subtipo do prometido
        assert_eq!(ty("{*Bool, true} as ∃X<:Top. X").unwrap(), "∃X. X");
        assert_eq!(ty("{*Top, true} as ∃X. X").unwrap(), "∃X. X");
        assert_eq!(
            ty("{*Bool->Bool, λb:Top. true} as ∃X. X").unwrap(),
            "∃X. X"
        );
    }

    #[test]
    fn existentials_are_covariant_in_the_body_with_equal_bounds() {
        let a = Type::exists_bounded("X", Type::Bool, Type::arrow(Type::named("X"), Type::named("X")));
        let b = Type::exists_bounded("Y", Type::Bool, Type::arrow(Type::named("Y"), Type::Bool));
        assert!(crate::features::types::Subtyping::is_subtype_of(&a, &b));
        assert!(!crate::features::types::Subtyping::is_subtype_of(&b, &a));
        // limites diferentes não se comparam (kernel)
        let c = Type::exists_bounded("X", Type::Top, Type::named("X"));
        let d = Type::exists_bounded("X", Type::Bool, Type::named("X"));
        assert!(!crate::features::types::Subtyping::is_subtype_of(&c, &d));
        assert!(!crate::features::types::Subtyping::is_subtype_of(&d, &c));
        // um pacote de `∃X<:Bool. X->X` vale onde se espera `∃X<:Bool. X->Bool`
        assert_eq!(
            ty("(λp:∃X<:Bool. X->Bool. true) ({*Bool, λb:Bool. b} as ∃X<:Bool. X->X)").unwrap(),
            "Bool"
        );
        // …e não o contrário
        assert!(ty("(λp:∃X<:Bool. X->X. true) ({*Bool, λb:Bool. true} as ∃X<:Bool. X->Bool)").is_err());
    }

    #[test]
    fn existential_packages_evaluate_like_in_system_f() {
        let t = parse("let {X, x} = ({*Bool, if true then false else true} as ∃X<:Bool. X) in true");
        let trace = run::<SystemFSmallStep>(t);
        assert_eq!(trace.final_state, parse("true"));
    }
}
