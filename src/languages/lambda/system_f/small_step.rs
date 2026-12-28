//! Semântica estrutural de `system-f`: call-by-value, esquerda para a direita
//! (TAPL, caps. 5 e 23). As regras são as de `stlc` mais
//!
//! ```text
//!   t1 → t1'                ⟹  t1 [T2] → t1' [T2]       (E-TApp)
//!   (ΛX. t12) [T2]  →  [X ↦ T2] t12                      (E-TAppTAbs)
//! ```
//!
//! Os valores são `true`, `false`, `λx:T. t` e `ΛX. t`: não se reduz sob `Λ`.

use crate::backbone::semantics::{Step, Transition};

use crate::features::bools::{step_bools, BoolStepRule};
use crate::features::lambda::{step_lambda, ByValueRule, Strategy};
use crate::features::poly::{step_poly, PolyStepRule};

use super::terms::Term;

crate::rules! {
    pub enum StepRule {
        App1 => "E-App1" {
            [r"t_1 \to t_1'"] => r"t_1\ t_2 \to t_1'\ t_2"
        },
        App2 => "E-App2" {
            [r"t_2 \to t_2'"] => r"v_1\ t_2 \to v_1\ t_2'"
        },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x{:}T_{11}.\, t_{12})\ v_2 \to [x \mapsto v_2]\, t_{12}"
        },
        TApp => "E-TApp" {
            [r"t_1 \to t_1'"] => r"t_1\ [T_2] \to t_1'\ [T_2]"
        },
        TAppTAbs => "E-TAppTAbs" {
            [] => r"(\Lambda X.\, t_{12})\ [T_2] \to [X \mapsto T_2]\, t_{12}"
        },
        If => "E-If" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to \mathsf{if}\ t_1'\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3"
        },
        IfTrue => "E-IfTrue" {
            [] => r"\mathsf{if}\ \mathsf{true}\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to t_2"
        },
        IfFalse => "E-IfFalse" {
            [] => r"\mathsf{if}\ \mathsf{false}\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to t_3"
        },
    }
}

impl From<BoolStepRule> for StepRule {
    fn from(rule: BoolStepRule) -> Self {
        match rule {
            BoolStepRule::IfTrue => Self::IfTrue,
            BoolStepRule::IfFalse => Self::IfFalse,
            BoolStepRule::If => Self::If,
        }
    }
}

impl From<ByValueRule> for StepRule {
    fn from(rule: ByValueRule) -> Self {
        match rule {
            ByValueRule::App1 => Self::App1,
            ByValueRule::App2 => Self::App2,
            ByValueRule::AppAbs => Self::AppAbs,
        }
    }
}

impl From<PolyStepRule> for StepRule {
    fn from(rule: PolyStepRule) -> Self {
        match rule {
            PolyStepRule::TApp => Self::TApp,
            PolyStepRule::TAppTAbs => Self::TAppTAbs,
        }
    }
}

pub struct SystemFSmallStep;

impl SystemFSmallStep {
    fn reduce(term: &Term) -> Option<(StepRule, Term, crate::backbone::semantics::Path)> {
        let mut sub = |child: &Term| Self::reduce(child).map(|(_, next, path)| (next, path));
        match term {
            Term::Bool(node) => {
                let (rule, next, path) = step_bools(node, &mut sub)?;
                Some((rule.into(), next, path))
            }
            Term::Lam(node) => {
                let (step, next, path) = step_lambda(node, Strategy::Value { left_first: true }, &mut sub)?;
                Some((ByValueRule::of(step).into(), next, path))
            }
            Term::Poly(node) => {
                let (rule, next, path) = step_poly(node, &mut sub)?;
                Some((rule.into(), next, path))
            }
        }
    }
}

impl Step for SystemFSmallStep {
    type State = Term;
    type Rule = StepRule;

    fn is_final(term: &Term) -> bool {
        term.is_value()
    }

    fn step(term: &Term) -> Option<Transition<StepRule, Term>> {
        let (rule, next, path) = Self::reduce(term)?;
        Some(Transition::new(rule, term.clone(), next).at(path))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::run;
    use crate::languages::lambda::system_f::testing::parse;

    #[test]
    fn a_type_application_instantiates_the_body() {
        let step = SystemFSmallStep::step(&parse("(ΛX. λx:X. x) [Bool]")).unwrap();
        assert_eq!(step.rule, StepRule::TAppTAbs);
        assert_eq!(step.to, parse("λx:Bool. x"));
    }

    #[test]
    fn the_instance_is_applied() {
        let trace = run::<SystemFSmallStep>(parse("(ΛX. λx:X. x) [Bool] true"));
        assert_eq!(trace.rules(), vec![StepRule::App1, StepRule::AppAbs]);
        assert_eq!(trace.final_state, parse("true"));
    }

    #[test]
    fn nothing_reduces_under_a_type_abstraction() {
        let t = parse("ΛX. (λx:X->X. x) (λy:X. y)");
        assert!(t.is_value());
        assert!(SystemFSmallStep::step(&t).is_none());
    }

    #[test]
    fn the_function_of_a_type_application_is_reduced_first() {
        let trace = run::<SystemFSmallStep>(parse("((λf:∀X. X->X. f) (ΛX. λx:X. x)) [Bool]"));
        assert_eq!(trace.rules(), vec![StepRule::TApp, StepRule::TAppTAbs]);
        assert_eq!(trace.final_state, parse("λx:Bool. x"));
    }

    #[test]
    fn stuck_terms() {
        for source in ["true [Bool]", "x [Bool]", "(λx:Bool. x) [Bool]"] {
            let trace = run::<SystemFSmallStep>(parse(source));
            assert!(trace.is_stuck(), "{source}");
        }
    }

    #[test]
    fn instantiation_renames_a_binder_that_would_capture() {
        // [X ↦ Y] (ΛY. λx:X. λy:Y. x) renomeia o ΛY antes
        let t = Term::ty_app(parse("ΛX. ΛY. λx:X. λy:Y. x"), crate::languages::lambda::system_f::types::Type::named("Y"));
        let step = SystemFSmallStep::step(&t).unwrap();
        assert_eq!(step.to.to_string(), "ΛY1. λx:Y. λy:Y1. x");
    }
}
