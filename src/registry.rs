//! As linguagens disponíveis para o CLI, o REPL e a página web.
//!
//! Para registrar uma nova linguagem, acrescente uma linha em
//! `RUNNERS` e outra em `SESSIONS`.

use crate::common::driver::{Dispatch, Runner};
use crate::common::language::Language;
use crate::common::interpreter::{Interpreter, Session};

use crate::arith::{
    Arith, ArithExtensions, ArithExtensionsMixed, ArithExtensionsRtl, TypedArith, UntypedArith,
};
use crate::stlc::{Stlc, StlcRtl};
use crate::lambda::{
    LambdaName      as LambdaCallByName,
    LambdaRtl       as LambdaCallByValueRtl,
    LambdaValue     as LambdaCallByValue,
    LambdaNormal    as LambdaNormalOrder,
};


type MakeRunner = fn() -> Box<dyn Runner>;
type MakeSession = fn() -> Box<dyn Interpreter>;

fn runner<L: Language + 'static>() -> Box<dyn Runner> {
    Box::new(Dispatch::<L>::new())
}

fn session_of<L: Language + 'static>() -> Box<dyn Interpreter> {
    Box::new(Session::<L>::new())
}

const RUNNERS: &[MakeRunner] = &[
    runner::<Arith>,
    runner::<UntypedArith>,
    runner::<TypedArith>,
    runner::<ArithExtensions>,
    runner::<ArithExtensionsRtl>,
    runner::<ArithExtensionsMixed>,

    runner::<LambdaCallByValue>,
    runner::<LambdaCallByValueRtl>,
    runner::<LambdaCallByName>,
    runner::<LambdaNormalOrder>,

    runner::<Stlc>,
    runner::<StlcRtl>,
];

const SESSIONS: &[(&str, MakeSession)] = &[
    (Arith::NAME, session_of::<Arith>),
    (UntypedArith::NAME, session_of::<UntypedArith>),
    (TypedArith::NAME, session_of::<TypedArith>),
    (ArithExtensions::NAME, session_of::<ArithExtensions>),
    (ArithExtensionsRtl::NAME, session_of::<ArithExtensionsRtl>),
    (ArithExtensionsMixed::NAME, session_of::<ArithExtensionsMixed>),

    (LambdaCallByValue::NAME, session_of::<LambdaCallByValue>),
    (LambdaCallByValueRtl::NAME, session_of::<LambdaCallByValueRtl>),
    (LambdaCallByName::NAME, session_of::<LambdaCallByName>),
    (LambdaNormalOrder::NAME, session_of::<LambdaNormalOrder>),

    (Stlc::NAME, session_of::<Stlc>),
    (StlcRtl::NAME, session_of::<StlcRtl>),
];

/// Os nomes das linguagens, na ordem de registro.
pub fn names() -> Vec<&'static str> {
    SESSIONS.iter().map(|(name, _)| *name).collect()
}

/// Executores de um comando só (sem estado), para o CLI.
pub fn all() -> Vec<Box<dyn Runner>> {
    RUNNERS.iter().map(|make| make()).collect()
}

pub fn find(name: &str) -> Option<Box<dyn Runner>> {
    all()
        .into_iter()
        .find(|runner| runner.name().eq_ignore_ascii_case(name))
}

/// O relatório JSON de `source` na linguagem `name`.
pub fn report(name: &str, source: &str) -> Option<String> {
    find(name).map(|runner| runner.report(source))
}

/// Uma sessão interativa nova da linguagem `name`.
pub fn session(name: &str) -> Option<Box<dyn Interpreter>> {
    SESSIONS
        .iter()
        .find(|(candidate, _)| candidate.eq_ignore_ascii_case(name))
        .map(|(_, make)| make())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::driver::Command;

    fn run(command: Command, source: &str) -> Result<String, String> {
        find("stlc").expect("stlc is registered").run(command, source)
    }

    #[test]
    fn finds_languages_case_insensitively() {
        assert!(find("Stlc").is_some());
        assert!(find("ARITH").is_some());
        assert!(find("nope").is_none());
        assert!(session("Stlc").is_some());
        assert!(session("nope").is_none());
    }

    #[test]
    fn names_follow_registration_order() {
        assert_eq!(
            names(),
            vec![
                "arith",
                "untyped-arith",
                "typed-arith",
                "arith-extensions",
                "arith-extensions-rtl",
                "arith-extensions-mixed",
                "lambda",
                "lambda-rtl",
                "lambda-name",
                "lambda-normal",
                "stlc",
                "stlc-rtl",
            ]
        );
    }

    #[test]
    fn runners_and_sessions_agree() {
        let runners: Vec<_> = all().iter().map(|r| r.name()).collect();
        assert_eq!(runners, names());
    }

    #[test]
    fn parse_prints_the_term() {
        assert_eq!(run(Command::Parse, "(λx:A. x)  y").unwrap(), "(λx:A. x) y\n");
    }

    #[test]
    fn type_prints_the_type_and_the_derivation() {
        assert_eq!(
            run(Command::Type, "λx:A. x").unwrap(),
            "type: A->A\n⊢ λx:A. x : A->A  [T-Abs]\n  x:A ⊢ x : A  [T-Var]\n"
        );
    }

    #[test]
    fn small_prints_the_trace() {
        assert_eq!(
            run(Command::Small, "(λx:A->A. x) (λy:A. y)").unwrap(),
            "(λx:A->A. x) (λy:A. y)\n→ λy:A. y  [E-AppAbs]\n"
        );
    }

    #[test]
    fn big_starts_with_the_value() {
        let out = run(Command::Big, "(λx:A->A. x) (λy:A. y)").unwrap();
        assert!(out.starts_with("value: λy:A. y\n"));
    }

    #[test]
    fn machine_runs_the_compiled_program() {
        let out = run(Command::Machine, "(λx:A->A. x) (λy:A. y)").unwrap();
        assert!(out.contains("steps: 5, outcome: final\n"));
        assert!(out.ends_with("value: <closure>\n"));
    }

    #[test]
    fn latex_contains_the_derivations() {
        let out = run(Command::Latex, "λx:A. x").unwrap();
        assert!(out.contains(r"\inferrule*") && out.contains("% small-step"));
    }

    #[test]
    fn syntax_errors_are_reported() {
        let error = run(Command::Parse, "λx. x").unwrap_err();
        assert!(error.starts_with("syntax error:"));
    }

    #[test]
    fn full_keeps_going_when_a_stage_fails() {
        // `x` é livre: não tipa, não avalia, não compila, e a execução trava.
        let out = run(Command::Full, "x").unwrap();

        assert!(out.contains("type error: unbound variable `x`"));
        assert!(out.contains("evaluation error: unbound variable `x`"));
        assert!(out.contains("compile error: unbound variable `x`"));
        assert!(out.contains("(stuck)"));
    }

    #[test]
    fn laws_hold_for_a_well_typed_term() {
        assert_eq!(run(Command::Laws, "λx:A. x").unwrap(), "all laws hold\n");
    }
}
