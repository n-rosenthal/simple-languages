//! `stlc-ext` como instância de [`Language`]: o estado é o [`Program`] (`t | μ`).
//!
//! Com isso o `stlc-ext` ganha de graça o que as outras linguagens têm: as leis
//! genéricas (progresso, preservação, passo pequeno × grande), o golden, o relatório
//! JSON e a página web. O que lhe é próprio (armazenamento, exceções) está no estado.

use std::fmt;

use crate::backbone::machine::NoCompile;
use crate::backbone::render::diagnostic::Diagnostic;
use crate::backbone::render::outline::Located;
use crate::backbone::runtime::language::{AxisValue, Example, Language, Syntax};
use crate::backbone::semantics::substitution::NoDefinitions;
use crate::backbone::semantics::{
    BigStep, Derivation, Eval, EvalDerivation, Step, Transition, Typed, Typing, TypingDerivation,
};
use crate::backbone::syntax::context::Context;

use super::ext_language::StlcExt;
use super::program::Program;
use super::semantics::ExtStore;
use super::syntax::parse_ext_source;
use super::term::{eval_in, typ_in, step_in, EvalFailure, EvalRule, StepRule, Term, Ty, TypeFailure, TypingRule};

/// Um erro de sintaxe: a mensagem do front-end do `stlc-ext`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExtSyntaxError(pub String);

impl fmt::Display for ExtSyntaxError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for ExtSyntaxError {}

impl Diagnostic for ExtSyntaxError {
    fn message(&self) -> String {
        self.0.clone()
    }

    /// O texto acabou antes de a construção terminar: o REPL pede outra linha.
    fn is_incomplete(&self) -> bool {
        self.0.contains("end of input")
    }
}

impl std::error::Error for TypeFailure {}
impl std::error::Error for EvalFailure {}

/// O passo pequeno sobre `t | μ`.
pub struct ExtSmallStep;

impl Step for ExtSmallStep {
    type State = Program;
    type Rule = StepRule;

    fn is_final(program: &Program) -> bool {
        program.is_final()
    }

    fn step(program: &Program) -> Option<Transition<StepRule, Program>> {
        let mut store = program.store.clone();
        let (rule, next, path) = step_in(&program.term, &mut store)?;
        let to = Program::extend(next, store, &program.sigma);
        Some(Transition::new(rule, program.clone(), to).at(path))
    }
}

/// A tipagem de `t | μ`: o termo, com `Σ` para os endereços.
pub struct ExtTyping;

type Judgement = Typed<Program, Ty>;

impl ExtTyping {
    fn locate(program: &Program) -> Result<TypingDerivation<Self>, Located<TypeFailure>> {
        let derivation = typ_in(&Context::empty(), &program.sigma, &program.term)?;
        Ok(lift_typing(derivation, program))
    }
}

/// Os nós de uma derivação mostram só o termo (o armazenamento fica na raiz).
fn lift_typing(
    derivation: Derivation<Typed<Term, Ty>, TypingRule>,
    root: &Program,
) -> Derivation<Judgement, TypingRule> {
    fn go(d: Derivation<Typed<Term, Ty>, TypingRule>) -> Derivation<Judgement, TypingRule> {
        let Typed { context, term, ty } = d.conclusion;
        Derivation {
            conclusion: Typed::new(context, Program::bare(term), ty),
            rule: d.rule,
            premises: d.premises.into_iter().map(go).collect(),
        }
    }
    let mut lifted = go(derivation);
    lifted.conclusion.term = root.clone();
    lifted
}

impl Typing for ExtTyping {
    type Term = Program;
    type Type = Ty;
    type Rule = TypingRule;
    type Error = TypeFailure;

    fn check(program: &Program) -> Result<TypingDerivation<Self>, TypeFailure> {
        Self::locate(program).map_err(|located| located.error)
    }

    fn error_path(program: &Program) -> Option<Vec<usize>> {
        Self::locate(program).err().map(|located| located.path)
    }

    /// Com subtipos, um passo pode estreitar o tipo (`raise` tem `⊥`, um registro
    /// ganha campos): preservação pede `after <: before`.
    fn preserves(before: &Ty, after: &Ty) -> bool {
        use crate::features::types::Subtyping;
        after.is_subtype_of(before)
    }
}

/// O passo grande: `t | μ ⇓ v | μ'`.
pub struct ExtBigStep;

fn lift_eval(
    derivation: Derivation<Eval<Term, Term>, EvalRule>,
    root: Eval<Program, Program>,
) -> Derivation<Eval<Program, Program>, EvalRule> {
    fn go(d: Derivation<Eval<Term, Term>, EvalRule>) -> Derivation<Eval<Program, Program>, EvalRule> {
        Derivation {
            conclusion: Eval { term: Program::bare(d.conclusion.term), value: Program::bare(d.conclusion.value) },
            rule: d.rule,
            premises: d.premises.into_iter().map(go).collect(),
        }
    }
    let mut lifted = go(derivation);
    lifted.conclusion = root;
    lifted
}

impl ExtBigStep {
    fn locate(program: &Program) -> Result<EvalDerivation<Self>, Located<EvalFailure>> {
        let mut store = program.store.clone();
        let derivation = eval_in(&program.term, &mut store)?;
        let value = Program::extend(derivation.conclusion.value.clone(), store, &program.sigma);
        Ok(lift_eval(derivation, Eval { term: program.clone(), value }))
    }
}

impl BigStep for ExtBigStep {
    type Term = Program;
    type Value = Program;
    type Rule = EvalRule;
    type Error = EvalFailure;

    fn evaluate(program: &Program) -> Result<EvalDerivation<Self>, EvalFailure> {
        Self::locate(program).map_err(|located| located.error)
    }

    fn error_path(program: &Program) -> Option<Vec<usize>> {
        Self::locate(program).err().map(|located| located.path)
    }
}

impl Language for StlcExt {
    const NAME: &'static str = "stlc-ext";
    const FAMILY: &'static str = "lambda";
    const FAMILY_TITLE: &'static str = "Simply Typed Lambda Calculus";
    const AXES: &'static [AxisValue] = StlcExt::axes();
    const DESCRIPTION: &'static str =
        "simply typed lambda calculus with unit, let, pairs, records, variants, refs, exceptions, recursive types, fix, lists and subtyping";

    type Term = Program;
    type Type = Ty;
    type Value = Program;

    type SyntaxError = ExtSyntaxError;

    type Typing = ExtTyping;
    type Small = ExtSmallStep;
    type Big = ExtBigStep;
    type Compiler = NoCompile<Program, Program>;

    type Definitions = NoDefinitions;

    fn parse(source: &str) -> Result<Program, ExtSyntaxError> {
        parse_ext_source(source).map(Program::new).map_err(ExtSyntaxError)
    }

    fn examples() -> &'static [Example] {
        super::EXAMPLES
    }

    fn syntax() -> &'static [Syntax] {
        Self::syntax_spec()
    }

    fn outline(program: &Program) -> Option<crate::backbone::render::outline::Outline> {
        Some(super::program::outline(&program.term))
    }

    fn spans(source: &str) -> Option<crate::backbone::render::outline::SpanTree> {
        super::spans::spans(source)
    }

    fn highlights(source: &str) -> Option<Vec<crate::backbone::render::outline::Highlight>> {
        super::spans::highlights(source)
    }
}

#[allow(dead_code)]
fn _store_is_used(_: &ExtStore) {}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::runtime::language::law_violations;

    /// Termos de `stlc-ext` para as leis genéricas: bem tipados, com armazenamento,
    /// exceções, recursão, e alguns que travam ou não tipam.
    const SAMPLES: &[&str] = &[
        "unit",
        "let x = unit in x",
        "let p = (unit, (unit, unit)) in (p.2).1",
        "let r = ref unit in let _ = (r := unit) in !r",
        "let r = ref true in let s = ref r in !(!s)",
        "let r = ref true in let _ = (r := false) in !r",
        "let c = ref unit in let d = ref c in let _ = (d := c) in !d",
        "(λr:{a: Bool}. r.a) {a = true, b = unit}",
        "try (raise unit) catch unit",
        "case <ok = unit> as <ok: Unit, err: Unit> of <ok = x> => x | <err = e> => unit",
        "(λx:Bool. x) (λy:Bool. y)",
        "let r = {a = unit} in r.inexistente",
        "unit unit",
        "if true then {a = true, b = unit} else {a = false}",
        "let r = ref (λx:Bool. x) in (!r) true",
    ];

    /// Um `raise` sem `try` é um resultado (o passo pequeno termina nele), mas o passo
    /// grande não tem derivação para ele: as leis "passo pequeno = passo grande" e "bem
    /// tipado avalia" não valem para esses termos, e ficam fora das amostras acima.
    #[test]
    fn an_uncaught_raise_is_a_small_step_result_without_a_big_step_derivation() {
        use crate::backbone::semantics::run;
        for source in ["raise unit", "if true then raise unit else true"] {
            let program = <StlcExt as Language>::parse(source).unwrap();
            let trace = run::<ExtSmallStep>(program.clone());
            assert!(trace.is_final(), "{source}");
            assert!(crate::features::exceptions::raised_value(&trace.final_state.term).is_some(), "{source}");
            assert!(matches!(ExtBigStep::evaluate(&program), Err(EvalFailure::Exception(_))), "{source}");
            // as demais leis valem
            let violated = law_violations::<StlcExt>(&program);
            assert_eq!(violated, vec!["small-step agrees with big-step", "well-typed terms evaluate (big-step)"], "{source}");
        }
    }

    #[test]
    fn every_law_holds_on_every_sample() {
        for source in SAMPLES.iter().copied().chain(super::super::EXAMPLES.iter().map(|e| e.source)) {
            let program = <StlcExt as Language>::parse(source).unwrap();
            let violated = law_violations::<StlcExt>(&program);
            assert!(violated.is_empty(), "{source}: {violated:?}");
        }
    }
}
