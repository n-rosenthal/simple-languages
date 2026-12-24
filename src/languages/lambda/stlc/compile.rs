//! Compilação de `stlc` para a linguagem de máquina compartilhada.
//!
//! Os tipos são apagados e as variáveis viram índices de de Bruijn:
//! `Context::lookup_index` dá exatamente o índice que `Access` espera.
//! `true` e `false` são constantes, e o `if` vira `cond; branch`: só o ramo
//! escolhido executa, e ele roda no mesmo ambiente (um `Branch` não
//! estende o ambiente, então os índices não mudam).
//!
//! Termos abertos são rejeitados na compilação, mesmo que a variável livre
//! esteja num ramo que nunca executaria; a semântica natural só falha se o
//! ramo for avaliado. A lei de correção, portanto, vale para termos
//! fechados.

use std::fmt;
use std::marker::PhantomData;

use crate::backbone::machine::{Compile, Instr, Program, Value as MachineValue};
use crate::backbone::semantics::{LeftToRight, OrderPolicy, RightToLeft};
use crate::backbone::render::outline::Located;

use crate::features::bools::{try_compile_bools, Bools};
use crate::features::lambda::{compile_lambda, Lambda, LambdaCompileError};

use super::terms::{Construct, Term};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CompileError {
    UnboundVariable { name: String },
}

impl fmt::Display for CompileError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
        }
    }
}

impl std::error::Error for CompileError {}

/// O compilador com a ordem `O` de avaliação de função e argumento.
pub struct StlcCompilerBy<O = LeftToRight>(PhantomData<fn() -> O>);

pub type StlcCompiler = StlcCompilerBy<LeftToRight>;
pub type StlcCompilerRtl = StlcCompilerBy<RightToLeft>;

/// `names` é a pilha de nomes ligados (índices de de Bruijn na máquina); o
/// tipo do parâmetro é apagado.
fn go<O: OrderPolicy<Construct>>(
    term: &Term,
    names: &mut Vec<String>,
    out: &mut Vec<Instr>,
) -> Result<(), Located<CompileError>> {
    match term {
        Term::Bool(node) => try_compile_bools(
            node,
            &mut |child: &Term, out: &mut Vec<Instr>| go::<O>(child, names, out),
            out,
        ),
        Term::Lam(node) => compile_lambda(
            node,
            O::order(&Construct::App).left_first(),
            names,
            &mut |child: &Term, names: &mut Vec<String>, out: &mut Vec<Instr>| {
                go::<O>(child, names, out)
            },
            out,
        ),
    }
}

impl<O: OrderPolicy<Construct>> Compile for StlcCompilerBy<O> {
    type Source = Term;
    type Value = Term;
    type Error = CompileError;

    fn compile(term: &Term) -> Result<Program, CompileError> {
        let mut out = Vec::new();
        go::<O>(term, &mut Vec::new(), &mut out).map_err(|located| located.error)?;
        Ok(Program::new(out))
    }

    fn error_path(term: &Term) -> Option<Vec<usize>> {
        go::<O>(term, &mut Vec::new(), &mut Vec::new()).err().map(|located| located.path)
    }

    /// Booleanos correspondem a booleanos; uma closure, a uma abstração
    /// (não há igualdade extensional entre funções).
    fn corresponds(machine: &MachineValue, source: &Term) -> bool {
        match (machine, source) {
            (MachineValue::Closure(_), Term::Lam(Lambda::Abs { .. })) => true,
            (MachineValue::Bool(b), Term::Bool(Bools::True)) => *b,
            (MachineValue::Bool(b), Term::Bool(Bools::False)) => !*b,
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::machine::{code, Vm};
    use crate::backbone::machine::Machine;
    use crate::languages::lambda::stlc::testing::parse;

    fn compile(source: &str) -> Result<Program, CompileError> {
        StlcCompiler::compile(&parse(source))
    }

    fn run(source: &str) -> Option<MachineValue> {
        Vm::execute(&compile(source).unwrap()).value
    }

    #[test]
    fn application_of_identities() {
        let id = || Instr::Closure(code(vec![Instr::Access(0)]));

        assert_eq!(
            compile("(λx:A->A. x) (λy:A. y)").unwrap(),
            Program::new(vec![id(), id(), Instr::Apply])
        );
    }

    #[test]
    fn variables_become_de_bruijn_indices() {
        let inner = |index| {
            Program::new(vec![Instr::Closure(code(vec![Instr::Closure(code(vec![
                Instr::Access(index),
            ]))]))])
        };

        assert_eq!(compile("λx:A. λy:A. x").unwrap(), inner(1));
        assert_eq!(compile("λx:A. λy:A. y").unwrap(), inner(0));
        assert_eq!(compile("λx:A. λx:A. x").unwrap(), inner(0)); // sombreamento
    }

    #[test]
    fn booleans_are_constants() {
        assert_eq!(compile("true").unwrap(), Program::new(vec![Instr::Bool(true)]));
        assert_eq!(compile("false").unwrap(), Program::new(vec![Instr::Bool(false)]));
    }

    #[test]
    fn conditionals_compile_to_branches() {
        assert_eq!(
            compile("if true then false else true").unwrap(),
            Program::new(vec![
                Instr::Bool(true),
                Instr::Branch(code(vec![Instr::Bool(false)]), code(vec![Instr::Bool(true)])),
            ])
        );
    }

    #[test]
    fn branches_run_in_the_same_environment() {
        // λb. λx. if b then x else x: `x` é o índice 0 e `b` é o índice 1 nos dois ramos
        let program = compile("λb:Bool. λx:A. if b then x else b").unwrap();
        let branch = Instr::Branch(
            code(vec![Instr::Access(0)]),
            code(vec![Instr::Access(1)]),
        );
        let expected = Program::new(vec![Instr::Closure(code(vec![Instr::Closure(code(vec![
            Instr::Access(1),
            branch,
        ]))]))]);
        assert_eq!(program, expected);
    }

    #[test]
    fn free_variables_fail_to_compile() {
        assert_eq!(
            compile("λx:A. y").unwrap_err(),
            CompileError::UnboundVariable { name: "y".into() }
        );
    }

    #[test]
    fn types_are_erased() {
        assert_eq!(
            compile("λx:A. x").unwrap(),
            compile("λx:(A->B)->C. x").unwrap()
        );
    }

    #[test]
    fn compiled_programs_run_on_the_vm() {
        assert!(matches!(
            run("(λf:A->A. λx:A. f x) (λy:A. y)"),
            Some(MachineValue::Closure(_))
        ));
        assert_eq!(
            run("(λb:Bool. if b then false else true) true"),
            Some(MachineValue::Bool(false))
        );
    }

    #[test]
    fn the_untaken_branch_never_runs() {
        assert_eq!(run("if true then true else (true true)"), Some(MachineValue::Bool(true)));
    }

    #[test]
    fn applying_a_boolean_gets_stuck() {
        assert_eq!(run("true false"), None);
    }
}

impl From<LambdaCompileError> for CompileError {
    fn from(error: LambdaCompileError) -> Self {
        match error {
            LambdaCompileError::UnboundVariable { name } => Self::UnboundVariable { name },
        }
    }
}
