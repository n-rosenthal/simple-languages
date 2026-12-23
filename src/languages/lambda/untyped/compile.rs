//! Compilação de `lambda` (call-by-value) para a linguagem de máquina
//! compartilhada: as variáveis viram índices de de Bruijn e a aplicação,
//! `função; argumento; apply` (esquerda → direita).
//!
//! Da direita para a esquerda o argumento precisa ser calculado antes da
//! função, mas a máquina quer a função *abaixo* dele na pilha. Como a função
//! pode ter variáveis livres, o truque é compilá-la dentro de uma closure que
//! recebe o argumento como `#0` (um binder extra, cujo índice desloca os das
//! variáveis livres em um):
//!
//! ```text
//!   (closure: função; #0; apply); argumento; apply
//! ```
//!
//! Termos abertos são rejeitados na compilação.

use std::marker::PhantomData;

use crate::backbone::machine::{Compile, Instr, Program, Value as MachineValue};
use crate::backbone::semantics::{LeftToRight, OrderPolicy};

use crate::backbone::render::outline::Located;
use crate::features::lambda::{compile_lambda, Lambda, LambdaCompileError};

use super::terms::{Construct, Term};

pub type CompileError = LambdaCompileError;

pub struct LambdaCompiler<O = LeftToRight>(PhantomData<fn() -> O>);

fn go<O: OrderPolicy<Construct>>(
    term: &Term,
    names: &mut Vec<String>,
    out: &mut Vec<Instr>,
) -> Result<(), Located<CompileError>> {
    let left_first = O::order(&Construct::App).left_first();
    let mut sub = |child: &Term, names: &mut Vec<String>, out: &mut Vec<Instr>| {
        go::<O>(child, names, out)
    };
    compile_lambda(term.node(), left_first, names, &mut sub, out)
}

impl<O: OrderPolicy<Construct>> Compile for LambdaCompiler<O> {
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

    fn corresponds(machine: &MachineValue, source: &Term) -> bool {
        matches!((machine, source.node()), (MachineValue::Closure(_), Lambda::Abs { .. }))
    }
}
