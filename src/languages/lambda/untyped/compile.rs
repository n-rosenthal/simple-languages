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

use std::fmt;
use std::marker::PhantomData;

use crate::backbone::machine::{code, Compile, Instr, Program, Value as MachineValue};
use crate::backbone::semantics::{LeftToRight, OrderPolicy};

use crate::backbone::render::outline::Located;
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

pub struct LambdaCompiler<O = LeftToRight>(PhantomData<fn() -> O>);

/// `names` guarda os binders em escopo, do mais externo ao mais interno:
/// o índice de de Bruijn é a distância até o último.
fn go<O: OrderPolicy<Construct>>(
    term: &Term,
    names: &mut Vec<String>,
    out: &mut Vec<Instr>,
) -> Result<(), Located<CompileError>> {
    match term {
        Term::Var(name) => {
            let position = names.iter().rposition(|bound| bound == name).ok_or_else(|| {
                Located::at(CompileError::UnboundVariable { name: name.clone() }, vec![])
            })?;
            out.push(Instr::Access(names.len() - 1 - position));
        }
        Term::Lambda { param, body } => {
            let mut inner = Vec::new();
            names.push(param.clone());
            let result = go::<O>(body, names, &mut inner);
            names.pop();
            result.map_err(|e| e.under(0))?;
            out.push(Instr::Closure(code(inner)));
        }
        Term::App { func, arg } => {
            if O::order(&Construct::App).left_first() {
                go::<O>(func, names, out).map_err(|e| e.under(0))?;
                go::<O>(arg, names, out).map_err(|e| e.under(1))?;
            } else {
                // o binder extra tem um nome que nenhuma variável do programa tem
                let mut inner = Vec::new();
                names.push(String::new());
                let result = go::<O>(func, names, &mut inner);
                names.pop();
                result.map_err(|e| e.under(0))?;
                inner.push(Instr::Access(0));
                inner.push(Instr::Apply);
                out.push(Instr::Closure(code(inner)));
                go::<O>(arg, names, out).map_err(|e| e.under(1))?;
            }
            out.push(Instr::Apply);
        }
    }
    Ok(())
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

    /// Uma closure corresponde a uma abstração (não há igualdade
    /// extensional entre funções).
    fn corresponds(machine: &MachineValue, source: &Term) -> bool {
        matches!((machine, source), (MachineValue::Closure(_), Term::Lambda { .. }))
    }
}
