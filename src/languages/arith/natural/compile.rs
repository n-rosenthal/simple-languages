//! Compilação de `typed-arith` e das suas extensões para a linguagem de
//! máquina compartilhada.
//!
//! Os numerais são inteiros da máquina e os booleanos, booleanos:
//!
//! ```text
//!   succ t    ⟹  t; 1; add
//!   iszero t  ⟹  t; 0; eq
//!   pred t    ⟹  (closure: #0 == 0 ? 0 : #0 - 1); t; apply
//!   not t     ⟹  t; branch (false | true)
//! ```
//!
//! O `pred` usa uma closure para usar o operando duas vezes sem avaliá-lo
//! duas vezes (a máquina não tem `dup`).
//!
//! Um operador binário `a ⊕ b` empilha os operandos na ordem de avaliação da
//! variante. Da esquerda para a direita é `a; b; ⊕`. Da direita para a
//! esquerda, a máquina precisa de `a` por baixo de `b` mas avaliar `b` antes:
//!
//! ```text
//!   (closure: a; #0; ⊕); b; apply
//! ```
//!
//! (a closure recebe `b` como `#0`; `a` não tem variáveis livres.)
//! `+` e `*` ainda passam por uma closure que satura o resultado em
//! [`MAX_NAT`], e `-` por outra que trunca em zero, como as semânticas.

use std::fmt;
use std::marker::PhantomData;

use crate::backbone::machine::{Compile, Instr, Program, Value as MachineValue};
use crate::features::bools::compile_bools;
use crate::features::nats::compile_nats;
use crate::features::operators::compile_ops;

use super::terms::{order_of, Term};
use super::variant::{Typed, Variant};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CompileError {}

impl fmt::Display for CompileError {
    fn fmt(&self, _: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self {}
    }
}

impl std::error::Error for CompileError {}

pub struct TypedArithCompiler<V = Typed>(PhantomData<fn() -> V>);

impl<V: Variant> TypedArithCompiler<V> {
    fn go(term: &Term, out: &mut Vec<Instr>) {
        let mut sub = |child: &Term, out: &mut Vec<Instr>| Self::go(child, out);
        match term {
            Term::Bool(n) => compile_bools(n, &mut sub, out),
            Term::Nat(n) => compile_nats(n, &mut sub, out),
            Term::Op(n) => compile_ops(n, order_of::<V::Eval>, &mut sub, out),
        }
    }
}

impl<V: Variant> Compile for TypedArithCompiler<V> {
    type Source = Term;
    type Value = Term;
    type Error = CompileError;

    fn compile(term: &Term) -> Result<Program, CompileError> {
        let mut out = Vec::new();
        Self::go(term, &mut out);
        Ok(Program::new(out))
    }

    fn corresponds(machine: &MachineValue, source: &Term) -> bool {
        match (machine, source.bool_value()) {
            (MachineValue::Bool(b), Some(value)) => *b == value,
            (MachineValue::Int(n), _) => {
                source.numeral_value().map_or(false, |m| usize::try_from(*n) == Ok(m))
            }
            _ => false,
        }
    }
}
