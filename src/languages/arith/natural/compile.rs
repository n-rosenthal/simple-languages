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

use crate::backbone::machine::{code, Compile, Instr, Prim, Program, Value as MachineValue};
use crate::backbone::semantics::OrderPolicy;

use super::terms::{BinaryOp, Term, MAX_NAT};
use super::variant::{Typed, Variant};

/// Nunca falha: a linguagem não tem variáveis. O tipo existe para o
/// contrato de `Compile`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CompileError {}

impl fmt::Display for CompileError {
    fn fmt(&self, _: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self {}
    }
}

impl std::error::Error for CompileError {}

pub struct TypedArithCompiler<V = Typed>(PhantomData<fn() -> V>);

fn prim(op: BinaryOp) -> Prim {
    match op {
        BinaryOp::Add => Prim::Add,
        BinaryOp::Mul => Prim::Mul,
        BinaryOp::Sub => Prim::Sub,
        BinaryOp::LessThan => Prim::Lt,
        BinaryOp::Equal => Prim::Eq,
        BinaryOp::And => Prim::And,
        BinaryOp::Or => Prim::Or,
    }
}

/// `x ↦ min(x, MAX_NAT)`, o corpo de uma closure.
fn saturate() -> Vec<Instr> {
    vec![
        Instr::Access(0),
        Instr::Int(MAX_NAT as i64),
        Instr::Prim(Prim::Lt),
        Instr::Branch(code(vec![Instr::Access(0)]), code(vec![Instr::Int(MAX_NAT as i64)])),
    ]
}

/// `x ↦ max(x, 0)`, o corpo de uma closure.
fn floor_at_zero() -> Vec<Instr> {
    vec![
        Instr::Access(0),
        Instr::Int(0),
        Instr::Prim(Prim::Lt),
        Instr::Branch(code(vec![Instr::Int(0)]), code(vec![Instr::Access(0)])),
    ]
}

impl<V: Variant> TypedArithCompiler<V> {
    fn go(term: &Term, out: &mut Vec<Instr>) {
        match term {
            Term::True => out.push(Instr::Bool(true)),
            Term::False => out.push(Instr::Bool(false)),
            Term::Zero => out.push(Instr::Int(0)),
            Term::If { condition, then_branch, else_branch } => {
                Self::go(condition, out);
                let (mut then_code, mut else_code) = (Vec::new(), Vec::new());
                Self::go(then_branch, &mut then_code);
                Self::go(else_branch, &mut else_code);
                out.push(Instr::Branch(code(then_code), code(else_code)));
            }
            Term::Succ(t) => {
                Self::go(t, out);
                out.push(Instr::Int(1));
                out.push(Instr::Prim(Prim::Add));
            }
            Term::IsZero(t) => {
                Self::go(t, out);
                out.push(Instr::Int(0));
                out.push(Instr::Prim(Prim::Eq));
            }
            Term::Pred(t) => {
                let body = vec![
                    Instr::Access(0),
                    Instr::Int(0),
                    Instr::Prim(Prim::Eq),
                    Instr::Branch(
                        code(vec![Instr::Int(0)]),
                        code(vec![Instr::Access(0), Instr::Int(1), Instr::Prim(Prim::Sub)]),
                    ),
                ];
                out.push(Instr::Closure(code(body)));
                Self::go(t, out);
                out.push(Instr::Apply);
            }
            Term::Not(t) => {
                Self::go(t, out);
                out.push(Instr::Branch(
                    code(vec![Instr::Bool(false)]),
                    code(vec![Instr::Bool(true)]),
                ));
            }
            Term::Binary { op, lhs, rhs } => {
                // o resultado passa por uma closure de pós-processamento, que
                // precisa estar na pilha *antes* dos operandos
                let post = match op {
                    BinaryOp::Add | BinaryOp::Mul => Some(saturate()),
                    BinaryOp::Sub => Some(floor_at_zero()),
                    _ => None,
                };
                if let Some(body) = &post {
                    out.push(Instr::Closure(code(body.clone())));
                }

                let (mut left, mut right) = (Vec::new(), Vec::new());
                Self::go(lhs, &mut left);
                Self::go(rhs, &mut right);

                if V::Eval::order(&op.construct()).left_first() {
                    out.extend(left);
                    out.extend(right);
                    out.push(Instr::Prim(prim(*op)));
                } else {
                    let mut body = left;
                    body.push(Instr::Access(0));
                    body.push(Instr::Prim(prim(*op)));
                    out.push(Instr::Closure(code(body)));
                    out.extend(right);
                    out.push(Instr::Apply);
                }

                if post.is_some() {
                    out.push(Instr::Apply);
                }
            }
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
        match (machine, source) {
            (MachineValue::Bool(b), Term::True) => *b,
            (MachineValue::Bool(b), Term::False) => !*b,
            (MachineValue::Int(n), term) => {
                term.numeral_value().map_or(false, |m| usize::try_from(*n) == Ok(m))
            }
            _ => false,
        }
    }
}
