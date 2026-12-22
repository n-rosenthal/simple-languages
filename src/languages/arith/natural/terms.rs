//! Termos de `typed-arith` (TAPL, fig. 3-2) e das suas extensões.
//!
//! ```text
//! t  ::= true | false | if t then t else t | 0 | succ t | pred t | iszero t
//!      | not t | t ⊕ t                     (extensões)
//! v  ::= true | false | nv
//! nv ::= 0 | succ nv
//! ```
//!
//! O termo é a composição dos fragmentos `Bools`, `Nats` e `Operators` (ver
//! [`crate::features`]): este módulo só liga os três ao tipo `Term`.
//!
//! Há um único tipo de termo para toda a família. Uma linguagem *estende* a
//! outra aceitando mais construções (o lexer da linguagem básica não produz
//! `+`), então todo termo da básica é, sem conversão, um termo da estendida.

use std::fmt;

use crate::backbone::render::outline::Outline;
use crate::backbone::semantics::OrderPolicy;
use crate::backbone::ToLatex;
use crate::features::bools::{fmt_bools, latex_bools, outline_bools, Bools, HasBools};
use crate::features::nats::{
    fmt_nats, latex_nats, numeral, numeral_value, outline_nats, HasNats, Nats,
};
use crate::features::operators::{
    fmt_ops, latex_ops, outline_ops, HasOperators, Operators,
};
use crate::features::term::FamilyTerm;

pub use crate::features::nats::MAX_NAT;
pub use crate::features::operators::{BinaryOp, Construct};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    Bool(Bools<Term>),
    Nat(Nats<Term>),
    /// `not t` e `t1 ⊕ t2` (extensões)
    Op(Operators<Term>),
}

impl HasBools for Term {
    fn from_bools(node: Bools<Self>) -> Self {
        Self::Bool(node)
    }
    fn as_bools(&self) -> Option<&Bools<Self>> {
        match self {
            Self::Bool(n) => Some(n),
            _ => None,
        }
    }
}

impl HasNats for Term {
    fn from_nats(node: Nats<Self>) -> Self {
        Self::Nat(node)
    }
    fn as_nats(&self) -> Option<&Nats<Self>> {
        match self {
            Self::Nat(n) => Some(n),
            _ => None,
        }
    }
}

impl HasOperators for Term {
    fn from_ops(node: Operators<Self>) -> Self {
        Self::Op(node)
    }
    fn as_ops(&self) -> Option<&Operators<Self>> {
        match self {
            Self::Op(n) => Some(n),
            _ => None,
        }
    }
}

impl FamilyTerm for Term {
    /// `v ::= true | false | nv`.
    fn is_value(&self) -> bool {
        self.bool_value().is_some() || self.is_numeric_value()
    }

    /// Um operando de um operador prefixo: só os átomos dispensam parênteses.
    fn is_atom(&self) -> bool {
        self.is_value()
    }
}

impl Term {
    pub fn boolean(value: bool) -> Self {
        Self::Bool(if value { Bools::True } else { Bools::False })
    }

    pub fn if_then_else(condition: Term, then_branch: Term, else_branch: Term) -> Self {
        Self::Bool(Bools::If(Box::new(condition), Box::new(then_branch), Box::new(else_branch)))
    }

    pub fn zero() -> Self {
        Self::Nat(Nats::Zero)
    }

    pub fn succ(term: Term) -> Self {
        Self::Nat(Nats::Succ(Box::new(term)))
    }

    pub fn pred(term: Term) -> Self {
        Self::Nat(Nats::Pred(Box::new(term)))
    }

    pub fn is_zero(term: Term) -> Self {
        Self::Nat(Nats::IsZero(Box::new(term)))
    }

    pub fn not(term: Term) -> Self {
        Self::Op(Operators::Not(Box::new(term)))
    }

    pub fn binary(op: BinaryOp, lhs: Term, rhs: Term) -> Self {
        Self::Op(Operators::Binary { op, lhs: Box::new(lhs), rhs: Box::new(rhs) })
    }

    /// O numeral `n`: `succ (... (succ 0))`.
    pub fn numeral(n: usize) -> Self {
        numeral(n)
    }

    /// `nv ::= 0 | succ nv`.
    pub fn is_numeric_value(&self) -> bool {
        self.numeral_value().is_some()
    }

    /// O `n` de um valor numérico `succ^n 0`.
    pub fn numeral_value(&self) -> Option<usize> {
        numeral_value(self)
    }

    pub fn bool_value(&self) -> Option<bool> {
        match self.as_bools()? {
            Bools::True => Some(true),
            Bools::False => Some(false),
            _ => None,
        }
    }

    /// O AST, com os filhos na ordem do texto (ver `common::outline`).
    pub fn outline(&self) -> Outline {
        let sub = |t: &Term| t.outline();
        match self {
            Self::Bool(n) => outline_bools(n, &sub),
            Self::Nat(n) => outline_nats(n, &sub),
            Self::Op(n) => outline_ops(n, &sub),
        }
    }
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Bool(n) => fmt_bools(n, f),
            Self::Nat(n) => fmt_nats(n, f),
            Self::Op(n) => fmt_ops(n, f),
        }
    }
}

impl ToLatex for Term {
    fn to_latex(&self) -> String {
        match self {
            Self::Bool(n) => latex_bools(n),
            Self::Nat(n) => latex_nats(n),
            Self::Op(n) => latex_ops(n),
        }
    }
}

/// A ordem em que `construct` visita os filhos, sob a política `P`.
pub fn order_of<P: OrderPolicy<Construct>>(construct: Construct) -> crate::backbone::semantics::Order {
    P::order(&construct)
}
