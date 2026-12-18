//! Termos de `typed-arith` (TAPL, fig. 3-2) e das suas extensões.
//!
//! ```text
//! t  ::= true | false | if t then t else t | 0 | succ t | pred t | iszero t
//!      | not t | t ⊕ t                     (extensões)
//! v  ::= true | false | nv
//! nv ::= 0 | succ nv
//! ```
//!
//! Há um único tipo de termo para toda a família. Uma linguagem *estende* a
//! outra aceitando mais construções (o lexer da linguagem básica não produz
//! `+`), então todo termo da básica é, sem conversão, um termo da estendida.

use std::fmt;

use super::types::Type;
use crate::backbone::render::outline::Outline;
use crate::backbone::semantics::order::OrderPolicy;

/// O maior valor que as operações `+` e `*` produzem. Os numerais são cadeias
/// de `succ`, e uma conta como `100 * 100` criaria um termo de 10 000 níveis,
/// que estoura a pilha em qualquer função recursiva sobre ele (inclusive no
/// navegador). A conta *satura* em `MAX_NAT`, e a máquina faz o mesmo.
pub const MAX_NAT: usize = 256;

/// As construções com mais de um filho, para as [relações de ordem](OrderPolicy).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Construct {
    /// `if`: condição, ramo `then`, ramo `else` (só a tipagem usa esta ordem;
    /// na avaliação a condição vem sempre primeiro e só um ramo executa).
    If,
    Add,
    Mul,
    Sub,
    Lt,
    Eq,
    And,
    Or,
}

pub use crate::languages::arith::operator::BinaryOp;

impl BinaryOp {
    pub fn construct(self) -> Construct {
        match self {
            Self::Add => Construct::Add,
            Self::Mul => Construct::Mul,
            Self::Sub => Construct::Sub,
            Self::LessThan => Construct::Lt,
            Self::Equal => Construct::Eq,
            Self::And => Construct::And,
            Self::Or => Construct::Or,
        }
    }

    /// O tipo dos dois operandos.
    pub fn operand_type(self) -> Type {
        match self {
            Self::Add | Self::Mul | Self::Sub | Self::LessThan | Self::Equal => Type::Nat,
            Self::And | Self::Or => Type::Bool,
        }
    }

    pub fn result_type(self) -> Type {
        match self {
            Self::Add | Self::Mul | Self::Sub => Type::Nat,
            Self::LessThan | Self::Equal | Self::And | Self::Or => Type::Bool,
        }
    }

    /// `v1 ⊕ v2` para dois valores, ou `None` se os valores não servem ao
    /// operador (`true + 1`): o termo está travado.
    pub fn apply(self, lhs: &Term, rhs: &Term) -> Option<Term> {
        match self.operand_type() {
            Type::Nat => {
                let (n, m) = (lhs.numeral_value()?, rhs.numeral_value()?);
                Some(match self {
                    Self::Add => Term::numeral(n.saturating_add(m).min(MAX_NAT)),
                    Self::Mul => Term::numeral(n.saturating_mul(m).min(MAX_NAT)),
                    Self::Sub => Term::numeral(n.saturating_sub(m)),
                    Self::LessThan => Term::boolean(n < m),
                    _ => Term::boolean(n == m),
                })
            }
            Type::Bool => {
                let (a, b) = (lhs.bool_value()?, rhs.bool_value()?);
                Some(Term::boolean(if self == Self::And { a && b } else { a || b }))
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    True,
    False,
    If { condition: Box<Term>, then_branch: Box<Term>, else_branch: Box<Term> },
    Zero,
    Succ(Box<Term>),
    Pred(Box<Term>),
    IsZero(Box<Term>),
    /// `not t` (extensão)
    Not(Box<Term>),
    /// `t1 ⊕ t2` (extensão)
    Binary { op: BinaryOp, lhs: Box<Term>, rhs: Box<Term> },
}

impl Term {
    pub fn boolean(value: bool) -> Self {
        if value {
            Self::True
        } else {
            Self::False
        }
    }

    pub fn if_then_else(condition: Term, then_branch: Term, else_branch: Term) -> Self {
        Self::If {
            condition: Box::new(condition),
            then_branch: Box::new(then_branch),
            else_branch: Box::new(else_branch),
        }
    }

    pub fn succ(term: Term) -> Self {
        Self::Succ(Box::new(term))
    }

    pub fn pred(term: Term) -> Self {
        Self::Pred(Box::new(term))
    }

    pub fn is_zero(term: Term) -> Self {
        Self::IsZero(Box::new(term))
    }

    pub fn not(term: Term) -> Self {
        Self::Not(Box::new(term))
    }

    pub fn binary(op: BinaryOp, lhs: Term, rhs: Term) -> Self {
        Self::Binary { op, lhs: Box::new(lhs), rhs: Box::new(rhs) }
    }

    /// O numeral `n`: `succ (... (succ 0))`.
    pub fn numeral(n: usize) -> Self {
        (0..n).fold(Self::Zero, |term, _| Self::succ(term))
    }

    /// `nv ::= 0 | succ nv`.
    pub fn is_numeric_value(&self) -> bool {
        self.numeral_value().is_some()
    }

    /// O `n` de um valor numérico `succ^n 0`.
    pub fn numeral_value(&self) -> Option<usize> {
        let mut n = 0;
        let mut term = self;
        loop {
            match term {
                Term::Zero => return Some(n),
                Term::Succ(inner) => {
                    n += 1;
                    term = inner;
                }
                _ => return None,
            }
        }
    }

    pub fn bool_value(&self) -> Option<bool> {
        match self {
            Term::True => Some(true),
            Term::False => Some(false),
            _ => None,
        }
    }

    /// `v ::= true | false | nv`.
    pub fn is_value(&self) -> bool {
        self.bool_value().is_some() || self.is_numeric_value()
    }
}

/// Os que cabem como operando sem parênteses: valores e aplicações de
/// operadores prefixos (que ligam mais forte que os binários).
fn is_simple(term: &Term) -> bool {
    matches!(term, Term::True | Term::False | Term::Succ(_) | Term::Pred(_) | Term::IsZero(_) | Term::Not(_))
        || term.is_numeric_value()
}

/// Um operando de um operador prefixo: só os átomos dispensam parênteses.
fn is_atom(term: &Term) -> bool {
    matches!(term, Term::True | Term::False) || term.is_numeric_value()
}

fn operand(f: &mut fmt::Formatter<'_>, term: &Term, simple: fn(&Term) -> bool) -> fmt::Result {
    if simple(term) {
        write!(f, "{term}")
    } else {
        write!(f, "({term})")
    }
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(n) = self.numeral_value() {
            return write!(f, "{n}");
        }

        match self {
            Self::True => write!(f, "true"),
            Self::False => write!(f, "false"),
            Self::If { condition, then_branch, else_branch } => {
                write!(f, "if {condition} then {then_branch} else {else_branch}")
            }
            Self::Zero => write!(f, "0"),
            Self::Succ(t) => {
                write!(f, "succ ")?;
                operand(f, t, is_atom)
            }
            Self::Pred(t) => {
                write!(f, "pred ")?;
                operand(f, t, is_atom)
            }
            Self::IsZero(t) => {
                write!(f, "iszero ")?;
                operand(f, t, is_atom)
            }
            Self::Not(t) => {
                write!(f, "not ")?;
                operand(f, t, is_atom)
            }
            Self::Binary { op, lhs, rhs } => {
                operand(f, lhs, is_simple)?;
                write!(f, " {} ", op.symbol())?;
                operand(f, rhs, is_simple)
            }
        }
    }
}

/// A ordem em que `construct` visita os filhos, sob a política `P`.
pub fn order_of<P: OrderPolicy<Construct>>(construct: Construct) -> crate::backbone::semantics::Order {
    P::order(&construct)
}

impl Term {
    /// O AST, com os filhos na ordem do texto (ver `common::outline`).
    pub fn outline(&self) -> Outline {
        match self {
            Term::True => Outline::leaf("true"),
            Term::False => Outline::leaf("false"),
            Term::Zero => Outline::leaf("0"),
            Term::If { condition, then_branch, else_branch } => Outline::new(
                "if",
                vec![condition.outline(), then_branch.outline(), else_branch.outline()],
            ),
            Term::Succ(t) => Outline::new("succ", vec![t.outline()]),
            Term::Pred(t) => Outline::new("pred", vec![t.outline()]),
            Term::IsZero(t) => Outline::new("iszero", vec![t.outline()]),
            Term::Not(t) => Outline::new("not", vec![t.outline()]),
            Term::Binary { op, lhs, rhs } => {
                Outline::new(op.symbol(), vec![lhs.outline(), rhs.outline()])
            }
        }
    }
}
