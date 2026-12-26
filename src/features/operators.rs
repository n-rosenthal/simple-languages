//! O fragmento dos operadores: `not` e os sete operadores binários.
//!
//! Os operadores binários são compartilhados pelas duas linguagens de `arith`.
//!
//! Os inteiros de 64 bits ([`integer`](super::integer)) e os naturais do
//! livro ([`natural`](super::natural)) têm os mesmos sete operadores, com o
//! mesmo símbolo, a mesma notação em LaTeX e a mesma precedência. O que muda
//! é o *significado*: a soma de inteiros dá a volta em 64 bits, a de naturais
//! satura. Por isso o enum e o que é só sintaxe moram aqui, e cada linguagem
//! acrescenta a sua tabela de casos (`impl BinaryOp` em `values.rs` e em
//! `natural/terms.rs`).

use std::fmt;

use crate::backbone::machine::{code, Instr, Prim};
use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::syntax::context::Context;
use crate::backbone::semantics::{Derivation, Eval, Order, Path, Rule, Typed};
use crate::backbone::syntax::frontend::{parse_binary, Level, ParseError, TokenStream};
use crate::backbone::syntax::source::Span;
use crate::backbone::ToLatex;

use super::bools::{Bools, HasBools};
use super::core::{EvalError, TypeError, TypingDer};
use super::nats::{numeral, numeral_value, HasNats, MAX_NAT};
use super::types::NatType;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BinaryOp {
    Add,
    Sub,
    Mul,
    LessThan,
    Equal,
    And,
    Or,
}

impl BinaryOp {
    pub const fn precedence(self) -> u8 {
        match self {
            Self::Or => 1,
            Self::And => 2,
            Self::Equal => 3,
            Self::LessThan => 4,
            Self::Add | Self::Sub => 5,
            Self::Mul => 6,
        }
    }

    pub const fn assoc(self) -> crate::backbone::syntax::frontend::Assoc {
        crate::backbone::syntax::frontend::Assoc::Left
    }

    pub const fn latex_str(self) -> &'static str {
        match self {
            Self::Add => "+",
            Self::Sub => "-",
            Self::Mul => r"\times",
            Self::LessThan => "<",
            Self::Equal => "=",
            Self::And => r"\wedge",
            Self::Or => r"\vee",
        }
    }

    /// Todos os operadores, na ordem em que aparecem na gramática.
    pub const ALL: [BinaryOp; 7] = [
        Self::Add,
        Self::Sub,
        Self::Mul,
        Self::LessThan,
        Self::Equal,
        Self::And,
        Self::Or,
    ];

    pub fn symbol(self) -> &'static str {
        match self {
            Self::Add => "+",
            Self::Sub => "-",
            Self::Mul => "*",
            Self::LessThan => "<",
            Self::Equal => "==",
            Self::And => "&&",
            Self::Or => "||",
        }
    }
}

impl fmt::Display for BinaryOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.symbol())
    }
}

impl ToLatex for BinaryOp {
    fn to_latex(&self) -> String {
        match self {
            Self::Add => "+".to_string(),
            Self::Sub => "-".to_string(),
            Self::Mul => r"\times".to_string(),
            Self::LessThan => "<".to_string(),
            Self::Equal => "=".to_string(),
            Self::And => r"\wedge".to_string(),
            Self::Or => r"\vee".to_string(),
        }
    }
}

// =============================================================================
// O fragmento
// =============================================================================

/// As construções com mais de um filho, para as relações de ordem.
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

    /// Os operandos são naturais ou booleanos?
    pub fn operand_is_nat(self) -> bool {
        !matches!(self, Self::And | Self::Or)
    }

    /// O resultado é natural ou booleano?
    pub fn result_is_nat(self) -> bool {
        matches!(self, Self::Add | Self::Mul | Self::Sub)
    }

    /// `v1 ⊕ v2` para dois valores, ou `None` se os valores não servem ao
    /// operador (`true + 1`): o termo está travado.
    pub fn fold<T: HasNats>(self, lhs: &T, rhs: &T) -> Option<T> {
        let boolean = |b| T::from_bools(if b { Bools::True } else { Bools::False });
        if self.operand_is_nat() {
            let (n, m) = (numeral_value(lhs)?, numeral_value(rhs)?);
            Some(match self {
                Self::Add => numeral(n.saturating_add(m).min(MAX_NAT)),
                Self::Mul => numeral(n.saturating_mul(m).min(MAX_NAT)),
                Self::Sub => numeral(n.saturating_sub(m)),
                Self::LessThan => boolean(n < m),
                _ => boolean(n == m),
            })
        } else {
            let (a, b) = (bool_value(lhs)?, bool_value(rhs)?);
            Some(boolean(if self == Self::And { a && b } else { a || b }))
        }
    }
}

fn bool_value<T: HasBools>(term: &T) -> Option<bool> {
    match term.as_bools()? {
        Bools::True => Some(true),
        Bools::False => Some(false),
        _ => None,
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Operators<T> {
    Not(Box<T>),
    Binary { op: BinaryOp, lhs: Box<T>, rhs: Box<T> },
}

pub trait HasOperators: HasNats {
    fn from_ops(node: Operators<Self>) -> Self;
    fn as_ops(&self) -> Option<&Operators<Self>>;
}

crate::rules! {
    pub enum OpStepRule {
        NotTrue => "E-NotTrue" { [] => r"\mathsf{not}\ \mathsf{true} \to \mathsf{false}" },
        NotFalse => "E-NotFalse" { [] => r"\mathsf{not}\ \mathsf{false} \to \mathsf{true}" },
        Not => "E-Not" { [r"t_1 \to t_1'"] => r"\mathsf{not}\ t_1 \to \mathsf{not}\ t_1'" },
        Op1 => "E-Op1" {
            [r"t \to t'", r"t\ \text{is the operand evaluated first}"]
                => r"\oplus(\ldots,\, t,\, \ldots) \to \oplus(\ldots,\, t',\, \ldots)"
        },
        Op2 => "E-Op2" {
            [r"t \to t'", r"v\ \text{(the operand evaluated first) is a value}"]
                => r"\oplus(\ldots,\, t,\, \ldots) \to \oplus(\ldots,\, t',\, \ldots)"
        },
        Add => "E-Plus" { [] => r"nv_1 + nv_2 \to nv_3" },
        Mul => "E-Times" { [] => r"nv_1 \times nv_2 \to nv_3" },
        Sub => "E-Minus" { [] => r"nv_1 - nv_2 \to nv_3" },
        Lt => "E-Lt" { [] => r"nv_1 < nv_2 \to b" },
        Eq => "E-EqNat" { [] => r"nv_1 = nv_2 \to b" },
        And => "E-And" { [] => r"b_1 \wedge b_2 \to b_3" },
        Or => "E-Or" { [] => r"b_1 \vee b_2 \to b_3" },
    }
}

crate::rules! {
    pub enum OpEvalRule {
        NotTrue => "B-NotTrue" {
            [r"t_1 \Downarrow \mathsf{true}"] => r"\mathsf{not}\ t_1 \Downarrow \mathsf{false}"
        },
        NotFalse => "B-NotFalse" {
            [r"t_1 \Downarrow \mathsf{false}"] => r"\mathsf{not}\ t_1 \Downarrow \mathsf{true}"
        },
        Add => "B-Plus" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 + t_2 \Downarrow nv_3"
        },
        Mul => "B-Times" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 \times t_2 \Downarrow nv_3"
        },
        Sub => "B-Minus" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 - t_2 \Downarrow nv_3"
        },
        Lt => "B-Lt" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 < t_2 \Downarrow b"
        },
        Eq => "B-EqNat" {
            [r"t_1 \Downarrow nv_1", r"t_2 \Downarrow nv_2"] => r"t_1 = t_2 \Downarrow b"
        },
        And => "B-And" {
            [r"t_1 \Downarrow b_1", r"t_2 \Downarrow b_2"] => r"t_1 \wedge t_2 \Downarrow b_3"
        },
        Or => "B-Or" {
            [r"t_1 \Downarrow b_1", r"t_2 \Downarrow b_2"] => r"t_1 \vee t_2 \Downarrow b_3"
        },
    }
}

crate::rules! {
    pub enum OpTypingRule {
        Not => "T-Not" {
            [r"\vdash t_1 : \mathsf{Bool}"] => r"\vdash \mathsf{not}\ t_1 : \mathsf{Bool}"
        },
        Add => "T-Plus" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 + t_2 : \mathsf{Nat}"
        },
        Mul => "T-Times" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 \times t_2 : \mathsf{Nat}"
        },
        Sub => "T-Minus" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 - t_2 : \mathsf{Nat}"
        },
        Lt => "T-Lt" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 < t_2 : \mathsf{Bool}"
        },
        Eq => "T-EqNat" {
            [r"\vdash t_1 : \mathsf{Nat}", r"\vdash t_2 : \mathsf{Nat}"]
                => r"\vdash t_1 = t_2 : \mathsf{Bool}"
        },
        And => "T-And" {
            [r"\vdash t_1 : \mathsf{Bool}", r"\vdash t_2 : \mathsf{Bool}"]
                => r"\vdash t_1 \wedge t_2 : \mathsf{Bool}"
        },
        Or => "T-Or" {
            [r"\vdash t_1 : \mathsf{Bool}", r"\vdash t_2 : \mathsf{Bool}"]
                => r"\vdash t_1 \vee t_2 : \mathsf{Bool}"
        },
    }
}

impl OpStepRule {
    fn compute(op: BinaryOp) -> Self {
        match op {
            BinaryOp::Add => Self::Add,
            BinaryOp::Mul => Self::Mul,
            BinaryOp::Sub => Self::Sub,
            BinaryOp::LessThan => Self::Lt,
            BinaryOp::Equal => Self::Eq,
            BinaryOp::And => Self::And,
            BinaryOp::Or => Self::Or,
        }
    }
}

impl OpEvalRule {
    fn compute(op: BinaryOp) -> Self {
        match op {
            BinaryOp::Add => Self::Add,
            BinaryOp::Mul => Self::Mul,
            BinaryOp::Sub => Self::Sub,
            BinaryOp::LessThan => Self::Lt,
            BinaryOp::Equal => Self::Eq,
            BinaryOp::And => Self::And,
            BinaryOp::Or => Self::Or,
        }
    }
}

impl OpTypingRule {
    fn compute(op: BinaryOp) -> Self {
        match op {
            BinaryOp::Add => Self::Add,
            BinaryOp::Mul => Self::Mul,
            BinaryOp::Sub => Self::Sub,
            BinaryOp::LessThan => Self::Lt,
            BinaryOp::Equal => Self::Eq,
            BinaryOp::And => Self::And,
            BinaryOp::Or => Self::Or,
        }
    }
}

/// A ordem em que cada construção visita os filhos (a política da linguagem).
pub type OrderOf = fn(Construct) -> Order;

// --- semântica estrutural ----------------------------------------------------

pub fn step_ops<T: HasOperators>(
    node: &Operators<T>,
    order: OrderOf,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(OpStepRule, T, Path)> {
    match node {
        Operators::Not(t) => match t.as_bools() {
            Some(Bools::True) => {
                Some((OpStepRule::NotTrue, T::from_bools(Bools::False), vec![]))
            }
            Some(Bools::False) => {
                Some((OpStepRule::NotFalse, T::from_bools(Bools::True), vec![]))
            }
            _ => {
                let (inner, mut path) = sub(t)?;
                path.insert(0, 0);
                Some((OpStepRule::Not, T::from_ops(Operators::Not(Box::new(inner))), path))
            }
        },
        Operators::Binary { op, lhs, rhs } => {
            // dois valores: calcula (ou trava, se não servem ao operador)
            if lhs.is_value() && rhs.is_value() {
                return op
                    .fold(&**lhs, &**rhs)
                    .map(|result| (OpStepRule::compute(*op), result, vec![]));
            }

            let left_first = order(op.construct()).left_first();
            let (first, second) = if left_first { (lhs, rhs) } else { (rhs, lhs) };

            // o operando visitado primeiro, até virar valor; depois o outro
            let (rule, reduced, mut path, is_first) = if !first.is_value() {
                let (inner, path) = sub(first)?;
                (OpStepRule::Op1, inner, path, true)
            } else {
                let (inner, path) = sub(second)?;
                (OpStepRule::Op2, inner, path, false)
            };

            let reduced_is_left = left_first == is_first;
            path.insert(0, if reduced_is_left { 0 } else { 1 });
            let next = if reduced_is_left {
                Operators::Binary { op: *op, lhs: Box::new(reduced), rhs: rhs.clone() }
            } else {
                Operators::Binary { op: *op, lhs: lhs.clone(), rhs: Box::new(reduced) }
            };
            Some((rule, T::from_ops(next), path))
        }
    }
}

// --- semântica natural -------------------------------------------------------

pub fn eval_ops<T, R, E>(
    term: &T,
    node: &Operators<T>,
    order: OrderOf,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasOperators,
    R: Rule + From<OpEvalRule>,
    E: From<EvalError<T>>,
{
    match node {
        Operators::Not(t) => {
            let inner = sub(t).map_err(|e| e.under(0))?;
            let (rule, value) = match bool_value(&inner.conclusion.value) {
                Some(true) => (OpEvalRule::NotTrue, T::from_bools(Bools::False)),
                Some(false) => (OpEvalRule::NotFalse, T::from_bools(Bools::True)),
                None => {
                    return Err(Located::at(
                        EvalError::ExpectedBool { operator: "not", found: inner.conclusion.value }
                            .into(),
                        vec![0],
                    ))
                }
            };
            Ok(Derivation::node(Eval { term: term.clone(), value }, rule.into(), vec![inner]))
        }
        Operators::Binary { op, lhs, rhs } => {
            let children = [&**lhs, &**rhs];
            let mut slots: [Option<Derivation<Eval<T, T>, R>>; 2] = [None, None];

            // avalia na ordem da linguagem; o primeiro erro é o do primeiro visitado
            for i in order(op.construct()).visit(2) {
                let derivation = sub(children[i]).map_err(|e| e.under(i))?;
                let value = &derivation.conclusion.value;
                let fits = if op.operand_is_nat() {
                    numeral_value(value).is_some()
                } else {
                    bool_value(value).is_some()
                };
                if !fits {
                    let found = value.clone();
                    let error = if op.operand_is_nat() {
                        EvalError::ExpectedNat { operator: op.symbol(), found }
                    } else {
                        EvalError::ExpectedBool { operator: op.symbol(), found }
                    };
                    return Err(Located::at(error.into(), vec![i]));
                }
                slots[i] = Some(derivation);
            }

            let [Some(left), Some(right)] = slots else { unreachable!("every child was visited") };
            let value = op
                .fold(&left.conclusion.value, &right.conclusion.value)
                .expect("operands were checked against the operator");
            Ok(Derivation::node(
                Eval { term: term.clone(), value },
                OpEvalRule::compute(*op).into(),
                vec![left, right],
            ))
        }
    }
}

// --- tipagem -----------------------------------------------------------------

pub fn type_ops<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Operators<T>,
    order: OrderOf,
    sub: &mut dyn FnMut(&T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasOperators,
    Ty: NatType,
    R: Rule + From<OpTypingRule>,
    E: From<TypeError<Ty>>,
{
    let closed = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Operators::Not(t) => {
            let inner = sub(t).map_err(|e| e.under(0))?;
            if !inner.conclusion.ty.is_subtype_of(&Ty::bool()) {
                return Err(Located::at(
TypeError::OperandMismatch {
                        operator: "not",
                        expected: Ty::bool(),
                        found: inner.conclusion.ty,
                    }.into(),
                    vec![0],
                ));
            }
            Ok(Derivation::node(closed(Ty::bool()), OpTypingRule::Not.into(), vec![inner]))
        }
        Operators::Binary { op, lhs, rhs } => {
            let children = [&**lhs, &**rhs];
            let mut slots: [Option<TypingDer<T, Ty, R>>; 2] = [None, None];
            let operand = if op.operand_is_nat() { Ty::nat() } else { Ty::bool() };

            for i in order(op.construct()).visit(2) {
                let derivation = sub(children[i]).map_err(|e| e.under(i))?;
                if !derivation.conclusion.ty.is_subtype_of(&operand) {
                    return Err(Located::at(
TypeError::OperandMismatch {
                            operator: op.symbol(),
                            expected: operand,
                            found: derivation.conclusion.ty,
                        }.into(),
                        vec![i],
                    ));
                }
                slots[i] = Some(derivation);
            }

            let [Some(left), Some(right)] = slots else { unreachable!("every child was visited") };
            let result = if op.result_is_nat() { Ty::nat() } else { Ty::bool() };
            Ok(Derivation::node(
                closed(result),
                OpTypingRule::compute(*op).into(),
                vec![left, right],
            ))
        }
    }
}

// --- compilação, impressão, AST ----------------------------------------------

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

pub fn compile_ops<T>(
    node: &Operators<T>,
    order: OrderOf,
    sub: &mut dyn FnMut(&T, &mut Vec<Instr>),
    out: &mut Vec<Instr>,
) {
    match node {
        Operators::Not(t) => {
            sub(t, out);
            out.push(Instr::Branch(code(vec![Instr::Bool(false)]), code(vec![Instr::Bool(true)])));
        }
        Operators::Binary { op, lhs, rhs } => {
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
            sub(lhs, &mut left);
            sub(rhs, &mut right);

            if order(op.construct()).left_first() {
                out.extend(left);
                out.extend(right);
                out.push(Instr::Prim(prim(*op)));
            } else {
                // a máquina precisa de `a` por baixo de `b`, mas avalia `b` antes:
                // (closure: a; #0; ⊕); b; apply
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

/// Os que cabem como operando de um operador binário sem parênteses.
fn is_simple<T: HasOperators>(term: &T) -> bool {
    term.is_atom()
        || matches!(term.as_nats(), Some(n) if !matches!(n, super::nats::Nats::Zero))
        || matches!(term.as_ops(), Some(Operators::Not(_)))
}

fn operand<T: HasOperators>(
    f: &mut fmt::Formatter<'_>,
    term: &T,
    simple: fn(&T) -> bool,
) -> fmt::Result {
    if simple(term) {
        write!(f, "{term}")
    } else {
        write!(f, "({term})")
    }
}

pub fn fmt_ops<T: HasOperators>(node: &Operators<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Operators::Not(t) => {
            write!(f, "not ")?;
            operand(f, &**t, T::is_atom)
        }
        Operators::Binary { op, lhs, rhs } => {
            operand(f, &**lhs, is_simple)?;
            write!(f, " {} ", op.symbol())?;
            operand(f, &**rhs, is_simple)
        }
    }
}

pub fn latex_ops<T: HasOperators>(node: &Operators<T>) -> String {
    let wrap = |t: &T, simple: bool| {
        if simple { t.to_latex() } else { format!("({})", t.to_latex()) }
    };
    match node {
        Operators::Not(t) => format!(r"\mathsf{{not}}\ {}", wrap(t, t.is_atom())),
        Operators::Binary { op, lhs, rhs } => format!(
            r"{} \mathbin{{{}}} {}",
            wrap(lhs, is_simple(&**lhs)),
            op.to_latex(),
            wrap(rhs, is_simple(&**rhs)),
        ),
    }
}

pub fn outline_ops<T>(node: &Operators<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Operators::Not(t) => Outline::new("not", vec![sub(t)]),
        Operators::Binary { op, lhs, rhs } => Outline::new(op.symbol(), vec![sub(lhs), sub(rhs)]),
    }
}

// --- parser ------------------------------------------------------------------

pub trait OpTokens: Copy + Eq + 'static {
    const NOT: Self;
    /// Os níveis de precedência, do mais fraco para o mais forte.
    const LEVELS: &'static [Level<Self, BinaryOp>];
}

pub trait OpNode: Sized {
    /// `start` é o span do `not`.
    fn not(inner: Self, start: Span) -> Self;
    /// Um nó binário começa onde o operando esquerdo começa.
    fn binary(op: BinaryOp, lhs: Self, rhs: Self) -> Self;
}

type Grammar<'a, N, K> = &'a dyn Fn(&mut TokenStream<'_, K>) -> Result<N, ParseError<K>>;

/// `not` e o seu operando; `None` se o próximo token não é `not`.
pub fn parse_op_prefixed<N: OpNode, K: OpTokens>(
    stream: &mut TokenStream<'_, K>,
    operand: Grammar<'_, N, K>,
) -> Option<Result<N, ParseError<K>>> {
    if stream.peek_kind()? != K::NOT {
        return None;
    }
    Some((|| {
        let start = stream.advance()?.span;
        Ok(N::not(operand(stream)?, start))
    })())
}

/// Os operadores binários sobre `operand` (a gramática dos prefixos); sem
/// nenhum dos tokens, é só `operand`.
pub fn parse_op_binary<N: OpNode, K: OpTokens>(
    stream: &mut TokenStream<'_, K>,
    operand: Grammar<'_, N, K>,
) -> Result<N, ParseError<K>> {
    parse_binary(stream, K::LEVELS, operand, &N::binary)
}

#[cfg(test)]
mod tests {
    //! `OpTerm` contém `Bools`, `Nats` e `Operators`: as funções dos dois
    //! primeiros fragmentos são as mesmas dos testes de `nats`, sem cópia.

    use super::*;
    use crate::backbone::semantics::{BigStep, EvalDerivation, Step, Transition, Typing};
    use crate::backbone::syntax::frontend::{delimited, lex, parse_complete, LexSpec, Words};
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::Scanner;
    use crate::features::bools::*;
    use crate::features::nats::*;
    use crate::features::core::ValueRule;
    use crate::features::term::FamilyTerm;
    use crate::features::types::BoolType;

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum OpTerm {
        Bool(Bools<OpTerm>),
        Nat(Nats<OpTerm>),
        Op(Operators<OpTerm>),
    }

    impl fmt::Display for OpTerm {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Bool(n) => fmt_bools(n, f),
                Self::Nat(n) => fmt_nats(n, f),
                Self::Op(n) => fmt_ops(n, f),
            }
        }
    }
    impl ToLatex for OpTerm {
        fn to_latex(&self) -> String {
            match self {
                Self::Bool(n) => latex_bools(n),
                Self::Nat(n) => latex_nats(n),
                Self::Op(n) => latex_ops(n),
            }
        }
    }
    impl FamilyTerm for OpTerm {
        fn is_value(&self) -> bool {
            matches!(self, Self::Bool(Bools::True | Bools::False)) || numeral_value(self).is_some()
        }
        fn is_atom(&self) -> bool {
            self.is_value()
        }
    }
    impl HasBools for OpTerm {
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
    impl HasNats for OpTerm {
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
    impl HasOperators for OpTerm {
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
    impl BoolNode for OpTerm {
        fn bools(node: Bools<Self>, _: Span) -> Self {
            Self::Bool(node)
        }
    }
    impl NatNode for OpTerm {
        fn nats(node: Nats<Self>, _: Span) -> Self {
            Self::Nat(node)
        }
    }
    impl OpNode for OpTerm {
        fn not(inner: Self, _: Span) -> Self {
            Self::Op(Operators::Not(Box::new(inner)))
        }
        fn binary(op: BinaryOp, lhs: Self, rhs: Self) -> Self {
            Self::Op(Operators::Binary { op, lhs: Box::new(lhs), rhs: Box::new(rhs) })
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    enum Tok {
        True,
        False,
        If,
        Then,
        Else,
        Integer,
        Succ,
        Pred,
        IsZero,
        Not,
        Plus,
        Minus,
        Star,
        Less,
        EqEq,
        AndAnd,
        OrOr,
        LParen,
        RParen,
    }
    impl BoolTokens for Tok {
        const TRUE: Self = Tok::True;
        const FALSE: Self = Tok::False;
        const IF: Self = Tok::If;
        const THEN: Self = Tok::Then;
        const ELSE: Self = Tok::Else;
    }
    impl NatTokens for Tok {
        const INTEGER: Self = Tok::Integer;
        const SUCC: Self = Tok::Succ;
        const PRED: Self = Tok::Pred;
        const ISZERO: Self = Tok::IsZero;
    }
    impl OpTokens for Tok {
        const NOT: Self = Tok::Not;
        const LEVELS: &'static [Level<Self, BinaryOp>] = &[
            Level::left(&[(Tok::OrOr, BinaryOp::Or)]),
            Level::left(&[(Tok::AndAnd, BinaryOp::And)]),
            Level::left(&[(Tok::EqEq, BinaryOp::Equal), (Tok::Less, BinaryOp::LessThan)]),
            Level::left(&[(Tok::Plus, BinaryOp::Add), (Tok::Minus, BinaryOp::Sub)]),
            Level::left(&[(Tok::Star, BinaryOp::Mul)]),
        ];
    }

    const SPEC: LexSpec<Tok> = LexSpec {
        keywords: &[
            ("true", Tok::True),
            ("false", Tok::False),
            ("if", Tok::If),
            ("then", Tok::Then),
            ("else", Tok::Else),
            ("succ", Tok::Succ),
            ("pred", Tok::Pred),
            ("iszero", Tok::IsZero),
            ("not", Tok::Not),
        ],
        symbols: &[
            ("==", Tok::EqEq),
            ("&&", Tok::AndAnd),
            ("||", Tok::OrOr),
            ("+", Tok::Plus),
            ("-", Tok::Minus),
            ("*", Tok::Star),
            ("<", Tok::Less),
            ("(", Tok::LParen),
            (")", Tok::RParen),
        ],
        integer: Some(Tok::Integer),
        words: Words::Reject("no variables"),
        ..LexSpec::EMPTY
    };

    type Stream<'a> = TokenStream<'a, Tok>;
    type PErr = ParseError<Tok>;

    fn term(stream: &mut Stream<'_>) -> Result<OpTerm, PErr> {
        parse_op_binary(stream, &prefixed)
    }

    fn prefixed(stream: &mut Stream<'_>) -> Result<OpTerm, PErr> {
        if let Some(parsed) = parse_nat_prefixed(stream, &prefixed) {
            return parsed;
        }
        if let Some(parsed) = parse_op_prefixed(stream, &prefixed) {
            return parsed;
        }
        atom(stream)
    }

    fn atom(stream: &mut Stream<'_>) -> Result<OpTerm, PErr> {
        if let Some(parsed) = parse_bool_atom(stream, &term) {
            return parsed;
        }
        if let Some(parsed) = parse_nat_atom(stream) {
            return parsed;
        }
        match stream.peek_kind() {
            Some(Tok::LParen) => delimited(stream, Tok::LParen, Tok::RParen, term),
            _ => Err(stream.unexpected()),
        }
    }

    fn t(source: &str) -> OpTerm {
        let lines = LineScanner::scan(source).unwrap();
        let tokens = lex(&SPEC, &lines).unwrap();
        parse_complete(&tokens, term).unwrap()
    }

    fn mixed(construct: Construct) -> Order {
        if construct == Construct::Add { Order::LeftToRight } else { Order::RightToLeft }
    }
    fn left_to_right(_: Construct) -> Order {
        Order::LeftToRight
    }
    fn right_to_left(_: Construct) -> Order {
        Order::RightToLeft
    }

    crate::compose_rules! { enum StepRule { Bool(BoolStepRule), Nat(NatStepRule), Op(OpStepRule) } }
    crate::compose_rules! {
        enum EvalRule { Value(ValueRule), Bool(BoolEvalRule), Nat(NatEvalRule), Op(OpEvalRule) }
    }
    crate::compose_rules! {
        enum TypingRule { Bool(BoolTypingRule), Nat(NatTypingRule), Op(OpTypingRule) }
    }

    struct Small<const R2L: bool>;
    impl<const R2L: bool> Step for Small<R2L> {
        type State = OpTerm;
        type Rule = StepRule;
        fn is_final(t: &OpTerm) -> bool {
            t.is_value()
        }
        fn step(t: &OpTerm) -> Option<Transition<StepRule, OpTerm>> {
            fn reduce(t: &OpTerm, order: OrderOf) -> Option<(StepRule, OpTerm, Path)> {
                let mut sub = |s: &OpTerm| reduce(s, order).map(|(_, t, p)| (t, p));
                match t {
                    OpTerm::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
                    OpTerm::Nat(n) => step_nats(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
                    OpTerm::Op(n) => step_ops(n, order, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
                }
            }
            let order: OrderOf = if R2L { right_to_left } else { left_to_right };
            let (rule, next, path) = reduce(t, order)?;
            Some(Transition::new(rule, t.clone(), next).at(path))
        }
    }

    struct Big(());
    impl Big {
        fn eval_with(term: &OpTerm, order: OrderOf) -> Result<EvalDerivation<Self>, EvalError<OpTerm>> {
            let mut sub = |s: &OpTerm| Self::eval_with(s, order).map_err(|e| Located::at(e, Vec::new()));
            match term {
                OpTerm::Bool(n) => eval_bools(term, n, &mut sub),
                OpTerm::Nat(n) => eval_nats(term, n, &mut sub),
                OpTerm::Op(n) => eval_ops(term, n, order, &mut sub),
            }
            .map_err(|l| l.error)
        }
    }
    impl BigStep for Big {
        type Term = OpTerm;
        type Value = OpTerm;
        type Rule = EvalRule;
        type Error = EvalError<OpTerm>;
        fn evaluate(term: &OpTerm) -> Result<EvalDerivation<Self>, Self::Error> {
            Self::eval_with(term, left_to_right)
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    enum Ty {
        Bool,
        Nat,
    }
    impl fmt::Display for Ty {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "{self:?}")
        }
    }
    impl crate::features::types::Subtyping for Ty {}
    impl BoolType for Ty {
        fn bool() -> Self {
            Ty::Bool
        }
    }
    impl NatType for Ty {
        fn nat() -> Self {
            Ty::Nat
        }
    }

    struct Typ;
    type Der = TypingDer<OpTerm, Ty, TypingRule>;
    impl Typ {
        fn locate(t: &OpTerm) -> Result<Der, Located<TypeError<Ty>>> {
            let mut sub = |s: &OpTerm| Self::locate(s);
            match t {
                OpTerm::Bool(n) => type_bools(t, &Context::empty(), n, Order::LeftToRight, &mut sub),
                OpTerm::Nat(n) => type_nats(t, &Context::empty(), n, &mut sub),
                OpTerm::Op(n) => type_ops(t, &Context::empty(), n, left_to_right, &mut sub),
            }
        }
    }
    impl Typing for Typ {
        type Term = OpTerm;
        type Type = Ty;
        type Rule = TypingRule;
        type Error = TypeError<Ty>;
        fn check(t: &OpTerm) -> Result<Der, Self::Error> {
            Self::locate(t).map_err(|l| l.error)
        }
    }

    fn value_of(source: &str) -> OpTerm {
        Big::evaluate(&t(source)).unwrap().conclusion.value
    }

    #[test]
    fn precedence_and_evaluation() {
        assert_eq!(value_of("1 + 2 * 3"), t("7"));
        assert_eq!(value_of("5 - 7"), t("0"));
        assert_eq!(value_of("not (1 < 2) || 2 == 2"), t("true"));
        assert_eq!(Typ::type_of(&t("1 + 2 * 3")).unwrap(), Ty::Nat);
        assert_eq!(Typ::type_of(&t("1 < 2 && true")).unwrap(), Ty::Bool);
    }

    #[test]
    fn products_saturate_at_the_limit() {
        assert_eq!(value_of("100 * 100"), numeral::<OpTerm>(MAX_NAT));
    }

    #[test]
    fn small_step_agrees_with_big_step() {
        for source in ["1 + 2 * 3", "not false && (1 == 1)", "if 1 < 2 then 5 - 2 else 0"] {
            let mut current = t(source);
            while let Some(step) = Small::<false>::step(&current) {
                current = step.to;
            }
            assert_eq!(current, value_of(source), "{source}");
        }
    }

    #[test]
    fn small_step_follows_the_chosen_order() {
        let term = t("(1 + 1) + (2 + 2)");
        let left = Small::<false>::step(&term).unwrap();
        assert_eq!(left.to.to_string(), "2 + (2 + 2)");
        let right = Small::<true>::step(&term).unwrap();
        assert_eq!(right.to.to_string(), "(1 + 1) + 4");
    }

    #[test]
    fn the_order_policy_decides_which_operand_error_comes_first() {
        let term = t("(succ true) + (iszero 0)");
        let left = Big::eval_with(&term, left_to_right).unwrap_err().to_string();
        let right = Big::eval_with(&term, right_to_left).unwrap_err().to_string();
        assert_eq!(left, "`succ` expects a number, found `true`");
        assert_eq!(right, "`+` expects a number, found `true`");
        // `mixed` visits `+` left to right and everything else right to left
        assert_eq!(mixed(Construct::Add), Order::LeftToRight);
    }

    #[test]
    fn ill_typed_operands_are_located() {
        let error = Typ::locate(&t("1 + true")).unwrap_err();
        assert_eq!(error.path, vec![1]);
        assert_eq!(error.error.to_string(), "`+` expects a Nat operand, found `Bool`");
    }

    #[test]
    fn printing_parenthesises_non_simple_operands() {
        assert_eq!(t("(1 + 2) * 3").to_string(), "(1 + 2) * 3");
        assert_eq!(t("not true && false").to_string(), "not true && false");
    }

    #[test]
    fn composed_rules_end_with_the_operator_rules() {
        let names: Vec<_> = StepRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(names.last(), Some(&"E-Or"));
        assert!(names.contains(&"E-Plus"));
    }
}
