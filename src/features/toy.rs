//! Uma linguagem de brinquedo só para testes: junta `Bools`, `Lambda<_, Ty>`,
//! `Lets`, `Pairs` e `Records`. Cada função de semântica só despacha para o
//! fragmento; os termos se montam com as funções deste módulo (não há parser).

use std::fmt;

use crate::backbone::render::outline::Located;
use crate::backbone::semantics::{Derivation, Eval, Order, Path, Rule};
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::syntax::context::Context;
use crate::backbone::ToLatex;

use super::bools::*;
use super::core::{EvalError, TypeError, TypingDer, ValueRule};
use super::lambda::*;
use super::lets::*;
use super::pairs::*;
use super::records::*;
use super::term::FamilyTerm;
use super::types::{BoolType, UnitType};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Toy {
    Lam(Lambda<Toy, Ty>),
    Bool(Bools<Toy>),
    Let(Lets<Toy>),
    Pair(Pairs<Toy>),
    Rec(Records<Toy>),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Ty {
    Bool,
    Unit,
    Arrow(Box<Ty>, Box<Ty>),
    Prod(Box<Ty>, Box<Ty>),
    /// A ordem dos campos não importa para a igualdade (campos ordenados).
    Record(Vec<(String, Ty)>),
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Ty::Bool => write!(f, "Bool"),
            Ty::Unit => write!(f, "Unit"),
            Ty::Arrow(a, b) => write!(f, "({a})->{b}"),
            Ty::Prod(a, b) => write!(f, "{a}*{b}"),
            Ty::Record(fields) => {
                let inner: Vec<_> = fields.iter().map(|(l, t)| format!("{l}:{t}")).collect();
                write!(f, "{{{}}}", inner.join(", "))
            }
        }
    }
}
impl Annotation for Ty {
    fn plain(&self) -> String {
        format!(":{self}")
    }
    fn latex(&self) -> String {
        format!("{{:}}{self}")
    }
}
impl ArrowType for Ty {
    fn arrow(from: Self, to: Self) -> Self {
        Ty::Arrow(Box::new(from), Box::new(to))
    }
    fn as_arrow(&self) -> Option<(&Self, &Self)> {
        match self {
            Ty::Arrow(a, b) => Some((a, b)),
            _ => None,
        }
    }
}
impl BoolType for Ty {
    fn bool() -> Self {
        Ty::Bool
    }
}
impl UnitType for Ty {
    fn unit() -> Self {
        Ty::Unit
    }
}
impl ProdType for Ty {
    fn prod(a: Self, b: Self) -> Self {
        Ty::Prod(Box::new(a), Box::new(b))
    }
    fn as_prod(&self) -> Option<(&Self, &Self)> {
        match self {
            Ty::Prod(a, b) => Some((a, b)),
            _ => None,
        }
    }
}
impl RecordType for Ty {
    fn record(mut fields: Vec<(String, Self)>) -> Self {
        fields.sort_by(|a, b| a.0.cmp(&b.0));
        Ty::Record(fields)
    }
    fn field(&self, label: &str) -> Option<&Self> {
        match self {
            Ty::Record(fields) => fields.iter().find(|(l, _)| l == label).map(|(_, t)| t),
            _ => None,
        }
    }
    fn is_record(&self) -> bool {
        matches!(self, Ty::Record(_))
    }
}

// --- construtores ---------------------------------------------------------------

pub fn var(name: &str) -> Toy {
    Toy::Lam(Lambda::Var(name.into()))
}
pub fn abs(param: &str, ty: Ty, body: Toy) -> Toy {
    Toy::Lam(Lambda::Abs { param: param.into(), ann: ty, body: Box::new(body) })
}
pub fn app(func: Toy, arg: Toy) -> Toy {
    Toy::Lam(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
}
pub fn tru() -> Toy {
    Toy::Bool(Bools::True)
}
pub fn fls() -> Toy {
    Toy::Bool(Bools::False)
}
pub fn unit() -> Toy {
    Toy::Let(Lets::Unit)
}
pub fn if_(c: Toy, t: Toy, e: Toy) -> Toy {
    Toy::Bool(Bools::If(Box::new(c), Box::new(t), Box::new(e)))
}
pub fn pair(a: Toy, b: Toy) -> Toy {
    Toy::Pair(Pairs::Pair(Box::new(a), Box::new(b)))
}
pub fn fst(t: Toy) -> Toy {
    Toy::Pair(Pairs::Fst(Box::new(t)))
}
pub fn snd(t: Toy) -> Toy {
    Toy::Pair(Pairs::Snd(Box::new(t)))
}
pub fn record(fields: Vec<(&str, Toy)>) -> Toy {
    Toy::Rec(Records::Record(fields.into_iter().map(|(l, t)| (l.to_string(), t)).collect()))
}
pub fn proj(t: Toy, label: &str) -> Toy {
    Toy::Rec(Records::Proj(Box::new(t), label.into()))
}

// --- o termo ----------------------------------------------------------------------

impl fmt::Display for Toy {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Lam(n) => fmt_lambda(n, f),
            Self::Bool(n) => fmt_bools(n, f),
            Self::Let(n) => fmt_lets(n, f),
            Self::Pair(n) => fmt_pairs(n, f),
            Self::Rec(n) => fmt_records(n, f),
        }
    }
}
impl ToLatex for Toy {
    fn to_latex(&self) -> String {
        match self {
            Self::Lam(n) => latex_lambda(n),
            Self::Bool(n) => latex_bools(n),
            Self::Let(n) => latex_lets(n),
            Self::Pair(n) => latex_pairs(n),
            Self::Rec(n) => latex_records(n),
        }
    }
}
impl FamilyTerm for Toy {
    fn is_value(&self) -> bool {
        match self {
            Self::Lam(n) => matches!(n, Lambda::Abs { .. }),
            Self::Bool(n) => matches!(n, Bools::True | Bools::False),
            Self::Let(n) => matches!(n, Lets::Unit),
            Self::Pair(Pairs::Pair(a, b)) => a.is_value() && b.is_value(),
            Self::Pair(_) => false,
            Self::Rec(Records::Record(fields)) => fields.iter().all(|(_, t)| t.is_value()),
            Self::Rec(_) => false,
        }
    }
    fn is_atom(&self) -> bool {
        matches!(
            self,
            Self::Lam(Lambda::Var(_))
                | Self::Bool(Bools::True | Bools::False)
                | Self::Let(Lets::Unit)
                | Self::Pair(Pairs::Pair(..))
                | Self::Rec(Records::Record(_))
        )
    }
    fn is_open(&self) -> bool {
        matches!(
            self,
            Self::Lam(Lambda::Abs { .. }) | Self::Bool(Bools::If(..)) | Self::Let(Lets::Let { .. })
        )
    }
}
impl HasLambda<Ty> for Toy {
    fn from_lambda(node: Lambda<Self, Ty>) -> Self {
        Self::Lam(node)
    }
    fn as_lambda(&self) -> Option<&Lambda<Self, Ty>> {
        match self {
            Self::Lam(n) => Some(n),
            _ => None,
        }
    }
}
impl HasBools for Toy {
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
impl HasLets for Toy {
    fn from_lets(node: Lets<Self>) -> Self {
        Self::Let(node)
    }
    fn as_lets(&self) -> Option<&Lets<Self>> {
        match self {
            Self::Let(n) => Some(n),
            _ => None,
        }
    }
}
impl HasPairs for Toy {
    fn from_pairs(node: Pairs<Self>) -> Self {
        Self::Pair(node)
    }
    fn as_pairs(&self) -> Option<&Pairs<Self>> {
        match self {
            Self::Pair(n) => Some(n),
            _ => None,
        }
    }
}
impl HasRecords for Toy {
    fn from_records(node: Records<Self>) -> Self {
        Self::Rec(node)
    }
    fn as_records(&self) -> Option<&Records<Self>> {
        match self {
            Self::Rec(n) => Some(n),
            _ => None,
        }
    }
}
impl Syntax for Toy {
    fn as_var(&self) -> Option<&str> {
        match self {
            Self::Lam(n) => as_var_lambda(n),
            _ => None,
        }
    }
    fn var(name: String) -> Self {
        Self::Lam(Lambda::Var(name))
    }
    fn children(&self) -> Vec<&Self> {
        match self {
            Self::Lam(n) => children_lambda(n),
            Self::Bool(n) => children_bools(n),
            Self::Let(n) => children_lets(n),
            Self::Pair(n) => children_pairs(n),
            Self::Rec(n) => children_records(n),
        }
    }
    fn binder(&self) -> Option<Binder<'_>> {
        match self {
            Self::Lam(n) => binder_lambda(n),
            Self::Let(n) => binder_lets(n),
            _ => None,
        }
    }
    fn rebuild(&self, binder: Option<String>, children: Vec<Self>) -> Self {
        match self {
            Self::Lam(n) => rebuild_lambda(n, binder, children),
            Self::Bool(n) => rebuild_bools(n, children),
            Self::Let(n) => rebuild_lets(n, binder, children),
            Self::Pair(n) => rebuild_pairs(n, children),
            Self::Rec(n) => rebuild_records(n, children),
        }
    }
    fn same_node(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Lam(a), Self::Lam(b)) => same_node_lambda(a, b),
            (Self::Bool(a), Self::Bool(b)) => same_node_bools(a, b),
            (Self::Let(a), Self::Let(b)) => same_node_lets(a, b),
            (Self::Pair(a), Self::Pair(b)) => same_node_pairs(a, b),
            (Self::Rec(a), Self::Rec(b)) => same_node_records(a, b),
            _ => false,
        }
    }
}

// --- semântica ---------------------------------------------------------------------

crate::compose_rules! {
    pub enum StepRule {
        Let(LetStepRule), Lam(ByValueRule), Bool(BoolStepRule), Pair(PairStepRule), Rec(RecordStepRule)
    }
}
crate::compose_rules! {
    pub enum EvalRule {
        Let(LetEvalRule), Lam(LamEvalRule), Value(ValueRule), Bool(BoolEvalRule),
        Pair(PairEvalRule), Rec(RecordEvalRule)
    }
}
crate::compose_rules! {
    pub enum TypingRule {
        Let(LetTypingRule), Lam(LamTypingRule), Bool(BoolTypingRule),
        Pair(PairTypingRule), Rec(RecordTypingRule)
    }
}

/// A regra mais externa, o termo seguinte e o caminho do redex.
pub fn step(t: &Toy) -> Option<(StepRule, Toy, Path)> {
    let mut sub = |s: &Toy| step(s).map(|(_, next, path)| (next, path));
    match t {
        Toy::Let(n) => step_lets(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
        Toy::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
        Toy::Lam(n) => step_lambda(n, Strategy::Value { left_first: true }, &mut sub)
            .map(|(s, t, p)| (ByValueRule::of(s).into(), t, p)),
        Toy::Pair(n) => step_pairs(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
        Toy::Rec(n) => step_records(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum Failure {
    Lambda(LambdaEvalError<Toy>),
    Core(EvalError<Toy>),
    Pair(PairEvalError<Toy>),
    Record(RecordEvalError<Toy>),
}
impl From<LambdaEvalError<Toy>> for Failure {
    fn from(e: LambdaEvalError<Toy>) -> Self {
        Self::Lambda(e)
    }
}
impl From<EvalError<Toy>> for Failure {
    fn from(e: EvalError<Toy>) -> Self {
        Self::Core(e)
    }
}
impl From<PairEvalError<Toy>> for Failure {
    fn from(e: PairEvalError<Toy>) -> Self {
        Self::Pair(e)
    }
}
impl From<RecordEvalError<Toy>> for Failure {
    fn from(e: RecordEvalError<Toy>) -> Self {
        Self::Record(e)
    }
}

pub type Evaluation = Derivation<Eval<Toy, Toy>, EvalRule>;

pub fn eval(t: &Toy) -> Result<Evaluation, Located<Failure>> {
    let mut sub = |s: &Toy| eval(s);
    match t {
        Toy::Let(n) => eval_lets(t, n, &mut sub),
        Toy::Bool(n) => eval_bools(t, n, &mut sub),
        Toy::Lam(n) => eval_lambda(t, n, true, &mut sub),
        Toy::Pair(n) => eval_pairs(t, n, &mut sub),
        Toy::Rec(n) => eval_records(t, n, &mut sub),
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum TFailure {
    Lambda(LambdaTypeError<Ty>),
    Core(TypeError<Ty>),
    Pair(PairTypeError<Ty>),
    Record(RecordTypeError<Ty>),
}
impl From<LambdaTypeError<Ty>> for TFailure {
    fn from(e: LambdaTypeError<Ty>) -> Self {
        Self::Lambda(e)
    }
}
impl From<TypeError<Ty>> for TFailure {
    fn from(e: TypeError<Ty>) -> Self {
        Self::Core(e)
    }
}
impl From<PairTypeError<Ty>> for TFailure {
    fn from(e: PairTypeError<Ty>) -> Self {
        Self::Pair(e)
    }
}
impl From<RecordTypeError<Ty>> for TFailure {
    fn from(e: RecordTypeError<Ty>) -> Self {
        Self::Record(e)
    }
}

pub type Typing = TypingDer<Toy, Ty, TypingRule>;

pub fn typ(ctx: &Context<Ty>, t: &Toy) -> Result<Typing, Located<TFailure>> {
    match t {
        Toy::Let(n) => type_lets(t, ctx, n, &mut |c, s| typ(c, s)),
        Toy::Bool(n) => type_bools(t, ctx, n, Order::LeftToRight, &mut |s| typ(ctx, s)),
        Toy::Lam(n) => type_lambda(t, ctx, n, true, &mut |c, s| typ(c, s)),
        Toy::Pair(n) => type_pairs(t, ctx, n, &mut |c, s| typ(c, s)),
        Toy::Rec(n) => type_records(t, ctx, n, &mut |c, s| typ(c, s)),
    }
}

pub fn type_of(t: &Toy) -> Result<Ty, Located<TFailure>> {
    typ(&Context::empty(), t).map(|d| d.conclusion.ty)
}

/// Passos até a forma normal: os nomes das regras e o termo final.
pub fn run(mut t: Toy) -> (Vec<&'static str>, Toy) {
    let mut rules = Vec::new();
    while let Some((rule, next, _)) = step(&t) {
        rules.push(rule.name());
        t = next;
    }
    (rules, t)
}
