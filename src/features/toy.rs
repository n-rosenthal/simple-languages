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
use super::exceptions::*;
use super::fix::*;
use super::recursive::*;
use super::records::*;
use super::refs::*;
use super::variants::*;
use super::term::FamilyTerm;
pub use super::ty::{mu, tvar, variant_ty, Ty};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Toy {
    Lam(Lambda<Toy, Ty>),
    Bool(Bools<Toy>),
    Let(Lets<Toy>),
    Pair(Pairs<Toy>),
    Rec(Records<Toy>),
    Var(Variants<Toy, Ty>),
    Ref(Refs<Toy>),
    Exc(Exceptions<Toy>),
    Mu(Recursive<Toy, Ty>),
    Fixp(Fix<Toy>),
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

pub fn new_ref(t: Toy) -> Toy {
    Toy::Ref(Refs::Ref(Box::new(t)))
}
pub fn deref(t: Toy) -> Toy {
    Toy::Ref(Refs::Deref(Box::new(t)))
}
pub fn assign(target: Toy, value: Toy) -> Toy {
    Toy::Ref(Refs::Assign(Box::new(target), Box::new(value)))
}
pub fn loc(n: usize) -> Toy {
    Toy::Ref(Refs::Loc(n))
}
pub fn raise(t: Toy) -> Toy {
    Toy::Exc(Exceptions::Raise(Box::new(t)))
}
pub fn try_catch(body: Toy, handler: Toy) -> Toy {
    Toy::Exc(Exceptions::Try { body: Box::new(body), handler: Box::new(handler) })
}
pub fn fix(t: Toy) -> Toy {
    Toy::Fixp(Fix::Fix(Box::new(t)))
}
pub fn fold(ty: Ty, t: Toy) -> Toy {
    Toy::Mu(Recursive::Fold { ann: ty, body: Box::new(t) })
}
pub fn unfold(ty: Ty, t: Toy) -> Toy {
    Toy::Mu(Recursive::Unfold { ann: ty, body: Box::new(t) })
}
pub fn tag(label: &str, payload: Toy, ty: Ty) -> Toy {
    Toy::Var(Variants::Tag { label: label.into(), payload: Box::new(payload), ann: ty })
}
pub fn arm(label: &str, binder: &str, body: Toy) -> Toy {
    Toy::Var(Variants::Arm { label: label.into(), binder: binder.into(), body: Box::new(body) })
}
pub fn case(scrutinee: Toy, arms: Vec<Toy>) -> Toy {
    Toy::Var(Variants::Case { scrutinee: Box::new(scrutinee), arms })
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
            Self::Var(n) => fmt_variants(n, f),
            Self::Ref(n) => fmt_refs(n, f),
            Self::Exc(n) => fmt_exceptions(n, f),
            Self::Mu(n) => fmt_recursive(n, f),
            Self::Fixp(n) => fmt_fix(n, f),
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
            Self::Var(n) => latex_variants(n),
            Self::Ref(n) => latex_refs(n),
            Self::Exc(n) => latex_exceptions(n),
            Self::Mu(n) => latex_recursive(n),
            Self::Fixp(n) => latex_fix(n),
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
            Self::Var(Variants::Tag { payload, .. }) => payload.is_value(),
            Self::Var(_) => false,
            Self::Ref(n) => matches!(n, Refs::Loc(_)),
            Self::Exc(_) => false,
            Self::Mu(Recursive::Fold { body, .. }) => body.is_value(),
            Self::Mu(_) => false,
            Self::Fixp(_) => false,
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
                | Self::Var(Variants::Tag { .. })
                | Self::Ref(Refs::Loc(_))
        )
    }
    fn is_open(&self) -> bool {
        matches!(
            self,
            Self::Lam(Lambda::Abs { .. }) | Self::Bool(Bools::If(..)) | Self::Let(Lets::Let { .. })
                | Self::Var(Variants::Case { .. } | Variants::Arm { .. })
                | Self::Exc(_)
                | Self::Mu(_)
                | Self::Fixp(_)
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
impl HasVariants<Ty> for Toy {
    fn from_variants(node: Variants<Self, Ty>) -> Self {
        Self::Var(node)
    }
    fn as_variants(&self) -> Option<&Variants<Self, Ty>> {
        match self {
            Self::Var(n) => Some(n),
            _ => None,
        }
    }
}
impl HasRefs for Toy {
    fn from_refs(node: Refs<Self>) -> Self {
        Self::Ref(node)
    }
    fn as_refs(&self) -> Option<&Refs<Self>> {
        match self {
            Self::Ref(n) => Some(n),
            _ => None,
        }
    }
    fn unit() -> Self {
        Self::Let(Lets::Unit)
    }
}
impl HasExceptions for Toy {
    fn from_exceptions(node: Exceptions<Self>) -> Self {
        Self::Exc(node)
    }
    fn as_exceptions(&self) -> Option<&Exceptions<Self>> {
        match self {
            Self::Exc(n) => Some(n),
            _ => None,
        }
    }
}
impl HasRecursive<Ty> for Toy {
    fn from_recursive(node: Recursive<Self, Ty>) -> Self {
        Self::Mu(node)
    }
    fn as_recursive(&self) -> Option<&Recursive<Self, Ty>> {
        match self {
            Self::Mu(n) => Some(n),
            _ => None,
        }
    }
}
impl HasFix for Toy {
    fn from_fix(node: Fix<Self>) -> Self {
        Self::Fixp(node)
    }
    fn as_fix(&self) -> Option<&Fix<Self>> {
        match self {
            Self::Fixp(n) => Some(n),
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
            Self::Var(n) => children_variants(n),
            Self::Ref(n) => children_refs(n),
            Self::Exc(n) => children_exceptions(n),
            Self::Mu(n) => children_recursive(n),
            Self::Fixp(n) => children_fix(n),
        }
    }
    fn binder(&self) -> Option<Binder<'_>> {
        match self {
            Self::Lam(n) => binder_lambda(n),
            Self::Let(n) => binder_lets(n),
            Self::Var(n) => binder_variants(n),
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
            Self::Var(n) => rebuild_variants(n, binder, children),
            Self::Ref(n) => rebuild_refs(n, children),
            Self::Exc(n) => rebuild_exceptions(n, children),
            Self::Mu(n) => rebuild_recursive(n, children),
            Self::Fixp(n) => rebuild_fix(n, children),
        }
    }
    fn same_node(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Lam(a), Self::Lam(b)) => same_node_lambda(a, b),
            (Self::Bool(a), Self::Bool(b)) => same_node_bools(a, b),
            (Self::Let(a), Self::Let(b)) => same_node_lets(a, b),
            (Self::Pair(a), Self::Pair(b)) => same_node_pairs(a, b),
            (Self::Rec(a), Self::Rec(b)) => same_node_records(a, b),
            (Self::Var(a), Self::Var(b)) => same_node_variants(a, b),
            (Self::Ref(a), Self::Ref(b)) => same_node_refs(a, b),
            (Self::Exc(a), Self::Exc(b)) => same_node_exceptions(a, b),
            (Self::Mu(a), Self::Mu(b)) => same_node_recursive(a, b),
            (Self::Fixp(a), Self::Fixp(b)) => same_node_fix(a, b),
            _ => false,
        }
    }
}

// --- semântica ---------------------------------------------------------------------

crate::compose_rules! {
    pub enum StepRule {
        Let(LetStepRule), Lam(ByValueRule), Bool(BoolStepRule), Pair(PairStepRule), Rec(RecordStepRule),
        Var(VariantStepRule), Ref(RefStepRule), Exc(ExceptionStepRule), Mu(RecursiveStepRule), Fixp(FixStepRule)
    }
}
crate::compose_rules! {
    pub enum EvalRule {
        Let(LetEvalRule), Lam(LamEvalRule), Value(ValueRule), Bool(BoolEvalRule),
        Pair(PairEvalRule), Rec(RecordEvalRule), Var(VariantEvalRule), Ref(RefEvalRule), Exc(ExceptionEvalRule), Mu(RecursiveEvalRule), Fixp(FixEvalRule)
    }
}
crate::compose_rules! {
    pub enum TypingRule {
        Let(LetTypingRule), Lam(LamTypingRule), Bool(BoolTypingRule),
        Pair(PairTypingRule), Rec(RecordTypingRule), Var(VariantTypingRule), Ref(RefTypingRule), Exc(ExceptionTypingRule), Mu(RecursiveTypingRule), Fixp(FixTypingRule)
    }
}

/// A regra mais externa, o termo seguinte e o caminho do redex (sem armazenamento
/// visível: um `ref` aloca num armazenamento descartado).
pub fn step(t: &Toy) -> Option<(StepRule, Toy, Path)> {
    step_in(t, &mut Store::new())
}

/// O mesmo passo, sobre um armazenamento que ele pode ler e alterar.
pub fn step_in(t: &Toy, store: &mut Store<Toy>) -> Option<(StepRule, Toy, Path)> {
    // Um filho que levantou deixa o fragmento sem passo; a propagação é daqui.
    let mut raised: Option<Toy> = None;
    let result = if let Toy::Ref(n) = t {
        step_refs(n, store, &mut |s, st| match raised_value(s) {
            Some(v) => {
                raised = Some(v.clone());
                None
            }
            None => step_in(s, st).map(|(_, next, path)| (next, path)),
        })
        .map(|(r, t, p)| (r.into(), t, p))
    } else {
        let mut sub = |s: &Toy| match raised_value(s) {
            Some(v) => {
                raised = Some(v.clone());
                None
            }
            None => step_in(s, store).map(|(_, next, path)| (next, path)),
        };
        match t {
            Toy::Let(n) => step_lets(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Lam(n) => step_lambda(n, Strategy::Value { left_first: true }, &mut sub)
                .map(|(s, t, p)| (ByValueRule::of(s).into(), t, p)),
            Toy::Pair(n) => step_pairs(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Rec(n) => step_records(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Var(n) => step_variants(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Exc(n) => step_exceptions(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Mu(n) => step_recursive(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Fixp(n) => step_fix::<Toy, Ty>(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Toy::Ref(_) => unreachable!("handled above"),
        }
    };
    result.or_else(|| raised.map(|v| {
        let (r, t, p) = propagate(v);
        (r.into(), t, p)
    }))
}

#[derive(Debug, PartialEq, Eq)]
pub enum Failure {
    Lambda(LambdaEvalError<Toy>),
    Core(EvalError<Toy>),
    Pair(PairEvalError<Toy>),
    Record(RecordEvalError<Toy>),
    Variant(VariantEvalError<Toy>),
    Ref(RefEvalError<Toy>),
    Exception(ExceptionEvalError<Toy>),
    Recursive(RecursiveEvalError<Toy>),
    Fix(FixEvalError<Toy>),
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
impl From<FixEvalError<Toy>> for Failure {
    fn from(e: FixEvalError<Toy>) -> Self {
        Self::Fix(e)
    }
}
impl From<RecursiveEvalError<Toy>> for Failure {
    fn from(e: RecursiveEvalError<Toy>) -> Self {
        Self::Recursive(e)
    }
}
impl From<ExceptionEvalError<Toy>> for Failure {
    fn from(e: ExceptionEvalError<Toy>) -> Self {
        Self::Exception(e)
    }
}
impl Uncaught<Toy> for Failure {
    fn raised(&self) -> Option<&Toy> {
        match self {
            Self::Exception(ExceptionEvalError::Raised { value }) => Some(value),
            _ => None,
        }
    }
}
impl From<RefEvalError<Toy>> for Failure {
    fn from(e: RefEvalError<Toy>) -> Self {
        Self::Ref(e)
    }
}
impl From<VariantEvalError<Toy>> for Failure {
    fn from(e: VariantEvalError<Toy>) -> Self {
        Self::Variant(e)
    }
}
impl From<RecordEvalError<Toy>> for Failure {
    fn from(e: RecordEvalError<Toy>) -> Self {
        Self::Record(e)
    }
}

pub type Evaluation = Derivation<Eval<Toy, Toy>, EvalRule>;

pub fn eval(t: &Toy) -> Result<Evaluation, Located<Failure>> {
    eval_in(t, &mut Store::new())
}

pub fn eval_in(t: &Toy, store: &mut Store<Toy>) -> Result<Evaluation, Located<Failure>> {
    if let Toy::Ref(n) = t {
        return eval_refs(t, n, store, &mut |s, st| eval_in(s, st));
    }
    let mut sub = |s: &Toy| eval_in(s, store);
    match t {
        Toy::Let(n) => eval_lets(t, n, &mut sub),
        Toy::Bool(n) => eval_bools(t, n, &mut sub),
        Toy::Lam(n) => eval_lambda(t, n, true, &mut sub),
        Toy::Pair(n) => eval_pairs(t, n, &mut sub),
        Toy::Rec(n) => eval_records(t, n, &mut sub),
        Toy::Var(n) => eval_variants(t, n, &mut sub),
        Toy::Exc(n) => eval_exceptions(t, n, &mut sub),
        Toy::Mu(n) => eval_recursive(t, n, &mut sub),
        Toy::Fixp(n) => eval_fix::<Toy, Ty, _, _>(t, n, &mut sub),
        Toy::Ref(_) => unreachable!("handled above"),
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum TFailure {
    Lambda(LambdaTypeError<Ty>),
    Core(TypeError<Ty>),
    Pair(PairTypeError<Ty>),
    Record(RecordTypeError<Ty>),
    Variant(VariantTypeError<Ty>),
    Ref(RefTypeError<Ty>),
    Exception(ExceptionTypeError<Ty>),
    Recursive(RecursiveTypeError<Ty>),
    Fix(FixTypeError<Ty>),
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
impl From<FixTypeError<Ty>> for TFailure {
    fn from(e: FixTypeError<Ty>) -> Self {
        Self::Fix(e)
    }
}
impl From<RecursiveTypeError<Ty>> for TFailure {
    fn from(e: RecursiveTypeError<Ty>) -> Self {
        Self::Recursive(e)
    }
}
impl From<ExceptionTypeError<Ty>> for TFailure {
    fn from(e: ExceptionTypeError<Ty>) -> Self {
        Self::Exception(e)
    }
}
impl From<RefTypeError<Ty>> for TFailure {
    fn from(e: RefTypeError<Ty>) -> Self {
        Self::Ref(e)
    }
}
impl From<VariantTypeError<Ty>> for TFailure {
    fn from(e: VariantTypeError<Ty>) -> Self {
        Self::Variant(e)
    }
}
impl From<RecordTypeError<Ty>> for TFailure {
    fn from(e: RecordTypeError<Ty>) -> Self {
        Self::Record(e)
    }
}

pub type Typing = TypingDer<Toy, Ty, TypingRule>;

pub fn typ(ctx: &Context<Ty>, t: &Toy) -> Result<Typing, Located<TFailure>> {
    typ_in(ctx, &[], t)
}

/// `sigma` é o tipo do armazenamento (o tipo de cada endereço).
pub fn typ_in(ctx: &Context<Ty>, sigma: &[Ty], t: &Toy) -> Result<Typing, Located<TFailure>> {
    match t {
        Toy::Let(n) => type_lets(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Bool(n) => type_bools(t, ctx, n, Order::LeftToRight, &mut |s| typ_in(ctx, sigma, s)),
        Toy::Lam(n) => type_lambda(t, ctx, n, true, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Pair(n) => type_pairs(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Rec(n) => type_records(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Var(n) => type_variants(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Exc(n) => type_exceptions(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Mu(n) => type_recursive(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Fixp(n) => type_fix(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Toy::Ref(n) => type_refs(t, ctx, sigma, n, &mut |c, s| typ_in(c, sigma, s)),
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

/// Como `run`, mas devolve também o armazenamento final.
pub fn run_with_store(mut t: Toy) -> (Vec<&'static str>, Toy, Store<Toy>) {
    let mut store = Store::new();
    let mut rules = Vec::new();
    while let Some((rule, next, _)) = step_in(&t, &mut store) {
        rules.push(rule.name());
        t = next;
    }
    (rules, t, store)
}
