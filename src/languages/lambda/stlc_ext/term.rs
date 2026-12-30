//! O termo do `stlc-ext`: os fragmentos `Lambda`, `Bools`, `Lets`, `Pairs`,
//! `Records`, `Variants`, `Refs` e `Exceptions` compostos num só tipo. Cada função
//! de semântica só despacha para o fragmento do nó; o que é de todos (a
//! propagação de exceções, o armazenamento) fica aqui, uma vez.

use std::fmt;

use crate::backbone::render::outline::Located;
use crate::backbone::semantics::{Derivation, Eval, Order, Path};
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::syntax::context::Context;
use crate::backbone::ToLatex;

use crate::features::bools::*;
use crate::features::core::{EvalError, TypeError, TypingDer, ValueRule};
use crate::features::lambda::*;
use crate::features::lets::*;
use crate::features::pairs::*;
use crate::features::exceptions::*;
use crate::features::fix::*;
use crate::features::lists::*;
use crate::features::recursive::*;
use crate::features::records::*;
use crate::features::refs::*;
use crate::features::variants::*;
use crate::features::term::FamilyTerm;
pub use crate::features::ty::{mu, tvar, variant_ty, Ty};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    Lam(Lambda<Term, Ty>),
    Bool(Bools<Term>),
    Let(Lets<Term>),
    Pair(Pairs<Term>),
    Rec(Records<Term>),
    Var(Variants<Term, Ty>),
    Ref(Refs<Term>),
    Exc(Exceptions<Term>),
    Mu(Recursive<Term, Ty>),
    Fixp(Fix<Term>),
    Lst(Lists<Term, Ty>),
}

// --- construtores ---------------------------------------------------------------

pub fn var(name: &str) -> Term {
    Term::Lam(Lambda::Var(name.into()))
}
pub fn abs(param: &str, ty: Ty, body: Term) -> Term {
    Term::Lam(Lambda::Abs { param: param.into(), ann: ty, body: Box::new(body) })
}
pub fn app(func: Term, arg: Term) -> Term {
    Term::Lam(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
}
pub fn tru() -> Term {
    Term::Bool(Bools::True)
}
pub fn fls() -> Term {
    Term::Bool(Bools::False)
}
pub fn unit() -> Term {
    Term::Let(Lets::Unit)
}
pub fn if_(c: Term, t: Term, e: Term) -> Term {
    Term::Bool(Bools::If(Box::new(c), Box::new(t), Box::new(e)))
}
pub fn pair(a: Term, b: Term) -> Term {
    Term::Pair(Pairs::Pair(Box::new(a), Box::new(b)))
}
pub fn fst(t: Term) -> Term {
    Term::Pair(Pairs::Fst(Box::new(t)))
}
pub fn snd(t: Term) -> Term {
    Term::Pair(Pairs::Snd(Box::new(t)))
}
pub fn record(fields: Vec<(&str, Term)>) -> Term {
    Term::Rec(Records::Record(fields.into_iter().map(|(l, t)| (l.to_string(), t)).collect()))
}
pub fn proj(t: Term, label: &str) -> Term {
    Term::Rec(Records::Proj(Box::new(t), label.into()))
}

pub fn new_ref(t: Term) -> Term {
    Term::Ref(Refs::Ref(Box::new(t)))
}
pub fn deref(t: Term) -> Term {
    Term::Ref(Refs::Deref(Box::new(t)))
}
pub fn assign(target: Term, value: Term) -> Term {
    Term::Ref(Refs::Assign(Box::new(target), Box::new(value)))
}
pub fn loc(n: usize) -> Term {
    Term::Ref(Refs::Loc(n))
}
pub fn raise(t: Term) -> Term {
    Term::Exc(Exceptions::Raise(Box::new(t)))
}
pub fn try_catch(body: Term, handler: Term) -> Term {
    Term::Exc(Exceptions::Try { body: Box::new(body), handler: Box::new(handler) })
}
pub fn fix(t: Term) -> Term {
    Term::Fixp(Fix::Fix(Box::new(t)))
}
pub fn fold(ty: Ty, t: Term) -> Term {
    Term::Mu(Recursive::Fold { ann: ty, body: Box::new(t) })
}
pub fn unfold(ty: Ty, t: Term) -> Term {
    Term::Mu(Recursive::Unfold { ann: ty, body: Box::new(t) })
}
pub fn nil(elem: Ty) -> Term {
    Term::Lst(Lists::Nil { elem })
}
pub fn cons(elem: Ty, head: Term, tail: Term) -> Term {
    Term::Lst(Lists::Cons { elem, head: Box::new(head), tail: Box::new(tail) })
}
pub fn isnil(elem: Ty, list: Term) -> Term {
    Term::Lst(Lists::IsNil { elem, list: Box::new(list) })
}
pub fn head(elem: Ty, list: Term) -> Term {
    Term::Lst(Lists::Head { elem, list: Box::new(list) })
}
pub fn tail(elem: Ty, list: Term) -> Term {
    Term::Lst(Lists::Tail { elem, list: Box::new(list) })
}
pub fn let_in(binder: &str, bound: Term, body: Term) -> Term {
    Term::Let(Lets::Let { binder: binder.into(), bound: Box::new(bound), body: Box::new(body) })
}
pub fn tag(label: &str, payload: Term, ty: Ty) -> Term {
    Term::Var(Variants::Tag { label: label.into(), payload: Box::new(payload), ann: ty })
}
pub fn arm(label: &str, binder: &str, body: Term) -> Term {
    Term::Var(Variants::Arm { label: label.into(), binder: binder.into(), body: Box::new(body) })
}
pub fn case(scrutinee: Term, arms: Vec<Term>) -> Term {
    Term::Var(Variants::Case { scrutinee: Box::new(scrutinee), arms })
}

// --- o termo ----------------------------------------------------------------------

impl fmt::Display for Term {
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
            Self::Lst(n) => fmt_lists(n, f),
        }
    }
}
impl ToLatex for Term {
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
            Self::Lst(n) => latex_lists(n),
        }
    }
}
impl FamilyTerm for Term {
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
            Self::Lst(Lists::Nil { .. }) => true,
            Self::Lst(Lists::Cons { head, tail, .. }) => head.is_value() && tail.is_value(),
            Self::Lst(_) => false,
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
                | Self::Lst(Lists::Nil { .. })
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
impl HasLambda<Ty> for Term {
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
impl HasLets for Term {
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
impl HasPairs for Term {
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
impl HasRecords for Term {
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
impl HasVariants<Ty> for Term {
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
impl HasRefs for Term {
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
impl HasExceptions for Term {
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
impl HasRecursive<Ty> for Term {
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
impl HasFix for Term {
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
impl HasLists<Ty> for Term {
    fn from_lists(node: Lists<Self, Ty>) -> Self {
        Self::Lst(node)
    }
    fn as_lists(&self) -> Option<&Lists<Self, Ty>> {
        match self {
            Self::Lst(n) => Some(n),
            _ => None,
        }
    }
}
impl Syntax for Term {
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
            Self::Lst(n) => children_lists(n),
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
            Self::Lst(n) => rebuild_lists(n, children),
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
            (Self::Lst(a), Self::Lst(b)) => same_node_lists(a, b),
            _ => false,
        }
    }
}

// --- semântica ---------------------------------------------------------------------

crate::compose_rules! {
    pub enum StepRule {
        Let(LetStepRule), Lam(ByValueRule), Bool(BoolStepRule), Pair(PairStepRule), Rec(RecordStepRule),
        Var(VariantStepRule), Ref(RefStepRule), Exc(ExceptionStepRule), Mu(RecursiveStepRule), Fixp(FixStepRule), Lst(ListStepRule)
    }
}
crate::compose_rules! {
    pub enum EvalRule {
        Let(LetEvalRule), Lam(LamEvalRule), Value(ValueRule), Bool(BoolEvalRule),
        Pair(PairEvalRule), Rec(RecordEvalRule), Var(VariantEvalRule), Ref(RefEvalRule), Exc(ExceptionEvalRule), Mu(RecursiveEvalRule), Fixp(FixEvalRule), Lst(ListEvalRule)
    }
}
crate::compose_rules! {
    pub enum TypingRule {
        Let(LetTypingRule), Lam(LamTypingRule), Bool(BoolTypingRule),
        Pair(PairTypingRule), Rec(RecordTypingRule), Var(VariantTypingRule), Ref(RefTypingRule), Exc(ExceptionTypingRule), Mu(RecursiveTypingRule), Fixp(FixTypingRule), Lst(ListTypingRule)
    }
}

/// A regra mais externa, o termo seguinte e o caminho do redex (sem armazenamento
/// visível: um `ref` aloca num armazenamento descartado).
pub fn step(t: &Term) -> Option<(StepRule, Term, Path)> {
    step_in(t, &mut Store::new())
}

/// O mesmo passo, sobre um armazenamento que ele pode ler e alterar.
pub fn step_in(t: &Term, store: &mut Store<Term>) -> Option<(StepRule, Term, Path)> {
    // Um filho que levantou deixa o fragmento sem passo; a propagação é daqui.
    let mut raised: Option<Term> = None;
    let result = if let Term::Ref(n) = t {
        step_refs(n, store, &mut |s, st| match raised_value(s) {
            Some(v) => {
                raised = Some(v.clone());
                None
            }
            None => step_in(s, st).map(|(_, next, path)| (next, path)),
        })
        .map(|(r, t, p)| (r.into(), t, p))
    } else {
        let mut sub = |s: &Term| match raised_value(s) {
            Some(v) => {
                raised = Some(v.clone());
                None
            }
            None => step_in(s, store).map(|(_, next, path)| (next, path)),
        };
        match t {
            Term::Let(n) => step_lets(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Lam(n) => step_lambda(n, Strategy::Value { left_first: true }, &mut sub)
                .map(|(s, t, p)| (ByValueRule::of(s).into(), t, p)),
            Term::Pair(n) => step_pairs(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Rec(n) => step_records(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Var(n) => step_variants(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Exc(n) => step_exceptions(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Mu(n) => step_recursive(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Fixp(n) => step_fix::<Term, Ty>(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Lst(n) => step_lists(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            Term::Ref(_) => unreachable!("handled above"),
        }
    };
    result.or_else(|| raised.map(|v| {
        let (r, t, p) = propagate(v);
        (r.into(), t, p)
    }))
}

#[derive(Debug, PartialEq, Eq)]
pub enum EvalFailure {
    Lambda(LambdaEvalError<Term>),
    Core(EvalError<Term>),
    Pair(PairEvalError<Term>),
    Record(RecordEvalError<Term>),
    Variant(VariantEvalError<Term>),
    Ref(RefEvalError<Term>),
    Exception(ExceptionEvalError<Term>),
    Recursive(RecursiveEvalError<Term>),
    Fix(FixEvalError<Term>),
    List(ListEvalError<Term>),
    /// O passo grande aninhou demais (provavelmente diverge).
    TooDeep { limit: usize },
}
impl From<LambdaEvalError<Term>> for EvalFailure {
    fn from(e: LambdaEvalError<Term>) -> Self {
        Self::Lambda(e)
    }
}
impl From<EvalError<Term>> for EvalFailure {
    fn from(e: EvalError<Term>) -> Self {
        Self::Core(e)
    }
}
impl From<PairEvalError<Term>> for EvalFailure {
    fn from(e: PairEvalError<Term>) -> Self {
        Self::Pair(e)
    }
}
impl From<FixEvalError<Term>> for EvalFailure {
    fn from(e: FixEvalError<Term>) -> Self {
        Self::Fix(e)
    }
}
impl From<ListEvalError<Term>> for EvalFailure {
    fn from(e: ListEvalError<Term>) -> Self {
        Self::List(e)
    }
}
impl From<RecursiveEvalError<Term>> for EvalFailure {
    fn from(e: RecursiveEvalError<Term>) -> Self {
        Self::Recursive(e)
    }
}
impl From<ExceptionEvalError<Term>> for EvalFailure {
    fn from(e: ExceptionEvalError<Term>) -> Self {
        Self::Exception(e)
    }
}
impl Uncaught<Term> for EvalFailure {
    fn raised(&self) -> Option<&Term> {
        match self {
            Self::Exception(ExceptionEvalError::Raised { value }) => Some(value),
            _ => None,
        }
    }
}
impl From<RefEvalError<Term>> for EvalFailure {
    fn from(e: RefEvalError<Term>) -> Self {
        Self::Ref(e)
    }
}
impl From<VariantEvalError<Term>> for EvalFailure {
    fn from(e: VariantEvalError<Term>) -> Self {
        Self::Variant(e)
    }
}
impl From<RecordEvalError<Term>> for EvalFailure {
    fn from(e: RecordEvalError<Term>) -> Self {
        Self::Record(e)
    }
}

pub type Evaluation = Derivation<Eval<Term, Term>, EvalRule>;

pub fn eval(t: &Term) -> Result<Evaluation, Located<EvalFailure>> {
    eval_in(t, &mut Store::new())
}

/// Quantos níveis de derivação o passo grande aceita antes de desistir. Um termo que
/// diverge (`ω` com tipos recursivos, `fix (λx. x)`) aninharia sem fim e estouraria a
/// pilha; o passo pequeno, que tem combustível, é o que mostra a divergência.
pub const MAX_EVAL_DEPTH: usize = 160;

thread_local! {
    static EVAL_DEPTH: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Desconta um nível ao sair, também quando a avaliação falha.
struct DepthGuard;

impl Drop for DepthGuard {
    fn drop(&mut self) {
        EVAL_DEPTH.with(|d| d.set(d.get() - 1));
    }
}

pub fn eval_in(t: &Term, store: &mut Store<Term>) -> Result<Evaluation, Located<EvalFailure>> {
    let depth = EVAL_DEPTH.with(|d| {
        d.set(d.get() + 1);
        d.get()
    });
    let _guard = DepthGuard;
    if depth > MAX_EVAL_DEPTH {
        return Err(Located::at(EvalFailure::TooDeep { limit: MAX_EVAL_DEPTH }, vec![]));
    }
    if let Term::Ref(n) = t {
        return eval_refs(t, n, store, &mut |s, st| eval_in(s, st));
    }
    let mut sub = |s: &Term| eval_in(s, store);
    match t {
        Term::Let(n) => eval_lets(t, n, &mut sub),
        Term::Bool(n) => eval_bools(t, n, &mut sub),
        Term::Lam(n) => eval_lambda(t, n, true, &mut sub),
        Term::Pair(n) => eval_pairs(t, n, &mut sub),
        Term::Rec(n) => eval_records(t, n, &mut sub),
        Term::Var(n) => eval_variants(t, n, &mut sub),
        Term::Exc(n) => eval_exceptions(t, n, &mut sub),
        Term::Mu(n) => eval_recursive(t, n, &mut sub),
        Term::Fixp(n) => eval_fix::<Term, Ty, _, _>(t, n, &mut sub),
        Term::Lst(n) => eval_lists(t, n, &mut sub),
        Term::Ref(_) => unreachable!("handled above"),
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum TypeFailure {
    Lambda(LambdaTypeError<Ty>),
    Core(TypeError<Ty>),
    Pair(PairTypeError<Ty>),
    Record(RecordTypeError<Ty>),
    Variant(VariantTypeError<Ty>),
    Ref(RefTypeError<Ty>),
    Exception(ExceptionTypeError<Ty>),
    Recursive(RecursiveTypeError<Ty>),
    Fix(FixTypeError<Ty>),
    List(ListTypeError<Ty>),
}
impl From<LambdaTypeError<Ty>> for TypeFailure {
    fn from(e: LambdaTypeError<Ty>) -> Self {
        Self::Lambda(e)
    }
}
impl From<TypeError<Ty>> for TypeFailure {
    fn from(e: TypeError<Ty>) -> Self {
        Self::Core(e)
    }
}
impl From<PairTypeError<Ty>> for TypeFailure {
    fn from(e: PairTypeError<Ty>) -> Self {
        Self::Pair(e)
    }
}
impl From<FixTypeError<Ty>> for TypeFailure {
    fn from(e: FixTypeError<Ty>) -> Self {
        Self::Fix(e)
    }
}
impl From<ListTypeError<Ty>> for TypeFailure {
    fn from(e: ListTypeError<Ty>) -> Self {
        Self::List(e)
    }
}
impl From<RecursiveTypeError<Ty>> for TypeFailure {
    fn from(e: RecursiveTypeError<Ty>) -> Self {
        Self::Recursive(e)
    }
}
impl From<ExceptionTypeError<Ty>> for TypeFailure {
    fn from(e: ExceptionTypeError<Ty>) -> Self {
        Self::Exception(e)
    }
}
impl From<RefTypeError<Ty>> for TypeFailure {
    fn from(e: RefTypeError<Ty>) -> Self {
        Self::Ref(e)
    }
}
impl From<VariantTypeError<Ty>> for TypeFailure {
    fn from(e: VariantTypeError<Ty>) -> Self {
        Self::Variant(e)
    }
}
impl From<RecordTypeError<Ty>> for TypeFailure {
    fn from(e: RecordTypeError<Ty>) -> Self {
        Self::Record(e)
    }
}

pub type Typing = TypingDer<Term, Ty, TypingRule>;

pub fn typ(ctx: &Context<Ty>, t: &Term) -> Result<Typing, Located<TypeFailure>> {
    typ_in(ctx, &[], t)
}

/// `sigma` é o tipo do armazenamento (o tipo de cada endereço).
pub fn typ_in(ctx: &Context<Ty>, sigma: &[Ty], t: &Term) -> Result<Typing, Located<TypeFailure>> {
    match t {
        Term::Let(n) => type_lets(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Bool(n) => type_bools(t, ctx, n, Order::LeftToRight, &mut |s| typ_in(ctx, sigma, s)),
        Term::Lam(n) => type_lambda(t, ctx, n, true, &mut |c, s| typ_in(c, sigma, s)),
        Term::Pair(n) => type_pairs(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Rec(n) => type_records(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Var(n) => type_variants(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Exc(n) => type_exceptions(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Mu(n) => type_recursive(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Fixp(n) => type_fix(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Lst(n) => type_lists(t, ctx, n, &mut |c, s| typ_in(c, sigma, s)),
        Term::Ref(n) => type_refs(t, ctx, sigma, n, &mut |c, s| typ_in(c, sigma, s)),
    }
}

pub fn type_of(t: &Term) -> Result<Ty, Located<TypeFailure>> {
    typ(&Context::empty(), t).map(|d| d.conclusion.ty)
}

