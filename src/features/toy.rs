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
use super::records::*;
use super::refs::*;
use super::variants::*;
use super::term::FamilyTerm;
use super::types::{BoolType, Subtyping, UnitType};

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
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Ty {
    Bool,
    Unit,
    Arrow(Box<Ty>, Box<Ty>),
    Prod(Box<Ty>, Box<Ty>),
    /// A ordem dos campos não importa para a igualdade (campos ordenados).
    Record(Vec<(String, Ty)>),
    /// Alternativas ordenadas por etiqueta.
    Variant(Vec<(String, Ty)>),
    Ref(Box<Ty>),
    /// O tipo de `raise` (⊥), abaixo de todos.
    Bot,
    /// Acima de todos.
    Top,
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
            Ty::Ref(t) => write!(f, "Ref {t}"),
            Ty::Bot => write!(f, "Bot"),
            Ty::Top => write!(f, "Top"),
            Ty::Variant(alts) => {
                let inner: Vec<_> = alts.iter().map(|(l, t)| format!("{l}:{t}")).collect();
                write!(f, "<{}>", inner.join(", "))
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

impl ToLatex for Ty {
    fn to_latex(&self) -> String {
        self.to_string()
    }
}
impl VariantType for Ty {
    fn alternatives(&self) -> Option<&[(String, Self)]> {
        match self {
            Ty::Variant(alts) => Some(alts),
            _ => None,
        }
    }
}
impl RefType for Ty {
    fn reference(target: Self) -> Self {
        Ty::Ref(Box::new(target))
    }
    fn as_ref_type(&self) -> Option<&Self> {
        match self {
            Ty::Ref(t) => Some(t),
            _ => None,
        }
    }
}
impl ExceptionType for Ty {
    fn bottom() -> Self {
        Ty::Bot
    }
}

fn field<'a>(fields: &'a [(String, Ty)], label: &str) -> Option<&'a Ty> {
    fields.iter().find(|(l, _)| l == label).map(|(_, t)| t)
}

impl Ty {
    /// O maior tipo que serve onde qualquer um dos dois serve (o `∧` de TAPL 16.3).
    pub fn meet(a: &Ty, b: &Ty) -> Option<Ty> {
        use Ty::*;
        Some(match (a, b) {
            (Top, t) | (t, Top) => t.clone(),
            (Bot, _) | (_, Bot) => Bot,
            (Arrow(a1, a2), Arrow(b1, b2)) => {
                Arrow(Box::new(Ty::join(a1, b1)?), Box::new(Ty::meet(a2, b2)?))
            }
            (Prod(a1, a2), Prod(b1, b2)) => {
                Prod(Box::new(Ty::meet(a1, b1)?), Box::new(Ty::meet(a2, b2)?))
            }
            (Record(x), Record(y)) => {
                let mut fields = Vec::new();
                for (l, t) in x {
                    fields.push((l.clone(), match field(y, l) {
                        Some(u) => Ty::meet(t, u)?,
                        None => t.clone(),
                    }));
                }
                for (l, u) in y {
                    if field(x, l).is_none() {
                        fields.push((l.clone(), u.clone()));
                    }
                }
                fields.sort_by(|a, b| a.0.cmp(&b.0));
                Record(fields)
            }
            (Variant(x), Variant(y)) => {
                let mut alts = Vec::new();
                for (l, t) in x {
                    if let Some(u) = field(y, l) {
                        alts.push((l.clone(), Ty::meet(t, u)?));
                    }
                }
                if alts.is_empty() {
                    return None;
                }
                Variant(alts)
            }
            _ if a == b => a.clone(),
            _ => return None,
        })
    }
}

/// Subtipos de TAPL cap. 15: `Top`/`Bot`, largura e profundidade de registros,
/// variantes covariantes (menos alternativas é subtipo), flechas contravariantes
/// na entrada, `Ref` invariante.
impl Subtyping for Ty {
    fn is_subtype_of(&self, other: &Self) -> bool {
        use Ty::*;
        match (self, other) {
            (a, b) if a == b => true,
            (_, Top) | (Bot, _) => true,
            (Arrow(a1, a2), Arrow(b1, b2)) => b1.is_subtype_of(a1) && a2.is_subtype_of(b2),
            (Prod(a1, a2), Prod(b1, b2)) => a1.is_subtype_of(b1) && a2.is_subtype_of(b2),
            (Record(x), Record(y)) => y
                .iter()
                .all(|(l, u)| field(x, l).is_some_and(|t| t.is_subtype_of(u))),
            (Variant(x), Variant(y)) => x
                .iter()
                .all(|(l, t)| field(y, l).is_some_and(|u| t.is_subtype_of(u))),
            (Ref(a), Ref(b)) => a.is_subtype_of(b) && b.is_subtype_of(a),
            _ => false,
        }
    }

    fn join(a: &Self, b: &Self) -> Option<Self> {
        use Ty::*;
        if a.is_subtype_of(b) {
            return Some(b.clone());
        }
        if b.is_subtype_of(a) {
            return Some(a.clone());
        }
        Some(match (a, b) {
            (Arrow(a1, a2), Arrow(b1, b2)) => match Ty::meet(a1, b1) {
                Some(m) => Arrow(Box::new(m), Box::new(Ty::join(a2, b2)?)),
                None => Top,
            },
            (Prod(a1, a2), Prod(b1, b2)) => {
                Prod(Box::new(Ty::join(a1, b1)?), Box::new(Ty::join(a2, b2)?))
            }
            (Record(x), Record(y)) => {
                let mut fields = Vec::new();
                for (l, t) in x {
                    if let Some(u) = field(y, l) {
                        fields.push((l.clone(), Ty::join(t, u)?));
                    }
                }
                Record(fields)
            }
            (Variant(x), Variant(y)) => {
                let mut alts = Vec::new();
                for (l, t) in x {
                    alts.push((l.clone(), match field(y, l) {
                        Some(u) => Ty::join(t, u)?,
                        None => t.clone(),
                    }));
                }
                for (l, u) in y {
                    if field(x, l).is_none() {
                        alts.push((l.clone(), u.clone()));
                    }
                }
                alts.sort_by(|a, b| a.0.cmp(&b.0));
                Variant(alts)
            }
            // Só no toy: referências distintas não têm união, para que
            // `ArmTypeMismatch` e `TryMismatch` continuem alcançáveis nos testes
            // (TAPL diria `Top`).
            (Ref(_), Ref(_)) => return None,
            _ => Top,
        })
    }
}
pub fn variant_ty(mut alts: Vec<(&str, Ty)>) -> Ty {
    alts.sort_by(|a, b| a.0.cmp(b.0));
    Ty::Variant(alts.into_iter().map(|(l, t)| (l.to_string(), t)).collect())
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
            _ => false,
        }
    }
}

// --- semântica ---------------------------------------------------------------------

crate::compose_rules! {
    pub enum StepRule {
        Let(LetStepRule), Lam(ByValueRule), Bool(BoolStepRule), Pair(PairStepRule), Rec(RecordStepRule),
        Var(VariantStepRule), Ref(RefStepRule), Exc(ExceptionStepRule)
    }
}
crate::compose_rules! {
    pub enum EvalRule {
        Let(LetEvalRule), Lam(LamEvalRule), Value(ValueRule), Bool(BoolEvalRule),
        Pair(PairEvalRule), Rec(RecordEvalRule), Var(VariantEvalRule), Ref(RefEvalRule), Exc(ExceptionEvalRule)
    }
}
crate::compose_rules! {
    pub enum TypingRule {
        Let(LetTypingRule), Lam(LamTypingRule), Bool(BoolTypingRule),
        Pair(PairTypingRule), Rec(RecordTypingRule), Var(VariantTypingRule), Ref(RefTypingRule), Exc(ExceptionTypingRule)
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
