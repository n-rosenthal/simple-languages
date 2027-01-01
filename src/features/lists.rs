//! O fragmento `Lists`: listas (TAPL, cap. 11.11).
//!
//! ```text
//! t ::= nil[T] | cons[T] t t | isnil[T] t | head[T] t | tail[T] t        T ::= List T
//! v ::= nil[T] | cons[T] v v
//! ```
//!
//! Cada operação carrega o tipo `T` dos elementos (como o `as T` das variantes e o
//! `[T]` de `fold`), e assim cada termo tem um só tipo. A semântica é call-by-value,
//! da esquerda para a direita: `cons` avalia a cabeça e depois a cauda.
//!
//! ```text
//!   isnil[T] nil[T]  →  true            isnil[T] (cons[T] v1 v2)  →  false
//!   head[T] (cons[T] v1 v2)  →  v1      tail[T] (cons[T] v1 v2)   →  v2
//! ```
//!
//! `head[T] nil[T]` e `tail[T] nil[T]` não têm regra: o passo pequeno trava neles
//! (TAPL deixa a operação parcial) e o grande devolve [`ListEvalError`]. Por isso
//! "progresso" não vale para termos bem tipados que usam `head` ou `tail` de uma lista
//! vazia.
//!
//! **Tipos.** `List T` é covariante: com a política de subtipos, `S <: T` dá
//! `List S <: List T`. `cons[T] t1 t2` pede `t1 <: T` e `t2 <: List T`; `head[T]` dá
//! `T` e `tail[T]` dá `List T`.

use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;

use super::bools::{Bools, HasBools};
use super::core::TypingDer;
use super::term::FamilyTerm;
use super::types::{BoolType, Subtyping};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Lists<T, A> {
    /// `nil[T]`
    Nil { elem: A },
    /// `cons[T] t1 t2`
    Cons { elem: A, head: Box<T>, tail: Box<T> },
    /// `isnil[T] t`
    IsNil { elem: A, list: Box<T> },
    /// `head[T] t`
    Head { elem: A, list: Box<T> },
    /// `tail[T] t`
    Tail { elem: A, list: Box<T> },
}

pub trait HasLists<A>: FamilyTerm {
    fn from_lists(node: Lists<Self, A>) -> Self;
    fn as_lists(&self) -> Option<&Lists<Self, A>>;
}

/// O que o fragmento exige do tipo da linguagem: `List T`.
pub trait ListType: Clone + PartialEq + fmt::Display + Subtyping {
    fn list(elem: Self) -> Self;
    fn as_list(&self) -> Option<&Self>;
}

crate::rules! {
    pub enum ListStepRule {
        Cons1 => "E-Cons1" {
            [r"t_1 \to t_1'"] => r"\mathsf{cons}[T]\ t_1\ t_2 \to \mathsf{cons}[T]\ t_1'\ t_2"
        },
        Cons2 => "E-Cons2" {
            [r"t_2 \to t_2'"] => r"\mathsf{cons}[T]\ v_1\ t_2 \to \mathsf{cons}[T]\ v_1\ t_2'"
        },
        IsNilNil => "E-IsnilNil" {
            [] => r"\mathsf{isnil}[S]\ (\mathsf{nil}[T]) \to \mathsf{true}"
        },
        IsNilCons => "E-IsnilCons" {
            [] => r"\mathsf{isnil}[S]\ (\mathsf{cons}[T]\ v_1\ v_2) \to \mathsf{false}"
        },
        IsNil => "E-Isnil" {
            [r"t_1 \to t_1'"] => r"\mathsf{isnil}[T]\ t_1 \to \mathsf{isnil}[T]\ t_1'"
        },
        HeadCons => "E-HeadCons" {
            [] => r"\mathsf{head}[S]\ (\mathsf{cons}[T]\ v_1\ v_2) \to v_1"
        },
        Head => "E-Head" {
            [r"t_1 \to t_1'"] => r"\mathsf{head}[T]\ t_1 \to \mathsf{head}[T]\ t_1'"
        },
        TailCons => "E-TailCons" {
            [] => r"\mathsf{tail}[S]\ (\mathsf{cons}[T]\ v_1\ v_2) \to v_2"
        },
        Tail => "E-Tail" {
            [r"t_1 \to t_1'"] => r"\mathsf{tail}[T]\ t_1 \to \mathsf{tail}[T]\ t_1'"
        },
    }
}

crate::rules! {
    pub enum ListEvalRule {
        Nil => "E-Nil" { [] => r"\mathsf{nil}[T] \Downarrow \mathsf{nil}[T]" },
        Cons => "E-Cons" {
            [r"t_1 \Downarrow v_1", r"t_2 \Downarrow v_2"]
                => r"\mathsf{cons}[T]\ t_1\ t_2 \Downarrow \mathsf{cons}[T]\ v_1\ v_2"
        },
        IsNilNil => "E-IsnilNil" {
            [r"t_1 \Downarrow \mathsf{nil}[T]"] => r"\mathsf{isnil}[S]\ t_1 \Downarrow \mathsf{true}"
        },
        IsNilCons => "E-IsnilCons" {
            [r"t_1 \Downarrow \mathsf{cons}[T]\ v_1\ v_2"] => r"\mathsf{isnil}[S]\ t_1 \Downarrow \mathsf{false}"
        },
        HeadCons => "E-HeadCons" {
            [r"t_1 \Downarrow \mathsf{cons}[T]\ v_1\ v_2"] => r"\mathsf{head}[S]\ t_1 \Downarrow v_1"
        },
        TailCons => "E-TailCons" {
            [r"t_1 \Downarrow \mathsf{cons}[T]\ v_1\ v_2"] => r"\mathsf{tail}[S]\ t_1 \Downarrow v_2"
        },
    }
}

crate::rules! {
    pub enum ListTypingRule {
        Nil => "T-Nil" { [] => r"\Gamma \vdash \mathsf{nil}[T] : \mathsf{List}\ T" },
        Cons => "T-Cons" {
            [r"\Gamma \vdash t_1 : T", r"\Gamma \vdash t_2 : \mathsf{List}\ T"]
                => r"\Gamma \vdash \mathsf{cons}[T]\ t_1\ t_2 : \mathsf{List}\ T"
        },
        IsNil => "T-Isnil" {
            [r"\Gamma \vdash t_1 : \mathsf{List}\ T"] => r"\Gamma \vdash \mathsf{isnil}[T]\ t_1 : \mathsf{Bool}"
        },
        Head => "T-Head" {
            [r"\Gamma \vdash t_1 : \mathsf{List}\ T"] => r"\Gamma \vdash \mathsf{head}[T]\ t_1 : T"
        },
        Tail => "T-Tail" {
            [r"\Gamma \vdash t_1 : \mathsf{List}\ T"]
                => r"\Gamma \vdash \mathsf{tail}[T]\ t_1 : \mathsf{List}\ T"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ListEvalError<T> {
    /// `isnil`, `head` ou `tail` de um valor que não é lista.
    NotAList { operator: &'static str, found: T },
    /// `head[T] nil[T]`
    HeadOfNil,
    /// `tail[T] nil[T]`
    TailOfNil,
}

impl<T: fmt::Display> fmt::Display for ListEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotAList { operator, found } => write!(f, "`{operator}` expects a list, found `{found}`"),
            Self::HeadOfNil => write!(f, "`head` of the empty list"),
            Self::TailOfNil => write!(f, "`tail` of the empty list"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ListTypeError<Ty> {
    /// A cabeça de `cons[T]` não tem o tipo `T`.
    ConsHead { elem: Ty, found: Ty },
    /// A cauda de `cons[T]` não tem o tipo `List T`.
    ConsTail { elem: Ty, found: Ty },
    /// O argumento de `isnil`, `head` ou `tail` não tem o tipo `List T`.
    ExpectedList { operator: &'static str, elem: Ty, found: Ty },
}

impl<Ty: fmt::Display> fmt::Display for ListTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ConsHead { elem, found } => {
                write!(f, "`cons[{elem}]` expects a head of type `{elem}`, but it has type `{found}`")
            }
            Self::ConsTail { elem, found } => write!(
                f,
                "`cons[{elem}]` expects a tail of type `List {elem}`, but it has type `{found}`"
            ),
            Self::ExpectedList { operator, elem, found } => write!(
                f,
                "`{operator}[{elem}]` expects a `List {elem}`, but its argument has type `{found}`"
            ),
        }
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for ListEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for ListTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_lists<T, A>(node: &Lists<T, A>) -> Vec<&T> {
    match node {
        Lists::Nil { .. } => vec![],
        Lists::Cons { head, tail, .. } => vec![head, tail],
        Lists::IsNil { list, .. } | Lists::Head { list, .. } | Lists::Tail { list, .. } => vec![list],
    }
}

pub fn rebuild_lists<T: HasLists<A>, A: Clone>(node: &Lists<T, A>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    let mut next = || Box::new(kids.next().expect("missing child: list operand"));
    T::from_lists(match node {
        Lists::Nil { elem } => Lists::Nil { elem: elem.clone() },
        Lists::Cons { elem, .. } => {
            let head = next();
            Lists::Cons { elem: elem.clone(), head, tail: next() }
        }
        Lists::IsNil { elem, .. } => Lists::IsNil { elem: elem.clone(), list: next() },
        Lists::Head { elem, .. } => Lists::Head { elem: elem.clone(), list: next() },
        Lists::Tail { elem, .. } => Lists::Tail { elem: elem.clone(), list: next() },
    })
}

/// Dois nós são "o mesmo" se são da mesma operação, com a mesma anotação.
pub fn same_node_lists<T, A: PartialEq>(a: &Lists<T, A>, b: &Lists<T, A>) -> bool {
    match (a, b) {
        (Lists::Nil { elem: x }, Lists::Nil { elem: y })
        | (Lists::Cons { elem: x, .. }, Lists::Cons { elem: y, .. })
        | (Lists::IsNil { elem: x, .. }, Lists::IsNil { elem: y, .. })
        | (Lists::Head { elem: x, .. }, Lists::Head { elem: y, .. })
        | (Lists::Tail { elem: x, .. }, Lists::Tail { elem: y, .. }) => x == y,
        _ => false,
    }
}

/// As anotações do nó: o tipo dos elementos.
pub fn elem_of<T, A>(node: &Lists<T, A>) -> &A {
    match node {
        Lists::Nil { elem }
        | Lists::Cons { elem, .. }
        | Lists::IsNil { elem, .. }
        | Lists::Head { elem, .. }
        | Lists::Tail { elem, .. } => elem,
    }
}

// --- semântica estrutural ------------------------------------------------------

pub fn step_lists<T, A>(
    node: &Lists<T, A>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(ListStepRule, T, Path)>
where
    T: HasLists<A> + HasBools,
    A: Clone,
{
    let boolean = |value: bool| T::from_bools(if value { Bools::True } else { Bools::False });
    match node {
        Lists::Nil { .. } => None,
        Lists::Cons { elem, head, tail } => {
            if !head.is_value() {
                let (inner, mut path) = sub(head)?;
                path.insert(0, 0);
                let next = T::from_lists(Lists::Cons { elem: elem.clone(), head: Box::new(inner), tail: tail.clone() });
                return Some((ListStepRule::Cons1, next, path));
            }
            if !tail.is_value() {
                let (inner, mut path) = sub(tail)?;
                path.insert(0, 1);
                let next = T::from_lists(Lists::Cons { elem: elem.clone(), head: head.clone(), tail: Box::new(inner) });
                return Some((ListStepRule::Cons2, next, path));
            }
            None
        }
        Lists::IsNil { elem, list } | Lists::Head { elem, list } | Lists::Tail { elem, list } => {
            if list.is_value() {
                return match (node, list.as_lists()?) {
                    (Lists::IsNil { .. }, Lists::Nil { .. }) => Some((ListStepRule::IsNilNil, boolean(true), vec![])),
                    (Lists::IsNil { .. }, Lists::Cons { .. }) => {
                        Some((ListStepRule::IsNilCons, boolean(false), vec![]))
                    }
                    (Lists::Head { .. }, Lists::Cons { head, .. }) => {
                        Some((ListStepRule::HeadCons, (**head).clone(), vec![]))
                    }
                    (Lists::Tail { .. }, Lists::Cons { tail, .. }) => {
                        Some((ListStepRule::TailCons, (**tail).clone(), vec![]))
                    }
                    _ => None,
                };
            }
            let (inner, mut path) = sub(list)?;
            path.insert(0, 0);
            let (rule, rebuilt) = match node {
                Lists::IsNil { .. } => (ListStepRule::IsNil, Lists::IsNil { elem: elem.clone(), list: Box::new(inner) }),
                Lists::Head { .. } => (ListStepRule::Head, Lists::Head { elem: elem.clone(), list: Box::new(inner) }),
                _ => (ListStepRule::Tail, Lists::Tail { elem: elem.clone(), list: Box::new(inner) }),
            };
            Some((rule, T::from_lists(rebuilt), path))
        }
    }
}

// --- semântica natural ---------------------------------------------------------

pub fn eval_lists<T, A, R, E>(
    term: &T,
    node: &Lists<T, A>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasLists<A> + HasBools,
    A: Clone,
    R: Rule + From<ListEvalRule>,
    E: From<ListEvalError<T>>,
{
    let result = |value: T| Eval { term: term.clone(), value };
    match node {
        Lists::Nil { .. } => Ok(Derivation::axiom(result(term.clone()), ListEvalRule::Nil.into())),
        Lists::Cons { elem, head, tail } => {
            let head = sub(head).map_err(|e| e.under(0))?;
            let tail = sub(tail).map_err(|e| e.under(1))?;
            let value = T::from_lists(Lists::Cons {
                elem: elem.clone(),
                head: Box::new(head.conclusion.value.clone()),
                tail: Box::new(tail.conclusion.value.clone()),
            });
            Ok(Derivation::node(result(value), ListEvalRule::Cons.into(), vec![head, tail]))
        }
        Lists::IsNil { list, .. } | Lists::Head { list, .. } | Lists::Tail { list, .. } => {
            let operator = match node {
                Lists::IsNil { .. } => "isnil",
                Lists::Head { .. } => "head",
                _ => "tail",
            };
            let inner = sub(list).map_err(|e| e.under(0))?;
            let found = inner.conclusion.value.clone();
            let (rule, value): (ListEvalRule, T) = match (node, found.as_lists()) {
                (Lists::IsNil { .. }, Some(Lists::Nil { .. })) => {
                    (ListEvalRule::IsNilNil, T::from_bools(Bools::True))
                }
                (Lists::IsNil { .. }, Some(Lists::Cons { .. })) => {
                    (ListEvalRule::IsNilCons, T::from_bools(Bools::False))
                }
                (Lists::Head { .. }, Some(Lists::Cons { head, .. })) => (ListEvalRule::HeadCons, (**head).clone()),
                (Lists::Tail { .. }, Some(Lists::Cons { tail, .. })) => (ListEvalRule::TailCons, (**tail).clone()),
                (Lists::Head { .. }, Some(Lists::Nil { .. })) => {
                    return Err(Located::at(ListEvalError::HeadOfNil.into(), vec![]))
                }
                (_, Some(Lists::Nil { .. })) => return Err(Located::at(ListEvalError::TailOfNil.into(), vec![])),
                _ => {
                    return Err(Located::at(ListEvalError::NotAList { operator, found }.into(), vec![0]));
                }
            };
            Ok(Derivation::node(result(value), rule.into(), vec![inner]))
        }
    }
}

// --- tipagem -------------------------------------------------------------------

pub fn type_lists<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Lists<T, Ty>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasLists<Ty>,
    Ty: ListType + BoolType,
    R: Rule + From<ListTypingRule>,
    E: From<ListTypeError<Ty>>,
{
    type_lists_with(term, ctx, node, sub, &|a: &Ty, b: &Ty| a.is_subtype_of(b))
}

/// [`type_lists`] com a subtipagem da linguagem (`subtype`), que pode depender de um
/// ambiente de tipos, como o Δ de F<:.
pub fn type_lists_with<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Lists<T, Ty>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
    subtype: &dyn Fn(&Ty, &Ty) -> bool,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasLists<Ty>,
    Ty: ListType + BoolType,
    R: Rule + From<ListTypingRule>,
    E: From<ListTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    let elem = elem_of(node).clone();
    let list_of = Ty::list(elem.clone());
    match node {
        Lists::Nil { .. } => Ok(Derivation::axiom(judgement(list_of), ListTypingRule::Nil.into())),
        Lists::Cons { head, tail, .. } => {
            let head = sub(ctx, head).map_err(|e| e.under(0))?;
            if !subtype(&head.conclusion.ty, &elem) {
                let found = head.conclusion.ty.clone();
                return Err(Located::at(ListTypeError::ConsHead { elem, found }.into(), vec![0]));
            }
            let tail = sub(ctx, tail).map_err(|e| e.under(1))?;
            if !subtype(&tail.conclusion.ty, &list_of) {
                let found = tail.conclusion.ty.clone();
                return Err(Located::at(ListTypeError::ConsTail { elem, found }.into(), vec![1]));
            }
            Ok(Derivation::node(judgement(list_of), ListTypingRule::Cons.into(), vec![head, tail]))
        }
        Lists::IsNil { list, .. } | Lists::Head { list, .. } | Lists::Tail { list, .. } => {
            let (operator, rule, ty) = match node {
                Lists::IsNil { .. } => ("isnil", ListTypingRule::IsNil, Ty::bool()),
                Lists::Head { .. } => ("head", ListTypingRule::Head, elem.clone()),
                _ => ("tail", ListTypingRule::Tail, list_of.clone()),
            };
            let inner = sub(ctx, list).map_err(|e| e.under(0))?;
            if !subtype(&inner.conclusion.ty, &list_of) {
                let found = inner.conclusion.ty.clone();
                return Err(Located::at(ListTypeError::ExpectedList { operator, elem, found }.into(), vec![0]));
            }
            Ok(Derivation::node(judgement(ty), rule.into(), vec![inner]))
        }
    }
}

/// A anotação de um nó (o tipo dos elementos).
pub fn own_types_lists<T, A>(node: &Lists<T, A>) -> Vec<&A> {
    vec![elem_of(node)]
}

/// O nó com o tipo dos elementos trocado por `f(tipo)`; os filhos ficam como estão.
pub fn map_own_types_lists<T: HasLists<A> + Clone, A: Clone>(node: &Lists<T, A>, f: &dyn Fn(&A) -> A) -> T {
    let elem = f(elem_of(node));
    T::from_lists(match node {
        Lists::Nil { .. } => Lists::Nil { elem },
        Lists::Cons { head, tail, .. } => Lists::Cons { elem, head: head.clone(), tail: tail.clone() },
        Lists::IsNil { list, .. } => Lists::IsNil { elem, list: list.clone() },
        Lists::Head { list, .. } => Lists::Head { elem, list: list.clone() },
        Lists::Tail { list, .. } => Lists::Tail { elem, list: list.clone() },
    })
}

// --- impressão, AST ------------------------------------------------------------

fn operand<T: FamilyTerm>(t: &T) -> String {
    if t.is_atom() { t.to_string() } else { format!("({t})") }
}

fn operand_latex<T: FamilyTerm>(t: &T) -> String {
    if t.is_atom() { t.to_latex() } else { format!(r"({})", t.to_latex()) }
}

pub fn fmt_lists<T: FamilyTerm, A: fmt::Display>(node: &Lists<T, A>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Lists::Nil { elem } => write!(f, "nil [{elem}]"),
        Lists::Cons { elem, head, tail } => write!(f, "cons [{elem}] {} {}", operand(&**head), operand(&**tail)),
        Lists::IsNil { elem, list } => write!(f, "isnil [{elem}] {}", operand(&**list)),
        Lists::Head { elem, list } => write!(f, "head [{elem}] {}", operand(&**list)),
        Lists::Tail { elem, list } => write!(f, "tail [{elem}] {}", operand(&**list)),
    }
}

pub fn latex_lists<T: FamilyTerm, A: fmt::Display>(node: &Lists<T, A>) -> String {
    match node {
        Lists::Nil { elem } => format!(r"\mathsf{{nil}}[{elem}]"),
        Lists::Cons { elem, head, tail } => {
            format!(r"\mathsf{{cons}}[{elem}]\ {}\ {}", operand_latex(&**head), operand_latex(&**tail))
        }
        Lists::IsNil { elem, list } => format!(r"\mathsf{{isnil}}[{elem}]\ {}", operand_latex(&**list)),
        Lists::Head { elem, list } => format!(r"\mathsf{{head}}[{elem}]\ {}", operand_latex(&**list)),
        Lists::Tail { elem, list } => format!(r"\mathsf{{tail}}[{elem}]\ {}", operand_latex(&**list)),
    }
}

pub fn outline_lists<T, A: fmt::Display>(node: &Lists<T, A>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Lists::Nil { elem } => Outline::new(format!("nil [{elem}]"), vec![]),
        Lists::Cons { elem, head, tail } => Outline::new(format!("cons [{elem}]"), vec![sub(head), sub(tail)]),
        Lists::IsNil { elem, list } => Outline::new(format!("isnil [{elem}]"), vec![sub(list)]),
        Lists::Head { elem, list } => Outline::new(format!("head [{elem}]"), vec![sub(list)]),
        Lists::Tail { elem, list } => Outline::new(format!("tail [{elem}]"), vec![sub(list)]),
    }
}

// --- compilação ------------------------------------------------------------------------------

/// A máquina não tem listas, então uma lista é a sua codificação de Scott, com o caso de `nil`
/// atrás de um `unit` para que só corra quando usado:
///
/// ```text
///   nil          =  λn. λc. n unit
///   cons h t     =  λn. λc. c h t                  (h e t já avaliados)
///   isnil l      =  l (λ_. true) (λh. λt. false)
///   head l       =  l (λ_. stuck) (λh. λt. h)      tail l  =  l (λ_. stuck) (λh. λt. t)
/// ```
///
/// em que `stuck` é `unit unit`, que trava: `head` e `tail` de `nil` não têm valor, como na
/// semântica. Os tipos dos elementos são apagados.
pub fn compile_lists<T, A, E>(
    node: &Lists<T, A>,
    names: &mut Vec<String>,
    sub: &mut dyn FnMut(&T, &mut Vec<String>, &mut Vec<crate::backbone::machine::Instr>) -> Result<(), Located<E>>,
    out: &mut Vec<crate::backbone::machine::Instr>,
) -> Result<(), Located<E>> {
    use crate::backbone::machine::{code, Instr};
    let closure = |body: Vec<Instr>| Instr::Closure(code(body));
    // `λa. λb. body`
    let curried = |body: Vec<Instr>| closure(vec![closure(body)]);
    match node {
        Lists::Nil { .. } => {
            // n = Access(1) sob `λn. λc.`
            out.push(curried(vec![Instr::Access(1), Instr::Unit, Instr::Apply]));
        }
        Lists::Cons { head, tail, .. } => {
            // (λh. λt. λn. λc. c h t) head tail: sob os quatro binders, c=0, n=1, t=2, h=3
            let body = vec![Instr::Access(0), Instr::Access(3), Instr::Apply, Instr::Access(2), Instr::Apply];
            out.push(closure(vec![closure(vec![curried(body)])]));
            sub(head, names, out).map_err(|e| e.under(0))?;
            out.push(Instr::Apply);
            sub(tail, names, out).map_err(|e| e.under(1))?;
            out.push(Instr::Apply);
        }
        Lists::IsNil { list, .. } | Lists::Head { list, .. } | Lists::Tail { list, .. } => {
            sub(list, names, out).map_err(|e| e.under(0))?;
            let (on_nil, on_cons) = match node {
                Lists::IsNil { .. } => (vec![Instr::Bool(true)], curried(vec![Instr::Bool(false)])),
                // `λh. λt. h` e `λh. λt. t`
                Lists::Head { .. } => (vec![Instr::Unit, Instr::Unit, Instr::Apply], curried(vec![Instr::Access(1)])),
                _ => (vec![Instr::Unit, Instr::Unit, Instr::Apply], curried(vec![Instr::Access(0)])),
            };
            out.push(closure(on_nil));
            out.push(Instr::Apply);
            out.push(on_cons);
            out.push(Instr::Apply);
        }
    }
    Ok(())
}
