//! O fragmento `Refs`: referências e armazenamento (TAPL, cap. 13).
//!
//! `t ::= ref t | !t | t := t | l`. O termo `l` é um endereço (`@n`): só aparece
//! em tempo de execução, quando `ref v` aloca. A semântica passa a depender de um
//! armazenamento `μ` (`Store<T>`): as funções deste módulo o recebem à parte e o
//! repassam à recursão `sub`; os outros fragmentos nem sabem que ele existe.
//! A tipagem usa o tipo do armazenamento `Σ` (um tipo por endereço), só para `l`.
//!
//! A conclusão de uma derivação natural continua `t ⇓ v`: o armazenamento final
//! não faz parte dela (as regras `E-*` mostram `μ` só no LaTeX do livro).

use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::term::FamilyTerm;

/// O armazenamento `μ`: uma célula por endereço, na ordem de alocação.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Store<T> {
    cells: Vec<T>,
}

impl<T> Default for Store<T> {
    fn default() -> Self {
        Self { cells: Vec::new() }
    }
}

impl<T> Store<T> {
    pub fn new() -> Self {
        Self::default()
    }
    pub fn alloc(&mut self, value: T) -> usize {
        self.cells.push(value);
        self.cells.len() - 1
    }
    pub fn read(&self, loc: usize) -> Option<&T> {
        self.cells.get(loc)
    }
    /// Falha (com o endereço) se ele não foi alocado.
    pub fn write(&mut self, loc: usize, value: T) -> Result<(), usize> {
        match self.cells.get_mut(loc) {
            Some(slot) => {
                *slot = value;
                Ok(())
            }
            None => Err(loc),
        }
    }
    pub fn len(&self) -> usize {
        self.cells.len()
    }
    pub fn is_empty(&self) -> bool {
        self.cells.is_empty()
    }
    pub fn cells(&self) -> &[T] {
        &self.cells
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Refs<T> {
    /// `ref t`
    Ref(Box<T>),
    /// `!t`
    Deref(Box<T>),
    /// `a := b`
    Assign(Box<T>, Box<T>),
    /// `@n`
    Loc(usize),
}

pub trait HasRefs: FamilyTerm {
    fn from_refs(node: Refs<Self>) -> Self;
    fn as_refs(&self) -> Option<&Refs<Self>>;
    /// O resultado de uma atribuição (`unit`, do fragmento `Lets`).
    fn unit() -> Self;
}

/// O que o tipo da linguagem precisa ter para tipar referências: `Ref T`.
pub trait RefType: Clone + PartialEq + fmt::Display + super::types::Subtyping {
    fn reference(target: Self) -> Self;
    fn as_ref_type(&self) -> Option<&Self>;
}

crate::rules! {
    pub enum RefStepRule {
        RefV => "E-RefV" {
            [] => r"\mathsf{ref}\ v_1 \mid \mu \to l \mid (\mu, l \mapsto v_1)"
        },
        Ref => "E-Ref" {
            [r"t_1 \mid \mu \to t_1' \mid \mu'"]
                => r"\mathsf{ref}\ t_1 \mid \mu \to \mathsf{ref}\ t_1' \mid \mu'"
        },
        DerefLoc => "E-DerefLoc" {
            [r"\mu(l) = v"] => r"!l \mid \mu \to v \mid \mu"
        },
        Deref => "E-Deref" {
            [r"t_1 \mid \mu \to t_1' \mid \mu'"] => r"!t_1 \mid \mu \to !t_1' \mid \mu'"
        },
        Assign => "E-Assign" {
            [] => r"l := v_2 \mid \mu \to \mathsf{unit} \mid [l \mapsto v_2]\mu"
        },
        Assign1 => "E-Assign1" {
            [r"t_1 \mid \mu \to t_1' \mid \mu'"]
                => r"t_1 := t_2 \mid \mu \to t_1' := t_2 \mid \mu'"
        },
        Assign2 => "E-Assign2" {
            [r"t_2 \mid \mu \to t_2' \mid \mu'"]
                => r"v_1 := t_2 \mid \mu \to v_1 := t_2' \mid \mu'"
        },
    }
}

crate::rules! {
    pub enum RefEvalRule {
        Loc => "E-Loc" { [] => r"l \Downarrow l" },
        Ref => "E-Ref" {
            [r"t \Downarrow v"] => r"\mathsf{ref}\ t \Downarrow l"
        },
        Deref => "E-Deref" {
            [r"t \Downarrow l"] => r"!t \Downarrow \mu(l)"
        },
        Assign => "E-Assign" {
            [r"t_1 \Downarrow l", r"t_2 \Downarrow v_2"] => r"t_1 := t_2 \Downarrow \mathsf{unit}"
        },
    }
}

crate::rules! {
    pub enum RefTypingRule {
        Loc => "T-Loc" {
            [r"\Sigma(l) = T_1"] => r"\Gamma \mid \Sigma \vdash l : \mathsf{Ref}\ T_1"
        },
        Ref => "T-Ref" {
            [r"\Gamma \mid \Sigma \vdash t_1 : T_1"]
                => r"\Gamma \mid \Sigma \vdash \mathsf{ref}\ t_1 : \mathsf{Ref}\ T_1"
        },
        Deref => "T-Deref" {
            [r"\Gamma \mid \Sigma \vdash t_1 : \mathsf{Ref}\ T_1"]
                => r"\Gamma \mid \Sigma \vdash !t_1 : T_1"
        },
        Assign => "T-Assign" {
            [r"\Gamma \mid \Sigma \vdash t_1 : \mathsf{Ref}\ T_1", r"\Gamma \mid \Sigma \vdash t_2 : T_1"]
                => r"\Gamma \mid \Sigma \vdash t_1 := t_2 : \mathsf{Unit}"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RefEvalError<T> {
    /// `!` ou `:=` sobre um valor que não é um endereço.
    ExpectedLoc { operator: &'static str, found: T },
    /// Um endereço que o armazenamento não alocou.
    DanglingLoc { loc: usize },
}

impl<T: fmt::Display> fmt::Display for RefEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ExpectedLoc { operator, found } => {
                write!(f, "`{operator}` expects a reference, found `{found}`")
            }
            Self::DanglingLoc { loc } => write!(f, "location @{loc} is not in the store"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RefTypeError<Ty> {
    ExpectedRef { operator: &'static str, found: Ty },
    AssignMismatch { expected: Ty, found: Ty },
    /// Um endereço fora do tipo do armazenamento `Σ`.
    UnknownLoc { loc: usize },
}

impl<Ty: fmt::Display> fmt::Display for RefTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ExpectedRef { operator, found } => {
                write!(f, "`{operator}` expects a `Ref` type, found `{found}`")
            }
            Self::AssignMismatch { expected, found } => {
                write!(f, "assigning `{found}` to a reference to `{expected}`")
            }
            Self::UnknownLoc { loc } => write!(f, "location @{loc} has no type in the store typing"),
        }
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for RefEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for RefTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_refs<T>(node: &Refs<T>) -> Vec<&T> {
    match node {
        Refs::Ref(t) | Refs::Deref(t) => vec![t],
        Refs::Assign(a, b) => vec![a, b],
        Refs::Loc(_) => vec![],
    }
}

pub fn rebuild_refs<T: HasRefs>(node: &Refs<T>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    let mut next = |what: &str| Box::new(kids.next().unwrap_or_else(|| panic!("missing child: {what}")));
    T::from_refs(match node {
        Refs::Ref(_) => Refs::Ref(next("operand")),
        Refs::Deref(_) => Refs::Deref(next("operand")),
        Refs::Assign(..) => Refs::Assign(next("target"), next("value")),
        Refs::Loc(n) => Refs::Loc(*n),
    })
}

/// Dois endereços são o mesmo nó só se forem o mesmo endereço.
pub fn same_node_refs<T>(a: &Refs<T>, b: &Refs<T>) -> bool {
    match (a, b) {
        (Refs::Loc(x), Refs::Loc(y)) => x == y,
        _ => std::mem::discriminant(a) == std::mem::discriminant(b),
    }
}

// --- semântica estrutural ------------------------------------------------------

pub fn step_refs<T: HasRefs>(
    node: &Refs<T>,
    store: &mut Store<T>,
    sub: &mut dyn FnMut(&T, &mut Store<T>) -> Option<(T, Path)>,
) -> Option<(RefStepRule, T, Path)> {
    fn through<T>(index: usize, (inner, mut path): (T, Path)) -> (T, Path) {
        path.insert(0, index);
        (inner, path)
    }
    match node {
        Refs::Loc(_) => None,
        Refs::Ref(t) => {
            if t.is_value() {
                let loc = store.alloc((**t).clone());
                return Some((RefStepRule::RefV, T::from_refs(Refs::Loc(loc)), vec![]));
            }
            let (inner, path) = through(0, sub(t, store)?);
            Some((RefStepRule::Ref, T::from_refs(Refs::Ref(Box::new(inner))), path))
        }
        Refs::Deref(t) => {
            if let Some(Refs::Loc(loc)) = t.as_refs() {
                let value = store.read(*loc)?.clone();
                return Some((RefStepRule::DerefLoc, value, vec![]));
            }
            let (inner, path) = through(0, sub(t, store)?);
            Some((RefStepRule::Deref, T::from_refs(Refs::Deref(Box::new(inner))), path))
        }
        Refs::Assign(a, b) => {
            if !a.is_value() {
                let (inner, path) = through(0, sub(a, store)?);
                return Some((RefStepRule::Assign1, T::from_refs(Refs::Assign(Box::new(inner), b.clone())), path));
            }
            if !b.is_value() {
                let (inner, path) = through(1, sub(b, store)?);
                return Some((RefStepRule::Assign2, T::from_refs(Refs::Assign(a.clone(), Box::new(inner))), path));
            }
            let Some(Refs::Loc(loc)) = a.as_refs() else { return None };
            store.write(*loc, (**b).clone()).ok()?;
            Some((RefStepRule::Assign, T::unit(), vec![]))
        }
    }
}

// --- semântica natural ---------------------------------------------------------

pub fn eval_refs<T, R, E>(
    term: &T,
    node: &Refs<T>,
    store: &mut Store<T>,
    sub: &mut dyn FnMut(&T, &mut Store<T>) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasRefs,
    R: Rule + From<RefEvalRule>,
    E: From<RefEvalError<T>>,
{
    let conclude = |value: T, rule: RefEvalRule, premises| {
        Derivation::node(Eval { term: term.clone(), value }, rule.into(), premises)
    };
    match node {
        Refs::Loc(_) => Ok(conclude(term.clone(), RefEvalRule::Loc, vec![])),
        Refs::Ref(t) => {
            let inner = sub(t, store).map_err(|e| e.under(0))?;
            let loc = store.alloc(inner.conclusion.value.clone());
            Ok(conclude(T::from_refs(Refs::Loc(loc)), RefEvalRule::Ref, vec![inner]))
        }
        Refs::Deref(t) => {
            let inner = sub(t, store).map_err(|e| e.under(0))?;
            let Some(Refs::Loc(loc)) = inner.conclusion.value.as_refs() else {
                return Err(Located::at(
                    RefEvalError::ExpectedLoc { operator: "!", found: inner.conclusion.value.clone() }.into(),
                    vec![0],
                ));
            };
            let Some(value) = store.read(*loc).cloned() else {
                return Err(Located::at(RefEvalError::DanglingLoc { loc: *loc }.into(), vec![]));
            };
            Ok(conclude(value, RefEvalRule::Deref, vec![inner]))
        }
        Refs::Assign(a, b) => {
            let target = sub(a, store).map_err(|e| e.under(0))?;
            let value = sub(b, store).map_err(|e| e.under(1))?;
            let Some(Refs::Loc(loc)) = target.conclusion.value.as_refs() else {
                return Err(Located::at(
                    RefEvalError::ExpectedLoc { operator: ":=", found: target.conclusion.value.clone() }.into(),
                    vec![0],
                ));
            };
            if store.write(*loc, value.conclusion.value.clone()).is_err() {
                return Err(Located::at(RefEvalError::DanglingLoc { loc: *loc }.into(), vec![]));
            }
            Ok(conclude(T::unit(), RefEvalRule::Assign, vec![target, value]))
        }
    }
}

// --- tipagem -------------------------------------------------------------------

/// `sigma` é o tipo do armazenamento: o tipo da célula de cada endereço.
pub fn type_refs<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    sigma: &[Ty],
    node: &Refs<T>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasRefs,
    Ty: RefType + super::types::UnitType,
    R: Rule + From<RefTypingRule>,
    E: From<RefTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Refs::Loc(loc) => match sigma.get(*loc) {
            Some(ty) => Ok(Derivation::node(judgement(Ty::reference(ty.clone())), RefTypingRule::Loc.into(), vec![])),
            None => Err(Located::at(RefTypeError::UnknownLoc { loc: *loc }.into(), vec![])),
        },
        Refs::Ref(t) => {
            let inner = sub(ctx, t).map_err(|e| e.under(0))?;
            let ty = Ty::reference(inner.conclusion.ty.clone());
            Ok(Derivation::node(judgement(ty), RefTypingRule::Ref.into(), vec![inner]))
        }
        Refs::Deref(t) => {
            let inner = sub(ctx, t).map_err(|e| e.under(0))?;
            let Some(target) = inner.conclusion.ty.as_ref_type().cloned() else {
                return Err(Located::at(
                    RefTypeError::ExpectedRef { operator: "!", found: inner.conclusion.ty.clone() }.into(),
                    vec![0],
                ));
            };
            Ok(Derivation::node(judgement(target), RefTypingRule::Deref.into(), vec![inner]))
        }
        Refs::Assign(a, b) => {
            let target = sub(ctx, a).map_err(|e| e.under(0))?;
            let value = sub(ctx, b).map_err(|e| e.under(1))?;
            let Some(expected) = target.conclusion.ty.as_ref_type() else {
                return Err(Located::at(
                    RefTypeError::ExpectedRef { operator: ":=", found: target.conclusion.ty.clone() }.into(),
                    vec![0],
                ));
            };
            if !value.conclusion.ty.is_subtype_of(expected) {
                return Err(Located::at(
                    RefTypeError::AssignMismatch { expected: expected.clone(), found: value.conclusion.ty.clone() }
                        .into(),
                    vec![1],
                ));
            }
            Ok(Derivation::node(judgement(Ty::unit()), RefTypingRule::Assign.into(), vec![target, value]))
        }
    }
}

// --- impressão, AST ------------------------------------------------------------

fn operand<T: FamilyTerm>(t: &T) -> String {
    if t.is_atom() { t.to_string() } else { format!("({t})") }
}

pub fn fmt_refs<T: FamilyTerm>(node: &Refs<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Refs::Ref(t) => write!(f, "ref {}", operand(&**t)),
        Refs::Deref(t) => write!(f, "!{}", operand(&**t)),
        Refs::Assign(a, b) => write!(f, "{} := {}", operand(&**a), operand(&**b)),
        Refs::Loc(n) => write!(f, "@{n}"),
    }
}

pub fn latex_refs<T: FamilyTerm>(node: &Refs<T>) -> String {
    let wrap = |t: &T| if t.is_atom() { t.to_latex() } else { format!("({})", t.to_latex()) };
    match node {
        Refs::Ref(t) => format!(r"\mathsf{{ref}}\ {}", wrap(t)),
        Refs::Deref(t) => format!("!{}", wrap(t)),
        Refs::Assign(a, b) => format!("{} := {}", wrap(a), wrap(b)),
        Refs::Loc(n) => format!("l_{{{n}}}"),
    }
}

pub fn outline_refs<T>(node: &Refs<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Refs::Ref(t) => Outline::new("ref", vec![sub(t)]),
        Refs::Deref(t) => Outline::new("!", vec![sub(t)]),
        Refs::Assign(a, b) => Outline::new(":=", vec![sub(a), sub(b)]),
        Refs::Loc(n) => Outline::new(format!("@{n}"), vec![]),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::Rule;
    use crate::backbone::syntax::binders::Syntax;
    use crate::backbone::ToLatex;
    use crate::features::lets::Lets;
    use crate::features::toy::*;

    #[test]
    fn prints_refs() {
        assert_eq!(new_ref(tru()).to_string(), "ref true");
        assert_eq!(deref(var("r")).to_string(), "!r");
        assert_eq!(assign(var("r"), fls()).to_string(), "r := false");
        assert_eq!(deref(app(var("f"), var("x"))).to_string(), "!(f x)");
        assert_eq!(loc(3).to_string(), "@3");
        assert_eq!(loc(3).to_latex(), "l_{3}");
    }

    #[test]
    fn a_location_is_a_value_and_a_ref_is_not() {
        assert!(loc(0).is_value());
        assert!(!new_ref(tru()).is_value());
    }

    #[test]
    fn ref_allocates_once_its_operand_is_a_value() {
        let (rules, last, store) = run_with_store(new_ref(if_(tru(), fls(), tru())));
        assert_eq!(rules, ["E-Ref", "E-RefV"]);
        assert_eq!(last, loc(0));
        assert_eq!(store.cells(), [fls()]);
    }

    #[test]
    fn deref_reads_and_assign_writes() {
        // !(r := true; r) com r = ref false, escrito com pares para sequenciar.
        let t = fst(pair(deref(loc(0)), assign(loc(0), tru())));
        let mut store = Store::new();
        store.alloc(fls());
        let mut cur = t;
        let mut rules = vec![];
        while let Some((r, next, _)) = step_in(&cur, &mut store) {
            rules.push(r.name());
            cur = next;
        }
        // o passo do toy devolve a regra mais externa (a congruência `E-Proj1`)
        assert_eq!(rules, ["E-Proj1", "E-Proj1", "E-PairBeta1"]);
        assert_eq!(cur, fls());
        assert_eq!(store.read(0), Some(&tru()));
    }

    #[test]
    fn aliases_see_each_others_writes() {
        // let r = ref false in let s = r in (s := true; !r)
        let t = Toy::Let(Lets::Let {
            binder: "r".into(),
            bound: Box::new(new_ref(fls())),
            body: Box::new(Toy::Let(Lets::Let {
                binder: "s".into(),
                bound: Box::new(var("r")),
                body: Box::new(snd(pair(assign(var("s"), tru()), deref(var("r"))))),
            })),
        });
        let (_, last, store) = run_with_store(t.clone());
        assert_eq!(last, tru());
        assert_eq!(store.len(), 1);
        assert_eq!(eval(&t).unwrap().conclusion.value, tru());
    }

    #[test]
    fn a_dangling_location_is_stuck_in_small_step() {
        assert!(step(&deref(loc(7))).is_none());
        assert!(step(&assign(loc(7), tru())).is_none());
    }

    #[test]
    fn assign_waits_for_the_target_then_the_value() {
        let t = assign(if_(tru(), loc(0), loc(1)), if_(tru(), fls(), tru()));
        let (rule, _, path) = step(&t).unwrap();
        assert_eq!((rule.name(), path), ("E-Assign1", vec![0]));
        let t = assign(loc(0), if_(tru(), fls(), tru()));
        let (rule, _, path) = step(&t).unwrap();
        assert_eq!((rule.name(), path), ("E-Assign2", vec![1]));
    }

    #[test]
    fn big_step_threads_the_store_left_to_right() {
        // (!r, r := true) com r = ref false: o `!r` lê antes da escrita.
        let t = Toy::Let(Lets::Let {
            binder: "r".into(),
            bound: Box::new(new_ref(fls())),
            body: Box::new(pair(deref(var("r")), assign(var("r"), tru()))),
        });
        assert_eq!(eval(&t).unwrap().conclusion.value, pair(fls(), unit()));
    }

    #[test]
    fn big_step_errors_are_located() {
        let e = eval(&deref(tru())).unwrap_err();
        assert_eq!(e.path, vec![0]);
        assert!(matches!(e.error, Failure::Ref(RefEvalError::ExpectedLoc { .. })));
        let e = eval(&deref(loc(4))).unwrap_err();
        assert!(e.path.is_empty());
        assert!(matches!(e.error, Failure::Ref(RefEvalError::DanglingLoc { loc: 4 })));
        let e = eval(&assign(tru(), fls())).unwrap_err();
        assert_eq!(e.path, vec![0]);
    }

    #[test]
    fn types_refs() {
        assert_eq!(type_of(&new_ref(tru())).unwrap(), Ty::Ref(Box::new(Ty::Bool)));
        assert_eq!(type_of(&deref(new_ref(tru()))).unwrap(), Ty::Bool);
        assert_eq!(type_of(&assign(new_ref(tru()), fls())).unwrap(), Ty::Unit);
        let d = typ(&Context::empty(), &assign(new_ref(tru()), fls())).unwrap();
        assert_eq!(d.rule.name(), "T-Assign");
    }

    #[test]
    fn typing_refs_reports_the_culprit() {
        let e = type_of(&deref(tru())).unwrap_err();
        assert_eq!(e.path, vec![0]);
        assert!(matches!(e.error, TFailure::Ref(RefTypeError::ExpectedRef { operator: "!", .. })));
        let e = type_of(&assign(new_ref(tru()), unit())).unwrap_err();
        assert_eq!(e.path, vec![1]);
        assert!(matches!(e.error, TFailure::Ref(RefTypeError::AssignMismatch { .. })));
        let e = type_of(&assign(tru(), tru())).unwrap_err();
        assert!(matches!(e.error, TFailure::Ref(RefTypeError::ExpectedRef { operator: ":=", .. })));
    }

    #[test]
    fn a_location_is_typed_by_the_store_typing() {
        assert!(matches!(type_of(&loc(0)).unwrap_err().error, TFailure::Ref(RefTypeError::UnknownLoc { loc: 0 })));
        let d = typ_in(&Context::empty(), &[Ty::Unit], &deref(loc(0))).unwrap();
        assert_eq!(d.conclusion.ty, Ty::Unit);
        assert_eq!(d.premises[0].rule.name(), "T-Loc");
    }

    #[test]
    fn substitution_goes_through_refs() {
        let t = assign(var("r"), deref(var("r")));
        assert!(t.free_vars().contains("r"));
        assert_eq!(t.substitute("r", &loc(0)), assign(loc(0), deref(loc(0))));
    }
}
