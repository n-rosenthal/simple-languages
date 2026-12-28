//! O fragmento `Recursive`: tipos recursivos iso-recursivos (TAPL, cap. 20).
//!
//! `t ::= fold [T] t | unfold [T] t`, com `T = μX. S` na anotação. O tipo `μX. S` não
//! é igual ao seu desdobramento `[X ↦ μX. S] S`: só `fold` e `unfold` convertem entre
//! os dois, e cada um carrega o `μ`-tipo (a anotação é o que faz o tipo de um `fold`
//! único, como o `as T` das variantes).
//!
//! `fold [T] v` é um valor quando `v` é; `unfold [T] (fold [U] v) → v`. Com variantes
//! dá listas e naturais: `Nat = μN. <zero: Unit, succ: N>`.
//!
//! **Tipos.** `fold [T] t : T` se `t` tem o tipo do desdobramento de `T`; `unfold [T] t`
//! tem o desdobramento de `T` se `t : T`. Os dois consultam a política de subtipos
//! (`Subtyping`), então um termo de um subtipo serve. O `μ`-tipo precisa ser fechado
//! (sem variáveis de tipo livres), senão a substituição poderia capturar.

use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::term::FamilyTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Recursive<T, A> {
    /// `fold [ann] body`
    Fold { ann: A, body: Box<T> },
    /// `unfold [ann] body`
    Unfold { ann: A, body: Box<T> },
}

pub trait HasRecursive<A>: FamilyTerm {
    fn from_recursive(node: Recursive<Self, A>) -> Self;
    fn as_recursive(&self) -> Option<&Recursive<Self, A>>;
}

/// O que o tipo da linguagem precisa ter para tipar `fold`/`unfold`.
pub trait RecursiveType: Clone + PartialEq + fmt::Display + super::types::Subtyping {
    /// Se este é um `μX. S` fechado, o seu desdobramento `[X ↦ μX. S] S`.
    fn unfolded(&self) -> Option<Self>;
}

crate::rules! {
    pub enum RecursiveStepRule {
        UnfoldFold => "E-UnfldFld" {
            [] => r"\mathsf{unfold}\ [S]\ (\mathsf{fold}\ [T]\ v_1) \to v_1"
        },
        Unfold => "E-Unfld" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{unfold}\ [T]\ t_1 \to \mathsf{unfold}\ [T]\ t_1'"
        },
        Fold => "E-Fld" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{fold}\ [T]\ t_1 \to \mathsf{fold}\ [T]\ t_1'"
        },
    }
}

crate::rules! {
    pub enum RecursiveEvalRule {
        Fold => "E-Fld" {
            [r"t_1 \Downarrow v_1"]
                => r"\mathsf{fold}\ [T]\ t_1 \Downarrow \mathsf{fold}\ [T]\ v_1"
        },
        Unfold => "E-Unfld" {
            [r"t_1 \Downarrow \mathsf{fold}\ [T]\ v_1"]
                => r"\mathsf{unfold}\ [S]\ t_1 \Downarrow v_1"
        },
    }
}

crate::rules! {
    pub enum RecursiveTypingRule {
        Fold => "T-Fld" {
            [r"U = [X \mapsto \mu X.T_1]\, T_1", r"\Gamma \vdash t_1 : U"]
                => r"\Gamma \vdash \mathsf{fold}\ [\mu X.T_1]\ t_1 : \mu X.T_1"
        },
        Unfold => "T-Unfld" {
            [r"\Gamma \vdash t_1 : \mu X.T_1"]
                => r"\Gamma \vdash \mathsf{unfold}\ [\mu X.T_1]\ t_1 : [X \mapsto \mu X.T_1]\, T_1"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RecursiveEvalError<T> {
    /// `unfold` de um valor que não é um `fold`.
    ExpectedFold { found: T },
}

impl<T: fmt::Display> fmt::Display for RecursiveEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::ExpectedFold { found } = self;
        write!(f, "`unfold` expects a `fold`, found `{found}`")
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RecursiveTypeError<Ty> {
    /// A anotação não é um `μ`-tipo fechado.
    NotRecursive { operator: &'static str, ann: Ty },
    /// O argumento de `fold` não tem o tipo do desdobramento.
    FoldMismatch { ann: Ty, expected: Ty, found: Ty },
    /// O argumento de `unfold` não tem o `μ`-tipo da anotação.
    UnfoldMismatch { ann: Ty, found: Ty },
}

impl<Ty: fmt::Display> fmt::Display for RecursiveTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotRecursive { operator, ann } => write!(
                f,
                "`{operator}` is annotated with `{ann}`, which is not a closed recursive type (`μX. T`)"
            ),
            Self::FoldMismatch { ann, expected, found } => write!(
                f,
                "`fold [{ann}]` expects its argument to have type `{expected}`, but it has type `{found}`"
            ),
            Self::UnfoldMismatch { ann, found } => {
                write!(f, "`unfold [{ann}]` expects its argument to have type `{ann}`, but it has type `{found}`")
            }
        }
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for RecursiveEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for RecursiveTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_recursive<T, A>(node: &Recursive<T, A>) -> Vec<&T> {
    match node {
        Recursive::Fold { body, .. } | Recursive::Unfold { body, .. } => vec![body],
    }
}

pub fn rebuild_recursive<T: HasRecursive<A>, A: Clone>(node: &Recursive<T, A>, children: Vec<T>) -> T {
    let body = Box::new(children.into_iter().next().expect("missing child: operand"));
    T::from_recursive(match node {
        Recursive::Fold { ann, .. } => Recursive::Fold { ann: ann.clone(), body },
        Recursive::Unfold { ann, .. } => Recursive::Unfold { ann: ann.clone(), body },
    })
}

pub fn same_node_recursive<T, A: PartialEq>(a: &Recursive<T, A>, b: &Recursive<T, A>) -> bool {
    match (a, b) {
        (Recursive::Fold { ann: x, .. }, Recursive::Fold { ann: y, .. })
        | (Recursive::Unfold { ann: x, .. }, Recursive::Unfold { ann: y, .. }) => x == y,
        _ => false,
    }
}

// --- semântica estrutural ------------------------------------------------------

pub fn step_recursive<T: HasRecursive<A>, A: Clone>(
    node: &Recursive<T, A>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(RecursiveStepRule, T, Path)> {
    match node {
        Recursive::Fold { ann, body } => {
            let (inner, mut path) = sub(body)?;
            path.insert(0, 0);
            let next = T::from_recursive(Recursive::Fold { ann: ann.clone(), body: Box::new(inner) });
            Some((RecursiveStepRule::Fold, next, path))
        }
        Recursive::Unfold { ann, body } => {
            if let Some(Recursive::Fold { body: v, .. }) = body.as_recursive() {
                if v.is_value() {
                    return Some((RecursiveStepRule::UnfoldFold, (**v).clone(), vec![]));
                }
            }
            let (inner, mut path) = sub(body)?;
            path.insert(0, 0);
            let next = T::from_recursive(Recursive::Unfold { ann: ann.clone(), body: Box::new(inner) });
            Some((RecursiveStepRule::Unfold, next, path))
        }
    }
}

// --- semântica natural ---------------------------------------------------------

pub fn eval_recursive<T, A, R, E>(
    term: &T,
    node: &Recursive<T, A>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasRecursive<A>,
    A: Clone,
    R: Rule + From<RecursiveEvalRule>,
    E: From<RecursiveEvalError<T>>,
{
    match node {
        Recursive::Fold { ann, body } => {
            let inner = sub(body).map_err(|e| e.under(0))?;
            let value = T::from_recursive(Recursive::Fold {
                ann: ann.clone(),
                body: Box::new(inner.conclusion.value.clone()),
            });
            Ok(Derivation::node(Eval { term: term.clone(), value }, RecursiveEvalRule::Fold.into(), vec![inner]))
        }
        Recursive::Unfold { body, .. } => {
            let inner = sub(body).map_err(|e| e.under(0))?;
            let value = match inner.conclusion.value.as_recursive() {
                Some(Recursive::Fold { body: v, .. }) => (**v).clone(),
                _ => {
                    return Err(Located::at(
                        RecursiveEvalError::ExpectedFold { found: inner.conclusion.value.clone() }.into(),
                        vec![0],
                    ))
                }
            };
            Ok(Derivation::node(Eval { term: term.clone(), value }, RecursiveEvalRule::Unfold.into(), vec![inner]))
        }
    }
}

// --- tipagem -------------------------------------------------------------------

pub fn type_recursive<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Recursive<T, Ty>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasRecursive<Ty>,
    Ty: RecursiveType,
    R: Rule + From<RecursiveTypingRule>,
    E: From<RecursiveTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    let (operator, ann, body) = match node {
        Recursive::Fold { ann, body } => ("fold", ann, body),
        Recursive::Unfold { ann, body } => ("unfold", ann, body),
    };
    let Some(unfolded) = ann.unfolded() else {
        return Err(Located::at(RecursiveTypeError::NotRecursive { operator, ann: ann.clone() }.into(), vec![]));
    };
    let inner = sub(ctx, body).map_err(|e| e.under(0))?;
    match node {
        Recursive::Fold { .. } => {
            if !inner.conclusion.ty.is_subtype_of(&unfolded) {
                return Err(Located::at(
                    RecursiveTypeError::FoldMismatch {
                        ann: ann.clone(),
                        expected: unfolded,
                        found: inner.conclusion.ty.clone(),
                    }
                    .into(),
                    vec![0],
                ));
            }
            Ok(Derivation::node(judgement(ann.clone()), RecursiveTypingRule::Fold.into(), vec![inner]))
        }
        Recursive::Unfold { .. } => {
            if !inner.conclusion.ty.is_subtype_of(ann) {
                return Err(Located::at(
                    RecursiveTypeError::UnfoldMismatch { ann: ann.clone(), found: inner.conclusion.ty.clone() }
                        .into(),
                    vec![0],
                ));
            }
            Ok(Derivation::node(judgement(unfolded), RecursiveTypingRule::Unfold.into(), vec![inner]))
        }
    }
}

// --- impressão, AST ------------------------------------------------------------

fn operand<T: FamilyTerm>(t: &T) -> String {
    if t.is_atom() { t.to_string() } else { format!("({t})") }
}

pub fn fmt_recursive<T: FamilyTerm, A: fmt::Display>(node: &Recursive<T, A>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Recursive::Fold { ann, body } => write!(f, "fold [{ann}] {}", operand(&**body)),
        Recursive::Unfold { ann, body } => write!(f, "unfold [{ann}] {}", operand(&**body)),
    }
}

pub fn latex_recursive<T: FamilyTerm, A: fmt::Display>(node: &Recursive<T, A>) -> String {
    let wrap = |t: &T| if t.is_atom() { t.to_latex() } else { format!(r"({})", t.to_latex()) };
    match node {
        Recursive::Fold { ann, body } => format!(r"\mathsf{{fold}}\ [{ann}]\ {}", wrap(body)),
        Recursive::Unfold { ann, body } => format!(r"\mathsf{{unfold}}\ [{ann}]\ {}", wrap(body)),
    }
}

pub fn outline_recursive<T, A: fmt::Display>(node: &Recursive<T, A>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Recursive::Fold { ann, body } => Outline::new(format!("fold [{ann}]"), vec![sub(body)]),
        Recursive::Unfold { ann, body } => Outline::new(format!("unfold [{ann}]"), vec![sub(body)]),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::Rule;
    use crate::features::toy::*;
    use crate::features::types::Subtyping;

    /// `Nat = μN. <zero: Unit, succ: N>`
    fn nat() -> Ty {
        mu("N", variant_ty(vec![("zero", Ty::Unit), ("succ", tvar("N"))]))
    }
    fn nat_body() -> Ty {
        variant_ty(vec![("zero", Ty::Unit), ("succ", nat())])
    }
    fn zero() -> Toy {
        fold(nat(), tag("zero", unit(), nat_body()))
    }
    fn succ(n: Toy) -> Toy {
        fold(nat(), tag("succ", n, nat_body()))
    }

    #[test]
    fn a_recursive_type_unfolds_once() {
        assert_eq!(nat().unfolded(), Some(nat_body()));
        // um tipo que não é `μ`, ou que tem variável livre, não desdobra
        assert_eq!(Ty::Bool.unfolded(), None);
        assert_eq!(mu("X", tvar("Y")).unfolded(), None);
    }

    #[test]
    fn the_unfolding_is_not_equal_to_the_recursive_type() {
        assert!(!nat().is_subtype_of(&nat_body()));
        assert!(!nat_body().is_subtype_of(&nat()));
    }

    #[test]
    fn recursive_types_are_equal_up_to_renaming_the_bound_variable() {
        let a = mu("X", variant_ty(vec![("zero", Ty::Unit), ("succ", tvar("X"))]));
        assert!(a.is_subtype_of(&nat()) && nat().is_subtype_of(&a));
        assert!(!mu("X", tvar("X")).is_subtype_of(&mu("X", Ty::Unit)));
        // `μX. μY. X` e `μY. μX. Y` ligam à variável de fora
        assert!(mu("X", mu("Y", tvar("X"))).is_subtype_of(&mu("Y", mu("X", tvar("Y")))));
        assert!(!mu("X", mu("Y", tvar("X"))).is_subtype_of(&mu("X", mu("Y", tvar("Y")))));
    }

    #[test]
    fn prints_recursive_types_and_terms() {
        assert_eq!(nat().to_string(), "μN. <succ:N, zero:Unit>");
        // o `μ` vai tão à direita quanto der: à esquerda de `->` leva parênteses
        let arrow = Ty::Arrow(Box::new(mu("X", tvar("X"))), Box::new(Ty::Bool));
        assert_eq!(arrow.to_string(), "(μX. X) -> Bool");
        assert!(zero().to_string().starts_with("fold [μN. <succ:N, zero:Unit>] "), "{}", zero());
        let t = unfold(nat(), app(var("f"), var("x")));
        assert_eq!(t.to_string(), "unfold [μN. <succ:N, zero:Unit>] (f x)");
    }

    #[test]
    fn fold_then_unfold_cancels_in_one_step() {
        let t = unfold(nat(), zero());
        let (rule, next, path) = step(&t).unwrap();
        assert_eq!(rule.name(), "E-UnfldFld");
        assert_eq!(next, tag("zero", unit(), nat_body()));
        assert!(path.is_empty());
    }

    #[test]
    fn fold_waits_for_its_body_and_is_a_value_after() {
        assert!(!fold(Ty::Bool, if_(tru(), fls(), tru())).is_value());
        assert!(succ(zero()).is_value());
        let t = unfold(nat(), fold(nat(), tag("zero", if_(tru(), unit(), unit()), nat_body())));
        let (rules, last) = run(t);
        assert_eq!(rules, ["E-Unfld", "E-UnfldFld"]);
        assert_eq!(last, tag("zero", unit(), nat_body()));
    }

    #[test]
    fn typing_fold_and_unfold() {
        assert_eq!(type_of(&zero()).unwrap(), nat());
        assert_eq!(type_of(&succ(succ(zero()))).unwrap(), nat());
        assert_eq!(type_of(&unfold(nat(), succ(zero()))).unwrap(), nat_body());
    }

    #[test]
    fn typing_errors() {
        use crate::features::toy::TFailure;
        // anotação que não é `μ`
        let e = type_of(&fold(Ty::Bool, tru())).unwrap_err();
        assert!(matches!(e.error, TFailure::Recursive(RecursiveTypeError::NotRecursive { operator: "fold", .. })));
        assert!(e.path.is_empty());
        // argumento do tipo errado
        let e = type_of(&fold(nat(), tru())).unwrap_err();
        let TFailure::Recursive(RecursiveTypeError::FoldMismatch { expected, found, .. }) = &e.error else {
            panic!("{:?}", e.error)
        };
        assert_eq!((expected, found), (&nat_body(), &Ty::Bool));
        assert_eq!(e.path, vec![0]);
        // `unfold` de um termo que não é do μ-tipo
        let e = type_of(&unfold(nat(), tru())).unwrap_err();
        assert!(matches!(e.error, TFailure::Recursive(RecursiveTypeError::UnfoldMismatch { .. })));
        // o desdobramento não é o μ-tipo: `unfold` de um desdobrado falha
        assert!(type_of(&unfold(nat(), tag("zero", unit(), nat_body()))).is_err());
    }

    #[test]
    fn big_step_unfolds_a_value() {
        let d = eval(&unfold(nat(), succ(zero()))).unwrap();
        assert_eq!(d.conclusion.value, tag("succ", zero(), nat_body()));
        assert_eq!(d.rule.name(), "E-Unfld");
        let d = eval(&succ(zero())).unwrap();
        assert_eq!(d.rule.name(), "E-Fld");
    }

    #[test]
    fn big_step_unfold_of_a_non_fold_is_an_error() {
        // ill-typed: `unfold` de um booleano
        let e = eval(&unfold(nat(), tru())).unwrap_err();
        assert!(matches!(e.error, crate::features::toy::Failure::Recursive(RecursiveEvalError::ExpectedFold { .. })));
        assert_eq!(e.path, vec![0]);
    }

    #[test]
    fn the_subtyping_policy_is_consulted() {
        // `fold` aceita um subtipo do desdobramento: um registro com mais campos
        let ty = mu("X", Ty::Record(vec![("a".into(), Ty::Unit)]));
        let wider = record(vec![("a", unit()), ("b", tru())]);
        assert!(type_of(&fold(ty, wider)).is_ok());
    }
}
