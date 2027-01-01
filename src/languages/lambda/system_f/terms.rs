//! Termos de System F (TAPL, cap. 23): `Bools` + `Lambda` anotado + `Poly`.
//!
//! `t ::= x | λx:T. t | t t | true | false | if t then t else t | ΛX<:T. t | t [T]
//!      | {*T, t} as T | let {X, x} = t in t | nil [T] | cons [T] t t | isnil [T] t | head [T] t | tail [T] t`
//!
//! (`{*T, t} as T` e `let` são os existenciais do cap. 24, ver [`crate::features::exist`]; as
//! operações de lista são o fragmento [`crate::features::lists`], com `List T` em [`Type`])
//!
//! (`ΛX. t` é `ΛX<:Top. t`; os limites só são aceitos pela tipagem de F<:.)

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::Outline;
use crate::backbone::semantics::substitution::NamedSubstitutionTerm;
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::ToLatex;
use crate::features::bools::{
    children_bools, fmt_bools, latex_bools, outline_bools, rebuild_bools, same_node_bools, Bools, HasBools,
};
use crate::features::lambda::{
    as_var_lambda, binder_lambda, children_lambda, fmt_lambda, latex_lambda, outline_lambda,
    rebuild_lambda, same_node_lambda, HasLambda, Lambda,
};
use crate::features::exist::{
    binder_exist, children_exist, fmt_exist, latex_exist, map_own_types_exist, outline_exist, own_types_exist,
    rebuild_exist, rename_type_binder_exist, same_node_exist, type_binder_exist, Exist, HasExist,
};
use crate::features::lists::{
    children_lists, fmt_lists, latex_lists, map_own_types_lists, outline_lists, own_types_lists, rebuild_lists,
    same_node_lists, HasLists, Lists,
};
use crate::features::poly::{
    children_poly, fmt_poly, latex_poly, map_own_types_poly, outline_poly, own_types_poly,
    rebuild_poly, same_node_poly, HasPoly, Poly, TypeSyntax,
};
use crate::features::term::FamilyTerm;

use super::types::Type;

/// A construção cuja ordem de visita a linguagem parametriza (só há a aplicação).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Construct {
    App,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    Bool(Bools<Term>),
    Lam(Lambda<Term, Type>),
    Poly(Poly<Term, Type>),
    Exist(Exist<Term, Type>),
    Lst(Lists<Term, Type>),
}

impl HasBools for Term {
    fn from_bools(node: Bools<Self>) -> Self {
        Self::Bool(node)
    }
    fn as_bools(&self) -> Option<&Bools<Self>> {
        match self {
            Self::Bool(node) => Some(node),
            _ => None,
        }
    }
}

impl HasLambda<Type> for Term {
    fn from_lambda(node: Lambda<Self, Type>) -> Self {
        Self::Lam(node)
    }
    fn as_lambda(&self) -> Option<&Lambda<Self, Type>> {
        match self {
            Self::Lam(node) => Some(node),
            _ => None,
        }
    }
}

impl HasPoly<Type> for Term {
    fn from_poly(node: Poly<Self, Type>) -> Self {
        Self::Poly(node)
    }
    fn as_poly(&self) -> Option<&Poly<Self, Type>> {
        match self {
            Self::Poly(node) => Some(node),
            _ => None,
        }
    }
}

impl HasExist<Type> for Term {
    fn from_exist(node: Exist<Self, Type>) -> Self {
        Self::Exist(node)
    }
    fn as_exist(&self) -> Option<&Exist<Self, Type>> {
        match self {
            Self::Exist(node) => Some(node),
            _ => None,
        }
    }
}

impl HasLists<Type> for Term {
    fn from_lists(node: Lists<Self, Type>) -> Self {
        Self::Lst(node)
    }
    fn as_lists(&self) -> Option<&Lists<Self, Type>> {
        match self {
            Self::Lst(node) => Some(node),
            _ => None,
        }
    }
}

impl FamilyTerm for Term {
    /// Valores: `true`, `false`, `λx:T. t`, `ΛX. t` e um pacote de valor.
    fn is_value(&self) -> bool {
        matches!(
            self,
            Term::Bool(Bools::True | Bools::False)
                | Term::Lam(Lambda::Abs { .. })
                | Term::Poly(Poly::TyAbs { .. })
        ) || matches!(self, Term::Exist(Exist::Pack { body, .. }) if body.is_value())
            || matches!(self, Term::Lst(Lists::Nil { .. }))
            || matches!(self, Term::Lst(Lists::Cons { head, tail, .. }) if head.is_value() && tail.is_value())
    }

    fn is_atom(&self) -> bool {
        matches!(self, Term::Lam(Lambda::Var(_)) | Term::Bool(Bools::True | Bools::False) | Term::Lst(Lists::Nil { .. }))
    }

    /// `λ`, `Λ`, `if`, `let` e `as T` se estendem o mais à direita possível.
    fn is_open(&self) -> bool {
        matches!(
            self,
            Term::Lam(Lambda::Abs { .. })
                | Term::Bool(Bools::If(..))
                | Term::Poly(Poly::TyAbs { .. })
                | Term::Exist(_)
        )
    }
}

impl Term {
    pub fn variable(name: impl Into<String>) -> Self {
        Self::Lam(Lambda::Var(name.into()))
    }

    pub fn boolean(value: bool) -> Self {
        Self::Bool(if value { Bools::True } else { Bools::False })
    }

    pub fn if_then_else(condition: Term, then_branch: Term, else_branch: Term) -> Self {
        Self::Bool(Bools::If(Box::new(condition), Box::new(then_branch), Box::new(else_branch)))
    }

    pub fn lambda(param: impl Into<String>, ty: Type, body: Term) -> Self {
        Self::Lam(Lambda::Abs { param: param.into(), ann: ty, body: Box::new(body) })
    }

    pub fn app(func: Term, arg: Term) -> Self {
        Self::Lam(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
    }

    /// `ΛX. t`
    pub fn ty_abs(param: impl Into<String>, body: Term) -> Self {
        Self::Poly(Poly::TyAbs { param: param.into(), bound: None, body: Box::new(body) })
    }

    /// `ΛX<:B. t`
    pub fn ty_abs_bounded(param: impl Into<String>, bound: Type, body: Term) -> Self {
        Self::Poly(Poly::TyAbs { param: param.into(), bound: Some(bound), body: Box::new(body) })
    }

    /// `t [T]`
    pub fn ty_app(func: Term, arg: Type) -> Self {
        Self::Poly(Poly::TyApp { func: Box::new(func), arg })
    }

    /// `{*S, t} as T`
    pub fn pack(witness: Type, body: Term, ann: Type) -> Self {
        Self::Exist(Exist::Pack { witness, body: Box::new(body), ann })
    }

    /// `let {X, x} = t1 in t2`
    pub fn unpack(ty_param: impl Into<String>, param: impl Into<String>, scrutinee: Term, body: Term) -> Self {
        Self::Exist(Exist::Unpack {
            ty_param: ty_param.into(),
            param: param.into(),
            scrutinee: Box::new(scrutinee),
            body: Box::new(body),
        })
    }

    /// `nil [T]`
    pub fn nil(elem: Type) -> Self {
        Self::Lst(Lists::Nil { elem })
    }

    /// `cons [T] h t`
    pub fn cons(elem: Type, head: Term, tail: Term) -> Self {
        Self::Lst(Lists::Cons { elem, head: Box::new(head), tail: Box::new(tail) })
    }

    /// `isnil [T] t`
    pub fn isnil(elem: Type, list: Term) -> Self {
        Self::Lst(Lists::IsNil { elem, list: Box::new(list) })
    }

    /// `head [T] t`
    pub fn head(elem: Type, list: Term) -> Self {
        Self::Lst(Lists::Head { elem, list: Box::new(list) })
    }

    /// `tail [T] t`
    pub fn tail(elem: Type, list: Term) -> Self {
        Self::Lst(Lists::Tail { elem, list: Box::new(list) })
    }

    pub fn is_value(&self) -> bool {
        FamilyTerm::is_value(self)
    }

    pub fn free_vars(&self) -> BTreeSet<String> {
        Syntax::free_vars(self)
    }

    /// `[name ↦ replacement] self` (termos em termos).
    pub fn substitute(&self, name: &str, replacement: &Term) -> Term {
        Syntax::substitute(self, name, replacement)
    }

    /// `[X ↦ ty] self` (tipos em termos): ver [`TypeSyntax::substitute_type`].
    pub fn substitute_type(&self, name: &str, ty: &Type) -> Term {
        TypeSyntax::substitute_type(self, name, ty)
    }

    pub fn alpha_eq(&self, other: &Term) -> bool {
        Syntax::alpha_eq(self, other)
    }

    pub fn outline(&self) -> Outline {
        match self {
            Term::Bool(node) => outline_bools(node, &|t: &Term| t.outline()),
            Term::Lam(node) => outline_lambda(node, &|t: &Term| t.outline()),
            Term::Poly(node) => outline_poly(node, &|t: &Term| t.outline()),
            Term::Exist(node) => outline_exist(node, &|t: &Term| t.outline()),
            Term::Lst(node) => outline_lists(node, &|t: &Term| t.outline()),
        }
    }
}

impl Syntax for Term {
    fn as_var(&self) -> Option<&str> {
        match self {
            Term::Lam(node) => as_var_lambda(node),
            _ => None,
        }
    }

    fn var(name: String) -> Self {
        Term::variable(name)
    }

    fn children(&self) -> Vec<&Term> {
        match self {
            Term::Bool(node) => children_bools(node),
            Term::Lam(node) => children_lambda(node),
            Term::Poly(node) => children_poly(node),
            Term::Exist(node) => children_exist(node),
            Term::Lst(node) => children_lists(node),
        }
    }

    /// Só as variáveis de *termo* ligam aqui; `ΛX` liga uma variável de tipo
    /// (ver [`TypeSyntax`]).
    fn binder(&self) -> Option<Binder<'_>> {
        match self {
            Term::Lam(node) => binder_lambda(node),
            Term::Exist(node) => binder_exist(node),
            _ => None,
        }
    }

    fn rebuild(&self, binder: Option<String>, children: Vec<Term>) -> Term {
        match self {
            Term::Bool(node) => rebuild_bools(node, children),
            Term::Lam(node) => rebuild_lambda(node, binder, children),
            Term::Poly(node) => rebuild_poly(node, children),
            Term::Exist(node) => rebuild_exist(node, binder, children),
            Term::Lst(node) => rebuild_lists(node, children),
        }
    }

    fn same_node(&self, other: &Term) -> bool {
        match (self, other) {
            (Term::Bool(a), Term::Bool(b)) => same_node_bools(a, b),
            (Term::Lam(a), Term::Lam(b)) => same_node_lambda(a, b),
            (Term::Poly(a), Term::Poly(b)) => same_node_poly(a, b),
            (Term::Exist(a), Term::Exist(b)) => same_node_exist(a, b),
            (Term::Lst(a), Term::Lst(b)) => same_node_lists(a, b),
            _ => false,
        }
    }
}

impl TypeSyntax<Type> for Term {
    fn own_types(&self) -> Vec<&Type> {
        match self {
            Term::Lam(Lambda::Abs { ann, .. }) => vec![ann],
            Term::Poly(node) => own_types_poly(node),
            Term::Exist(node) => own_types_exist(node),
            Term::Lst(node) => own_types_lists(node),
            _ => vec![],
        }
    }

    /// `let {X, x} = t1 in t2` liga `X` em `t2`.
    fn type_binder(&self) -> Option<(&str, &'static [usize])> {
        match self {
            Term::Exist(node) => type_binder_exist(node),
            _ => None,
        }
    }

    fn rename_type_binder(&self, name: String) -> Term {
        match self {
            Term::Exist(node) => rename_type_binder_exist(node, name),
            other => other.clone(),
        }
    }

    fn map_own_types(&self, f: &dyn Fn(&Type) -> Type) -> Term {
        match self {
            Term::Lam(Lambda::Abs { param, ann, body }) => {
                Term::Lam(Lambda::Abs { param: param.clone(), ann: f(ann), body: body.clone() })
            }
            Term::Poly(node) => map_own_types_poly(node, f),
            Term::Exist(node) => map_own_types_exist(node, f),
            Term::Lst(node) => map_own_types_lists(node, f),
            other => other.clone(),
        }
    }
}

impl NamedSubstitutionTerm for Term {
    fn substitute_name(&self, name: &str, replacement: &Term) -> Term {
        self.substitute(name, replacement)
    }
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Term::Bool(node) => fmt_bools(node, f),
            Term::Lam(node) => fmt_lambda(node, f),
            Term::Poly(node) => fmt_poly(node, f),
            Term::Exist(node) => fmt_exist(node, f),
            Term::Lst(node) => fmt_lists(node, f),
        }
    }
}

impl ToLatex for Term {
    fn to_latex(&self) -> String {
        match self {
            Term::Bool(node) => latex_bools(node),
            Term::Lam(node) => latex_lambda(node),
            Term::Poly(node) => latex_poly(node),
            Term::Exist(node) => latex_exist(node),
            Term::Lst(node) => latex_lists(node),
        }
    }
}
