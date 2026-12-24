//! Termos de `lambda` (TAPL, fig. 5-3): `t ::= x | λx. t | t t`.

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::Outline;
use crate::backbone::semantics::substitution::NamedSubstitutionTerm;
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::ToLatex;
use crate::features::lambda::{
    as_var_lambda, binder_lambda, children_lambda, fmt_lambda, latex_lambda, outline_lambda,
    rebuild_lambda, same_node_lambda, HasLambda, Lambda,
};
use crate::features::term::FamilyTerm;

/// As construções com mais de um filho, para as
/// [relações de ordem](crate::backbone::semantics::OrderPolicy): na aplicação,
/// o filho 0 é a função e o filho 1, o argumento.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Construct {
    App,
}

/// O termo de `lambda` é o fragmento [`Lambda`] e nada mais.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    Lam(Lambda<Term>),
}

impl HasLambda for Term {
    fn from_lambda(node: Lambda<Self>) -> Self {
        Self::Lam(node)
    }
    fn as_lambda(&self) -> Option<&Lambda<Self>> {
        let Self::Lam(node) = self;
        Some(node)
    }
}

impl FamilyTerm for Term {
    /// Os valores do call-by-value e do call-by-name: as abstrações.
    fn is_value(&self) -> bool {
        matches!(self.node(), Lambda::Abs { .. })
    }

    fn is_atom(&self) -> bool {
        matches!(self.node(), Lambda::Var(_))
    }
}

impl Term {
    pub fn variable(name: impl Into<String>) -> Self {
        Self::Lam(Lambda::Var(name.into()))
    }

    pub fn lambda(param: impl Into<String>, body: Term) -> Self {
        Self::Lam(Lambda::Abs { param: param.into(), ann: (), body: Box::new(body) })
    }

    pub fn app(func: Term, arg: Term) -> Self {
        Self::Lam(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
    }

    /// O nó do fragmento (o único que este termo tem).
    pub fn node(&self) -> &Lambda<Term> {
        let Self::Lam(node) = self;
        node
    }

    /// Variáveis livres (ver [`Syntax::free_vars`]).
    pub fn free_vars(&self) -> BTreeSet<String> {
        Syntax::free_vars(self)
    }

    /// `[name ↦ replacement] self`, sem captura (ver [`Syntax::substitute`]).
    pub fn substitute(&self, name: &str, replacement: &Term) -> Term {
        Syntax::substitute(self, name, replacement)
    }

    /// Igualdade módulo renomeação de variáveis ligadas (ver [`Syntax::alpha_eq`]).
    pub fn alpha_eq(&self, other: &Term) -> bool {
        Syntax::alpha_eq(self, other)
    }

    /// O AST, com os filhos na ordem do texto (ver `common::outline`).
    pub fn outline(&self) -> Outline {
        outline_lambda(self.node(), &|t: &Term| t.outline())
    }
}

impl Syntax for Term {
    fn as_var(&self) -> Option<&str> {
        as_var_lambda(self.node())
    }

    fn var(name: String) -> Self {
        Term::variable(name)
    }

    fn children(&self) -> Vec<&Term> {
        children_lambda(self.node())
    }

    fn binder(&self) -> Option<Binder<'_>> {
        binder_lambda(self.node())
    }

    fn rebuild(&self, binder: Option<String>, children: Vec<Term>) -> Term {
        rebuild_lambda(self.node(), binder, children)
    }

    fn same_node(&self, other: &Term) -> bool {
        same_node_lambda(self.node(), other.node())
    }
}

impl NamedSubstitutionTerm for Term {
    fn substitute_name(&self, name: &str, replacement: &Term) -> Term {
        self.substitute(name, replacement)
    }
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt_lambda(self.node(), f)
    }
}

impl ToLatex for Term {
    fn to_latex(&self) -> String {
        latex_lambda(self.node())
    }
}
