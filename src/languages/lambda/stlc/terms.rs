//! Termos de `stlc` (TAPL, caps. 9 e 10): `Bools` + `Lambda` anotado com tipos.

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::Outline;
use crate::backbone::semantics::substitution::NamedSubstitutionTerm;
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::ToLatex;
use crate::features::bools::{
    children_bools, fmt_bools, latex_bools, outline_bools, rebuild_bools, same_node_bools,
    Bools, HasBools,
};
use crate::features::lambda::{
    as_var_lambda, binder_lambda, children_lambda, fmt_lambda, latex_lambda, outline_lambda,
    rebuild_lambda, same_node_lambda, HasLambda, Lambda,
};
use crate::features::term::FamilyTerm;

use super::types::Type;

/// As construções cuja ordem de visita dos filhos a linguagem parametriza
/// ([`OrderPolicy`](crate::backbone::semantics::OrderPolicy)). Na aplicação, o
/// filho 0 é a função e o filho 1, o argumento.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Construct {
    App,
}

/// `t ::= x | λx:T. t | t t | true | false | if t then t else t`
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    Bool(Bools<Term>),
    Lam(Lambda<Term, Type>),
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

impl FamilyTerm for Term {
    /// Valores: `true`, `false` e as abstrações (TAPL, cap. 9).
    fn is_value(&self) -> bool {
        matches!(
            self,
            Term::Bool(Bools::True | Bools::False) | Term::Lam(Lambda::Abs { .. })
        )
    }

    /// Átomos não precisam de parênteses como argumento de uma aplicação.
    fn is_atom(&self) -> bool {
        matches!(self, Term::Lam(Lambda::Var(_)) | Term::Bool(Bools::True | Bools::False))
    }

    /// Uma abstração ou um `if` à esquerda de uma aplicação precisam de
    /// parênteses (os dois se estendem o mais à direita possível).
    fn is_open(&self) -> bool {
        matches!(self, Term::Lam(Lambda::Abs { .. }) | Term::Bool(Bools::If(..)))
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
        Self::Bool(Bools::If(
            Box::new(condition),
            Box::new(then_branch),
            Box::new(else_branch),
        ))
    }

    pub fn lambda(param: impl Into<String>, ty: Type, body: Term) -> Self {
        Self::Lam(Lambda::Abs { param: param.into(), ann: ty, body: Box::new(body) })
    }

    pub fn app(func: Term, arg: Term) -> Self {
        Self::Lam(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
    }

    /// Valores: `true`, `false` e as abstrações (TAPL, cap. 9).
    pub fn is_value(&self) -> bool {
        FamilyTerm::is_value(self)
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
        match self {
            Term::Bool(node) => outline_bools(node, &|t: &Term| t.outline()),
            Term::Lam(node) => outline_lambda(node, &|t: &Term| t.outline()),
        }
    }
}

impl Syntax for Term {
    fn as_var(&self) -> Option<&str> {
        match self {
            Term::Lam(node) => as_var_lambda(node),
            Term::Bool(_) => None,
        }
    }

    fn var(name: String) -> Self {
        Term::variable(name)
    }

    fn children(&self) -> Vec<&Term> {
        match self {
            Term::Bool(node) => children_bools(node),
            Term::Lam(node) => children_lambda(node),
        }
    }

    fn binder(&self) -> Option<Binder<'_>> {
        match self {
            Term::Lam(node) => binder_lambda(node),
            Term::Bool(_) => None,
        }
    }

    fn rebuild(&self, binder: Option<String>, children: Vec<Term>) -> Term {
        match self {
            Term::Bool(node) => rebuild_bools(node, children),
            Term::Lam(node) => rebuild_lambda(node, binder, children),
        }
    }

    fn same_node(&self, other: &Term) -> bool {
        match (self, other) {
            (Term::Bool(a), Term::Bool(b)) => same_node_bools(a, b),
            (Term::Lam(a), Term::Lam(b)) => same_node_lambda(a, b),
            _ => false,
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
        }
    }
}

impl ToLatex for Term {
    fn to_latex(&self) -> String {
        match self {
            Term::Bool(node) => latex_bools(node),
            Term::Lam(node) => latex_lambda(node),
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::languages::lambda::stlc::testing::parse;

    #[test]
    fn free_variables() {
        assert!(parse("λx:A. x").free_vars().is_empty());
        let vars: Vec<_> = parse("λx:A. f x y").free_vars().into_iter().collect();
        assert_eq!(vars, vec!["f", "y"]);
    }

    #[test]
    fn free_variables_of_conditionals() {
        let vars: Vec<_> = parse("if a then b else λx:Bool. x c").free_vars().into_iter().collect();
        assert_eq!(vars, vec!["a", "b", "c"]);
        assert!(parse("if true then false else true").free_vars().is_empty());
    }

    #[test]
    fn values_are_booleans_and_abstractions() {
        assert!(parse("true").is_value());
        assert!(parse("false").is_value());
        assert!(parse("λx:A. x").is_value());
        assert!(!parse("x").is_value());
        assert!(!parse("if true then true else false").is_value());
        assert!(!parse("(λx:A. x) y").is_value());
    }

    #[test]
    fn substitution_replaces_free_occurrences() {
        let result = parse("f x").substitute("x", &parse("λy:A. y"));
        assert_eq!(result, parse("f (λy:A. y)"));
    }

    #[test]
    fn substitution_goes_into_conditionals() {
        let result = parse("if x then x else y").substitute("x", &parse("true"));
        assert_eq!(result, parse("if true then true else y"));
    }

    #[test]
    fn substitution_respects_shadowing() {
        let term = parse("λx:A. x");
        assert_eq!(term.substitute("x", &parse("z")), term);
    }

    #[test]
    fn substitution_avoids_capture() {
        // [x ↦ y](λy:A. x)  deve ser  λy1:A. y,  não  λy:A. y
        let result = parse("λy:A. x").substitute("x", &parse("y"));

        assert_eq!(result, parse("λy1:A. y"));
        assert!(result.alpha_eq(&parse("λz:A. y")));
        assert!(!result.alpha_eq(&parse("λy:A. y")));
    }

    #[test]
    fn alpha_equivalence() {
        assert!(parse("λx:A. x").alpha_eq(&parse("λy:A. y")));
        assert!(parse("λx:A. λy:A. x").alpha_eq(&parse("λa:A. λb:A. a")));
        assert!(!parse("λx:A. λy:A. x").alpha_eq(&parse("λa:A. λb:A. b")));
        assert!(!parse("λx:A. x").alpha_eq(&parse("λx:B. x")));
        assert!(!parse("λx:A. z").alpha_eq(&parse("λx:A. w"))); // livres diferentes
        assert!(parse("λx:Bool. if x then x else false").alpha_eq(&parse("λy:Bool. if y then y else false")));
        assert!(!parse("true").alpha_eq(&parse("false")));
    }
}
