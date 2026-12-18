use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::Outline;

use crate::backbone::semantics::substitution::NamedSubstitutionTerm;
use crate::backbone::syntax::binders::{Binder, Syntax};

use super::types::Type;

/// As construções cuja ordem de visita dos filhos a linguagem parametriza
/// ([`OrderPolicy`](crate::backbone::semantics::OrderPolicy)). Na aplicação, o
/// filho 0 é a função e o filho 1, o argumento.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Construct {
    App,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    /// `x`
    Var(String),
    /// `true`
    True,
    /// `false`
    False,
    /// `if c then t else e`
    If { condition: Box<Term>, then_branch: Box<Term>, else_branch: Box<Term> },
    /// `λx:T. body`
    Lambda { param: String, ty: Type, body: Box<Term> },
    /// `f x`
    App { func: Box<Term>, arg: Box<Term> },
}

impl Term {
    pub fn variable(name: impl Into<String>) -> Self {
        Self::Var(name.into())
    }

    pub fn boolean(value: bool) -> Self {
        if value {
            Self::True
        } else {
            Self::False
        }
    }

    pub fn if_then_else(condition: Term, then_branch: Term, else_branch: Term) -> Self {
        Self::If {
            condition: Box::new(condition),
            then_branch: Box::new(then_branch),
            else_branch: Box::new(else_branch),
        }
    }

    pub fn lambda(param: impl Into<String>, ty: Type, body: Term) -> Self {
        Self::Lambda { param: param.into(), ty, body: Box::new(body) }
    }

    pub fn app(func: Term, arg: Term) -> Self {
        Self::App { func: Box::new(func), arg: Box::new(arg) }
    }

    /// Valores: `true`, `false` e as abstrações (TAPL, cap. 9).
    pub fn is_value(&self) -> bool {
        matches!(self, Term::True | Term::False | Term::Lambda { .. })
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
}

impl Syntax for Term {
    fn as_var(&self) -> Option<&str> {
        match self {
            Term::Var(x) => Some(x),
            _ => None,
        }
    }

    fn var(name: String) -> Self {
        Term::Var(name)
    }

    fn children(&self) -> Vec<&Term> {
        match self {
            Term::Var(_) | Term::True | Term::False => vec![],
            Term::If { condition, then_branch, else_branch } => {
                vec![condition, then_branch, else_branch]
            }
            Term::Lambda { body, .. } => vec![body],
            Term::App { func, arg } => vec![func, arg],
        }
    }

    fn binder(&self) -> Option<Binder<'_>> {
        match self {
            Term::Lambda { param, .. } => Some(Binder { name: param, scope: &[0] }),
            _ => None,
        }
    }

    fn rebuild(&self, binder: Option<String>, children: Vec<Term>) -> Term {
        let mut kids = children.into_iter();
        let mut next = |what: &str| kids.next().unwrap_or_else(|| panic!("missing child: {what}"));
        match self {
            Term::Var(_) | Term::True | Term::False => self.clone(),
            Term::If { .. } => {
                Term::if_then_else(next("condition"), next("then branch"), next("else branch"))
            }
            Term::Lambda { param, ty, .. } => {
                Term::lambda(binder.unwrap_or_else(|| param.clone()), ty.clone(), next("body"))
            }
            Term::App { .. } => Term::app(next("function"), next("argument")),
        }
    }

    fn same_node(&self, other: &Term) -> bool {
        match (self, other) {
            (Term::True, Term::True) | (Term::False, Term::False) => true,
            (Term::If { .. }, Term::If { .. }) | (Term::App { .. }, Term::App { .. }) => true,
            (Term::Lambda { ty: t, .. }, Term::Lambda { ty: u, .. }) => t == u,
            _ => false,
        }
    }
}

impl NamedSubstitutionTerm for Term {
    fn substitute_name(&self, name: &str, replacement: &Term) -> Term {
        self.substitute(name, replacement)
    }
}

/// Átomos não precisam de parênteses como argumento de uma aplicação.
fn is_atom(term: &Term) -> bool {
    matches!(term, Term::Var(_) | Term::True | Term::False)
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Var(x) => write!(f, "{x}"),
            Self::True => write!(f, "true"),
            Self::False => write!(f, "false"),
            Self::If { condition, then_branch, else_branch } => {
                write!(f, "if {condition} then {then_branch} else {else_branch}")
            }
            Self::Lambda { param, ty, body } => write!(f, "λ{param}:{ty}. {body}"),
            Self::App { func, arg } => {
                // Aplicação é associativa à esquerda: só uma abstração ou um
                // `if` à esquerda precisam de parênteses (os dois se estendem
                // o mais à direita possível).
                match **func {
                    Term::Lambda { .. } | Term::If { .. } => write!(f, "({func})")?,
                    _ => write!(f, "{func}")?,
                }
                write!(f, " ")?;
                if is_atom(arg) {
                    write!(f, "{arg}")
                } else {
                    write!(f, "({arg})")
                }
            }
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

impl Term {
    /// O AST, com os filhos na ordem do texto (ver `common::outline`).
    pub fn outline(&self) -> Outline {
        match self {
            Term::Var(name) => Outline::leaf(name.clone()),
            Term::True => Outline::leaf("true"),
            Term::False => Outline::leaf("false"),
            Term::If { condition, then_branch, else_branch } => Outline::new(
                "if",
                vec![condition.outline(), then_branch.outline(), else_branch.outline()],
            ),
            Term::Lambda { param, ty, body } => {
                Outline::new(format!("λ{param}:{ty}"), vec![body.outline()])
            }
            Term::App { func, arg } => Outline::new("app", vec![func.outline(), arg.outline()]),
        }
    }
}
