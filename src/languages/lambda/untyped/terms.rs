//! Termos de `lambda` (TAPL, fig. 5-3): `t ::= x | λx. t | t t`.

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::Outline;

use crate::backbone::semantics::substitution::NamedSubstitutionTerm;
use crate::backbone::syntax::binders::{Binder, Syntax};

/// As construções com mais de um filho, para as
/// [relações de ordem](crate::backbone::semantics::OrderPolicy): na aplicação,
/// o filho 0 é a função e o filho 1, o argumento.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Construct {
    App,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    /// `x`
    Var(String),
    /// `λx. body`
    Lambda { param: String, body: Box<Term> },
    /// `f x`
    App { func: Box<Term>, arg: Box<Term> },
}

impl Term {
    pub fn variable(name: impl Into<String>) -> Self {
        Self::Var(name.into())
    }

    pub fn lambda(param: impl Into<String>, body: Term) -> Self {
        Self::Lambda { param: param.into(), body: Box::new(body) }
    }

    pub fn app(func: Term, arg: Term) -> Self {
        Self::App { func: Box::new(func), arg: Box::new(arg) }
    }

    /// Os valores do call-by-value e do call-by-name: as abstrações.
    pub fn is_value(&self) -> bool {
        matches!(self, Term::Lambda { .. })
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
            Term::Var(_) => vec![],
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
        match self {
            Term::Var(_) => self.clone(),
            Term::Lambda { param, .. } => Term::lambda(
                binder.unwrap_or_else(|| param.clone()),
                kids.next().expect("a lambda has a body"),
            ),
            Term::App { .. } => Term::app(
                kids.next().expect("an application has a function"),
                kids.next().expect("an application has an argument"),
            ),
        }
    }

    fn same_node(&self, other: &Term) -> bool {
        matches!(
            (self, other),
            (Term::Lambda { .. }, Term::Lambda { .. }) | (Term::App { .. }, Term::App { .. })
        )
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
            Self::Var(x) => write!(f, "{x}"),
            Self::Lambda { param, body } => write!(f, "λ{param}. {body}"),
            Self::App { func, arg } => {
                // só uma abstração à esquerda precisa de parênteses (ela se
                // estende o mais à direita possível)
                match **func {
                    Term::Lambda { .. } => write!(f, "({func})")?,
                    _ => write!(f, "{func}")?,
                }
                write!(f, " ")?;
                match **arg {
                    Term::Var(_) => write!(f, "{arg}"),
                    _ => write!(f, "({arg})"),
                }
            }
        }
    }
}

impl Term {
    /// O AST, com os filhos na ordem do texto (ver `common::outline`).
    pub fn outline(&self) -> Outline {
        match self {
            Term::Var(name) => Outline::leaf(name.clone()),
            Term::Lambda { param, body } => Outline::new(format!("λ{param}"), vec![body.outline()]),
            Term::App { func, arg } => Outline::new("app", vec![func.outline(), arg.outline()]),
        }
    }
}
