//! Os tipos de System F (TAPL, cap. 23): `T ::= X | Bool | T → T | ∀X. T`.

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::syntax::binders::fresh_name;
use crate::backbone::ToLatex;
use crate::features::lambda::{Annotation, ArrowType};
use crate::features::poly::PolyType;
use crate::features::types::{BoolType, Subtyping};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    Bool,
    /// Uma variável de tipo, `X`.
    Var(String),
    Arrow(Box<Type>, Box<Type>),
    /// `∀X. T`
    Forall(String, Box<Type>),
}

impl Type {
    /// `Bool` é o tipo dos booleanos; qualquer outro nome é uma variável de tipo.
    pub fn named(name: impl Into<String>) -> Self {
        let name = name.into();
        if name == "Bool" {
            Self::Bool
        } else {
            Self::Var(name)
        }
    }

    pub fn arrow(from: Type, to: Type) -> Self {
        Self::Arrow(Box::new(from), Box::new(to))
    }

    pub fn forall(param: impl Into<String>, body: Type) -> Self {
        Self::Forall(param.into(), Box::new(body))
    }

    fn all_names(&self, out: &mut BTreeSet<String>) {
        match self {
            Self::Bool => {}
            Self::Var(x) => {
                out.insert(x.clone());
            }
            Self::Arrow(a, b) => {
                a.all_names(out);
                b.all_names(out);
            }
            Self::Forall(x, body) => {
                out.insert(x.clone());
                body.all_names(out);
            }
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Bool => write!(f, "Bool"),
            Self::Var(x) => write!(f, "{x}"),
            // `->` associa à direita; um `∀` à esquerda se estenderia sobre a seta
            Self::Arrow(from, to) => match **from {
                Type::Arrow(..) | Type::Forall(..) => write!(f, "({from})->{to}"),
                _ => write!(f, "{from}->{to}"),
            },
            Self::Forall(x, body) => write!(f, "∀{x}. {body}"),
        }
    }
}

impl ToLatex for Type {
    fn to_latex(&self) -> String {
        match self {
            Type::Bool => r"\mathsf{Bool}".to_string(),
            Type::Var(x) => x.clone(),
            Type::Arrow(from, to) => match **from {
                Type::Arrow(..) | Type::Forall(..) => format!(r"({}) \to {}", from.to_latex(), to.to_latex()),
                _ => format!(r"{} \to {}", from.to_latex(), to.to_latex()),
            },
            Type::Forall(x, body) => format!(r"\forall {x}.\, {}", body.to_latex()),
        }
    }
}

impl Annotation for Type {
    fn plain(&self) -> String {
        format!(":{self}")
    }
    fn latex(&self) -> String {
        format!("{{:}}{}", self.to_latex())
    }
}

impl ArrowType for Type {
    fn arrow(from: Self, to: Self) -> Self {
        Type::arrow(from, to)
    }
    fn as_arrow(&self) -> Option<(&Self, &Self)> {
        match self {
            Type::Arrow(from, to) => Some((from, to)),
            _ => None,
        }
    }
}

impl BoolType for Type {
    fn bool() -> Self {
        Type::Bool
    }
}

/// Em System F os tipos se comparam módulo α-equivalência: `∀X. X->X` e `∀Y. Y->Y`
/// são o mesmo tipo.
impl Subtyping for Type {
    fn is_subtype_of(&self, other: &Self) -> bool {
        PolyType::alpha_eq(self, other)
    }
}

impl PolyType for Type {
    fn tvar(name: String) -> Self {
        Type::Var(name)
    }
    fn forall(param: String, body: Self) -> Self {
        Type::Forall(param, Box::new(body))
    }
    fn as_forall(&self) -> Option<(&str, &Self)> {
        match self {
            Type::Forall(x, body) => Some((x, body)),
            _ => None,
        }
    }

    fn free_tyvars(&self) -> BTreeSet<String> {
        match self {
            Type::Bool => BTreeSet::new(),
            Type::Var(x) => BTreeSet::from([x.clone()]),
            Type::Arrow(a, b) => {
                let mut free = a.free_tyvars();
                free.extend(b.free_tyvars());
                free
            }
            Type::Forall(x, body) => {
                let mut free = body.free_tyvars();
                free.remove(x);
                free
            }
        }
    }

    fn substitute_ty(&self, x: &str, with: &Self) -> Self {
        match self {
            Type::Bool => Type::Bool,
            Type::Var(y) if y == x => with.clone(),
            Type::Var(y) => Type::Var(y.clone()),
            Type::Arrow(a, b) => Type::arrow(a.substitute_ty(x, with), b.substitute_ty(x, with)),
            // `∀x` faz sombra
            Type::Forall(y, _) if y == x => self.clone(),
            Type::Forall(y, body) if with.free_tyvars().contains(y) => {
                // `∀y` capturaria um `y` livre em `with`: renomeia
                let mut avoid = with.free_tyvars();
                body.all_names(&mut avoid);
                avoid.insert(y.clone());
                avoid.insert(x.to_string());
                let fresh = fresh_name(y, &avoid);
                let renamed = body.substitute_ty(y, &Type::Var(fresh.clone()));
                Type::forall(fresh, renamed.substitute_ty(x, with))
            }
            Type::Forall(y, body) => Type::forall(y.clone(), body.substitute_ty(x, with)),
        }
    }

    fn alpha_eq(&self, other: &Self) -> bool {
        fn go<'a>(a: &'a Type, b: &'a Type, left: &mut Vec<&'a str>, right: &mut Vec<&'a str>) -> bool {
            match (a, b) {
                (Type::Bool, Type::Bool) => true,
                (Type::Var(x), Type::Var(y)) => {
                    // a ligação mais interna que usa o nome; livres comparam por nome
                    let i = left.iter().rposition(|n| n == x);
                    let j = right.iter().rposition(|n| n == y);
                    match (i, j) {
                        (Some(i), Some(j)) => i == j,
                        (None, None) => x == y,
                        _ => false,
                    }
                }
                (Type::Arrow(a1, a2), Type::Arrow(b1, b2)) => {
                    go(a1, b1, left, right) && go(a2, b2, left, right)
                }
                (Type::Forall(x, a), Type::Forall(y, b)) => {
                    left.push(x);
                    right.push(y);
                    let equal = go(a, b, left, right);
                    left.pop();
                    right.pop();
                    equal
                }
                _ => false,
            }
        }
        go(self, other, &mut Vec::new(), &mut Vec::new())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn x() -> Type {
        Type::named("X")
    }

    fn id_type(v: &str) -> Type {
        let v = Type::named(v);
        Type::forall(match &v { Type::Var(n) => n.clone(), _ => unreachable!() }, Type::arrow(v.clone(), v))
    }

    #[test]
    fn bool_is_special_and_other_names_are_variables() {
        assert_eq!(Type::named("Bool"), Type::Bool);
        assert_eq!(Type::named("X"), Type::Var("X".into()));
    }

    #[test]
    fn display_parenthesizes_a_forall_on_the_left_of_an_arrow() {
        assert_eq!(id_type("X").to_string(), "∀X. X->X");
        assert_eq!(Type::arrow(id_type("X"), Type::Bool).to_string(), "(∀X. X->X)->Bool");
        assert_eq!(Type::arrow(Type::Bool, id_type("X")).to_string(), "Bool->∀X. X->X");
    }

    #[test]
    fn alpha_equivalence_renames_bound_variables_only() {
        assert!(id_type("X").is_subtype_of(&id_type("Y")));
        assert!(!id_type("X").is_subtype_of(&Type::arrow(Type::Bool, Type::Bool)));
        // livres comparam por nome
        assert!(!Type::named("X").is_subtype_of(&Type::named("Y")));
        // `∀X. ∀Y. X->Y` não é `∀X. ∀Y. Y->X`
        let a = Type::forall("X", Type::forall("Y", Type::arrow(Type::named("X"), Type::named("Y"))));
        let b = Type::forall("X", Type::forall("Y", Type::arrow(Type::named("Y"), Type::named("X"))));
        assert!(!a.is_subtype_of(&b));
        // … mas é `∀A. ∀B. A->B`
        let c = Type::forall("A", Type::forall("B", Type::arrow(Type::named("A"), Type::named("B"))));
        assert!(a.is_subtype_of(&c));
    }

    #[test]
    fn substitution_replaces_free_occurrences_only() {
        // [X ↦ Bool] (X -> ∀X. X) = Bool -> ∀X. X
        let t = Type::arrow(x(), Type::forall("X", x()));
        assert_eq!(t.substitute_ty("X", &Type::Bool).to_string(), "Bool->∀X. X");
    }

    #[test]
    fn substitution_avoids_capture() {
        // [X ↦ Y] (∀Y. X -> Y) renomeia o ∀: ∀Y1. Y -> Y1
        let t = Type::forall("Y", Type::arrow(x(), Type::named("Y")));
        let result = t.substitute_ty("X", &Type::named("Y"));
        assert_eq!(result.to_string(), "∀Y1. Y->Y1");
        assert!(result.free_tyvars().contains("Y"));
    }

    #[test]
    fn free_variables_skip_the_bound_ones() {
        let t = Type::forall("X", Type::arrow(x(), Type::named("Z")));
        assert_eq!(t.free_tyvars(), BTreeSet::from(["Z".to_string()]));
    }
}
