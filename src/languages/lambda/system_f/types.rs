//! Os tipos de System F (TAPL, cap. 23) e de F<: (cap. 26):
//! `T ::= X | Bool | Top | T → T | ∀X<:T. T`.
//!
//! Um só tipo serve às duas linguagens. `∀X. T` é `∀X<:Top. T`; em System F não
//! há subtipagem e `Top` nem os limites aparecem (a tipagem os recusa, ver
//! [`super::typing`]).

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::syntax::binders::fresh_name;
use crate::backbone::ToLatex;
use crate::features::lambda::{Annotation, ArrowType};
use crate::features::exist::ExistType;
use crate::features::poly::PolyType;
use crate::features::types::{BoolType, Subtyping};

use super::bounds::Kernel;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    Bool,
    /// O maior tipo: todo tipo é subtipo de `Top`.
    Top,
    /// Uma variável de tipo, `X`.
    Var(String),
    Arrow(Box<Type>, Box<Type>),
    /// `∀X<:B. T` (o limite `B` é `Top` em `∀X. T`)
    Forall(String, Box<Type>, Box<Type>),
    /// `∃X<:B. T` (o limite `B` é `Top` em `∃X. T`)
    Exists(String, Box<Type>, Box<Type>),
}

/// Os dois quantificadores de [`Type`] se comportam do mesmo modo diante das
/// variáveis ligadas; o que os distingue é só o símbolo.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Quantifier {
    Forall,
    Exists,
}

impl Quantifier {
    fn symbol(self) -> &'static str {
        match self {
            Self::Forall => "∀",
            Self::Exists => "∃",
        }
    }
    fn latex(self) -> &'static str {
        match self {
            Self::Forall => r"\forall",
            Self::Exists => r"\exists",
        }
    }
}

impl Type {
    /// `Bool` é o tipo dos booleanos e `Top` o maior tipo; qualquer outro nome é
    /// uma variável de tipo.
    pub fn named(name: impl Into<String>) -> Self {
        let name = name.into();
        match name.as_str() {
            "Bool" => Self::Bool,
            "Top" => Self::Top,
            _ => Self::Var(name),
        }
    }

    pub fn arrow(from: Type, to: Type) -> Self {
        Self::Arrow(Box::new(from), Box::new(to))
    }

    /// `∀X. T`
    pub fn forall(param: impl Into<String>, body: Type) -> Self {
        Self::Forall(param.into(), Box::new(Self::Top), Box::new(body))
    }

    /// `∀X<:B. T`
    pub fn forall_bounded(param: impl Into<String>, bound: Type, body: Type) -> Self {
        Self::Forall(param.into(), Box::new(bound), Box::new(body))
    }

    /// `∃X. T`
    pub fn exists(param: impl Into<String>, body: Type) -> Self {
        Self::Exists(param.into(), Box::new(Self::Top), Box::new(body))
    }

    /// `∃X<:B. T`
    pub fn exists_bounded(param: impl Into<String>, bound: Type, body: Type) -> Self {
        Self::Exists(param.into(), Box::new(bound), Box::new(body))
    }

    /// `(quantificador, X, limite, corpo)` de um `∀` ou `∃`.
    pub fn quantified(&self) -> Option<(Quantifier, &str, &Type, &Type)> {
        match self {
            Self::Forall(x, bound, body) => Some((Quantifier::Forall, x, bound, body)),
            Self::Exists(x, bound, body) => Some((Quantifier::Exists, x, bound, body)),
            _ => None,
        }
    }

    pub fn quantify(q: Quantifier, param: String, bound: Type, body: Type) -> Self {
        match q {
            Quantifier::Forall => Self::Forall(param, Box::new(bound), Box::new(body)),
            Quantifier::Exists => Self::Exists(param, Box::new(bound), Box::new(body)),
        }
    }

    pub(super) fn all_names(&self, out: &mut BTreeSet<String>) {
        match self {
            Self::Bool | Self::Top => {}
            Self::Var(x) => {
                out.insert(x.clone());
            }
            Self::Arrow(a, b) => {
                a.all_names(out);
                b.all_names(out);
            }
            Self::Forall(x, bound, body) | Self::Exists(x, bound, body) => {
                out.insert(x.clone());
                bound.all_names(out);
                body.all_names(out);
            }
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Bool => write!(f, "Bool"),
            Self::Top => write!(f, "Top"),
            Self::Var(x) => write!(f, "{x}"),
            // `->` associa à direita; um `∀` à esquerda se estenderia sobre a seta
            Self::Arrow(from, to) => match **from {
                Type::Arrow(..) | Type::Forall(..) | Type::Exists(..) => write!(f, "({from})->{to}"),
                _ => write!(f, "{from}->{to}"),
            },
            Self::Forall(x, bound, body) | Self::Exists(x, bound, body) => {
                let symbol = self.quantified().map_or("", |(q, ..)| q.symbol());
                if **bound == Type::Top {
                    write!(f, "{symbol}{x}. {body}")
                } else {
                    write!(f, "{symbol}{x}<:{bound}. {body}")
                }
            }
        }
    }
}

impl ToLatex for Type {
    fn to_latex(&self) -> String {
        match self {
            Type::Bool => r"\mathsf{Bool}".to_string(),
            Type::Top => r"\top".to_string(),
            Type::Var(x) => x.clone(),
            Type::Arrow(from, to) => match **from {
                Type::Arrow(..) | Type::Forall(..) | Type::Exists(..) => {
                    format!(r"({}) \to {}", from.to_latex(), to.to_latex())
                }
                _ => format!(r"{} \to {}", from.to_latex(), to.to_latex()),
            },
            Type::Forall(x, bound, body) | Type::Exists(x, bound, body) => {
                let symbol = self.quantified().map_or("", |(q, ..)| q.latex());
                if **bound == Type::Top {
                    format!(r"{symbol} {x}.\, {}", body.to_latex())
                } else {
                    format!(r"{symbol} {x}{{<:}}{}.\, {}", bound.to_latex(), body.to_latex())
                }
            }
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

/// `Type` é, por si, o tipo de F<: com o seu algoritmo de subtipagem (ver
/// [`Kernel`]) num ambiente vazio: uma variável livre não tem limite. System F
/// usa só a igualdade módulo α, na sua disciplina ([`super::bounds::Invariant`]).
impl Subtyping for Type {
    fn is_subtype_of(&self, other: &Self) -> bool {
        Kernel::subtype_in(&[], self, other)
    }
}

impl PolyType for Type {
    fn tvar(name: String) -> Self {
        Type::Var(name)
    }
    fn forall(param: String, bound: Self, body: Self) -> Self {
        Type::Forall(param, Box::new(bound), Box::new(body))
    }
    fn as_forall(&self) -> Option<(&str, &Self, &Self)> {
        match self {
            Type::Forall(x, bound, body) => Some((x, bound, body)),
            _ => None,
        }
    }
    fn top() -> Self {
        Type::Top
    }
    fn is_top(&self) -> bool {
        matches!(self, Type::Top)
    }

    fn free_tyvars(&self) -> BTreeSet<String> {
        match self {
            Type::Bool | Type::Top => BTreeSet::new(),
            Type::Var(x) => BTreeSet::from([x.clone()]),
            Type::Arrow(a, b) => {
                let mut free = a.free_tyvars();
                free.extend(b.free_tyvars());
                free
            }
            Type::Forall(x, bound, body) | Type::Exists(x, bound, body) => {
                let mut free = body.free_tyvars();
                free.remove(x);
                free.extend(bound.free_tyvars());
                free
            }
        }
    }

    fn substitute_ty(&self, x: &str, with: &Self) -> Self {
        match self {
            Type::Bool | Type::Top => self.clone(),
            Type::Var(y) if y == x => with.clone(),
            Type::Var(y) => Type::Var(y.clone()),
            Type::Arrow(a, b) => Type::arrow(a.substitute_ty(x, with), b.substitute_ty(x, with)),
            // `∀x` faz sombra ao corpo, mas não ao limite
            Type::Forall(y, bound, body) | Type::Exists(y, bound, body) => {
                let q = self.quantified().map_or(Quantifier::Forall, |(q, ..)| q);
                if y == x {
                    return Type::quantify(q, y.clone(), bound.substitute_ty(x, with), (**body).clone());
                }
                if with.free_tyvars().contains(y) {
                    // o quantificador capturaria um `y` livre em `with`: renomeia
                    let mut avoid = with.free_tyvars();
                    body.all_names(&mut avoid);
                    bound.all_names(&mut avoid);
                    avoid.insert(y.clone());
                    avoid.insert(x.to_string());
                    let fresh = fresh_name(y, &avoid);
                    let renamed = body.substitute_ty(y, &Type::Var(fresh.clone()));
                    return Type::quantify(q, fresh, bound.substitute_ty(x, with), renamed.substitute_ty(x, with));
                }
                Type::quantify(q, y.clone(), bound.substitute_ty(x, with), body.substitute_ty(x, with))
            }
        }
    }

    fn alpha_eq(&self, other: &Self) -> bool {
        fn go<'a>(a: &'a Type, b: &'a Type, left: &mut Vec<&'a str>, right: &mut Vec<&'a str>) -> bool {
            match (a, b) {
                (Type::Bool, Type::Bool) | (Type::Top, Type::Top) => true,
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
                (Type::Forall(x, ba, a), Type::Forall(y, bb, b))
                | (Type::Exists(x, ba, a), Type::Exists(y, bb, b)) => {
                    // o limite está fora do alcance do `∀`
                    if !go(ba, bb, left, right) {
                        return false;
                    }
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

impl ExistType for Type {
    fn exists(param: String, bound: Self, body: Self) -> Self {
        Type::Exists(param, Box::new(bound), Box::new(body))
    }
    fn as_exists(&self) -> Option<(&str, &Self, &Self)> {
        match self {
            Type::Exists(x, bound, body) => Some((x, bound, body)),
            _ => None,
        }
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
        assert!(id_type("X").alpha_eq(&id_type("Y")));
        assert!(!id_type("X").alpha_eq(&Type::arrow(Type::Bool, Type::Bool)));
        // livres comparam por nome
        assert!(!Type::named("X").alpha_eq(&Type::named("Y")));
        // `∀X. ∀Y. X->Y` não é `∀X. ∀Y. Y->X`
        let a = Type::forall("X", Type::forall("Y", Type::arrow(Type::named("X"), Type::named("Y"))));
        let b = Type::forall("X", Type::forall("Y", Type::arrow(Type::named("Y"), Type::named("X"))));
        assert!(!a.alpha_eq(&b));
        // … mas é `∀A. ∀B. A->B`
        let c = Type::forall("A", Type::forall("B", Type::arrow(Type::named("A"), Type::named("B"))));
        assert!(a.alpha_eq(&c));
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

    #[test]
    fn existential_types_print_and_compare_like_quantifiers() {
        let e = Type::exists("X", Type::arrow(Type::named("X"), Type::Bool));
        assert_eq!(e.to_string(), "∃X. X->Bool");
        assert_eq!(Type::arrow(e.clone(), Type::Bool).to_string(), "(∃X. X->Bool)->Bool");
        assert!(e.alpha_eq(&Type::exists("Y", Type::arrow(Type::named("Y"), Type::Bool))));
        // um `∃` não é um `∀`
        assert!(!e.alpha_eq(&Type::forall("X", Type::arrow(Type::named("X"), Type::Bool))));
        assert_eq!(Type::exists_bounded("X", Type::Bool, x()).to_string(), "∃X<:Bool. X");
    }

    #[test]
    fn existential_substitution_avoids_capture() {
        let t = Type::exists("Y", Type::arrow(x(), Type::named("Y")));
        assert_eq!(t.substitute_ty("X", &Type::named("Y")).to_string(), "∃Y1. Y->Y1");
        // a variável ligada faz sombra
        assert_eq!(Type::exists("X", x()).substitute_ty("X", &Type::Bool).to_string(), "∃X. X");
    }
}
