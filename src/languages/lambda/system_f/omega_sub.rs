//! F<:ω (TAPL, cap. 31): Fω com subtipagem e quantificação limitada.
//!
//! ```text
//! K ::= * | K => K            T ::= X | Top | Bool | T → T | ∀X<:T. T | ∃X<:T. T
//!                                 | λX::K. T | T T
//! ```
//!
//! É [`Omega`](super::omega::Omega) com os limites de F<: de volta, e cada um dos dois
//! enriquece o outro: o limite de uma variável é um tipo *de qualquer kind*
//! (`∀F<:G. F Bool -> G Bool`, com `G :: *->*`), e `Top` ganha um por kind, `Top_K`.
//!
//! No mesmo lugar do limite cabe uma coisa só, como em Fω:
//!
//! * `∀X<:B. T`: o limite é o tipo `B`, e `X` tem o kind de `B`;
//! * `∀X::K. T`: sem limite, que é o mesmo que `X <: Top_K`; guarda-se [`Type::Kind`](Type::Kind)`(K)`,
//!   e `*`, o padrão, é o `Top` de sempre.
//!
//! As regras novas, além de F<: e do kinding de Fω:
//!
//! ```text
//!   Δ ⊢ S :: K                                Δ ⊢ S <: T :: K1=>K2    Δ ⊢ U :: K1
//!   ------------------- (S-Top)              ------------------------------------ (S-App)
//!   Δ ⊢ S <: Top_K :: K                                Δ ⊢ S U <: T U :: K2
//! ```
//!
//! e `Top_{K1=>K2} U = Top_{K2}` na normalização. A promoção da variável (S-TVar) vale para a
//! cabeça de uma aplicação: `F U <: B U` quando `F <: B`. Como em F<: *kernel*, `∀X<:B1. T1` só
//! é subtipo de `∀X<:B2. T2` quando os limites são equivalentes, o que mantém a relação decidível.

use std::collections::BTreeSet;

use crate::backbone::syntax::binders::fresh_name;
use crate::features::poly::{BoundPolicy, PolyType, TyEnv};

use super::bounds::Discipline;
use super::kinds::Kind;
use super::omega::{expect_star, kind_of_bound, kinding, KindError, Omega};
use super::types::Type;

/// Quantos passos (promoções e comparações de corpos) a subtipagem se permite.
const DEPTH: usize = 400;

pub struct OmegaSub;

impl OmegaSub {
    /// `Δ ⊢ T :: K`, com limites de tipo.
    pub fn kind_of(env: &TyEnv<Type>, ty: &Type) -> Result<Kind, KindError> {
        kinding(env, ty, true)
    }

    fn bound_of<'a>(env: &'a TyEnv<Type>, name: &str) -> Option<&'a Type> {
        env.iter().rev().find(|(n, _)| n == name).map(|(_, bound)| bound)
    }

    /// A aplicação `X U1 ... Un` como cabeça e argumentos.
    fn spine(ty: &Type) -> (&Type, Vec<&Type>) {
        let mut arguments = vec![];
        let mut head = ty;
        while let Type::App(operator, argument) = head {
            arguments.push(&**argument);
            head = operator;
        }
        arguments.reverse();
        (head, arguments)
    }

    /// A promoção: a variável na cabeça de `ty` trocada pelo seu limite, e a forma normal.
    /// `None` se a cabeça não é uma variável com limite em `Δ`.
    fn promote(env: &TyEnv<Type>, ty: &Type) -> Option<Type> {
        let (head, arguments) = Self::spine(ty);
        let Type::Var(x) = head else { return None };
        let bound = Self::bound_of(env, x)?;
        let promoted = arguments.into_iter().fold(bound.clone(), |f, a| Type::app(f, a.clone()));
        Some(Omega::normalize(&promoted))
    }

    /// `Δ ⊢ s <: t` para tipos já bem formados do mesmo kind.
    fn sub(env: &TyEnv<Type>, s: &Type, t: &Type, depth: usize) -> bool {
        if depth == 0 {
            return false;
        }
        let (s, t) = (Omega::normalize(s), Omega::normalize(t));
        if s.alpha_eq(&t) {
            return true;
        }
        match (&s, &t) {
            // S-Top
            (_, Type::Top) => Self::kind_of(env, &s) == Ok(Kind::Star),
            (_, Type::Kind(k)) => Self::kind_of(env, &s).as_ref() == Ok(k),
            // `List` é covariante
            (Type::List(a), Type::List(b)) => Self::sub(env, a, b, depth - 1),
            // S-Arrow
            (Type::Arrow(s1, s2), Type::Arrow(t1, t2)) => {
                Self::sub(env, t1, s1, depth - 1) && Self::sub(env, s2, t2, depth - 1)
            }
            // S-All, S-Some (kernel) e S-Abs: limites equivalentes e corpos sob o mesmo `X <: B`
            (Type::Forall(x, b1, body1), Type::Forall(y, b2, body2))
            | (Type::Exists(x, b1, body1), Type::Exists(y, b2, body2))
            | (Type::Lam(x, b1, body1), Type::Lam(y, b2, body2)) => {
                if !(Self::sub(env, b1, b2, depth - 1) && Self::sub(env, b2, b1, depth - 1)) {
                    return false;
                }
                let mut avoid = BTreeSet::new();
                s.all_names(&mut avoid);
                t.all_names(&mut avoid);
                avoid.extend(env.iter().map(|(n, _)| n.clone()));
                let fresh = fresh_name(x, &avoid);
                let left = body1.substitute_ty(x, &Type::Var(fresh.clone()));
                let right = body2.substitute_ty(y, &Type::Var(fresh.clone()));
                let mut inner = env.to_vec();
                inner.push((fresh, (**b1).clone()));
                Self::sub(&inner, &left, &right, depth - 1)
            }
            // S-App: o mesmo argumento, operadores em subtipagem; se não, promove-se a cabeça
            (Type::App(s1, u), Type::App(t1, v))
                if Omega::equivalent(u, v) && Self::sub(env, s1, t1, depth - 1) =>
            {
                true
            }
            // S-TVar
            _ => match Self::promote(env, &s) {
                Some(promoted) if !promoted.alpha_eq(&s) => Self::sub(env, &promoted, &t, depth - 1),
                _ => false,
            },
        }
    }
}

impl BoundPolicy<Type> for OmegaSub {
    /// `Δ ⊢ s <: t`, e `s` e `t` precisam ter o mesmo kind (`t` pode ser `Top_K`, o limite
    /// padrão de `∀X::K`).
    fn subtype(env: &TyEnv<Type>, s: &Type, t: &Type) -> bool {
        let Ok(kind) = Self::kind_of(env, s) else { return false };
        match t {
            Type::Top | Type::Kind(_) => {}
            _ => {
                if Self::kind_of(env, t).as_ref() != Ok(&kind) {
                    return false;
                }
            }
        }
        Self::sub(env, s, t, DEPTH)
    }

    /// A forma normal, e a promoção das variáveis até uma função ou um quantificador.
    fn expose(env: &TyEnv<Type>, ty: &Type) -> Type {
        let mut current = Omega::normalize(ty);
        for _ in 0..DEPTH {
            if matches!(current, Type::Arrow(..) | Type::Forall(..) | Type::Exists(..)) {
                break;
            }
            match Self::promote(env, &current) {
                Some(next) if !next.alpha_eq(&current) => current = next,
                _ => break,
            }
        }
        current
    }
}

impl Discipline for OmegaSub {
    const BOUNDED: bool = true;

    fn admits(ty: &Type) -> bool {
        match ty {
            Type::Bool | Type::Top | Type::Var(_) | Type::Kind(_) => true,
            Type::List(elem) => Self::admits(elem),
            Type::Arrow(a, b) | Type::App(a, b) => Self::admits(a) && Self::admits(b),
            Type::Forall(_, bound, body) | Type::Exists(_, bound, body) => {
                Self::admits(bound) && Self::admits(body)
            }
            // um operador abstrai sobre um kind, não sobre um limite
            Type::Lam(_, bound, body) => kind_of_bound(bound).is_some() && Self::admits(body),
        }
    }

    /// Toda anotação de uma λ é um tipo próprio: tem kind `*`.
    fn check_annotation(env: &TyEnv<Type>, ty: &Type) -> Result<(), KindError> {
        expect_star(env, ty, true)
    }

    /// O limite de `ΛX<:B` é um tipo bem formado de algum kind.
    fn check_bound(env: &TyEnv<Type>, bound: &Type) -> Result<(), KindError> {
        match bound {
            Type::Top | Type::Kind(_) => Ok(()),
            _ => kinding(env, bound, true).map(|_| ()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn v(name: &str) -> Type {
        Type::named(name)
    }

    fn op() -> Kind {
        Kind::arrow(Kind::Star, Kind::Star)
    }

    /// `λX::*. body`
    fn lam(body: Type) -> Type {
        Type::lam("X", Kind::Star, body)
    }

    fn env(bindings: &[(&str, Type)]) -> Vec<(String, Type)> {
        bindings.iter().map(|(n, b)| (n.to_string(), b.clone())).collect()
    }

    fn sub(delta: &[(String, Type)], s: &Type, t: &Type) -> bool {
        OmegaSub::subtype(delta, s, t)
    }

    #[test]
    fn top_is_the_top_of_every_kind() {
        assert!(sub(&[], &Type::Bool, &Type::Top));
        assert!(sub(&[], &Type::arrow(Type::Bool, Type::Bool), &Type::Top));
        // `Top_(*->*)` está acima de todo operador, e só deles
        let top_op = Type::kind_bound(op());
        assert!(sub(&[], &lam(v("X")), &top_op));
        assert!(!sub(&[], &Type::Bool, &top_op));
        assert!(!sub(&[], &lam(v("X")), &Type::Top));
        assert!(!sub(&[], &Type::Top, &Type::Bool));
    }

    #[test]
    fn operators_are_compared_pointwise() {
        let smaller = lam(Type::arrow(Type::Top, v("X")));
        let bigger = lam(Type::arrow(v("X"), v("X")));
        assert!(sub(&[], &smaller, &bigger));
        assert!(!sub(&[], &bigger, &smaller));
        assert!(sub(&[], &bigger, &bigger));
        // operadores de kinds diferentes não se comparam
        assert!(!sub(&[], &lam(v("X")), &Type::lam("X", op(), Type::Bool)));
    }

    #[test]
    fn a_variable_takes_the_kind_of_its_bound() {
        let delta = env(&[("G", Type::Kind(op())), ("F", v("G")), ("X", Type::Bool)]);
        assert_eq!(OmegaSub::kind_of(&delta, &v("F")), Ok(op()));
        assert_eq!(OmegaSub::kind_of(&delta, &Type::app(v("F"), Type::Bool)), Ok(Kind::Star));
        assert_eq!(OmegaSub::kind_of(&delta, &v("X")), Ok(Kind::Star));
        assert!(OmegaSub::kind_of(&delta, &Type::app(v("F"), v("F"))).is_err());
        // o limite é avaliado antes da variável: `F` não pode ser limitada por si mesma
        let bad = env(&[("F", v("F"))]);
        assert!(OmegaSub::kind_of(&bad, &v("F")).is_err());
    }

    #[test]
    fn s_app_promotes_the_head_of_an_application() {
        let delta = env(&[("G", Type::Kind(op())), ("F", v("G"))]);
        let f_bool = Type::app(v("F"), Type::Bool);
        let g_bool = Type::app(v("G"), Type::Bool);
        assert!(sub(&delta, &f_bool, &g_bool));
        assert!(!sub(&delta, &g_bool, &f_bool));
        assert!(sub(&delta, &f_bool, &Type::Top));
        // os argumentos têm que ser os mesmos
        assert!(!sub(&delta, &f_bool, &Type::app(v("G"), Type::Top)));
        // `G Bool` é só um `Top`, já que `G` não tem mais que o kind
        assert_eq!(OmegaSub::expose(&delta, &f_bool), Type::Top);
    }

    #[test]
    fn a_bound_that_is_an_operator_makes_the_application_a_function() {
        let twice = lam(Type::arrow(v("X"), v("X")));
        let delta = env(&[("F", twice)]);
        let f_bool = Type::app(v("F"), Type::Bool);
        assert_eq!(OmegaSub::expose(&delta, &f_bool).to_string(), "Bool->Bool");
        assert!(sub(&delta, &f_bool, &Type::arrow(Type::Bool, Type::Bool)));
        assert!(sub(&delta, &f_bool, &Type::arrow(Type::Bool, Type::Top)));
        assert!(!sub(&delta, &Type::arrow(Type::Bool, Type::Bool), &f_bool));
    }

    #[test]
    fn the_kernel_rule_wants_equivalent_bounds() {
        let tau = lam(Type::arrow(v("X"), v("X")));
        let a = Type::forall_bounded("F", tau.clone(), Type::app(v("F"), Type::Bool));
        let b = Type::forall_bounded("G", tau.clone(), Type::app(v("G"), Type::Bool));
        assert!(sub(&[], &a, &b));
        let c = Type::forall_bounded("F", lam(Type::arrow(Type::Top, v("X"))), Type::app(v("F"), Type::Bool));
        assert!(!sub(&[], &a, &c));
        assert!(!sub(&[], &c, &a));
        // `∀F::*->*` e `∀F<:λX.X->X` têm limites diferentes
        let d = Type::forall_kinded("F", op(), Type::app(v("F"), Type::Bool));
        assert!(!sub(&[], &a, &d));
        assert!(sub(&[], &d, &d));
    }

    #[test]
    fn kinds_must_agree() {
        // `Bool` tem kind `*`, e o limite pede `*->*`
        assert!(!sub(&[], &Type::Bool, &lam(Type::arrow(v("X"), v("X")))));
        // um tipo mal formado não está abaixo de nada
        assert!(!sub(&[], &Type::app(Type::Bool, Type::Bool), &Type::Top));
        assert!(!sub(&[], &v("Y"), &Type::Top));
    }

    #[test]
    fn beta_equivalent_types_are_subtypes_of_each_other() {
        let redex = Type::app(lam(Type::arrow(v("X"), v("X"))), Type::Bool);
        let plain = Type::arrow(Type::Bool, Type::Bool);
        assert!(sub(&[], &redex, &plain));
        assert!(sub(&[], &plain, &redex));
    }

    #[test]
    fn admits_what_each_smaller_language_rejects() {
        assert!(OmegaSub::admits(&Type::Top));
        assert!(OmegaSub::admits(&Type::forall_bounded("F", lam(v("X")), Type::app(v("F"), Type::Bool))));
        // um operador abstrai sobre um kind, não sobre um limite de tipo
        assert!(!OmegaSub::admits(&Type::Lam("X".into(), Box::new(Type::Bool), Box::new(v("X")))));
    }
}
