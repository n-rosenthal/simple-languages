//! As duas disciplinas de tipos sobre o mesmo [`Type`]: System F, em que dois tipos
//! se comparam módulo α e `Top` e os limites não existem, e F<: ("kernel F<:",
//! TAPL, cap. 26), com subtipagem e quantificação limitada.
//!
//! A diferença entre as linguagens é só esta *política* (ver
//! [`BoundPolicy`](crate::features::poly::BoundPolicy)): termos, léxico, parser e
//! semântica operacional são os mesmos, porque os limites não afetam a execução.

use crate::backbone::syntax::binders::fresh_name;
use crate::features::poly::{BoundPolicy, PolyType, TyEnv};

use super::omega::KindError;
use super::types::Type;

/// Uma disciplina de tipos para o [`Type`] de `system-f`.
pub trait Discipline: BoundPolicy<Type> + 'static {
    /// O tipo (inclusive o que está nos limites) pertence à linguagem?
    fn admits(ty: &Type) -> bool;
    /// O limite de `ΛX<:B` pode ser escrito?
    const BOUNDED: bool;
    /// O que pode estar depois de `ΛX<:` ou `ΛX::` nesta disciplina.
    fn admits_bound(_bound: &Type) -> bool {
        true
    }
    /// O limite de `ΛX<:B` é um tipo bem formado nesta disciplina?
    fn check_bound(_env: &TyEnv<Type>, _bound: &Type) -> Result<(), KindError> {
        Ok(())
    }
    /// A anotação de uma λ é um tipo bem formado nesta disciplina? (Fω pede kind `*`.)
    fn check_annotation(_env: &TyEnv<Type>, _ty: &Type) -> Result<(), KindError> {
        Ok(())
    }
}

/// System F: sem subtipagem. `Top` e os limites estão fora da linguagem.
pub struct Invariant;

impl BoundPolicy<Type> for Invariant {
    fn subtype(_: &TyEnv<Type>, s: &Type, t: &Type) -> bool {
        // o limite de um `∀X. T` é `Top`: qualquer argumento o satisfaz
        t.is_top() || s.alpha_eq(t)
    }
    fn expose(_: &TyEnv<Type>, ty: &Type) -> Type {
        ty.clone()
    }
}

impl Discipline for Invariant {
    const BOUNDED: bool = false;
    fn admits(ty: &Type) -> bool {
        match ty {
            Type::Top | Type::Kind(_) | Type::Lam(..) | Type::App(..) => false,
            Type::Bool | Type::Var(_) => true,
            Type::List(elem) => Self::admits(elem),
            Type::Arrow(a, b) => Self::admits(a) && Self::admits(b),
            Type::Forall(_, bound, body) | Type::Exists(_, bound, body) => {
                **bound == Type::Top && Self::admits(body)
            }
        }
    }
}

/// F<:, na versão *kernel*: `∀X<:B1. T1 <: ∀X<:B2. T2` pede limites equivalentes
/// (`B1 <: B2` e `B2 <: B1`), o que mantém a subtipagem decidível.
pub struct Kernel;

impl Kernel {
    fn bound_of<'a>(env: &'a TyEnv<Type>, name: &str) -> Option<&'a Type> {
        env.iter().rev().find(|(n, _)| n == name).map(|(_, bound)| bound)
    }

    /// `Δ ⊢ s <: t`
    pub fn subtype_in(env: &TyEnv<Type>, s: &Type, t: &Type) -> bool {
        match (s, t) {
            (_, Type::Top) => true,
            (Type::Bool, Type::Bool) => true,
            (Type::Var(x), Type::Var(y)) if x == y => true,
            // SA-TVar: uma variável vale o que o seu limite vale
            (Type::Var(x), _) => match Self::bound_of(env, x) {
                Some(bound) => Self::subtype_in(env, bound, t),
                None => false,
            },
            // `List` é covariante
            (Type::List(a), Type::List(b)) => Self::subtype_in(env, a, b),
            // SA-Arrow: contravariante no domínio, covariante na imagem
            (Type::Arrow(s1, s2), Type::Arrow(t1, t2)) => {
                Self::subtype_in(env, t1, s1) && Self::subtype_in(env, s2, t2)
            }
            // SA-All e SA-Some (kernel): limites equivalentes e corpos sob o mesmo `X <: B`
            (Type::Forall(x, b1, body1), Type::Forall(y, b2, body2))
            | (Type::Exists(x, b1, body1), Type::Exists(y, b2, body2)) => {
                if !(Self::subtype_in(env, b1, b2) && Self::subtype_in(env, b2, b1)) {
                    return false;
                }
                let mut avoid = std::collections::BTreeSet::new();
                s.all_names(&mut avoid);
                t.all_names(&mut avoid);
                avoid.extend(env.iter().map(|(n, _)| n.clone()));
                let fresh = fresh_name(x, &avoid);
                let left = body1.substitute_ty(x, &Type::Var(fresh.clone()));
                let right = body2.substitute_ty(y, &Type::Var(fresh.clone()));
                let mut inner = env.to_vec();
                inner.push((fresh, (**b1).clone()));
                Self::subtype_in(&inner, &left, &right)
            }
            _ => false,
        }
    }
}

impl BoundPolicy<Type> for Kernel {
    fn subtype(env: &TyEnv<Type>, s: &Type, t: &Type) -> bool {
        Self::subtype_in(env, s, t)
    }

    fn expose(env: &TyEnv<Type>, ty: &Type) -> Type {
        let mut current = ty.clone();
        // as variáveis só são limitadas por variáveis anteriores: termina
        while let Type::Var(x) = &current {
            match Self::bound_of(env, x) {
                Some(bound) => current = bound.clone(),
                None => break,
            }
        }
        current
    }
}

impl Discipline for Kernel {
    const BOUNDED: bool = true;
    fn admits(ty: &Type) -> bool {
        // os operadores de tipo e os kinds são de Fω
        match ty {
            Type::Kind(_) | Type::Lam(..) | Type::App(..) => false,
            Type::Bool | Type::Top | Type::Var(_) => true,
            Type::List(elem) => Self::admits(elem),
            Type::Arrow(a, b) => Self::admits(a) && Self::admits(b),
            Type::Forall(_, bound, body) | Type::Exists(_, bound, body) => {
                Self::admits(bound) && Self::admits(body)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn t(name: &str) -> Type {
        Type::named(name)
    }

    fn env(bindings: &[(&str, Type)]) -> Vec<(String, Type)> {
        bindings.iter().map(|(n, b)| (n.to_string(), b.clone())).collect()
    }

    #[test]
    fn everything_is_below_top_and_nothing_else_is_above_it() {
        assert!(Kernel::subtype_in(&[], &Type::Bool, &Type::Top));
        assert!(Kernel::subtype_in(&[], &Type::arrow(Type::Bool, Type::Bool), &Type::Top));
        assert!(!Kernel::subtype_in(&[], &Type::Top, &Type::Bool));
    }

    #[test]
    fn a_variable_is_below_its_bound() {
        let delta = env(&[("X", Type::Bool)]);
        assert!(Kernel::subtype_in(&delta, &t("X"), &Type::Bool));
        assert!(Kernel::subtype_in(&delta, &t("X"), &Type::Top));
        assert!(Kernel::subtype_in(&delta, &t("X"), &t("X")));
        assert!(!Kernel::subtype_in(&delta, &Type::Bool, &t("X")));
        // sem limite no ambiente, só `Top` e ela mesma
        assert!(!Kernel::subtype_in(&[], &t("X"), &Type::Bool));
    }

    #[test]
    fn bounds_chain_through_variables() {
        let delta = env(&[("X", Type::Bool), ("Y", t("X"))]);
        assert!(Kernel::subtype_in(&delta, &t("Y"), &t("X")));
        assert!(Kernel::subtype_in(&delta, &t("Y"), &Type::Bool));
        assert!(!Kernel::subtype_in(&delta, &t("X"), &t("Y")));
        assert_eq!(Kernel::expose(&delta, &t("Y")), Type::Bool);
    }

    #[test]
    fn arrows_are_contravariant_in_the_domain() {
        let id_top = Type::arrow(Type::Top, Type::Bool);
        let id_bool = Type::arrow(Type::Bool, Type::Bool);
        assert!(Kernel::subtype_in(&[], &id_top, &id_bool));
        assert!(!Kernel::subtype_in(&[], &id_bool, &id_top));
        let to_bool = Type::arrow(Type::Bool, Type::Bool);
        let to_top = Type::arrow(Type::Bool, Type::Top);
        assert!(Kernel::subtype_in(&[], &to_bool, &to_top));
        assert!(!Kernel::subtype_in(&[], &to_top, &to_bool));
    }

    #[test]
    fn quantifiers_compare_bodies_under_the_same_bound() {
        let a = Type::forall_bounded("X", Type::Bool, Type::arrow(t("X"), t("X")));
        let b = Type::forall_bounded("Y", Type::Bool, Type::arrow(t("Y"), Type::Bool));
        // X->X <: X->Bool, pois X <: Bool
        assert!(Kernel::subtype_in(&[], &a, &b));
        assert!(!Kernel::subtype_in(&[], &b, &a));
    }

    #[test]
    fn kernel_rule_wants_equivalent_bounds() {
        let a = Type::forall_bounded("X", Type::Bool, t("X"));
        let b = Type::forall_bounded("X", Type::Top, t("X"));
        assert!(!Kernel::subtype_in(&[], &a, &b));
        assert!(!Kernel::subtype_in(&[], &b, &a));
        assert!(Kernel::subtype_in(&[], &a, &a));
    }

    #[test]
    fn invariant_admits_neither_top_nor_bounds() {
        assert!(Invariant::admits(&Type::forall("X", Type::arrow(t("X"), t("X")))));
        assert!(!Invariant::admits(&Type::Top));
        assert!(!Invariant::admits(&Type::arrow(Type::Bool, Type::Top)));
        assert!(!Invariant::admits(&Type::forall_bounded("X", Type::Bool, t("X"))));
    }
}
