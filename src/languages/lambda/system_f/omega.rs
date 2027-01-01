//! Fω (TAPL, cap. 29): System F com operadores de tipo.
//!
//! ```text
//! K ::= * | K => K                        T ::= X | Bool | T → T | ∀X::K. T | ∃X::K. T
//!                                             | λX::K. T | T T
//! ```
//!
//! Os tipos passam a ter um sistema de tipos próprio, o *kinding* `Δ ⊢ T :: K`, e dois
//! tipos são o mesmo tipo quando têm a mesma forma normal (`(λX::*. X→X) Bool ≡ Bool→Bool`).
//! Como em F<:, só a *disciplina de tipos* muda: termos, léxico, parser e semântica
//! operacional são os de [`system_f`](super), porque os kinds não afetam a execução.
//!
//! O kind de uma variável ocupa o lugar do limite em `Δ` (`∀X::K` guarda
//! [`Type::Kind`](super::types::Type::Kind), e `*`, o padrão, é o `Top` de sempre), e a
//! checagem "o argumento de `t [T]` cabe no que `X` pede" é a mesma pergunta de
//! [`BoundPolicy::subtype`], agora respondida por kinding: `Δ ⊢ T :: K`.

use crate::features::poly::{BoundPolicy, PolyType, TyEnv};

use super::bounds::Discipline;
use super::kinds::Kind;
use super::types::Type;

/// Por que um tipo não tem kind (ou não o que se espera).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum KindError {
    Unbound(String),
    /// `T` tem o kind `found`, mas se esperava `expected`.
    Mismatch { ty: Type, expected: Kind, found: Kind },
    /// `T1 T2` com `T1` que não é um operador.
    NotAnOperator { ty: Type, found: Kind },
    /// `Top`, um kind ou um limite de F<: onde Fω não os tem.
    NotInFomega(Type),
}

impl std::fmt::Display for KindError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Unbound(name) => write!(f, "unbound type variable `{name}`"),
            Self::Mismatch { ty, expected, found } => {
                write!(f, "`{ty}` has kind `{found}`, but kind `{expected}` is expected")
            }
            Self::NotAnOperator { ty, found } => {
                write!(f, "`{ty}` has kind `{found}`: it is not a type operator and cannot be applied")
            }
            Self::NotInFomega(ty) => write!(f, "`{ty}` is outside Fω"),
        }
    }
}

/// O kind que o limite guardado em `Δ` ou num binder representa.
pub fn kind_of_bound(bound: &Type) -> Option<Kind> {
    match bound {
        Type::Top => Some(Kind::Star),
        Type::Kind(k) => Some(k.clone()),
        _ => None,
    }
}

/// O kind de um limite guardado em `Δ`. Com limites de tipo (`bounded`, F<:ω), uma variável
/// `X <: B` tem o kind de `B`, calculado no ambiente que vem antes dela.
fn bound_kind(env: &TyEnv<Type>, bound: &Type, bounded: bool) -> Result<Kind, KindError> {
    match kind_of_bound(bound) {
        Some(kind) => Ok(kind),
        None if bounded => kinding(env, bound, true),
        None => Err(KindError::NotInFomega(bound.clone())),
    }
}

/// `Δ ⊢ T :: K`. Em Fω (`bounded = false`) `Top` e os limites de tipo estão fora; em F<:ω
/// (`bounded = true`) `Top` é o tipo próprio mais alto, de kind `*`.
pub(super) fn kinding(env: &TyEnv<Type>, ty: &Type, bounded: bool) -> Result<Kind, KindError> {
    match ty {
        Type::Bool => Ok(Kind::Star),
        Type::Top if bounded => Ok(Kind::Star),
        Type::Top | Type::Kind(_) => Err(KindError::NotInFomega(ty.clone())),
        Type::Var(x) => match env.iter().rposition(|(name, _)| name == x) {
            Some(at) => bound_kind(&env[..at], &env[at].1, bounded),
            None => Err(KindError::Unbound(x.clone())),
        },
        Type::Arrow(a, b) => {
            expect_star(env, a, bounded)?;
            expect_star(env, b, bounded)?;
            Ok(Kind::Star)
        }
        Type::List(elem) => {
            expect_star(env, elem, bounded)?;
            Ok(Kind::Star)
        }
        Type::Forall(x, bound, body) | Type::Exists(x, bound, body) => {
            bound_kind(env, bound, bounded)?;
            let mut inner = env.to_vec();
            inner.push((x.clone(), (**bound).clone()));
            expect_star(&inner, body, bounded)?;
            Ok(Kind::Star)
        }
        Type::Lam(x, bound, body) => {
            let kind = kind_of_bound(bound).ok_or_else(|| KindError::NotInFomega((**bound).clone()))?;
            let mut inner = env.to_vec();
            inner.push((x.clone(), (**bound).clone()));
            Ok(Kind::arrow(kind, kinding(&inner, body, bounded)?))
        }
        Type::App(operator, argument) => match kinding(env, operator, bounded)? {
            Kind::Arrow(from, to) => {
                let found = kinding(env, argument, bounded)?;
                if found == *from {
                    Ok(*to)
                } else {
                    Err(KindError::Mismatch { ty: (**argument).clone(), expected: *from, found })
                }
            }
            found => Err(KindError::NotAnOperator { ty: (**operator).clone(), found }),
        },
    }
}

pub(super) fn expect_star(env: &TyEnv<Type>, ty: &Type, bounded: bool) -> Result<(), KindError> {
    match kinding(env, ty, bounded)? {
        Kind::Star => Ok(()),
        found => Err(KindError::Mismatch { ty: ty.clone(), expected: Kind::Star, found }),
    }
}

pub struct Omega;

impl Omega {
    /// `Δ ⊢ T :: K`
    pub fn kind_of(env: &TyEnv<Type>, ty: &Type) -> Result<Kind, KindError> {
        kinding(env, ty, false)
    }

    fn expect_star(env: &TyEnv<Type>, ty: &Type) -> Result<(), KindError> {
        expect_star(env, ty, false)
    }

    /// A forma normal de `ty` por β-redução (TAPL 29.2), sob os binders também. Um tipo
    /// bem formado normaliza sempre; para um que não seja, há um limite de 500 passos (a recursão é funda).
    pub fn normalize(ty: &Type) -> Type {
        let mut fuel = 500;
        Self::normalize_with(ty, &mut fuel)
    }

    fn normalize_with(ty: &Type, fuel: &mut usize) -> Type {
        match ty {
            Type::Bool | Type::Top | Type::Var(_) | Type::Kind(_) => ty.clone(),
            Type::Arrow(a, b) => Type::arrow(Self::normalize_with(a, fuel), Self::normalize_with(b, fuel)),
            Type::List(elem) => Type::list(Self::normalize_with(elem, fuel)),
            Type::Forall(x, bound, body) | Type::Exists(x, bound, body) | Type::Lam(x, bound, body) => {
                let q = ty.quantified().map(|(q, ..)| q).expect("a binder");
                Type::quantify(q, x.clone(), (**bound).clone(), Self::normalize_with(body, fuel))
            }
            Type::App(operator, argument) => {
                let operator = Self::normalize_with(operator, fuel);
                // `Top_{K1=>K2} U = Top_{K2}` (F<:ω)
                if let Type::Kind(Kind::Arrow(_, result)) = &operator {
                    return Type::kind_bound((**result).clone());
                }
                if let Type::Lam(x, _, body) = &operator {
                    if *fuel > 0 {
                        *fuel -= 1;
                        let reduced = body.substitute_ty(x, argument);
                        return Self::normalize_with(&reduced, fuel);
                    }
                }
                Type::app(operator, Self::normalize_with(argument, fuel))
            }
        }
    }

    /// Dois tipos são equivalentes quando têm a mesma forma normal, módulo α.
    pub fn equivalent(a: &Type, b: &Type) -> bool {
        Self::normalize(a).alpha_eq(&Self::normalize(b))
    }
}

impl BoundPolicy<Type> for Omega {
    /// Dois usos: se `t` é um kind (ou `Top`, o kind `*`), a pergunta é "o argumento `s` tem
    /// esse kind?"; senão, "`s` e `t` são o mesmo tipo?".
    fn subtype(env: &TyEnv<Type>, s: &Type, t: &Type) -> bool {
        match t {
            Type::Top => Self::kind_of(env, s) == Ok(Kind::Star),
            Type::Kind(k) => Self::kind_of(env, s).as_ref() == Ok(k),
            _ => Self::equivalent(s, t),
        }
    }

    fn expose(_: &TyEnv<Type>, ty: &Type) -> Type {
        Self::normalize(ty)
    }
}

impl Discipline for Omega {
    const BOUNDED: bool = true;

    fn admits(ty: &Type) -> bool {
        match ty {
            Type::Top => false,
            Type::Bool | Type::Var(_) | Type::Kind(_) => true,
            Type::List(elem) => Self::admits(elem),
            Type::Arrow(a, b) | Type::App(a, b) => Self::admits(a) && Self::admits(b),
            Type::Forall(_, bound, body) | Type::Exists(_, bound, body) | Type::Lam(_, bound, body) => {
                matches!(**bound, Type::Top | Type::Kind(_)) && Self::admits(body)
            }
        }
    }

    /// Só kinds: Fω não tem `<:`.
    fn admits_bound(bound: &Type) -> bool {
        matches!(bound, Type::Kind(_))
    }

    /// Toda anotação de uma λ é um tipo próprio: tem kind `*`.
    fn check_annotation(env: &TyEnv<Type>, ty: &Type) -> Result<(), KindError> {
        Self::expect_star(env, ty)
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

    #[test]
    fn kinds_of_the_basic_types() {
        assert_eq!(Omega::kind_of(&[], &Type::Bool), Ok(Kind::Star));
        assert_eq!(Omega::kind_of(&[], &Type::arrow(Type::Bool, Type::Bool)), Ok(Kind::Star));
        assert_eq!(Omega::kind_of(&[], &Type::forall("X", Type::arrow(v("X"), v("X")))), Ok(Kind::Star));
        assert!(matches!(Omega::kind_of(&[], &v("X")), Err(KindError::Unbound(_))));
    }

    #[test]
    fn operators_have_arrow_kinds() {
        let id = Type::lam("X", Kind::Star, v("X"));
        assert_eq!(Omega::kind_of(&[], &id), Ok(op()));
        assert_eq!(Omega::kind_of(&[], &Type::app(id.clone(), Type::Bool)), Ok(Kind::Star));
        // `Bool Bool`: `Bool` não é um operador
        assert!(matches!(
            Omega::kind_of(&[], &Type::app(Type::Bool, Type::Bool)),
            Err(KindError::NotAnOperator { .. })
        ));
        // o argumento tem o kind errado
        assert!(matches!(
            Omega::kind_of(&[], &Type::app(id.clone(), id)),
            Err(KindError::Mismatch { .. })
        ));
        // um operador sozinho não é um tipo de função
        assert!(matches!(
            Omega::kind_of(&[], &Type::arrow(Type::lam("X", Kind::Star, v("X")), Type::Bool)),
            Err(KindError::Mismatch { .. })
        ));
    }

    #[test]
    fn a_higher_kinded_variable_applies_to_a_proper_type() {
        let env = vec![("F".to_string(), Type::Kind(op()))];
        assert_eq!(Omega::kind_of(&env, &Type::app(v("F"), Type::Bool)), Ok(Kind::Star));
        assert!(Omega::kind_of(&env, &Type::app(v("F"), v("F"))).is_err());
    }

    #[test]
    fn beta_normal_forms() {
        let twice = Type::lam("X", Kind::Star, Type::arrow(v("X"), v("X")));
        assert_eq!(Omega::normalize(&Type::app(twice.clone(), Type::Bool)).to_string(), "Bool->Bool");
        // sob um binder e em cadeia
        let compose = Type::lam(
            "F",
            op(),
            Type::lam("G", op(), Type::lam("X", Kind::Star, Type::app(v("F"), Type::app(v("G"), v("X"))))),
        );
        let applied = Type::app(Type::app(Type::app(compose, twice.clone()), twice), Type::Bool);
        assert_eq!(Omega::normalize(&applied).to_string(), "(Bool->Bool)->Bool->Bool");
        assert!(Omega::equivalent(&Type::app(Type::lam("X", Kind::Star, v("X")), Type::Bool), &Type::Bool));
    }

    #[test]
    fn substitution_into_an_operator_avoids_capture() {
        // (λX. λY. X) Y  =  λY1. Y
        let k = Type::lam("X", Kind::Star, Type::lam("Y", Kind::Star, v("X")));
        let normal = Omega::normalize(&Type::app(k, v("Y")));
        assert_eq!(normal.to_string(), "λY1. Y");
    }

    #[test]
    fn a_looping_type_gives_up_instead_of_hanging() {
        // (λX. X X) (λX. X X) não tem kind, mas a normalização não pode travar
        let omega = Type::lam("X", Kind::Star, Type::app(v("X"), v("X")));
        let looping = Type::app(omega.clone(), omega);
        let _ = Omega::normalize(&looping);
    }

    #[test]
    fn the_bound_slot_is_asked_for_a_kind() {
        let env: Vec<(String, Type)> = vec![];
        assert!(Omega::subtype(&env, &Type::Bool, &Type::Top));
        assert!(!Omega::subtype(&env, &Type::lam("X", Kind::Star, v("X")), &Type::Top));
        assert!(Omega::subtype(&env, &Type::lam("X", Kind::Star, v("X")), &Type::Kind(op())));
        assert!(!Omega::subtype(&env, &Type::Bool, &Type::Kind(op())));
    }
}
