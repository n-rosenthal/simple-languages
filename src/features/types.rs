//! O que um fragmento exige do tipo da linguagem.

use std::fmt::Display;

/// A política de subtipos da linguagem. O padrão é a igualdade (sem subtipos);
/// uma linguagem com subtipos sobrescreve os dois métodos. Os fragmentos só
/// perguntam `is_subtype_of` (onde um tipo é *esperado*: argumento, condição,
/// atribuição) e `join` (onde dois tipos precisam virar um: ramos de `if`,
/// de `case`, de `try`). A regra T-Sub fica implícita: não há nó para ela
/// nas derivações.
pub trait Subtyping: Clone + PartialEq {
    /// `self <: other`: um termo de tipo `self` serve onde `other` é esperado.
    fn is_subtype_of(&self, other: &Self) -> bool {
        self == other
    }

    /// O menor tipo que serve onde qualquer um dos dois serve, se existir.
    fn join(a: &Self, b: &Self) -> Option<Self> {
        if a.is_subtype_of(b) {
            Some(b.clone())
        } else if b.is_subtype_of(a) {
            Some(a.clone())
        } else {
            None
        }
    }
}

pub trait BoolType: Clone + PartialEq + Display + Subtyping {
    fn bool() -> Self;
}

pub trait NatType: BoolType {
    fn nat() -> Self;
}

pub trait UnitType: Clone + PartialEq + Display {
    fn unit() -> Self;
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::features::toy::*;

    fn rec(fields: Vec<(&str, Ty)>) -> Ty {
        <Ty as crate::features::records::RecordType>::record(
            fields.into_iter().map(|(l, t)| (l.to_string(), t)).collect(),
        )
    }
    fn arrow(a: Ty, b: Ty) -> Ty {
        Ty::Arrow(Box::new(a), Box::new(b))
    }

    #[test]
    fn the_default_policy_is_equality() {
        #[derive(Clone, PartialEq, Debug)]
        struct Plain(u8);
        impl Subtyping for Plain {}
        assert!(Plain(1).is_subtype_of(&Plain(1)));
        assert!(!Plain(1).is_subtype_of(&Plain(2)));
        assert_eq!(Plain::join(&Plain(1), &Plain(1)), Some(Plain(1)));
        assert_eq!(Plain::join(&Plain(1), &Plain(2)), None);
    }

    #[test]
    fn top_and_bottom_bound_every_type() {
        for t in [Ty::Bool, Ty::Unit, arrow(Ty::Bool, Ty::Unit), rec(vec![("a", Ty::Bool)])] {
            assert!(t.is_subtype_of(&Ty::Top));
            assert!(Ty::Bot.is_subtype_of(&t));
            assert!(!Ty::Top.is_subtype_of(&t));
        }
    }

    #[test]
    fn records_have_width_depth_and_permutation_subtyping() {
        let ab = rec(vec![("a", Ty::Bool), ("b", Ty::Unit)]);
        let a = rec(vec![("a", Ty::Bool)]);
        assert!(ab.is_subtype_of(&a));
        assert!(!a.is_subtype_of(&ab));
        let ba = rec(vec![("b", Ty::Unit), ("a", Ty::Bool)]);
        assert!(ab.is_subtype_of(&ba) && ba.is_subtype_of(&ab));
        let deep = rec(vec![("x", ab.clone())]);
        assert!(deep.is_subtype_of(&rec(vec![("x", a)])));
    }

    #[test]
    fn arrows_are_contravariant_in_the_argument_and_covariant_in_the_result() {
        let ab = rec(vec![("a", Ty::Bool), ("b", Ty::Unit)]);
        let a = rec(vec![("a", Ty::Bool)]);
        assert!(arrow(a.clone(), ab.clone()).is_subtype_of(&arrow(ab.clone(), a.clone())));
        assert!(!arrow(ab.clone(), a.clone()).is_subtype_of(&arrow(a, ab)));
    }

    #[test]
    fn variants_with_fewer_alternatives_are_subtypes() {
        let small = variant_ty(vec![("a", Ty::Bool)]);
        let big = variant_ty(vec![("a", Ty::Bool), ("b", Ty::Unit)]);
        assert!(small.is_subtype_of(&big));
        assert!(!big.is_subtype_of(&small));
    }

    #[test]
    fn references_are_invariant() {
        let ab = rec(vec![("a", Ty::Bool), ("b", Ty::Unit)]);
        let a = rec(vec![("a", Ty::Bool)]);
        let r = |t: Ty| Ty::Ref(Box::new(t));
        assert!(r(a.clone()).is_subtype_of(&r(a.clone())));
        assert!(!r(ab).is_subtype_of(&r(a)));
    }

    #[test]
    fn join_and_meet_of_records() {
        let ab = rec(vec![("a", Ty::Bool), ("b", Ty::Unit)]);
        let ac = rec(vec![("a", Ty::Bool), ("c", Ty::Bool)]);
        assert_eq!(Ty::join(&ab, &ac), Some(rec(vec![("a", Ty::Bool)])));
        assert_eq!(
            Ty::meet(&ab, &ac),
            Some(rec(vec![("a", Ty::Bool), ("b", Ty::Unit), ("c", Ty::Bool)]))
        );
        assert_eq!(Ty::join(&Ty::Bool, &Ty::Unit), Some(Ty::Top));
        assert_eq!(Ty::join(&Ty::Bot, &Ty::Bool), Some(Ty::Bool));
    }

    #[test]
    fn join_of_variants_is_the_union() {
        let a = variant_ty(vec![("a", Ty::Bool)]);
        let b = variant_ty(vec![("b", Ty::Unit)]);
        assert_eq!(Ty::join(&a, &b), Some(variant_ty(vec![("a", Ty::Bool), ("b", Ty::Unit)])));
    }

    // --- os fragmentos consultam a política -------------------------------------

    fn full() -> Toy {
        record(vec![("a", tru()), ("b", unit())])
    }
    fn just_a() -> Toy {
        record(vec![("a", tru())])
    }

    #[test]
    fn application_accepts_a_subtype_argument() {
        let f = abs("r", rec(vec![("a", Ty::Bool)]), proj(var("r"), "a"));
        assert_eq!(type_of(&app(f.clone(), full())).unwrap(), Ty::Bool);
        let g = abs("r", rec(vec![("a", Ty::Bool), ("b", Ty::Unit)]), proj(var("r"), "a"));
        assert!(type_of(&app(g, just_a())).is_err());
    }

    #[test]
    fn if_branches_are_joined() {
        let t = if_(tru(), full(), just_a());
        assert_eq!(type_of(&t).unwrap(), rec(vec![("a", Ty::Bool)]));
        let t = if_(tru(), tru(), unit());
        assert_eq!(type_of(&t).unwrap(), Ty::Top);
    }

    #[test]
    fn raise_now_types_inside_an_if() {
        assert_eq!(type_of(&if_(tru(), fls(), raise(unit()))).unwrap(), Ty::Bool);
        assert_eq!(
            type_of(&abs("x", Ty::Bool, raise(var("x")))).unwrap(),
            arrow(Ty::Bool, Ty::Bot)
        );
    }

    #[test]
    fn case_arms_and_try_are_joined() {
        let opt = variant_ty(vec![("none", Ty::Unit), ("some", Ty::Bool)]);
        let t = case(
            tag("none", unit(), opt),
            vec![arm("none", "u", full()), arm("some", "b", just_a())],
        );
        assert_eq!(type_of(&t).unwrap(), rec(vec![("a", Ty::Bool)]));
        assert_eq!(type_of(&try_catch(full(), just_a())).unwrap(), rec(vec![("a", Ty::Bool)]));
    }

    #[test]
    fn a_variant_payload_may_be_a_subtype_of_the_alternative() {
        let ty = variant_ty(vec![("r", rec(vec![("a", Ty::Bool)]))]);
        assert_eq!(type_of(&tag("r", full(), ty.clone())).unwrap(), ty);
    }

    #[test]
    fn assignment_accepts_a_subtype_value_but_references_stay_invariant() {
        let a = rec(vec![("a", Ty::Bool)]);
        // r : Ref {a: Bool}; r := {a, b} é aceito
        let r = abs("r", Ty::Ref(Box::new(a.clone())), assign(var("r"), full()));
        assert_eq!(type_of(&r).unwrap(), arrow(Ty::Ref(Box::new(a)), Ty::Unit));
        // mas uma referência a {a, b} não serve onde se espera Ref {a}
        let f = abs("r", Ty::Ref(Box::new(rec(vec![("a", Ty::Bool)]))), deref(var("r")));
        assert!(type_of(&app(f, new_ref(full()))).is_err());
    }
}
