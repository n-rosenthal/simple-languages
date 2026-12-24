//! Tipagem de `typed-arith` (TAPL, fig. 8-2) e das suas extensões: `⊢ t : T`.
//!
//! A ordem em que os subtermos são examinados é a `V::Check` da variante:
//! o primeiro erro de tipo encontrado é o reportado. Só isso muda; um termo é
//! bem tipado, com o mesmo tipo, em qualquer ordem.

use std::marker::PhantomData;

use crate::backbone::render::outline::Located;
use crate::backbone::semantics::{Typing, TypingDerivation};
use crate::features::bools::{type_bools, BoolTypingRule};
use crate::features::nats::{type_nats, NatTypingRule};
use crate::features::operators::{type_ops, OpTypingRule};

use super::terms::{order_of, Construct, Term};
use super::types::Type;
use super::variant::{Typed, Variant};
use crate::backbone::semantics::OrderPolicy;
use crate::backbone::Context;

crate::compose_rules! {
    pub enum TypingRule { Bool(BoolTypingRule), Nat(NatTypingRule), Op(OpTypingRule) }
}

impl TypingRule {
    /// As regras do núcleo (sem as extensões).
    pub const CORE: &'static [TypingRule] =
        Self::ALL.split_at(BoolTypingRule::ALL.len() + NatTypingRule::ALL.len()).0;
}

pub type TypeError = crate::features::core::TypeError<Type>;

pub struct TypedArithTyping<V = Typed>(PhantomData<fn() -> V>);

impl<V: Variant> Typing for TypedArithTyping<V> {
    fn error_path(term: &Term) -> Option<Vec<usize>> {
        Self::locate(term).err().map(|located| located.path)
    }

    type Term = Term;
    type Type = Type;
    type Rule = TypingRule;
    type Error = TypeError;

    fn rules() -> &'static [TypingRule] {
        if V::EXTENDED {
            TypingRule::ALL
        } else {
            TypingRule::CORE
        }
    }

    fn check(term: &Term) -> Result<TypingDerivation<Self>, TypeError> {
        Self::locate(term).map_err(|located| located.error)
    }
}

impl<V: Variant> TypedArithTyping<V> {
    fn locate(term: &Term) -> Result<TypingDerivation<Self>, Located<TypeError>> {
        let mut sub = |child: &Term| Self::locate(child);
        match term {
            Term::Bool(n) => {
                type_bools(term, &Context::empty(), n, V::Check::order(&Construct::If), &mut sub)
            }
            Term::Nat(n) => type_nats(term, &Context::empty(), n, &mut sub),
            Term::Op(n) => type_ops(term, &Context::empty(), n, order_of::<V::Check>, &mut sub),
        }
    }
}
