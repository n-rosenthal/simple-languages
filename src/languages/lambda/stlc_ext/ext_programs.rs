use std::collections::BTreeMap;

use crate::languages::lambda::stlc_ext::ext_bridge::check_and_eval_ext;
use crate::languages::lambda::stlc_ext::extensions::{
    ext_let_from_binder, ExtEvalResult, ExtStore, ExtTerm, ExtType,
};

pub fn ext_unit() -> ExtTerm {
    ExtTerm::Unit
}

pub fn ext_var(name: impl Into<String>) -> ExtTerm {
    ExtTerm::Var(name.into())
}

pub fn ext_let(binder: impl Into<String>, bound: ExtTerm, body: ExtTerm) -> ExtTerm {
    ext_let_from_binder(&binder.into(), bound, body)
}

pub fn ext_pair(fst: ExtTerm, snd: ExtTerm) -> ExtTerm {
    ExtTerm::Pair(Box::new(fst), Box::new(snd))
}

pub fn ext_fst(term: ExtTerm) -> ExtTerm {
    ExtTerm::Fst(Box::new(term))
}

pub fn ext_snd(term: ExtTerm) -> ExtTerm {
    ExtTerm::Snd(Box::new(term))
}

pub fn ext_record(fields: Vec<(&str, ExtTerm)>) -> ExtTerm {
    ExtTerm::Record(
        fields
            .into_iter()
            .map(|(k, v)| (k.to_string(), v))
            .collect(),
    )
}

pub fn ext_proj(term: ExtTerm, field: impl Into<String>) -> ExtTerm {
    ExtTerm::Proj(Box::new(term), field.into())
}

pub fn ext_variant(
    label: impl Into<String>,
    payload: ExtTerm,
    alts: Vec<(&str, ExtType)>,
) -> ExtTerm {
    let mut map: BTreeMap<String, ExtType> = BTreeMap::new();
    for (k, t) in alts {
        map.insert(k.to_string(), t);
    }
    ExtTerm::Variant {
        label: label.into(),
        payload: Box::new(payload),
        as_type: ExtType::Variant(map),
    }
}

pub fn ext_case(scrutinee: ExtTerm, arms: Vec<(&str, &str, ExtTerm)>) -> ExtTerm {
    ExtTerm::Case {
        scrutinee: Box::new(scrutinee),
        branches: arms
            .into_iter()
            .map(|(lbl, binder, body)| (lbl.to_string(), binder.to_string(), body))
            .collect(),
    }
}

pub fn ext_ref(term: ExtTerm) -> ExtTerm {
    ExtTerm::Ref(Box::new(term))
}

pub fn ext_deref(term: ExtTerm) -> ExtTerm {
    ExtTerm::Deref(Box::new(term))
}

pub fn ext_assign(lhs: ExtTerm, rhs: ExtTerm) -> ExtTerm {
    ExtTerm::Assign(Box::new(lhs), Box::new(rhs))
}

pub fn ext_raise(payload: ExtTerm) -> ExtTerm {
    ExtTerm::Raise(Box::new(payload))
}

pub fn ext_try_catch(body: ExtTerm, handler: ExtTerm) -> ExtTerm {
    ExtTerm::TryCatch {
        body: Box::new(body),
        handler: Box::new(handler),
    }
}

pub fn run_ext_program(term: &ExtTerm, fuel: usize) -> Result<(ExtType, ExtEvalResult), String> {
    let mut store = ExtStore::new();
    check_and_eval_ext(term, &mut store, fuel)
}
