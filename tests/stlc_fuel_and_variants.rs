use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::ext_bridge::{check_and_eval_ext, eval_ext_fresh_store};
use simple_languages::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm,
    ExtType,
};

#[test]
fn out_of_fuel_returns_out_of_fuel_when_budget_is_zero() {
    let mut store = ExtStore::new();
    let term = ext_let_from_binder("x", ExtTerm::Unit, ExtTerm::Var("x".to_string()));
    assert_eq!(eval_ext_with_fuel(&term, &mut store, 0), ExtEvalResult::OutOfFuel);
}

#[test]
fn variant_case_selects_matching_branch_and_evaluates_payload() {
    let mut alts = BTreeMap::new();
    alts.insert("hit".to_string(), ExtType::Unit);
    alts.insert("miss".to_string(), ExtType::Unit);

    let term = ExtTerm::Case {
        scrutinee: Box::new(ExtTerm::Variant {
            label: "miss".to_string(),
            payload: Box::new(ExtTerm::Unit),
            as_type: ExtType::Variant(alts),
        }),
        branches: vec![
            ("hit".to_string(), "v".to_string(), ExtTerm::Raise(Box::new(ExtTerm::Var("v".to_string())))),
            ("miss".to_string(), "v".to_string(), ExtTerm::Var("v".to_string())),
        ],
    };

    let (ty, res) = eval_ext_fresh_store(&term, 16).expect("case deve tipar e selecionar ramo miss");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn error_paths_identify_invalid_projections_and_assignments() {
    let empty = BTreeMap::new();

    let err_proj = type_check_ext(&ExtTerm::Proj(Box::new(ExtTerm::Unit), "a".into()), &empty, vec![])
        .unwrap_err();
    assert!(!err_proj.formatted().is_empty());

    let err_assign = type_check_ext(
        &ExtTerm::Assign(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)),
        &empty,
        vec![],
    )
    .unwrap_err();
    assert!(!err_assign.formatted().is_empty());

    let err_bridge = check_and_eval_ext(
        &ExtTerm::Fst(Box::new(ExtTerm::Unit)),
        &mut ExtStore::new(),
        8,
    )
    .unwrap_err();
    assert!(!err_bridge.is_empty());
}
