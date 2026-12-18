use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::ext_bridge::{
    alloc_ext_cell, check_and_eval_ext, eval_ext_fresh_store, record_field_term,
};
use simple_languages::languages::lambda::stlc_ext::extensions::{
    ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm, ExtType,
};

#[test]
fn record_field_term_lookup_and_projection_eval_work() {
    let rec = ExtTerm::Record(vec![
        ("id".to_string(), ExtTerm::Unit),
        ("pair".to_string(), ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit))),
    ]);

    assert_eq!(record_field_term(&rec, "id"), Some(&ExtTerm::Unit));
    assert!(record_field_term(&rec, "missing").is_none());
    assert!(record_field_term(&ExtTerm::Unit, "id").is_none());

    let proj_expr = ext_let_from_binder(
        "rec",
        rec,
        ExtTerm::Snd(Box::new(ExtTerm::Proj(
            Box::new(ExtTerm::Var("rec".to_string())),
            "pair".to_string(),
        ))),
    );

    let (ty, res) = eval_ext_fresh_store(&proj_expr, 24)
        .expect("projeção em campo par de registro deve tipar e avaliar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn independent_stores_do_not_leak_cells_across_evaluations() {
    let mut store_a = ExtStore::new();
    let mut store_b = ExtStore::new();

    let loc_a = alloc_ext_cell(&mut store_a, ExtTerm::Unit);
    assert_eq!(store_a.read(loc_a), Some(&ExtTerm::Unit));
    assert!(store_b.read(loc_a).is_none());

    let (ty, res) = check_and_eval_ext(
        &ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)),
        &mut store_b,
        8,
    )
    .expect("par de Unit deve tipar e avaliar");
    assert_eq!(
        ty,
        ExtType::Prod(Box::new(ExtType::Unit), Box::new(ExtType::Unit))
    );
    assert_eq!(
        res,
        ExtEvalResult::Value(ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)))
    );

    let err = type_check_ext(
        &ExtTerm::Proj(
            Box::new(ExtTerm::Record(vec![("only".to_string(), ExtTerm::Unit)])),
            "other".to_string(),
        ),
        &BTreeMap::new(),
        vec![],
    )
    .unwrap_err();
    assert!(!err.formatted().is_empty());
}
