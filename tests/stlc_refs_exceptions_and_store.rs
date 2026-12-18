use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::ext_bridge::check_and_eval_ext;
use simple_languages::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm,
    ExtType,
};

#[test]
fn store_allocates_reads_and_overwrites_values() {
    let mut store = ExtStore::new();
    let loc0 = store.alloc(ExtTerm::Unit);
    let loc1 = store.alloc(ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)));

    assert_eq!(store.read(loc0), Some(&ExtTerm::Unit));
    assert!(store.read(loc1).is_some());

    store
        .write(loc0, ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)))
        .expect("deve sobrescrever célula existente");
    assert_eq!(
        store.read(loc0),
        Some(&ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)))
    );
    assert!(store.write(12345, ExtTerm::Unit).is_err());
}

#[test]
fn type_check_and_eval_cover_let_pair_record_variant_and_try_catch() {
    let mut store = ExtStore::new();

    let mut alts = BTreeMap::new();
    alts.insert("ok".to_string(), ExtType::Unit);
    alts.insert("fail".to_string(), ExtType::Unit);

    let program = ext_let_from_binder(
        "record_val",
        ExtTerm::Record(vec![
            ("pair".to_string(), ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit))),
            (
                "variant".to_string(),
                ExtTerm::Variant {
                    label: "ok".to_string(),
                    payload: Box::new(ExtTerm::Unit),
                    as_type: ExtType::Variant(alts),
                },
            ),
        ]),
        ExtTerm::TryCatch {
            body: Box::new(ExtTerm::Fst(Box::new(ExtTerm::Proj(
                Box::new(ExtTerm::Var("record_val".to_string())),
                "pair".to_string(),
            )))),
            handler: Box::new(ExtTerm::Unit),
        },
    );

    let (ty, res) = check_and_eval_ext(&program, &mut store, 32)
        .expect("programa composto deve tipar e avaliar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn subtyping_and_error_paths_report_clear_diagnostics() {
    assert!(ExtType::Bot.is_subtype_of(&ExtType::Unit));
    assert!(ExtType::Unit.is_subtype_of(&ExtType::Top));
    assert!(!ExtType::Top.is_subtype_of(&ExtType::Unit));

    let err = type_check_ext(
        &ExtTerm::Fst(Box::new(ExtTerm::Unit)),
        &BTreeMap::new(),
        vec![],
    )
    .unwrap_err();
    assert!(err.formatted().contains("fst"));

    let raised = eval_ext_with_fuel(
        &ExtTerm::Raise(Box::new(ExtTerm::Unit)),
        &mut ExtStore::new(),
        8,
    );
    assert_eq!(raised, ExtEvalResult::Raised(ExtTerm::Unit));
}
