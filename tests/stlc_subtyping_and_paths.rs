use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::ext_bridge::check_and_eval_ext;
use simple_languages::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm,
    ExtType,
};

#[test]
fn subtyping_top_and_bot_relations_hold() {
    assert!(ExtType::Bot.is_subtype_of(&ExtType::Unit));
    assert!(ExtType::Unit.is_subtype_of(&ExtType::Top));
    assert!(ExtType::Bot.is_subtype_of(&ExtType::Top));
    assert!(!ExtType::Top.is_subtype_of(&ExtType::Unit));
}

#[test]
fn nested_let_shadowing_and_store_roundtrip_work() {
    let mut store = ExtStore::new();
    let term = ext_let_from_binder(
        "x",
        ExtTerm::Unit,
        ext_let_from_binder(
            "x",
            ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)),
            ExtTerm::Snd(Box::new(ExtTerm::Var("x".into()))),
        ),
    );

    let (ty, res) = check_and_eval_ext(&term, &mut store, 16).expect("deve tipar e avaliar sombreamento");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));

    let loc = store.alloc(ExtTerm::Unit);
    assert_eq!(store.read(loc), Some(&ExtTerm::Unit));
    assert_eq!(
        eval_ext_with_fuel(&ExtTerm::Unit, &mut store, 4),
        ExtEvalResult::Value(ExtTerm::Unit)
    );
}

#[test]
fn error_paths_are_non_empty_for_invalid_terms() {
    let err = type_check_ext(
        &ExtTerm::Proj(
            Box::new(ExtTerm::Record(vec![("ok".into(), ExtTerm::Unit)])),
            "absent".into(),
        ),
        &BTreeMap::new(),
        vec![],
    )
    .unwrap_err();
    assert!(!err.formatted().is_empty());
}
