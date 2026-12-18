use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm,
    ExtType,
};

#[test]
fn ext_let_helper_and_eval_roundtrip_work() {
    let mut store = ExtStore::new();
    let term = ext_let_from_binder(
        "u",
        ExtTerm::Unit,
        ExtTerm::Pair(Box::new(ExtTerm::Var("u".into())), Box::new(ExtTerm::Unit)),
    );

    let ty = type_check_ext(&term, &BTreeMap::new(), vec![]).expect("deve tipar let com Unit");
    assert_eq!(ty, ExtType::Prod(Box::new(ExtType::Unit), Box::new(ExtType::Unit)));

    let res = eval_ext_with_fuel(&term, &mut store, 16);
    assert_eq!(
        res,
        ExtEvalResult::Value(ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)))
    );
}
