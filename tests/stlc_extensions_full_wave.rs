use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm,
    ExtType,
};

#[test]
fn ext_store_alloc_read_and_write_mutate_cells() {
    let mut store = ExtStore::new();
    let loc = store.alloc(ExtTerm::Unit);
    assert_eq!(store.read(loc), Some(&ExtTerm::Unit));

    let pair = ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit));
    store.write(loc, pair.clone()).expect("escrita em localização válida deve funcionar");
    assert_eq!(store.read(loc), Some(&pair));
    assert!(store.write(999, ExtTerm::Unit).is_err());
}

#[test]
fn ext_case_variant_and_uncaught_raise_behave_as_expected() {
    let mut store = ExtStore::new();
    let mut alts = BTreeMap::new();
    alts.insert("ok".to_string(), ExtType::Unit);
    alts.insert("err".to_string(), ExtType::Unit);

    let variant_ty = ExtType::Variant(alts);
    let term = ext_let_from_binder(
        "v",
        ExtTerm::Variant {
            label: "ok".to_string(),
            payload: Box::new(ExtTerm::Unit),
            as_type: variant_ty,
        },
        ExtTerm::Case {
            scrutinee: Box::new(ExtTerm::Var("v".to_string())),
            branches: vec![
                ("ok".to_string(), "x".to_string(), ExtTerm::Var("x".to_string())),
                ("err".to_string(), "e".to_string(), ExtTerm::Raise(Box::new(ExtTerm::Var("e".to_string())))),
            ],
        },
    );

    let ty = type_check_ext(&term, &BTreeMap::new(), vec![]).expect("case exaustivo deve tipar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(eval_ext_with_fuel(&term, &mut store, 16), ExtEvalResult::Value(ExtTerm::Unit));

    let raised = eval_ext_with_fuel(&ExtTerm::Raise(Box::new(ExtTerm::Unit)), &mut store, 8);
    assert_eq!(raised, ExtEvalResult::Raised(ExtTerm::Unit));
}
