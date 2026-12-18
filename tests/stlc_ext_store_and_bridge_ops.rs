use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::ext_bridge::{alloc_ext_cell, check_and_eval_ext, eval_ext_fresh_store};
use simple_languages::languages::lambda::stlc_ext::extensions::{
    ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm, ExtType,
};

#[test]
fn fresh_store_evaluates_nested_let_and_records() {
    let term = ext_let_from_binder(
        "outer",
        ExtTerm::Record(vec![
            ("a".to_string(), ExtTerm::Unit),
            ("b".to_string(), ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit))),
        ]),
        ExtTerm::Fst(Box::new(ExtTerm::Proj(
            Box::new(ExtTerm::Var("outer".to_string())),
            "b".to_string(),
        ))),
    );

    let (ty, res) = eval_ext_fresh_store(&term, 24).expect("deve tipar e avaliar em store novo");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn alloc_ext_cell_and_store_mutation_work_together() {
    let mut store = ExtStore::new();
    let loc = alloc_ext_cell(&mut store, ExtTerm::Unit);
    assert_eq!(store.read(loc), Some(&ExtTerm::Unit));

    let next_val = ExtTerm::Record(vec![("done".to_string(), ExtTerm::Unit)]);
    store.write(loc, next_val.clone()).expect("escrita em célula alocada deve funcionar");
    assert_eq!(store.read(loc), Some(&next_val));

    let try_expr = ExtTerm::TryCatch {
        body: Box::new(ExtTerm::Raise(Box::new(ExtTerm::Unit))),
        handler: Box::new(ExtTerm::Unit),
    };
    let (ty, res) = check_and_eval_ext(&try_expr, &mut store, 16).expect("try/catch deve recuperar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn type_error_path_preserves_nested_context_segments() {
    let err = type_check_ext(
        &ExtTerm::Let {
            binder: "x".to_string(),
            bound: Box::new(ExtTerm::Snd(Box::new(ExtTerm::Unit))),
            body: Box::new(ExtTerm::Var("x".to_string())),
        },
        &BTreeMap::new(),
        vec![],
    )
    .unwrap_err();

    let formatted = err.formatted();
    assert!(formatted.contains("let.bound"), "esperado `let.bound` em {formatted:?}");
}
