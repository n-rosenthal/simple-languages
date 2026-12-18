use std::collections::BTreeMap;

use simple_languages::backbone::render::pretty::Doc;
use simple_languages::languages::lambda::stlc_ext::ext_bridge::check_and_eval_ext;
use simple_languages::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, ext_let_from_binder, type_check_ext, ExtEvalResult, ExtStore, ExtTerm,
    ExtType,
};

#[test]
fn example_chained_let_with_pairs_and_records() {
    let mut store = ExtStore::new();
    let rec = ExtTerm::Record(vec![
        ("first".to_string(), ExtTerm::Unit),
        ("second".to_string(), ExtTerm::Unit),
    ]);
    let prog = ext_let_from_binder(
        "ctx_pair",
        ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(rec)),
        ext_let_from_binder(
            "rec_val",
            ExtTerm::Snd(Box::new(ExtTerm::Var("ctx_pair".to_string()))),
            ExtTerm::Proj(Box::new(ExtTerm::Var("rec_val".to_string())), "second".to_string()),
        ),
    );

    let (ty, res) = check_and_eval_ext(&prog, &mut store, 24)
        .expect("cadeia de let com par e registro deve tipar e avaliar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn example_try_catch_and_variant_case_flow() {
    let mut store = ExtStore::new();

    let ok_flow = ExtTerm::TryCatch {
        body: Box::new(ExtTerm::Unit),
        handler: Box::new(ExtTerm::Raise(Box::new(ExtTerm::Unit))),
    };
    assert_eq!(
        eval_ext_with_fuel(&ok_flow, &mut store, 16),
        ExtEvalResult::Value(ExtTerm::Unit)
    );

    let recover_flow = ExtTerm::TryCatch {
        body: Box::new(ExtTerm::Raise(Box::new(ExtTerm::Unit))),
        handler: Box::new(ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit))),
    };
    assert_eq!(
        eval_ext_with_fuel(&recover_flow, &mut store, 16),
        ExtEvalResult::Value(ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)))
    );

    let mut alts = BTreeMap::new();
    alts.insert("hit".to_string(), ExtType::Unit);
    alts.insert("miss".to_string(), ExtType::Unit);
    let case_term = ExtTerm::Case {
        scrutinee: Box::new(ExtTerm::Variant {
            label: "hit".to_string(),
            payload: Box::new(ExtTerm::Unit),
            as_type: ExtType::Variant(alts),
        }),
        branches: vec![
            ("hit".to_string(), "x".to_string(), ExtTerm::Var("x".to_string())),
            ("miss".to_string(), "y".to_string(), ExtTerm::Var("y".to_string())),
        ],
    };
    let ty = type_check_ext(&case_term, &BTreeMap::new(), vec![])
        .expect("case com variantes deve ser bem tipado");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(
        eval_ext_with_fuel(&case_term, &mut store, 16),
        ExtEvalResult::Value(ExtTerm::Unit)
    );
}

#[test]
fn example_error_paths_and_pretty_doc_rendering() {
    let empty = BTreeMap::new();

    let err_snd = type_check_ext(&ExtTerm::Snd(Box::new(ExtTerm::Unit)), &empty, vec![])
        .unwrap_err();
    assert!(err_snd.formatted().contains("snd"));

    let err_assign = type_check_ext(
        &ExtTerm::Assign(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)),
        &empty,
        vec![],
    )
    .unwrap_err();
    assert!(err_assign.formatted().contains("assign"));

    let doc = Doc::Text("let x = () in x".to_string()).nest(2);
    assert!(!doc.render(40).is_empty());
}
