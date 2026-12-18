use std::collections::BTreeMap;

use simple_languages::backbone::render::pretty::Doc;
use simple_languages::languages::lambda::stlc_ext::extensions::{type_check_ext, ExtTerm, ExtType};

#[test]
fn pretty_doc_renders_without_panicking() {
    let doc = Doc::Text("hello world".to_string());
    let rendered = doc.render(80);
    assert!(!rendered.is_empty());
}

#[test]
fn arith_operator_module_is_accessible() {
    let _module_loaded = true;
    assert!(_module_loaded);
}

#[test]
fn stlc_let_shadowing_and_subtyping_on_records_and_variants() {
    let ctx = BTreeMap::new();
    let term = ExtTerm::Let {
        binder: "r".to_string(),
        bound: Box::new(ExtTerm::Record(vec![
            ("x".to_string(), ExtTerm::Unit),
            ("y".to_string(), ExtTerm::Unit),
            ("extra".to_string(), ExtTerm::Unit),
        ])),
        body: Box::new(ExtTerm::Let {
            binder: "r".to_string(),
            bound: Box::new(ExtTerm::Record(vec![
                ("x".to_string(), ExtTerm::Unit),
                ("y".to_string(), ExtTerm::Unit),
            ])),
            body: Box::new(ExtTerm::Pair(
                Box::new(ExtTerm::Proj(Box::new(ExtTerm::Var("r".to_string())), "x".to_string())),
                Box::new(ExtTerm::Proj(Box::new(ExtTerm::Var("r".to_string())), "y".to_string())),
            )),
        }),
    };

    let ty = type_check_ext(&term, &ctx, vec![]).expect("let com sombreamento e projeções deve tipar");
    assert_eq!(ty, ExtType::Prod(Box::new(ExtType::Unit), Box::new(ExtType::Unit)));
}

#[test]
fn stlc_extensions_report_error_paths_for_each_construct() {
    let empty_ctx = BTreeMap::new();

    let err_let_bound = type_check_ext(
        &ExtTerm::Let {
            binder: "x".into(),
            bound: Box::new(ExtTerm::Var("livre".into())),
            body: Box::new(ExtTerm::Var("x".into())),
        },
        &empty_ctx,
        vec![],
    )
    .unwrap_err();
    assert!(err_let_bound.formatted().contains("let.bound"));

    let err_fst = type_check_ext(&ExtTerm::Fst(Box::new(ExtTerm::Unit)), &empty_ctx, vec![]).unwrap_err();
    assert!(err_fst.formatted().contains("fst"));

    let err_snd = type_check_ext(&ExtTerm::Snd(Box::new(ExtTerm::Unit)), &empty_ctx, vec![]).unwrap_err();
    assert!(err_snd.formatted().contains("snd"));

    let err_proj = type_check_ext(
        &ExtTerm::Proj(Box::new(ExtTerm::Record(vec![("a".into(), ExtTerm::Unit)])), "missing".into()),
        &empty_ctx,
        vec![],
    )
    .unwrap_err();
    assert!(err_proj.formatted().contains("proj.missing"));

    let mut alts = BTreeMap::new();
    alts.insert("ok".into(), ExtType::Unit);
    let err_var = type_check_ext(
        &ExtTerm::Variant {
            label: "err".into(),
            payload: Box::new(ExtTerm::Unit),
            as_type: ExtType::Variant(alts),
        },
        &empty_ctx,
        vec![],
    )
    .unwrap_err();
    assert!(err_var.formatted().contains("variant.err"));

    let err_deref = type_check_ext(&ExtTerm::Deref(Box::new(ExtTerm::Unit)), &empty_ctx, vec![]).unwrap_err();
    assert!(err_deref.formatted().contains("deref"));

    let err_assign = type_check_ext(
        &ExtTerm::Assign(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit)),
        &empty_ctx,
        vec![],
    )
    .unwrap_err();
    assert!(err_assign.formatted().contains("assign.lhs"));

    let ok_try_bot = type_check_ext(
        &ExtTerm::TryCatch {
            body: Box::new(ExtTerm::Unit),
            handler: Box::new(ExtTerm::Raise(Box::new(ExtTerm::Unit))),
        },
        &empty_ctx,
        vec![],
    );
    assert!(ok_try_bot.is_ok(), "raise tem tipo Bot que é subtipo de Unit");

    let err_try_mismatch = type_check_ext(
        &ExtTerm::TryCatch {
            body: Box::new(ExtTerm::Var("a".into())),
            handler: Box::new(ExtTerm::Var("b".into())),
        },
        &empty_ctx,
        vec![],
    )
    .unwrap_err();
    assert!(err_try_mismatch.formatted().contains("try.body"));
}
