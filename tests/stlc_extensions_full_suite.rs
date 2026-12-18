use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::ext_programs::{
    ext_case, ext_deref, ext_fst, ext_let, ext_pair, ext_proj, ext_raise, ext_record, ext_ref,
    ext_snd, ext_try_catch, ext_unit, ext_var, ext_variant, run_ext_program,
};
use simple_languages::languages::lambda::stlc_ext::extensions::{type_check_ext, ExtEvalResult, ExtType};

#[test]
fn records_pairs_and_shadowing_let_evaluate_cleanly() {
    let prog = ext_let(
        "x",
        ext_record(vec![
            ("pair", ext_pair(ext_unit(), ext_unit())),
            ("tag", ext_unit()),
        ]),
        ext_let(
            "x",
            ext_fst(ext_proj(ext_var("x"), "pair")),
            ext_pair(ext_var("x"), ext_unit()),
        ),
    );

    let (ty, res) = run_ext_program(&prog, 32).expect("deve tipar e avaliar com sombreamento");
    assert_eq!(ty, ExtType::Prod(Box::new(ExtType::Unit), Box::new(ExtType::Unit)));
    assert_eq!(
        res,
        ExtEvalResult::Value(ext_pair(ext_unit(), ext_unit()))
    );
}

#[test]
fn variants_case_and_try_catch_work_together() {
    let alts = vec![("ok", ExtType::Unit), ("err", ExtType::Unit)];
    let case_expr = ext_case(
        ext_variant("ok", ext_unit(), alts),
        vec![
            ("ok", "v", ext_var("v")),
            ("err", "e", ext_raise(ext_var("e"))),
        ],
    );
    let guarded = ext_try_catch(case_expr, ext_snd(ext_pair(ext_unit(), ext_unit())));

    let (ty, res) = run_ext_program(&guarded, 32).expect("case + try/catch deve avaliar para Unit");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ext_unit()));
}

#[test]
fn ref_and_deref_and_subtyping_checks_hold() {
    let read_ref = ext_let("r", ext_ref(ext_unit()), ext_deref(ext_var("r")));
    let (ty, res) = run_ext_program(&read_ref, 16).expect("ref + deref deve tipar e ler Unit");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ext_unit()));

    assert!(ExtType::Bot.is_subtype_of(&ExtType::Unit));
    assert!(ExtType::Unit.is_subtype_of(&ExtType::Top));

    let mut ctx = BTreeMap::new();
    ctx.insert("bad".to_string(), ExtType::Unit);
    let err = type_check_ext(&ext_fst(ext_var("bad")), &ctx, vec![]).unwrap_err();
    assert!(!err.formatted().is_empty());
}
