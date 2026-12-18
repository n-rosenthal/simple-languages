use std::collections::BTreeMap;

use simple_languages::languages::lambda::stlc_ext::ext_programs::{
    ext_assign, ext_case, ext_deref, ext_fst, ext_let, ext_pair, ext_proj, ext_raise, ext_record,
    ext_ref, ext_snd, ext_try_catch, ext_unit, ext_var, ext_variant, run_ext_program,
};
use simple_languages::languages::lambda::stlc_ext::extensions::{
    type_check_ext, ExtEvalResult, ExtType, EXT_EXAMPLES,
};

#[test]
fn cookbook_01_unit_and_let_shadowing() {
    // let x = ((), ()) in let x = fst x in x
    let prog = ext_let(
        "x",
        ext_pair(ext_unit(), ext_unit()),
        ext_let("x", ext_fst(ext_var("x")), ext_var("x")),
    );
    let (ty, res) = run_ext_program(&prog, 24).expect("let com sombreamento deve avaliar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ext_unit()));
}

#[test]
fn cookbook_02_records_and_nested_projections() {
    // let cfg = { status = (), nested = ((), ()) } in snd (cfg.nested)
    let prog = ext_let(
        "cfg",
        ext_record(vec![
            ("status", ext_unit()),
            ("nested", ext_pair(ext_unit(), ext_unit())),
        ]),
        ext_snd(ext_proj(ext_var("cfg"), "nested")),
    );
    let (ty, res) = run_ext_program(&prog, 24).expect("registro + projeção + snd deve avaliar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ext_unit()));
}

#[test]
fn cookbook_03_variants_case_dispatch() {
    // case (<some = ()> as <some: Unit, none: Unit>) of <some = v> => v | <none = _> => ()
    let alts = vec![("some", ExtType::Unit), ("none", ExtType::Unit)];
    let prog = ext_case(
        ext_variant("some", ext_unit(), alts),
        vec![
            ("some", "v", ext_var("v")),
            ("none", "_", ext_unit()),
        ],
    );
    let (ty, res) = run_ext_program(&prog, 24).expect("case em variante deve despachar ramo");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ext_unit()));
}

#[test]
fn cookbook_04_references_alloc_write_and_read() {
    // let cell = ref () in let _ = (cell := ()) in !cell
    let prog = ext_let(
        "cell",
        ext_ref(ext_unit()),
        ext_let(
            "_",
            ext_assign(ext_var("cell"), ext_unit()),
            ext_deref(ext_var("cell")),
        ),
    );
    let (ty, res) = run_ext_program(&prog, 32).expect("ref + assign + deref deve avaliar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ext_unit()));
}

#[test]
fn cookbook_05_exceptions_try_catch_and_error_paths() {
    // try (raise ()) catch ()
    let recovered = ext_try_catch(ext_raise(ext_unit()), ext_unit());
    let (ty, res) = run_ext_program(&recovered, 24).expect("try/catch deve capturar raise interno");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ext_unit()));

    // Erro de campo ausente em registro reporta caminho exato
    let bad_proj = ext_proj(ext_record(vec![("a", ext_unit())]), "missing");
    let err = type_check_ext(&bad_proj, &BTreeMap::new(), vec![]).unwrap_err();
    assert!(err.formatted().contains("missing"));
    assert!(!EXT_EXAMPLES.is_empty());
}
