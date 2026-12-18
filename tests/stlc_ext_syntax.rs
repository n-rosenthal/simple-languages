use simple_languages::languages::lambda::stlc_ext::ext_bridge::check_and_eval_ext;
use simple_languages::languages::lambda::stlc_ext::ext_syntax::parse_ext_source;
use simple_languages::languages::lambda::stlc_ext::extensions::{ExtEvalResult, ExtStore, ExtTerm, ExtType, EXT_EXAMPLES};

#[test]
fn parses_and_evaluates_concrete_extensions_syntax() {
    let mut store = ExtStore::new();
    let src = "let r = ref (unit, unit) in let _ = (r := (unit, unit)) in (!r).2";
    let term = parse_ext_source(src).expect("deve parsear sintaxe concreta de extensões");
    let (ty, res) = check_and_eval_ext(&term, &mut store, 40)
        .expect("deve tipar e avaliar termo parseado");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn parses_all_catalog_examples_with_concrete_syntax() {
    for ex in EXT_EXAMPLES {
        parse_ext_source(ex.source)
            .unwrap_or_else(|e| panic!("falha ao parsear exemplo '{}': {e}", ex.title));
    }
}
