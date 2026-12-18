use simple_languages::languages::lambda::stlc_ext::ext_bridge::{check_and_eval_ext, ext_type_from_core};
use simple_languages::languages::lambda::stlc_ext::extensions::{ExtEvalResult, ExtStore, ExtTerm, ExtType};
use simple_languages::languages::lambda::stlc::types::Type as CoreType;

#[test]
fn converts_core_stlc_types_and_evaluates_extended_terms() {
    let ext_bool = ext_type_from_core(&CoreType::Bool).expect("deve converter Bool");
    assert_eq!(ext_bool, ExtType::Bool);

    let mut store = ExtStore::new();
    let term = ExtTerm::Fst(Box::new(ExtTerm::Pair(
        Box::new(ExtTerm::Unit),
        Box::new(ExtTerm::Unit),
    )));
    let (ty, res) = check_and_eval_ext(&term, &mut store, 8).expect("deve tipar e avaliar");
    assert_eq!(ty, ExtType::Unit);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}
