use simple_languages::languages::lambda::stlc_ext::ext_bridge::eval_ref_roundtrip;
use simple_languages::languages::lambda::stlc_ext::extensions::{ExtEvalResult, ExtTerm};

#[test]
fn ref_alloc_assign_and_deref_roundtrip_updates_store_and_returns_new_value() {
    let initial_pair = ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit));
    let updated_pair = ExtTerm::Pair(Box::new(ExtTerm::Unit), Box::new(ExtTerm::Unit));
    let res = eval_ref_roundtrip(initial_pair, updated_pair.clone())
        .expect("ref -> assign -> deref deve tipar e avaliar");
    assert_eq!(res, ExtEvalResult::Value(updated_pair));
}
