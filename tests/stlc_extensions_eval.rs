use simple_languages::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, ExtEvalResult, ExtStore, ExtTerm, ExtType,
};

#[test]
fn let_pair_and_record_evaluate_to_values() {
    let mut store = ExtStore::new();
    let term = ExtTerm::Let {
        binder: "p".into(),
        bound: Box::new(ExtTerm::Pair(
            Box::new(ExtTerm::Unit),
            Box::new(ExtTerm::Record(vec![("ok".into(), ExtTerm::Unit)])),
        )),
        body: Box::new(ExtTerm::Proj(
            Box::new(ExtTerm::Snd(Box::new(ExtTerm::Var("p".into())))),
            "ok".into(),
        )),
    };

    let res = eval_ext_with_fuel(&term, &mut store, 32);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
}

#[test]
fn try_catch_recovers_from_raise_and_subtyping_holds() {
    let mut store = ExtStore::new();
    let term = ExtTerm::TryCatch {
        body: Box::new(ExtTerm::Raise(Box::new(ExtTerm::Unit))),
        handler: Box::new(ExtTerm::Unit),
    };

    let res = eval_ext_with_fuel(&term, &mut store, 16);
    assert_eq!(res, ExtEvalResult::Value(ExtTerm::Unit));
    assert!(ExtType::Bot.is_subtype_of(&ExtType::Unit));
    assert!(ExtType::Unit.is_subtype_of(&ExtType::Top));
}
