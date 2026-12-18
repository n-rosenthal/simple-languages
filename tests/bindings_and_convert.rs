use simple_languages::backbone::runtime::driver::Options;
use simple_languages::backbone::syntax::context::Context;
use simple_languages::backbone::render::report::report_json;
use simple_languages::languages::lambda::untyped::language::Lambda;
use simple_languages::languages::lambda::untyped::small_step::CallByValue;
use simple_languages::languages::lambda::untyped::terms::Term as NamedTerm;
use simple_languages::languages::lambda::nameless::convert::{to_named, to_nameless};

#[test]
fn lambda_bindings_emitted_in_report_json() {
    let json = report_json::<Lambda<CallByValue>>(r"(\x. (\y. x y))", &Options::default());
    assert!(json.contains("\"bindings\""), "JSON deve conter bindings: {json}");
}

#[test]
fn named_and_nameless_roundtrip_on_identity() {
    let id = NamedTerm::Lambda {
        param: "x".into(),
        body: Box::new(NamedTerm::Var("x".into())),
    };
    let db = to_nameless(&id, &Context::empty()).expect("identidade deve converter");
    let mut ctx = Context::empty();
    let restored = to_named(&db, &mut ctx);
    assert!(id.alpha_eq(&restored));
}
