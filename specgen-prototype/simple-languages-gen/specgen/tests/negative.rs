use specgen::generate;

const OK: &str = include_str!("../../specs/Booleans.spec");

fn errs(src: &str) -> String {
    generate(src, &|_| None).expect_err("should be rejected").join("\n")
}

#[test]
fn booleans_spec_generates() {
    assert!(generate(OK, &|_| None).is_ok());
}

#[test]
fn undeclared_variable() {
    let bad = OK.replace("infer if true  then t2 else t3 -> t2;", "infer if true then t2 else zz -> t2;");
    assert!(errs(&bad).contains("zz"));
}

#[test]
fn value_with_a_step_rule() {
    let bad = OK.replace("rule E-IfTrue  :", "rule E-Oops : infer true -> false;\n  rule E-IfTrue  :");
    assert!(errs(&bad).contains("is a value"));
}

#[test]
fn nondeterministic_overlap() {
    // two rules that overlap on `if true then _ else _` and `if _ then false else _`
    let bad = OK.replace(
        "rule E-If      :",
        "rule E-Bad : infer if t1 then false else t3 -> t3;\n  rule E-If      :",
    );
    assert!(errs(&bad).contains("not deterministic"), "{}", errs(&bad));
}

#[test]
fn undeclared_keyword() {
    let bad = OK.replace("keyword true false if then else Bool;", "keyword true false if then Bool;");
    assert!(errs(&bad).contains("else"));
}

#[test]
fn missing_typing_rule() {
    let bad = OK.replace("rule T-False   : infer G |- false : Bool;", "");
    assert!(errs(&bad).contains("exactly one typing rule"));
}

#[test]
fn undeclared_hook() {
    let bad = OK.replace("hook join(T2 : Type, T3 : Type) : Optional[Type] default equal;", "");
    assert!(errs(&bad).contains("undeclared hook"));
}
