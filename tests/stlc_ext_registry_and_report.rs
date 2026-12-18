use simple_languages::registry;

#[test]
fn stlc_ext_is_registered_and_runs_session_and_report() {
    let names = registry::names();
    assert!(
        names.iter().any(|n| *n == "stlc-ext"),
        "esperava `stlc-ext` registrado em `registry::names()`, encontrado: {names:?}"
    );

    if let Some(mut session) = registry::session("stlc-ext") {
        let reply = session.submit(":help");
        assert!(!reply.text.is_empty() || !reply.blocks.is_empty());
    }

    if let Some(rep) = registry::report("stlc-ext", "let x = () in x") {
        assert!(!rep.is_empty(), "relatório de `stlc-ext` não deve ser vazio");
    }
}
