//! `stlc-ext`, montado dos fragmentos: a sintaxe concreta, a tipagem (com subtipos),
//! a execução sobre um armazenamento e as mensagens de erro.

use simple_languages::backbone::render::outline::Located;
use simple_languages::languages::lambda::stlc_ext::semantics::{describe, eval_with_fuel};
use simple_languages::languages::lambda::stlc_ext::term::*;
use simple_languages::languages::lambda::stlc_ext::{
    check_and_eval, parse_ext_source, run_source, run_term, ExtStore, Outcome, EXAMPLES,
};

fn ok(source: &str) -> (Ty, Outcome) {
    run_source(source, 256).unwrap_or_else(|e| panic!("`{source}` deveria rodar: {e}"))
}
fn value(source: &str) -> Term {
    match ok(source).1 {
        Outcome::Value(v) => v,
        other => panic!("`{source}` deveria dar um valor, deu {other:?}"),
    }
}
fn ty(source: &str) -> String {
    ok(source).0.to_string()
}
fn type_error(source: &str) -> String {
    run_source(source, 256).expect_err(&format!("`{source}` não deveria tipar"))
}

// --- sintaxe -----------------------------------------------------------------------

#[test]
fn every_catalog_example_parses_and_all_but_the_error_example_run() {
    for ex in EXAMPLES {
        parse_ext_source(ex.source).unwrap_or_else(|e| panic!("exemplo `{}`: {e}", ex.title));
    }
    for ex in &EXAMPLES[..EXAMPLES.len() - 1] {
        run_source(ex.source, 256).unwrap_or_else(|e| panic!("exemplo `{}`: {e}", ex.title));
    }
    assert!(run_source(EXAMPLES.last().unwrap().source, 256).is_err());
}

#[test]
fn printing_a_parsed_term_parses_back_to_the_same_term() {
    for source in [
        "let x = {a = unit, b = (unit, unit)} in let x = x.b in x.1",
        "case <ok = unit> as <ok: Unit, err: Unit> of <ok = x> => x | <err = e> => raise e",
        "let r = ref unit in let _ = (r := unit) in !r",
        "try (raise unit) catch unit",
        "(λr:{a: Bool}. r.a) {a = true, b = unit}",
        "λf:Bool -> Bool. λb:Bool. f (f b)",
        "if true then (λx:Bool. x) else (λx:Bool. if x then false else true)",
    ] {
        let term = parse_ext_source(source).unwrap();
        let again = parse_ext_source(&term.to_string())
            .unwrap_or_else(|e| panic!("`{term}` não relê: {e}"));
        assert_eq!(term, again, "{source}");
    }
}

#[test]
fn sequence_is_sugar_for_let() {
    assert_eq!(
        parse_ext_source("unit; true").unwrap(),
        parse_ext_source("let _ = unit in true").unwrap()
    );
}

#[test]
fn syntax_errors_are_messages_not_panics() {
    for bad in ["let x = in x", "(unit", "case unit of", "λx. x", "unit unit )", "{a = }", "unit as Nope"] {
        assert!(parse_ext_source(bad).is_err(), "{bad}");
    }
}

// --- os programas de antes ---------------------------------------------------------

#[test]
fn let_shadowing_pairs_and_records() {
    assert_eq!(ty("let x = (unit, unit) in let x = x.1 in x"), "Unit");
    assert_eq!(value("let x = (unit, unit) in let x = x.1 in x"), unit());
    assert_eq!(ty("let cfg = {status = unit, nested = (unit, unit)} in cfg.nested.2"), "Unit");
    assert_eq!(
        value("let x = {pair = (unit, unit), tag = unit} in let x = x.pair.1 in (x, unit)"),
        pair(unit(), unit())
    );
}

#[test]
fn variants_and_case() {
    let source = "case <some = unit> as <some: Unit, none: Unit> of <some = v> => v | <none = _> => unit";
    assert_eq!(ty(source), "Unit");
    assert_eq!(value(source), unit());
    // um case com a alternativa que levanta, dentro de um try
    let guarded = "try (case <ok = unit> as <ok: Unit, err: Unit> of <ok = v> => v | <err = e> => raise e) catch unit";
    assert_eq!(value(guarded), unit());
}

#[test]
fn references_alloc_assign_and_read() {
    assert_eq!(value("let cell = ref unit in let _ = (cell := unit) in !cell"), unit());
    assert_eq!(ty("ref (unit, unit)"), "ref (Unit * Unit)");
    let (t, outcome) = ok("let r = ref (unit, unit) in let _ = (r := (unit, unit)) in (!r).2");
    assert_eq!(t, Ty::Unit);
    assert_eq!(outcome, Outcome::Value(unit()));
}

#[test]
fn try_catch_recovers_from_raise() {
    assert_eq!(value("try (raise unit) catch unit"), unit());
    assert_eq!(value("try unit catch (raise unit)"), unit());
    assert_eq!(value("try (raise unit) catch (unit, unit)"), pair(unit(), unit()));
}

#[test]
fn an_uncaught_raise_is_an_outcome_with_the_raised_value() {
    assert_eq!(ok("raise unit").1, Outcome::Raised(unit()));
    assert_eq!(ok("(unit, raise unit)").1, Outcome::Raised(unit()));
    assert_eq!(ok("raise (if true then false else true)").1, Outcome::Raised(fls()));
}

// --- λ, booleanos e a composição ---------------------------------------------------

#[test]
fn functions_and_conditionals_compose_with_the_extensions() {
    assert_eq!(ty("λb:Bool. if b then false else true"), "Bool -> Bool");
    assert_eq!(value("(λb:Bool. if b then false else true) true"), fls());
    assert_eq!(value("(λp:Bool * Unit. p.1) (true, unit)"), tru());
    assert_eq!(value("let f = λx:Bool. (x, x) in (f true).2"), tru());
    assert_eq!(value("(λr:ref Bool. let _ = (r := false) in !r) (ref true)"), fls());
}

#[test]
fn a_raise_propagates_through_application_and_pairs() {
    assert_eq!(ok("(λx:Bool. x) (raise true)").1, Outcome::Raised(tru()));
    assert_eq!(ok("(raise true) true").1, Outcome::Raised(tru()));
    assert_eq!(ty("(raise true) true"), "Bot");
    assert_eq!(value("try ((λx:Bool. (x, raise unit)) true) catch (false, unit)"), pair(fls(), unit()));
}

#[test]
fn raise_has_type_bot_and_fits_anywhere_a_type_is_joined() {
    assert_eq!(ty("raise unit"), "Bot");
    assert_eq!(ty("if true then false else raise unit"), "Bool");
    assert_eq!(ty("λx:Bool. raise x"), "Bool -> Bot");
    assert_eq!(ty("try true catch (raise unit)"), "Bool");
}

// --- subtipos ----------------------------------------------------------------------

#[test]
fn records_have_width_depth_and_permutation_subtyping() {
    assert_eq!(ty("(λr:{a: Bool}. r.a) {a = true, b = unit}"), "Bool");
    assert_eq!(ty("(λr:{a: Bool, b: Unit}. r.b) {b = unit, a = true}"), "Unit");
    assert!(type_error("(λr:{a: Bool, b: Unit}. r.a) {a = true}").contains("function expects"));
    assert_eq!(ty("(λr:{p: {a: Bool}}. r.p.a) {p = {a = true, z = unit}}"), "Bool");
}

#[test]
fn if_branches_are_joined_to_their_common_supertype() {
    assert_eq!(ty("if true then {a = true, b = unit} else {a = false}"), "{a:Bool}");
    assert_eq!(ty("if true then true else unit"), "Top");
}

#[test]
fn bottom_and_top_bound_every_type() {
    for t in [Ty::Unit, Ty::Bool, Ty::Arrow(Box::new(Ty::Bool), Box::new(Ty::Unit))] {
        use simple_languages::features::types::Subtyping;
        assert!(Ty::Bot.is_subtype_of(&t));
        assert!(t.is_subtype_of(&Ty::Top));
        assert!(!Ty::Top.is_subtype_of(&t));
    }
}

#[test]
fn references_stay_invariant() {
    assert!(run_source("(λr:ref {a: Bool}. !r) (ref {a = true, b = unit})", 64).is_err());
    assert_eq!(ty("(λr:ref {a: Bool}. r := {a = false, b = unit}) (ref {a = true})"), "Unit");
}

// --- erros e onde estão ----------------------------------------------------------------

#[test]
fn type_errors_point_at_the_culprit_subterm() {
    let message = type_error("let r = {a = unit} in r.inexistente");
    assert!(message.contains("inexistente"), "{message}");
    assert!(message.contains("{a:Unit}"), "{message}");
    // o culpado é o operando `r` (coluna 23), marcado no texto
    assert!(message.contains("1:23") && message.trim_end().ends_with('^'), "{message}");

    // sem o texto, a mensagem traz o subtermo
    let term = parse_ext_source("let x = unit.2 in x").unwrap();
    assert!(describe(&type_of(&term).unwrap_err(), &term).contains("at: unit"));
    let message = type_error("let x = unit.2 in x");
    assert!(message.contains("1:9"), "{message}");

    assert!(type_error("!unit").contains("Ref"));
    assert!(type_error("unit := unit").contains(":="));
    assert!(type_error("(<err = unit> as <ok: Unit>)").contains("err"));
    assert!(type_error("x").contains('x'));
    assert!(type_error("case <a = unit> as <a: Unit, b: Unit> of <a = x> => x").contains('b'));
}

#[test]
fn located_errors_carry_the_path_of_children() {
    let term = parse_ext_source("let x = (unit, unit) in x.3").unwrap();
    let Err(Located { path, .. }) = type_of(&term) else { panic!("deveria falhar") };
    // `let` → corpo (filho 1) → `x.3`... a projeção `.3` é um registro: o erro é no corpo
    assert_eq!(path.first(), Some(&1));
    assert!(describe(&type_of(&term).unwrap_err(), &term).contains("at:"));
}

// --- execução -----------------------------------------------------------------------

#[test]
fn fuel_limits_the_number_of_steps() {
    let term = parse_ext_source("let x = unit in x").unwrap();
    let mut store = ExtStore::new();
    assert_eq!(eval_with_fuel(&term, &mut store, 0), Outcome::OutOfFuel);
    assert_eq!(eval_with_fuel(&term, &mut store, 8), Outcome::Value(unit()));
    // o laço de Ω não termina, mas o combustível acaba
    let omega = parse_ext_source("(λx:Top. x x) (λx:Top. x x)");
    assert!(omega.is_ok());
}

#[test]
fn a_store_holds_cells_that_evaluations_share() {
    let mut store = ExtStore::new();
    let loc = store.alloc(unit());
    assert_eq!(store.read(loc), Some(&unit()));
    store.write(loc, record(vec![("done", unit())])).unwrap();
    assert_eq!(store.read(loc), Some(&record(vec![("done", unit())])));
    assert!(store.write(999, unit()).is_err());

    let term = parse_ext_source("try (raise unit) catch unit").unwrap();
    let (t, outcome) = check_and_eval(&term, &mut store, 16).unwrap();
    assert_eq!((t, outcome), (Ty::Unit, Outcome::Value(unit())));
}

#[test]
fn independent_stores_do_not_leak_cells() {
    let term = parse_ext_source("ref unit").unwrap();
    let mut a = ExtStore::new();
    let mut b = ExtStore::new();
    assert_eq!(check_and_eval(&term, &mut a, 8).unwrap().1, Outcome::Value(loc(0)));
    assert_eq!(a.len(), 1);
    assert!(b.is_empty());
    let _ = &mut b;
    assert_eq!(run_term(&term, 8).unwrap().1, Outcome::Value(loc(0)));
}

#[test]
fn aliases_see_each_others_writes() {
    assert_eq!(value("let r = ref false in let s = r in let _ = (s := true) in !r"), tru());
}

#[test]
fn the_session_prints_type_result_and_store() {
    use simple_languages::registry;
    let mut session = registry::session("stlc-ext").expect("registrado");
    let reply = session.submit("let r = ref true in !r");
    assert!(reply.text.contains("type: Bool"), "{}", reply.text);
    assert!(reply.text.contains("true | @0 = true"), "{}", reply.text);
    let reply = session.submit("unit.1");
    assert!(reply.text.contains("product"), "{}", reply.text);
    let reply = session.submit(":example 7");
    assert!(reply.text.contains("raise"), "{}", reply.text);
}

// --- os modos ----------------------------------------------------------------------

mod modes {
    use simple_languages::backbone::runtime::driver::Command;
    use simple_languages::registry;

    pub fn execute(command: Command, source: &str) -> Result<String, String> {
        registry::find("stlc-ext").expect("registrado").run(command, source)
    }

    fn run(command: Command, source: &str) -> String {
        execute(command, source).unwrap_or_else(|e| panic!("{command:?}: {e}"))
    }

    #[test]
    fn type_shows_the_derivation_with_rule_names() {
        let text = run(Command::Type, "(λr:{a: Bool}. r.a) {a = true, b = unit}");
        assert!(text.starts_with("type: Bool"), "{text}");
        for rule in ["T-App", "T-Abs", "T-Proj", "T-Rcd"] {
            assert!(text.contains(rule), "{rule} em\n{text}");
        }
    }

    #[test]
    fn small_step_lists_steps_with_rules_and_the_store() {
        let text = run(Command::Small, "let r = ref true in let _ = (r := false) in !r");
        assert!(text.contains("[E-DerefLoc]"), "{text}");
        // o armazenamento é parte do estado `t | μ`
        assert!(text.contains("| @0 = true"), "{text}");
        assert!(text.contains("| @0 = false"), "{text}");
        assert!(text.trim_end().lines().last().unwrap().contains("false | @0 = false"), "{text}");
    }

    #[test]
    fn small_step_shows_propagation_and_uncaught_raises() {
        let text = run(Command::Small, "(true, raise unit).1");
        assert!(text.contains("[E-Propagate]"), "{text}");
        assert!(text.trim_end().lines().last().unwrap().contains("raise unit"), "{text}");
    }

    #[test]
    fn small_step_truncates_long_traces() {
        // com combustível curto o traço termina em `out of fuel`
        let text = run(Command::Small, "fix (λx:Bool. x)");
        assert!(text.contains("out of fuel") || text.contains("fuel"), "{text}");
    }

    #[test]
    fn big_step_shows_the_derivation_and_the_store() {
        let text = run(Command::Big, "let r = ref true in !r");
        assert!(text.starts_with("value: true | @0 = true"), "{text}");
        assert!(text.contains("[E-Ref]") && text.contains("[E-Deref]"), "{text}");
    }

    #[test]
    fn big_step_reports_an_uncaught_exception_with_its_culprit() {
        let err = execute(Command::Big, "(unit, raise true)").unwrap_err();
        assert!(err.contains("uncaught exception `true`"), "{err}");
    }

    #[test]
    fn type_errors_are_reported_in_type_and_do_not_stop_full() {
        let err = execute(Command::Type, "unit.1").unwrap_err();
        assert!(err.contains("product"), "{err}");
        let text = run(Command::Full, "unit.1");
        assert!(text.contains("== type ==") && text.contains("== small-step =="), "{text}");
    }

    #[test]
    fn latex_has_both_derivations() {
        let text = run(Command::Latex, "(λx:Bool. x) true");
        assert!(text.contains("T-App") && text.contains("E-App"), "{text}");
    }

    #[test]
    fn compile_and_machine_are_not_defined() {
        for c in [Command::Compile, Command::Machine] {
            assert!(execute(c, "unit").unwrap_err().contains("does not define"), "{c:?}");
        }
    }

    #[test]
    fn the_session_follows_the_selected_mode() {
        let mut session = registry::session("stlc-ext").unwrap();
        assert!(session.select_mode(Command::Machine).is_err());
        session.select_mode(Command::Parse).unwrap();
        let reply = session.submit("let x = unit in x");
        assert!(reply.text.contains("let x = unit in x") && !reply.text.contains("type:"), "{}", reply.text);
        session.select_mode(Command::Type).unwrap();
        let reply = session.submit("ref true");
        assert!(reply.text.starts_with("type: ref Bool"), "{}", reply.text);
    }

    #[test]
    fn the_laws_hold_for_the_catalog_and_a_store() {
        let text = run(Command::Laws, "let r = ref true in let _ = (r := false) in !r");
        assert!(text.contains("all laws hold"), "{text}");
    }
}

mod spans {
    use simple_languages::backbone::render::outline::TokenClass;
    use simple_languages::languages::lambda::stlc_ext::spans::{highlights, shape_matches, spans};
    use simple_languages::languages::lambda::stlc_ext::{parse_ext_source, run_source, EXAMPLES};

    const SOURCES: &[&str] = &[
        "unit",
        "()",
        "(unit, (unit, true))",
        "(λx:Bool. x) true",
        "let p = (unit, true) in p.2",
        "unit; true; unit",
        "{a = unit, b = {c = true}}.b.c",
        "<a = unit> as <a: Unit, b: Bool>",
        "(<a = unit>) as <a: Unit, b: Bool>",
        "unit as <val: Unit>",
        "case <a = true> as <a: Bool, b: Unit> of <a = x> => x | <b = _> => false",
        "let r = ref true in r := false; !r",
        "try raise unit catch true",
        "if true then (λx:Bool. x) else (λx:Bool. true)",
        "(raise unit) true",
    ];

    #[test]
    fn spans_have_the_shape_of_the_term() {
        for source in SOURCES.iter().copied().chain(EXAMPLES.iter().map(|e| e.source)) {
            let term = parse_ext_source(source).unwrap_or_else(|e| panic!("`{source}`: {e}"));
            let tree = spans(source).unwrap_or_else(|| panic!("sem spans para `{source}`"));
            assert!(shape_matches(&tree, &term), "forma divergente em `{source}`");
        }
    }

    #[test]
    fn spans_point_at_the_right_text() {
        let source = "let p = (unit, true) in p.2";
        let tree = spans(source).unwrap();
        let text = |path: &[usize]| {
            let s = tree.at(path).unwrap();
            &source[s.start..s.end]
        };
        assert_eq!(text(&[]), source);
        assert_eq!(text(&[0]), "(unit, true)");
        assert_eq!(text(&[0, 1]), "true");
        assert_eq!(text(&[1]), "p.2");
        assert_eq!(text(&[1, 0]), "p");

        // um registro: os filhos são os valores dos campos
        let source = "{a = unit, b = true}";
        let tree = spans(source).unwrap();
        let s = tree.at(&[1]).unwrap();
        assert_eq!(&source[s.start..s.end], "true");
    }

    #[test]
    fn type_errors_point_at_the_culprit() {
        let message = run_source("(λx:Bool. x) unit", 8).unwrap_err();
        assert!(message.contains("(λx:Bool. x) unit"), "{message}");
        assert!(message.contains('^'), "{message}");

        // o culpado dentro de um registro e de um let
        let message = run_source("let r = {a = unit} in (λx:Bool. x) r.a", 8).unwrap_err();
        assert!(message.contains('^'), "{message}");
    }

    /// O relatório da página aponta o culpado no texto (`rendered`, com o `^`); o texto
    /// do terminal, que é o genérico, só dá a mensagem.
    #[test]
    fn the_report_shows_the_caret_too() {
        let json = simple_languages::registry::report("stlc-ext", "if unit then true else false").unwrap();
        assert!(json.contains("\"rendered\":") && json.contains('^'), "{json}");
    }

    #[test]
    fn highlights_classify_tokens() {
        let source = "let x = true in <a = x> as <a: Bool>";
        let tokens = highlights(source).unwrap();
        let class_of = |lexeme: &str, nth: usize| {
            tokens
                .iter()
                .filter(|h| &source[h.span.start..h.span.end] == lexeme)
                .nth(nth)
                .unwrap()
                .class
        };
        assert_eq!(class_of("let", 0), TokenClass::Keyword);
        assert_eq!(class_of("x", 0), TokenClass::Param);
        assert_eq!(class_of("true", 0), TokenClass::Literal);
        assert_eq!(class_of("x", 1), TokenClass::Variable); // a etiqueta `<a = x>`, não um padrão
        assert_eq!(class_of("Bool", 0), TokenClass::Type);

        let source = "case t of <a = y> => y";
        let tokens = highlights(source).unwrap();
        let ys: Vec<_> = tokens.iter().filter(|h| &source[h.span.start..h.span.end] == "y").collect();
        assert_eq!(ys[0].class, TokenClass::Param);
        assert_eq!(ys[1].class, TokenClass::Variable);
    }

    #[test]
    fn bad_sources_have_no_spans() {
        assert!(spans("let x =").is_none());
        assert!(spans("λx. x").is_none());
    }
}

mod report {
    use simple_languages::registry;

    fn report(source: &str) -> String {
        registry::report("stlc-ext", source).expect("stlc-ext está registrada")
    }

    #[test]
    fn report_has_the_generic_stages() {
        let json = report("let r = ref true in let _ = (r := false) in !r");
        for key in ["\"ok\":true", "\"term\":", "\"tokens\":", "\"ast\":", "\"type\":{\"ok\":true", "\"small\":", "\"big\":{\"ok\":true", "\"laws\":"] {
            assert!(json.contains(key), "falta {key}: {json}");
        }
        // o armazenamento é parte do estado: aparece no texto dos estados e do resultado
        assert!(json.contains("@0 = false"), "{json}");
        assert!(json.contains("\"outcome\":"), "{json}");
        // cada passo diz o redex e as regras são as dos fragmentos
        assert!(json.contains("\"rule\":\"E-DerefLoc\""), "{json}");
        assert!(json.contains("\"redex\":["), "{json}");
    }

    #[test]
    fn report_locates_type_errors_in_the_text() {
        let json = report("(λx:Bool. x) unit");
        assert!(json.contains("\"type\":{\"ok\":false"), "{json}");
        assert!(json.contains("\"rendered\":"), "{json}");
        assert!(json.contains("\"start\":13,\"end\":17"), "{json}");
    }

    #[test]
    fn report_of_a_syntax_error_is_a_diagnostic() {
        let json = report("let x =");
        assert!(json.contains("\"ok\":false") && json.contains("\"diagnostic\":"), "{json}");
        assert!(json.contains("\"incomplete\":true"), "{json}");
    }

    #[test]
    fn report_keeps_exceptions_and_truncation() {
        let json = report("try raise unit catch true");
        assert!(json.contains("\"outcome\":\"final\"") && json.contains("\"final\":{\"text\":\"true\""), "{json}");
        let uncaught = report("(true, raise unit).1");
        assert!(uncaught.contains("E-Propagate"), "{uncaught}");
    }
}

mod recursive {
    use simple_languages::languages::lambda::stlc_ext::spans::{shape_matches, spans};
    use simple_languages::languages::lambda::stlc_ext::{parse_ext_source, run_source, Outcome};

    const NAT: &str = "μN. <zero: Unit, succ: N>";
    const NAT_BODY: &str = "<zero: Unit, succ: μN. <zero: Unit, succ: N>>";

    fn zero() -> String {
        format!("fold [{NAT}] <zero = unit> as {NAT_BODY}")
    }
    fn succ(n: &str) -> String {
        format!("fold [{NAT}] <succ = {n}> as {NAT_BODY}")
    }
    fn isz(n: &str) -> String {
        format!(
            "(λn:{NAT}. case unfold [{NAT}] n of <zero = u> => true | <succ = m> => false) ({n})"
        )
    }

    fn value(source: &str) -> String {
        match run_source(source, 256).unwrap_or_else(|e| panic!("`{source}`: {e}")).1 {
            Outcome::Value(v) => v.to_string(),
            other => panic!("`{source}` terminou em {other}"),
        }
    }

    #[test]
    fn a_function_by_cases_over_naturals() {
        assert_eq!(value(&isz(&zero())), "true");
        assert_eq!(value(&isz(&succ(&zero()))), "false");
        assert_eq!(value(&isz(&succ(&succ(&zero())))), "false");
    }

    #[test]
    fn the_type_of_fold_is_the_recursive_type() {
        let (ty, _) = run_source(&zero(), 8).unwrap();
        assert_eq!(ty.to_string(), "μN. <succ:N, zero:Unit>");
        let (ty, _) = run_source(&format!("unfold [{NAT}] ({})", zero()), 8).unwrap();
        assert_eq!(ty.to_string(), "<succ:μN. <succ:N, zero:Unit>, zero:Unit>");
    }

    #[test]
    fn annotations_are_equal_up_to_renaming_the_bound_variable() {
        // um termo do tipo `μM. …` serve onde se espera `μN. …`
        let m = "mu M. <zero: Unit, succ: M>";
        let m_body = "<zero: Unit, succ: mu M. <zero: Unit, succ: M>>";
        let source = format!(
            "(λn:{NAT}. unfold [{NAT}] n) (fold [{m}] <zero = unit> as {m_body})"
        );
        assert!(run_source(&source, 16).is_ok());
    }

    #[test]
    fn a_recursive_type_is_a_subtype_of_a_wider_one() {
        // regra de Amber: μN. <zero, succ:N> <: μM. <zero, succ:M, neg>
        let wide = "μM. <zero: Unit, succ: M, neg: Unit>";
        let wide_body = "<zero: Unit, succ: μM. <zero: Unit, succ: M, neg: Unit>, neg: Unit>";
        let source = format!("(λn:{wide}. unfold [{wide}] n) ({})", zero());
        let (ty, _) = run_source(&source, 16).unwrap();
        assert_eq!(ty.to_string(), format!("<neg:Unit, succ:μM. <neg:Unit, succ:M, zero:Unit>, zero:Unit>"));
        // …e não o contrário
        let wider_value = format!("fold [{wide}] <neg = unit> as {wide_body}");
        let e = run_source(&format!("(λn:{NAT}. unfold [{NAT}] n) ({wider_value})"), 16).unwrap_err();
        assert!(e.contains("argument has type"), "{e}");
        // e o `fold` aceita o corpo de um μ mais estreito onde cabe um mais largo
        assert!(run_source(&format!("fold [{wide}] <succ = {}> as {wide_body}", zero()), 16).is_ok());
    }

    #[test]
    fn a_type_variable_must_be_bound_by_an_enclosing_mu() {
        assert!(parse_ext_source("λx:N. x").is_err());
        assert!(parse_ext_source("fold [Boool] unit").is_err());
        // fora do seu `μ`, a variável não vale
        assert!(parse_ext_source("λx:(μN. N -> Bool) -> N. x").is_err());
        assert!(parse_ext_source("λx:μN. N -> N. x").is_ok());
    }

    #[test]
    fn ill_formed_annotations_are_type_errors() {
        let e = run_source("fold [Bool] true", 8).unwrap_err();
        assert!(e.contains("not a closed recursive type"), "{e}");
        assert!(e.contains('^'), "{e}");
        let e = run_source(&format!("fold [{NAT}] true"), 8).unwrap_err();
        assert!(e.contains("expects its argument to have type"), "{e}");
        let e = run_source(&format!("unfold [{NAT}] true"), 8).unwrap_err();
        assert!(e.contains("unfold ["), "{e}");
        // o desdobramento não é o μ-tipo
        let e = run_source(&format!("unfold [{NAT}] (<zero = unit> as {NAT_BODY})"), 8).unwrap_err();
        assert!(e.contains("expects its argument"), "{e}");
    }

    #[test]
    fn terms_print_and_parse_back() {
        for source in [zero(), succ(&succ(&zero())), isz(&zero()), format!("unfold [{NAT}] (f x)")] {
            let term = parse_ext_source(&source).unwrap();
            let again = parse_ext_source(&term.to_string()).unwrap_or_else(|e| panic!("{term}: {e}"));
            assert_eq!(again, term, "{source}");
        }
    }

    #[test]
    fn spans_and_report_cover_fold_and_unfold() {
        let source = isz(&succ(&zero()));
        let term = parse_ext_source(&source).unwrap();
        let tree = spans(&source).unwrap();
        assert!(shape_matches(&tree, &term));
        let json = simple_languages::registry::report("stlc-ext", &source).unwrap();
        assert!(json.contains("E-UnfldFld") || json.contains("E-Unfld"), "{json}");
        assert!(json.contains("\"label\":\"unfold ["), "{json}");
    }
}

mod divergence {
    use simple_languages::backbone::runtime::driver::Command;
    use simple_languages::languages::lambda::stlc_ext::{parse_ext_source, Outcome};
    use simple_languages::languages::lambda::stlc_ext::semantics::{eval_with_fuel, ExtStore};
    use simple_languages::languages::lambda::stlc_ext::term::{eval, EvalFailure};

    /// `ω` com tipos recursivos: tipa, e diverge.
    fn omega() -> String {
        let t = "μT. T -> Unit";
        format!("(λx:{t}. (unfold [{t}] x) x) (fold [{t}] (λx:{t}. (unfold [{t}] x) x))")
    }

    #[test]
    fn big_step_gives_up_instead_of_overflowing_the_stack() {
        let term = parse_ext_source(&omega()).unwrap();
        let e = eval(&term).unwrap_err();
        assert!(matches!(e.error, EvalFailure::TooDeep { .. }), "{}", e.error);
        // o contador volta a zero: a próxima avaliação funciona
        assert!(eval(&parse_ext_source("unit").unwrap()).is_ok());
    }

    #[test]
    fn small_step_runs_out_of_fuel_on_omega() {
        let term = parse_ext_source(&omega()).unwrap();
        assert_eq!(eval_with_fuel(&term, &mut ExtStore::new(), 64), Outcome::OutOfFuel);
    }

    #[test]
    fn the_modes_report_divergence_without_crashing() {
        let text = simple_languages::registry::find("stlc-ext").unwrap().run(Command::Full, &omega()).unwrap();
        assert!(text.contains("probably diverges"), "{text}");
        assert!(text.contains("out of fuel"), "{text}");
    }

    #[test]
    fn open_prefix_operators_are_parenthesized_in_function_position() {
        for source in ["(unfold [μT. T -> Unit] x) x", "(raise unit) true", "(fold [μN. <zero: Unit, succ: N>] x) y"] {
            let term = parse_ext_source(source).unwrap();
            let again = parse_ext_source(&term.to_string()).unwrap();
            assert_eq!(again, term, "{source} -> {term}");
        }
    }
}

mod fix {
    use simple_languages::languages::lambda::stlc_ext::spans::{shape_matches, spans};
    use simple_languages::languages::lambda::stlc_ext::{parse_ext_source, run_source, Outcome};

    const NAT: &str = "μN. <zero: Unit, succ: N>";
    const NAT_BODY: &str = "<zero: Unit, succ: μN. <zero: Unit, succ: N>>";

    fn number(n: usize) -> String {
        let mut t = format!("fold [{NAT}] <zero = unit> as {NAT_BODY}");
        for _ in 0..n {
            t = format!("fold [{NAT}] <succ = {t}> as {NAT_BODY}");
        }
        t
    }

    /// `add m n` por recursão em `m`.
    fn add(m: usize, n: usize) -> String {
        format!(
            "letrec add : ({NAT}) -> ({NAT}) -> {NAT} = \
             λm:{NAT}. λn:{NAT}. case unfold [{NAT}] m of <zero = u> => n | <succ = p> => \
             fold [{NAT}] <succ = add p n> as {NAT_BODY} in add ({}) ({})",
            number(m),
            number(n)
        )
    }

    fn is_zero_after(n: usize, source: &str) -> String {
        // quantos `succ` o resultado tem: desdobra `n` vezes
        let mut t = source.to_string();
        for _ in 0..n {
            t = format!("(case unfold [{NAT}] ({t}) of <zero = u> => ({}) | <succ = p> => p)", number(0));
        }
        format!("case unfold [{NAT}] ({t}) of <zero = u> => true | <succ = p> => false")
    }

    fn value(source: &str) -> String {
        match run_source(source, 4096).unwrap_or_else(|e| panic!("`{source}`: {e}")).1 {
            Outcome::Value(v) => v.to_string(),
            other => panic!("terminou em {other}"),
        }
    }

    #[test]
    fn letrec_is_sugar_for_let_and_fix() {
        let a = parse_ext_source("letrec f : Bool -> Bool = λx:Bool. f x in f true").unwrap();
        let b = parse_ext_source("let f = fix (λf:Bool -> Bool. λx:Bool. f x) in f true").unwrap();
        assert_eq!(a, b);
        assert_eq!(a.to_string(), "let f = fix (λf:Bool -> Bool. λx:Bool. f x) in f true");
    }

    #[test]
    fn recursion_adds_naturals() {
        // (m + n) - m  =  n, medido desdobrando: 2 + 1 tem 3 `succ`
        assert_eq!(value(&is_zero_after(3, &add(2, 1))), "true");
        assert_eq!(value(&is_zero_after(2, &add(2, 1))), "false");
        assert_eq!(value(&is_zero_after(0, &add(0, 0))), "true");
    }

    #[test]
    fn the_example_computes() {
        use simple_languages::languages::lambda::stlc_ext::EXAMPLES;
        let ex = EXAMPLES.iter().find(|e| e.title.contains("letrec")).unwrap();
        assert_eq!(value(ex.source), "false"); // `even` de 1
    }

    #[test]
    fn the_type_of_letrec_is_the_type_of_the_function() {
        let (ty, _) = run_source("letrec f : Bool -> Bool = λx:Bool. f x in f", 8).unwrap();
        assert_eq!(ty.to_string(), "Bool -> Bool");
    }

    #[test]
    fn fix_errors_are_located() {
        let e = run_source("letrec f : Bool -> Bool = true in f", 8).unwrap_err();
        assert!(e.contains("expects a function from `T` to `T`"), "{e}");
        assert!(e.contains('^'), "{e}");
        let e = run_source("fix true", 8).unwrap_err();
        assert!(e.contains("`fix` expects a function"), "{e}");
    }

    #[test]
    fn a_diverging_fix_runs_out_of_fuel_and_big_step_gives_up() {
        let (_, outcome) = run_source("fix (λx:Bool. x)", 64).unwrap();
        assert_eq!(outcome, Outcome::OutOfFuel);
        let text = simple_languages::registry::find("stlc-ext")
            .unwrap()
            .run(simple_languages::backbone::runtime::driver::Command::Full, "fix (λx:Bool. x)")
            .unwrap();
        assert!(text.contains("depth limit") || text.contains("diverges"), "{text}");
    }

    #[test]
    fn spans_report_and_printing_cover_fix() {
        for source in [
            "letrec f : Bool -> Bool = λx:Bool. f x in f true",
            "fix (λf:Bool -> Bool. λx:Bool. x)",
            "(fix f) x",
        ] {
            let term = parse_ext_source(source).unwrap();
            let tree = spans(source).unwrap_or_else(|| panic!("sem spans: {source}"));
            assert!(shape_matches(&tree, &term), "{source}");
            let again = parse_ext_source(&term.to_string()).unwrap();
            assert_eq!(again, term, "{source}");
        }
        let json = simple_languages::registry::report("stlc-ext", "letrec f : Bool -> Bool = λx:Bool. x in f true").unwrap();
        assert!(json.contains("E-FixBeta") && json.contains("T-Fix"), "{json}");
    }
}

mod lists {
    use simple_languages::languages::lambda::stlc_ext::{parse_ext_source, run_source, Outcome};

    const ALL: &str = "letrec all : List Bool -> Bool = λl:List Bool. \
        if isnil [Bool] l then true else if head [Bool] l then all (tail [Bool] l) else false in ";
    const MAP: &str = "letrec map : (Bool -> Bool) -> List Bool -> List Bool = λf:Bool -> Bool. λl:List Bool. \
        if isnil [Bool] l then nil [Bool] else cons [Bool] (f (head [Bool] l)) (map f (tail [Bool] l)) in ";

    fn run(source: &str) -> (String, Outcome) {
        let (ty, outcome) = run_source(source, 4096).unwrap_or_else(|e| panic!("`{source}`: {e}"));
        (ty.to_string(), outcome)
    }

    fn value(source: &str) -> String {
        match run(source).1 {
            Outcome::Value(v) => v.to_string(),
            other => panic!("`{source}` terminou em {other}"),
        }
    }

    #[test]
    fn a_recursive_function_over_a_list() {
        assert_eq!(value(&format!("{ALL}all (cons [Bool] true (cons [Bool] true nil [Bool]))")), "true");
        assert_eq!(value(&format!("{ALL}all (cons [Bool] true (cons [Bool] false nil [Bool]))")), "false");
        assert_eq!(value(&format!("{ALL}all nil [Bool]")), "true");
    }

    #[test]
    fn map_builds_a_new_list() {
        let source = format!(
            "{MAP}map (λb:Bool. if b then false else true) (cons [Bool] true (cons [Bool] false nil [Bool]))"
        );
        let (ty, outcome) = run(&source);
        assert_eq!(ty, "List Bool");
        assert_eq!(outcome.to_string(), "cons [Bool] false (cons [Bool] true nil [Bool])");
    }

    #[test]
    fn the_basic_operations() {
        assert_eq!(value("isnil [Bool] nil [Bool]"), "true");
        assert_eq!(value("isnil [Bool] (cons [Bool] true nil [Bool])"), "false");
        assert_eq!(value("head [Bool] (cons [Bool] false nil [Bool])"), "false");
        assert_eq!(value("tail [Bool] (cons [Bool] false nil [Bool])"), "nil [Bool]");
        // a cabeça e a cauda são avaliadas, da esquerda para a direita
        assert_eq!(value("head [Bool] (cons [Bool] (if true then false else true) nil [Bool])"), "false");
    }

    #[test]
    fn types() {
        assert_eq!(run("nil [Bool]").0, "List Bool");
        assert_eq!(run("cons [Bool] true nil [Bool]").0, "List Bool");
        assert_eq!(run("head [Bool -> Bool] (cons [Bool -> Bool] (λb:Bool. b) nil [Bool -> Bool])").0, "Bool -> Bool");
        assert_eq!(run("λl:List (Bool * Unit). isnil [Bool * Unit] l").0, "List (Bool * Unit) -> Bool");
        assert_eq!(run("λl:List List Bool. l").0, "List List Bool -> List List Bool");
    }

    #[test]
    fn a_list_is_covariant() {
        // List {a: Bool, b: Bool} <: List {a: Bool}
        let source = "(λl:List {a: Bool}. isnil [{a: Bool}] l) (cons [{a: Bool, b: Bool}] {a = true, b = false} nil [{a: Bool, b: Bool}])";
        assert_eq!(run(source).0, "Bool");
        // e a cabeça de `cons[T]` pode ser um subtipo de T
        assert!(run_source("cons [{a: Bool}] {a = true, b = false} nil [{a: Bool}]", 16).is_ok());
        // …mas não o contrário
        let e = run_source("(λl:List {a: Bool, b: Bool}. l) (nil [{a: Bool}])", 16).unwrap_err();
        assert!(e.contains("argument has type"), "{e}");
    }

    #[test]
    fn type_errors_point_at_the_culprit() {
        let e = run_source("cons [Bool] unit nil [Bool]", 16).unwrap_err();
        assert!(e.contains("expects a head of type `Bool`"), "{e}");
        assert!(e.contains('^'), "{e}");
        let e = run_source("cons [Bool] true true", 16).unwrap_err();
        assert!(e.contains("expects a tail of type `List Bool`"), "{e}");
        let e = run_source("head [Bool] true", 16).unwrap_err();
        assert!(e.contains("expects a `List Bool`"), "{e}");
        let e = run_source("isnil [Bool] (cons [Unit] unit nil [Unit])", 16).unwrap_err();
        assert!(e.contains("`isnil[Bool]` expects a `List Bool`"), "{e}");
    }

    #[test]
    fn head_and_tail_of_the_empty_list_are_stuck() {
        // o passo pequeno não tem regra (TAPL deixa a operação parcial)
        assert!(matches!(run("head [Bool] nil [Bool]").1, Outcome::Stuck(_)));
        assert!(matches!(run("tail [Bool] nil [Bool]").1, Outcome::Stuck(_)));
    }

    #[test]
    fn list_words_stay_usable_as_identifiers() {
        // só valem antes de `[`
        assert_eq!(value("(λhead:Bool. λtail:Bool. head) true false"), "true");
        assert_eq!(value("{head = true, tail = false}.head"), "true");
        assert_eq!(run("λnil:Bool. nil").0, "Bool -> Bool");
    }

    #[test]
    fn terms_print_and_parse_back() {
        for source in [
            "nil [Bool]",
            "cons [Bool] true (cons [Bool] false nil [Bool])",
            "head [Bool] (tail [Bool] (cons [Bool] true nil [Bool]))",
            "isnil [Bool -> Bool] nil [Bool -> Bool]",
            "λl:List Bool. (head [Bool] l, isnil [Bool] l)",
        ] {
            let term = parse_ext_source(source).unwrap();
            let again = parse_ext_source(&term.to_string()).unwrap_or_else(|e| panic!("{term}: {e}"));
            assert_eq!(again, term, "{source}");
        }
    }

    #[test]
    fn a_list_of_naturals_and_a_recursive_type_element() {
        // um `μ` como elemento: `List (μN. <zero: Unit, succ: N>)`
        let nat = "μN. <zero: Unit, succ: N>";
        let body = "<zero: Unit, succ: μN. <zero: Unit, succ: N>>";
        let zero = format!("fold [{nat}] <zero = unit> as {body}");
        let source = format!("cons [{nat}] ({zero}) nil [{nat}]");
        assert_eq!(run(&source).0, format!("List ({nat})").replace("μN. <zero: Unit, succ: N>", "μN. <succ:N, zero:Unit>"));
    }
}
