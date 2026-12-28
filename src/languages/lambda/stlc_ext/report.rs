//! O relatório JSON de `stlc-ext` para a página web, no mesmo formato do
//! relatório genérico (`backbone::render::report`): `term`, `tokens`, `ast`,
//! `type`, `small`, `big` e `laws`, para a página não ter nada próprio desta
//! linguagem. O que o genérico não conhece é o armazenamento `μ`: cada estado
//! do passo pequeno leva `store` (o texto do armazenamento), e o fim da
//! avaliação o armazenamento final.

use crate::backbone::render::outline::{Outline, SpanTree};
use crate::backbone::render::report::{
    changed_range, derivation_json, diagnostic_json, focus_json, locate_error, math, outline_json,
    span_json, tokens_json, Json,
};
use crate::backbone::semantics::Rule;
use crate::backbone::syntax::binders::Syntax;
use crate::backbone::syntax::context::Context;
use crate::backbone::syntax::frontend::parse_source;
use crate::backbone::syntax::source::LineScanner;
use crate::backbone::ToLatex;
use crate::features::exceptions::{outline_exceptions, raised_value};
use crate::features::fix::outline_fix;
use crate::features::lambda::outline_lambda;
use crate::features::lets::outline_lets;
use crate::features::pairs::outline_pairs;
use crate::features::records::outline_records;
use crate::features::recursive::outline_recursive;
use crate::features::refs::outline_refs;
use crate::features::bools::outline_bools;
use crate::features::term::FamilyTerm;
use crate::features::variants::outline_variants;

use super::semantics::{ExtStore, Outcome};
use super::spans::{highlights, shape_matches, spans};
use super::syntax::{ExtLexer, ExtParser};
use super::term::*;

/// O rótulo de um nó (o que o fragmento imprime nele); os filhos vêm de
/// `Syntax::children`, a forma que os caminhos dos erros e dos redexes usam.
pub fn outline(term: &Term) -> Outline {
    let none = |_: &Term| Outline::leaf("");
    let label = match term {
        Term::Lam(n) => outline_lambda(n, &none).label,
        Term::Bool(n) => outline_bools(n, &none).label,
        Term::Let(n) => outline_lets(n, &none).label,
        Term::Pair(n) => outline_pairs(n, &none).label,
        Term::Rec(n) => outline_records(n, &none).label,
        Term::Var(n) => outline_variants(n, &none).label,
        Term::Ref(n) => outline_refs(n, &none).label,
        Term::Exc(n) => outline_exceptions(n, &none).label,
        Term::Mu(n) => outline_recursive(n, &none).label,
        Term::Fixp(n) => outline_fix(n, &none).label,
    };
    Outline::new(label, term.children().into_iter().map(outline).collect())
}

fn store_text(store: &ExtStore) -> String {
    let cells: Vec<String> = store.cells().iter().enumerate().map(|(i, v)| format!("@{i} = {v}")).collect();
    cells.join(", ")
}

/// `{text, latex}` do termo e, se o armazenamento não está vazio, `store`.
fn state(term: &Term, store: &ExtStore) -> Json {
    let mut fields = vec![
        ("text", Json::string(&term.to_string())),
        ("latex", Json::string(&term.to_latex())),
    ];
    if !store.is_empty() {
        fields.push(("store", Json::string(&store_text(store))));
    }
    Json::object(fields)
}

/// As posições de um termo impresso, se o parser com spans concorda com ele
/// (um termo com endereços `@0` não se relê, e fica sem posições).
fn spans_for(printed: &str, term: &Term) -> Option<SpanTree> {
    spans(printed).filter(|tree| shape_matches(tree, term))
}

fn path_array(path: &[usize]) -> Json {
    Json::array(path.iter().map(|&i| Json::number(i)))
}

fn type_json(term: &Term, source: &str, spans: Option<&SpanTree>) -> Json {
    match typ(&Context::empty(), term) {
        Ok(d) => Json::object([
            ("ok", Json::bool(true)),
            ("type", math(&d.conclusion.ty)),
            ("tree", derivation_json(&d)),
        ]),
        Err(e) => failure("type", &e.error.to_string(), Some(e.path), source, spans),
    }
}

fn failure(stage: &'static str, message: &str, path: Option<Vec<usize>>, source: &str, spans: Option<&SpanTree>) -> Json {
    let mut fields = vec![
        ("ok", Json::bool(false)),
        ("stage", Json::string(stage)),
        ("error", Json::string(message)),
    ];
    locate_error(&mut fields, message, path, source, spans);
    Json::object(fields)
}

fn big_json(term: &Term, source: &str, spans: Option<&SpanTree>) -> Json {
    let mut store = ExtStore::new();
    match eval_in(term, &mut store) {
        Ok(d) => {
            let mut fields = vec![
                ("ok", Json::bool(true)),
                ("value", math(&d.conclusion.value)),
                ("tree", derivation_json(&d)),
            ];
            if !store.is_empty() {
                fields.push(("store", Json::string(&store_text(&store))));
            }
            Json::object(fields)
        }
        Err(e) => failure("big-step", &e.error.to_string(), Some(e.path), source, spans),
    }
}

fn small_json(term: &Term, fuel: usize, max_steps: usize) -> Json {
    let mut store = ExtStore::new();
    let mut current = term.clone();
    let start = state(&current, &store);
    let start_text = current.to_string();
    let mut steps = Vec::new();
    let mut total = 0usize;
    let mut left = fuel;

    let outcome = loop {
        if current.is_value() {
            break Outcome::Value(current.clone());
        }
        if let Some(v) = raised_value(&current) {
            break Outcome::Raised(v.clone());
        }
        if left == 0 {
            break Outcome::OutOfFuel;
        }
        left -= 1;
        let from = current.clone();
        let from_store = store.clone();
        let Some((rule, next, path)) = step_in(&current, &mut store) else {
            break Outcome::Stuck(current.clone());
        };
        total += 1;
        if steps.len() < max_steps {
            let (from_text, to_text) = (from.to_string(), next.to_string());
            let from_spans = spans_for(&from_text, &from);
            let to_spans = spans_for(&to_text, &next);
            let mut fields = vec![
                ("rule", Json::string(rule.name())),
                ("rule_latex", Json::string(&rule.to_latex())),
                ("focus", focus_json(changed_range(&from_text, &to_text))),
                ("focus_after", focus_json(changed_range(&to_text, &from_text))),
                ("from", state(&from, &from_store)),
                ("to", state(&next, &store)),
                ("redex", path_array(&path)),
                ("ast", outline_json(&outline(&from), Some(&path), from_spans.as_ref())),
                (
                    "redex_span",
                    from_spans.as_ref().and_then(|t| t.at(&path)).map_or_else(Json::null, span_json),
                ),
                (
                    "result_span",
                    to_spans.as_ref().and_then(|t| t.at(&path)).map_or_else(Json::null, span_json),
                ),
            ];
            fields.push(("to_tokens", tokens_json(highlights(&to_text))));
            steps.push(Json::object(fields));
        }
        current = next;
    };

    Json::object([
        ("outcome", Json::string(&outcome.to_string())),
        ("total", Json::number(total)),
        ("truncated", Json::bool(steps.len() < total)),
        ("start", start),
        ("start_tokens", tokens_json(highlights(&start_text))),
        ("final", state(&current, &store)),
        ("steps", Json::array(steps)),
    ])
}

/// O relatório de `source`; `fuel` limita os passos e `max_steps` os mostrados.
pub fn report_json(source: &str, fuel: usize, max_steps: usize) -> String {
    let family = Json::object([
        ("id", Json::string("lambda")),
        ("title", Json::string("Simply Typed Lambda Calculus")),
        (
            "axes",
            Json::array(super::ext_language::StlcExt::axes().iter().map(|a| {
                Json::object([("axis", Json::string(a.axis)), ("value", Json::string(a.value))])
            })),
        ),
    ]);
    let mut fields: Vec<(&str, Json)> = vec![
        ("language", Json::string("stlc-ext")),
        ("family", family),
        ("source", Json::string(source)),
        (
            "capabilities",
            Json::object([
                ("typing", Json::bool(true)),
                ("small_step", Json::bool(true)),
                ("big_step", Json::bool(true)),
                ("compile", Json::bool(false)),
            ]),
        ),
    ];

    let term = match parse_source::<LineScanner, ExtLexer, ExtParser>(source) {
        Ok(term) => term,
        Err(error) => {
            fields.push(("ok", Json::bool(false)));
            fields.push(("diagnostic", diagnostic_json(source, &error)));
            return Json::object(fields).into_string();
        }
    };

    let tree = spans_for(source, &term);
    fields.push(("ok", Json::bool(true)));
    fields.push(("term", math(&term)));
    fields.push(("tokens", tokens_json(highlights(source))));
    fields.push(("ast", outline_json(&outline(&term), None, tree.as_ref())));
    fields.push(("type", type_json(&term, source, tree.as_ref())));
    fields.push(("small", small_json(&term, fuel, max_steps)));
    fields.push(("big", big_json(&term, source, tree.as_ref())));
    fields.push((
        "laws",
        Json::object([("violated", Json::array([])), ("applicable", Json::number(0))]),
    ));
    Json::object(fields).into_string()
}
