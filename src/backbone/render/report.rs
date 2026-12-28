//! Relatório estruturado (JSON) de um termo: tudo o que a interface web
//! precisa para abas, passo a passo e árvores de derivação, sem que o JS
//! reimplemente semântica alguma. O Rust continua sendo a fonte da verdade;
//! a página só apresenta.
//!
//! Não há `serde` aqui (o backbone não tem dependências): [`Json`] é um
//! escritor mínimo. O relatório é genérico em [`Language`], logo nenhuma
//! linguagem precisa de código próprio.
//!
//! Formato (campos omitidos quando o estágio não existe na linguagem):
//!
//! ```text
//! { language, source, capabilities{typing,small_step,big_step,compile},
//!   ok, diagnostic{stage,message,line,column,start,end,incomplete,rendered},
//!   term{text,latex}, type{ok,type,tree|error},
//!   small{outcome,total,truncated,start,steps[{rule,from,to,focus}],final},
//!   big{ok,value,tree|error}, program{ok,text|error},
//!   machine{ok,outcome,steps,value,trace},
//!   laws{violated[],applicable:n} }
//! ```
//!
//! Com `Language::spans`, os nós do `ast` do termo levam `span` (`start`/`end`
//! em `char`s) e o erro de tipo leva `path`, `start`, `end`, `line`, `column`
//! e `rendered` (o trecho do fonte com `^`). Os spans só aparecem se a forma
//! da árvore de spans coincide com a do `outline` do termo.
//!
//! Cada passo traz `redex`, o caminho **exato** do redex em `from` (índices
//! de filho na ordem do texto), e `ast`, o AST de `from` com esse nó marcado
//! (`"redex": true`). `focus` continua sendo a aproximação sobre o texto
//! impresso (prefixo e sufixo comuns removidos), em `char`s, para as
//! linguagens sem `Language::outline`.

use std::fmt::{Display, Write};

use crate::backbone::render::diagnostic::{render, Diagnostic, Position, SourceMap};
use crate::backbone::runtime::driver::Options;
use crate::backbone::render::outline::{Highlight, Outline, SpanTree};
use crate::backbone::runtime::language::{applicable_laws, capabilities, law_violations, Language};
use crate::backbone::machine::{Compile, Config, Machine, Vm};
use crate::backbone::Span;
use crate::backbone::semantics::{run_with_fuel, BigStep, Derivation, Rule, Typing};
use crate::backbone::ToLatex;

/// Um escritor de JSON: valores já serializados, compostos por texto.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Json(String);

impl Json {
    pub fn null() -> Self {
        Json("null".into())
    }

    pub fn bool(value: bool) -> Self {
        Json(value.to_string())
    }

    pub fn number(value: usize) -> Self {
        Json(value.to_string())
    }

    pub fn string(value: &str) -> Self {
        let mut out = String::with_capacity(value.len() + 2);
        out.push('"');
        for c in value.chars() {
            match c {
                '"' => out.push_str("\\\""),
                '\\' => out.push_str("\\\\"),
                '\n' => out.push_str("\\n"),
                '\r' => out.push_str("\\r"),
                '\t' => out.push_str("\\t"),
                c if (c as u32) < 0x20 => {
                    let _ = write!(out, "\\u{:04x}", c as u32);
                }
                c => out.push(c),
            }
        }
        out.push('"');
        Json(out)
    }

    pub fn array(items: impl IntoIterator<Item = Json>) -> Self {
        let items: Vec<String> = items.into_iter().map(|j| j.0).collect();
        Json(format!("[{}]", items.join(",")))
    }

    pub fn object<'a>(fields: impl IntoIterator<Item = (&'a str, Json)>) -> Self {
        let fields: Vec<String> = fields
            .into_iter()
            .map(|(k, v)| format!("{}:{}", Json::string(k).0, v.0))
            .collect();
        Json(format!("{{{}}}", fields.join(",")))
    }

    pub fn into_string(self) -> String {
        self.0
    }
}

fn text(value: impl Display) -> Json {
    Json::string(&value.to_string())
}

pub(crate) fn math(value: &(impl Display + ToLatex)) -> Json {
    Json::object([("text", text(value)), ("latex", Json::string(&value.to_latex()))])
}

pub(crate) fn derivation_json<J: Display + ToLatex, R: Rule>(d: &Derivation<J, R>) -> Json {
    Json::object([
        ("rule", Json::string(d.rule.name())),
        ("conclusion", math(&d.conclusion)),
        ("premises", Json::array(d.premises.iter().map(derivation_json))),
    ])
}

/// O intervalo `[start, end)` (em `char`s) de `a` que difere de `b`, tirados
/// o prefixo e o sufixo comuns. `None` se os textos são iguais.
pub(crate) fn changed_range(a: &str, b: &str) -> Option<(usize, usize)> {
    let a: Vec<char> = a.chars().collect();
    let b: Vec<char> = b.chars().collect();
    let prefix = a.iter().zip(&b).take_while(|(x, y)| x == y).count();
    if prefix == a.len() && prefix == b.len() {
        return None;
    }
    let max_suffix = a.len().min(b.len()) - prefix;
    let suffix = a
        .iter()
        .rev()
        .zip(b.iter().rev())
        .take(max_suffix)
        .take_while(|(x, y)| x == y)
        .count();
    Some((prefix, a.len() - suffix))
}

/// O AST em JSON; o nó em `redex` (se houver) leva `\"redex\": true`.
pub(crate) fn outline_json(node: &Outline, redex: Option<&[usize]>, spans: Option<&SpanTree>) -> Json {
    let mut fields = vec![("label", Json::string(&node.label))];
    if let Some(tree) = spans {
        fields.push(("span", span_json(tree.span)));
    }
    if redex.is_some_and(<[usize]>::is_empty) {
        fields.push(("redex", Json::bool(true)));
    }
    let children = node.children.iter().enumerate().map(|(i, child)| {
        let inside = match redex {
            Some([first, rest @ ..]) if *first == i => Some(rest),
            _ => None,
        };
        outline_json(child, inside, spans.and_then(|t| t.children.get(i)))
    });
    fields.push(("children", Json::array(children)));
    Json::object(fields)
}

pub(crate) fn span_json(span: Span) -> Json {
    Json::object([("start", Json::number(span.start)), ("end", Json::number(span.end))])
}

/// Um erro com posição, para `render` mostrar o `^` sob o trecho.
struct At<'a>(&'a str, Span);

impl Diagnostic for At<'_> {
    fn message(&self) -> String {
        self.0.to_string()
    }
    fn position(&self) -> Position {
        Position::Span(self.1)
    }
}

pub(crate) fn focus_json(range: Option<(usize, usize)>) -> Json {
    match range {
        Some((start, end)) => {
            Json::object([("start", Json::number(start)), ("end", Json::number(end))])
        }
        None => Json::null(),
    }
}

fn syntax_diagnostic<L: Language>(source: &str, error: &L::SyntaxError) -> Json {
    diagnostic_json(source, error)
}

/// O diagnóstico de um erro de sintaxe, com a posição se ele a tem.
pub(crate) fn diagnostic_json(source: &str, diagnostic: &dyn Diagnostic) -> Json {
    let map = SourceMap::new(source);
    let mut fields = vec![
        ("stage", Json::string("syntax")),
        ("message", Json::string(&diagnostic.message())),
        ("incomplete", Json::bool(diagnostic.is_incomplete())),
        ("rendered", Json::string(&render(source, 0, diagnostic))),
    ];
    let located = match diagnostic.position() {
        Position::Span(span) => Some((span.start, span.end)),
        Position::EndOfInput => Some((map.len(), map.len())),
        Position::Unknown => None,
    };
    if let Some((start, end)) = located {
        let at = map.line_column(start);
        fields.push(("start", Json::number(start)));
        fields.push(("end", Json::number(end)));
        fields.push(("line", Json::number(at.line)));
        fields.push(("column", Json::number(at.column)));
    }
    Json::object(fields)
}

/// O relatório completo de `source` em JSON (ver o formato no topo do módulo).
fn family_json<L: Language>() -> Json {
    let axes = L::AXES.iter().map(|a| {
        Json::object([
            ("axis", Json::string(a.axis)),
            ("value", Json::string(a.value)),
        ])
    });
    Json::object([
        ("id", Json::string(L::FAMILY)),
        ("title", Json::string(L::FAMILY_TITLE)),
        ("axes", Json::array(axes)),
    ])
}


pub(crate) fn path_json(path: &[usize]) -> Json {
    Json::array(path.iter().map(|&idx| Json::number(idx)))
}

fn bindings_json(pairs: &[(Vec<usize>, Vec<usize>)]) -> Json {
    Json::array(pairs.iter().map(|(binder, occurrence)| {
        Json::object([
            ("binder", path_json(binder)),
            ("occurrence", path_json(occurrence)),
        ])
    }))
}

pub fn report_json<L: Language>(source: &str, options: &Options) -> String {
    let caps = capabilities::<L>();
    let mut fields: Vec<(&str, Json)> = vec![
        ("language", Json::string(L::NAME)),
        ("family", family_json::<L>()),
        ("source", Json::string(source)),
        (
            "capabilities",
            Json::object([
                ("typing", Json::bool(caps.typing)),
                ("small_step", Json::bool(caps.small_step)),
                ("big_step", Json::bool(caps.big_step)),
                ("compile", Json::bool(caps.compile)),
            ]),
        ),
    ];

    let term = match L::parse(source) {
        Ok(term) => term,
        Err(error) => {
            fields.push(("ok", Json::bool(false)));
            fields.push(("diagnostic", syntax_diagnostic::<L>(source, &error)));
            return Json::object(fields).into_string();
        }
    };
    if let Some(pairs) = L::bindings(&term) {
        fields.push(("bindings", bindings_json(&pairs)));
    }
    fields.push(("ok", Json::bool(true)));
    fields.push(("term", math(&term)));
    fields.push(("tokens", tokens_json(L::highlights(source))));
    // as posições só valem se o parser com spans concorda com o termo
    let outline = L::outline(&term);
    let spans = L::spans(source)
        .filter(|tree| outline.as_ref().is_some_and(|o| tree.matches(o)));
    if let Some(outline) = outline {
        fields.push(("ast", outline_json(&outline, None, spans.as_ref())));
    }

    if caps.typing {
        fields.push(("type", typing_json::<L>(&term, source, spans.as_ref())));
    }
    if caps.small_step {
        fields.push(("small", small_json::<L>(&term, options)));
    }
    if caps.big_step {
        fields.push(("big", big_json::<L>(&term, source, spans.as_ref())));
    }
    if caps.compile {
        fields.push(("program", program_json::<L>(&term, source, spans.as_ref())));
        fields.push(("machine", machine_json::<L>(&term, source, spans.as_ref(), options)));
    }
    fields.push((
        "laws",
        Json::object([
            ("violated", Json::array(law_violations::<L>(&term).into_iter().map(Json::string))),
            ("applicable", Json::number(applicable_laws::<L>())),
        ]),
    ));

    Json::object(fields).into_string()
}

/// Acrescenta a `fields` onde o erro aconteceu: o caminho do subtermo
/// culpado e, havendo spans que concordam com o AST, o trecho do texto, a
/// linha e a coluna e o `rendered` com o `^` sob o culpado.
pub(crate) fn locate_error(
    fields: &mut Vec<(&'static str, Json)>,
    message: &str,
    path: Option<Vec<usize>>,
    source: &str,
    spans: Option<&SpanTree>,
) {
    let Some(path) = path else { return };
    fields.push(("path", Json::array(path.iter().map(|i| Json::number(*i)))));
    if let Some(span) = spans.and_then(|tree| tree.at(&path)) {
        let at = SourceMap::new(source).line_column(span.start);
        fields.push(("start", Json::number(span.start)));
        fields.push(("end", Json::number(span.end)));
        fields.push(("line", Json::number(at.line)));
        fields.push(("column", Json::number(at.column)));
        fields.push(("rendered", Json::string(&render(source, 0, &At(message, span)))));
    }
}

/// Um erro de `stage` (`"big-step"`, `"compile"`), com posição se houver.
pub(crate) fn located_failure(
    stage: &'static str,
    error: impl Display,
    path: Option<Vec<usize>>,
    source: &str,
    spans: Option<&SpanTree>,
) -> Json {
    let message = error.to_string();
    let mut fields = vec![
        ("ok", Json::bool(false)),
        ("stage", Json::string(stage)),
        ("error", Json::string(&message)),
    ];
    locate_error(&mut fields, &message, path, source, spans);
    Json::object(fields)
}

fn typing_json<L: Language>(term: &L::Term, source: &str, spans: Option<&SpanTree>) -> Json {
    match <L::Typing as Typing>::check(term) {
        Ok(d) => Json::object([
            ("ok", Json::bool(true)),
            ("type", math(&d.conclusion.ty)),
            ("tree", derivation_json(&d)),
        ]),
        Err(e) => {
            let message = e.to_string();
            let mut fields = vec![
                ("ok", Json::bool(false)),
                ("stage", Json::string("type")),
                ("error", Json::string(&message)),
            ];
            // onde: o caminho do subtermo culpado e, havendo spans, o trecho
            locate_error(&mut fields, &message, <L::Typing as Typing>::error_path(term), source, spans);
            Json::object(fields)
        }
    }
}

fn big_json<L: Language>(term: &L::Term, source: &str, spans: Option<&SpanTree>) -> Json {
    match <L::Big as BigStep>::evaluate(term) {
        Ok(d) => Json::object([
            ("ok", Json::bool(true)),
            ("value", math(&d.conclusion.value)),
            ("tree", derivation_json(&d)),
        ]),
        Err(e) => {
            located_failure("big-step", e, <L::Big as BigStep>::error_path(term), source, spans)
        }
    }
}

fn small_json<L: Language>(term: &L::Term, options: &Options) -> Json {
    let trace = run_with_fuel::<L::Small>(term.clone(), options.fuel);
    let shown = trace.steps.len().min(options.max_steps_shown);

    let steps = trace.steps.iter().take(shown).map(|t| {
        let (from, to) = (t.from.to_string(), t.to.to_string());
        let path = t.redex.as_deref();
        let mut fields = vec![
            ("rule", Json::string(t.rule.name())),
            ("rule_latex", Json::string(&t.rule.to_latex())),
            ("focus", focus_json(changed_range(&from, &to))),
            ("focus_after", focus_json(changed_range(&to, &from))),
            ("from", math(&t.from)),
            ("to", math(&t.to)),
            ("redex", match path {
                Some(p) => Json::array(p.iter().map(|i| Json::number(*i))),
                None => Json::null(),
            }),
        ];
        // o AST de `from` com o redex exato marcado e, se o parser com spans
        // concorda com ele, a posição de cada nó no texto de `from`
        if let Some(outline) = L::outline(&t.from) {
            let spans = L::spans(&from).filter(|tree| tree.matches(&outline));
            fields.push(("ast", outline_json(&outline, path, spans.as_ref())));
            // o trecho do redex no texto de `from` e o do contractum no de `to`
            if let Some(p) = path {
                fields.push((
                    "redex_span",
                    match spans.as_ref().and_then(|tree| tree.at(p)) {
                        Some(span) => span_json(span),
                        None => Json::null(),
                    },
                ));
                fields.push(("result_span", span_at::<L>(&t.to, &to, p)));
            }
        }
        fields.push(("to_tokens", tokens_json(L::highlights(&to))));
        Json::object(fields)
    });

    Json::object([
        ("outcome", text(&trace.outcome)),
        ("total", Json::number(trace.steps.len())),
        ("truncated", Json::bool(shown < trace.steps.len())),
        ("start", math(&trace.start)),
        ("start_tokens", tokens_json(L::highlights(&trace.start.to_string()))),
        ("final", math(&trace.final_state)),
        ("steps", Json::array(steps)),
    ])
}

/// Os trechos classificados como `[[início, fim, "classe"], ...]`, ou `null`
/// se a linguagem não colore.
pub(crate) fn tokens_json(highlights: Option<Vec<Highlight>>) -> Json {
    match highlights {
        Some(list) => Json::array(list.into_iter().map(|h| {
            Json::array([
                Json::number(h.span.start),
                Json::number(h.span.end),
                Json::string(h.class.name()),
            ])
        })),
        None => Json::null(),
    }
}

/// O trecho de `term` (impresso como `printed`) no caminho `path`, ou `null`
/// se a linguagem não tem spans ou o parser com spans diverge do AST.
fn span_at<L: Language>(term: &L::Term, printed: &str, path: &[usize]) -> Json {
    let found = L::outline(term)
        .zip(L::spans(printed))
        .filter(|(outline, spans)| spans.matches(outline))
        .and_then(|(_, spans)| spans.at(path));
    match found {
        Some(span) => span_json(span),
        None => Json::null(),
    }
}

fn program_json<L: Language>(term: &L::Term, source: &str, spans: Option<&SpanTree>) -> Json {
    match <L::Compiler as Compile>::compile(term) {
        Ok(p) => Json::object([("ok", Json::bool(true)), ("text", text(p))]),
        Err(e) => located_failure(
            "compile",
            e,
            <L::Compiler as Compile>::error_path(term),
            source,
            spans,
        ),
    }
}

fn machine_json<L: Language>(
    term: &L::Term,
    source: &str,
    spans: Option<&SpanTree>,
    options: &Options,
) -> Json {
    let program = match <L::Compiler as Compile>::compile(term) {
        Ok(p) => p,
        Err(e) => {
            return located_failure(
                "compile",
                e,
                <L::Compiler as Compile>::error_path(term),
                source,
                spans,
            )
        }
    };
    let execution = Vm::execute_with_fuel(&program, options.fuel);
    let trace = &execution.trace;
    let shown = trace.steps.len().min(options.max_steps_shown);

    // uma linha por passo: a instrução prestes a executar e o estado depois
    let rows = trace.steps.iter().take(shown).map(|t| {
        Json::object([
            ("rule", Json::string(t.rule.name())),
            ("instr", Json::string(&next_instruction(&t.from))),
            ("config", config_json(&t.to)),
        ])
    });

    Json::object([
        ("ok", Json::bool(true)),
        ("outcome", text(&trace.outcome)),
        ("steps", Json::number(trace.len())),
        (
            "value",
            match &execution.value {
                Some(v) => text(v),
                None => Json::null(),
            },
        ),
        ("start", config_json(&trace.start)),
        ("rows", Json::array(rows)),
        ("truncated", Json::bool(shown < trace.steps.len())),
        ("trace", Json::string(&trace.to_text_limited(options.max_steps_shown))),
    ])
}

fn next_instruction(config: &Config) -> String {
    match config.code.get(config.pc) {
        Some(instr) => instr.mnemonic(),
        None if config.frames.is_empty() => "halt".to_string(),
        None => "return".to_string(),
    }
}

/// Pilha (da base ao topo), ambiente (do binding mais recente ao mais
/// antigo) e quantos quadros de retorno estão pendentes.
fn config_json(config: &Config) -> Json {
    let env = (0..).map_while(|i| config.env.get(i)).map(text);
    Json::object([
        ("next", Json::string(&next_instruction(config))),
        ("stack", Json::array(config.stack.iter().map(text))),
        ("env", Json::array(env)),
        ("frames", Json::number(config.frames.len())),
    ])
}
