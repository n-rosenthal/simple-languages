use crate::backbone::render::document::{blocks_to_text, Block};
use crate::backbone::runtime::driver::{Command, Runner};
use crate::languages::lambda::stlc_ext::modes;
use crate::backbone::runtime::interpreter::{Interpreter, Reply, ReplyKind};
use crate::backbone::runtime::language::{AxisValue, Example, Syntax};
use crate::languages::lambda::stlc_ext::semantics::{
    check_and_eval_in, ExtStore, Outcome,
};
use crate::languages::lambda::stlc_ext::syntax::parse_ext_source;
use crate::languages::lambda::stlc_ext::term::Ty;
use crate::languages::lambda::stlc_ext::EXAMPLES;

const EXT_AXES: &[AxisValue] = &[
    AxisValue::new("representation", "named"),
    AxisValue::new("extensions", "full"),
];

fn extract_ext_rhs(stmt: &str) -> &str {
    let s = stmt.trim();
    if let Some((lhs, rhs)) = s.split_once(" = ") {
        let lhs_t = lhs.trim();
        let is_simple_ident = !lhs_t.is_empty()
            && !lhs_t.contains(char::is_whitespace)
            && !matches!(lhs_t, "let" | "in" | "case" | "of" | "as" | "ref" | "raise" | "try" | "catch" | "unit")
            && lhs_t.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
        if is_simple_ident {
            return rhs.trim();
        }
    }
    s
}

pub struct StlcExt;

impl StlcExt {
    /// Tipo e resultado, com um armazenamento novo.
    pub fn run_source(source: &str, fuel: usize) -> Result<(Ty, Outcome), String> {
        let term = parse_ext_source(source)?;
        check_and_eval_in(source, &term, &mut ExtStore::new(), fuel)
    }

    /// O texto de uma execução: tipo, resultado e, se houve alocação, o armazenamento.
    pub fn run_text(source: &str, fuel: usize) -> Result<String, String> {
        let term = parse_ext_source(source)?;
        let mut store = ExtStore::new();
        let (ty, outcome) = check_and_eval_in(source, &term, &mut store, fuel)?;
        let mut text = format!("type: {ty}\nresult: {outcome}");
        if !store.is_empty() {
            let cells: Vec<String> =
                store.cells().iter().enumerate().map(|(i, v)| format!("@{i} = {v}")).collect();
            text.push_str(&format!("\nstore: {}", cells.join(", ")));
        }
        Ok(text)
    }

    pub fn catalog_examples() -> &'static [Example] {
        EXAMPLES
    }

    pub fn syntax_spec() -> &'static [Syntax] {
        &[
            Syntax {
                title: "termos estendidos",
                meta: "t",
                productions: &[
                    r"\mathsf{unit}\ |\ x\ |\ \mathsf{true}\ |\ \mathsf{false}",
                    r"\lambda x{:}T.\ t\ |\ t_1\ t_2\ |\ \mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3",
                    r"\mathsf{let}\ x = t_1\ \mathsf{in}\ t_2",
                    r"(t_1, t_2)\ |\ t.1\ |\ t.2",
                    r"\{\ell_i = t_i\}\ |\ t.\ell",
                    r"\langle \ell = t \rangle\ \mathsf{as}\ T\ |\ \mathsf{case}\ t\ \mathsf{of}\ \dots",
                    r"\mathsf{ref}\ t\ |\ !t\ |\ t_1\ :=\ t_2",
                    r"\mathsf{raise}\ t\ |\ \mathsf{try}\ t_1\ \mathsf{catch}\ t_2",
                ],
            },
            Syntax {
                title: "tipos estendidos",
                meta: "T",
                productions: &[
                    r"\mathsf{Unit}",
                    r"\mathsf{Bool}",
                    r"\mathsf{Top}",
                    r"\mathsf{Bot}",
                    r"T_1 \to T_2",
                    r"T_1 \times T_2",
                    r"\mathsf{Ref}\ T",
                ],
            },
        ]
    }

    pub const fn axes() -> &'static [AxisValue] {
        EXT_AXES
    }
}

fn json_escape(text: &str) -> String {
    text.replace('\\', "\\\\").replace('"', "\\\"").replace('\n', "\\n")
}

fn make_reply(kind: ReplyKind, text: impl Into<String>, quit: bool) -> Reply {
    Reply {
        kind,
        text: text.into(),
        blocks: Vec::new(),
        quit,
    }
}

pub struct StlcExtRunner;

impl Runner for StlcExtRunner {
    fn name(&self) -> &'static str {
        "stlc-ext"
    }

    fn family(&self) -> &'static str {
        "lambda"
    }

    fn family_title(&self) -> &'static str {
        "Simply Typed Lambda Calculus"
    }

    fn axes(&self) -> &'static [AxisValue] {
        StlcExt::axes()
    }

    fn run(&self, command: Command, source: &str) -> Result<String, String> {
        let blocks = modes::execute(command, source, 256, 64)?;
        Ok(blocks_to_text(&blocks))
    }

    fn report(&self, source: &str) -> String {
        match StlcExt::run_source(source, 256) {
            Ok((ty, res)) => format!(
                r#"{{"language":"stlc-ext","family":{{"id":"lambda","title":"Simply Typed Lambda Calculus"}},"ok":true,"type":"{}","result":"{}"}}"#,
                json_escape(&ty.to_string()),
                json_escape(&res.to_string())
            ),
            Err(err) => format!(
                r#"{{"language":"stlc-ext","family":{{"id":"lambda","title":"Simply Typed Lambda Calculus"}},"ok":false,"error":"{}"}}"#,
                json_escape(&err)
            ),
        }
    }
}

pub struct StlcExtSession {
    mode: Command,
    fuel: usize,
}

impl Default for StlcExtSession {
    fn default() -> Self {
        Self {
            mode: Command::Full,
            fuel: 256,
        }
    }
}

impl StlcExtSession {
    /// Cada instrução (separadas por `;;`) no modo atual; as respostas ficam
    /// separadas por uma linha, e os blocos vão junto para a página web.
    fn run_statements(&self, source: &str) -> Reply {
        let mut blocks = Vec::new();
        for stmt in source.split(";;") {
            let s = stmt.trim();
            if s.is_empty() {
                continue;
            }
            match modes::execute(self.mode, extract_ext_rhs(s), self.fuel, 64) {
                Ok(mut produced) => {
                    if !blocks.is_empty() {
                        blocks.push(Block::Text("---\n".to_string()));
                    }
                    blocks.append(&mut produced);
                }
                Err(err) => return make_reply(ReplyKind::Error, err, false),
            }
        }
        Reply { kind: ReplyKind::Output, text: blocks_to_text(&blocks), blocks, quit: false }
    }
}

impl Interpreter for StlcExtSession {
    fn language(&self) -> &'static str {
        "stlc-ext"
    }

    fn family(&self) -> &'static str {
        "lambda"
    }

    fn family_title(&self) -> &'static str {
        "Simply Typed Lambda Calculus"
    }

    fn axes(&self) -> &'static [AxisValue] {
        StlcExt::axes()
    }

    fn description(&self) -> &'static str {
        "simply typed lambda calculus with unit, let, pairs, records, variants, refs, exceptions and subtyping"
    }

    fn supports_definitions(&self) -> bool {
        false
    }

    fn mode(&self) -> Command {
        self.mode
    }

    fn modes(&self) -> Vec<Command> {
        modes::MODES.to_vec()
    }

    fn set_mode(&mut self, command: Command) {
        self.mode = command;
    }

    fn select_mode(&mut self, command: Command) -> Result<(), String> {
        if !modes::defines(command) {
            return Err(command.unavailable("stlc-ext"));
        }
        self.mode = command;
        Ok(())
    }

    fn fuel(&self) -> usize {
        self.fuel
    }

    fn set_fuel(&mut self, fuel: usize) -> usize {
        self.fuel = fuel.max(1);
        self.fuel
    }

    fn needs_more(&self, _text: &str) -> bool {
        false
    }

    fn submit(&mut self, line: &str) -> Reply {
        let trimmed = line.trim();
        if trimmed.is_empty() {
            return make_reply(ReplyKind::Info, "", false);
        }
        if trimmed == ":q" || trimmed == ":quit" {
            return make_reply(ReplyKind::Info, "", true);
        }
        if trimmed == ":examples" {
            let list = StlcExt::catalog_examples()
                .iter()
                .enumerate()
                .map(|(i, ex)| format!("{}: {} — {}", i + 1, ex.title, ex.source))
                .collect::<Vec<_>>()
                .join("\n");
            return make_reply(ReplyKind::Info, list, false);
        }
        if let Some(rest) = trimmed.strip_prefix(":example") {
            let arg = rest.trim();
            if arg.is_empty() {
                return make_reply(ReplyKind::Error, "missing example number", false);
            }
            let Ok(idx) = arg.parse::<usize>() else {
                return make_reply(ReplyKind::Error, format!("invalid example number: {arg}"), false);
            };
            let Some(ex) = idx.checked_sub(1).and_then(|i| StlcExt::catalog_examples().get(i)) else {
                return make_reply(ReplyKind::Error, format!("unknown example: {idx}"), false);
            };
            let mut reply = self.run_statements(ex.source);
            reply.text = format!("> {}\n{}", ex.source, reply.text);
            return reply;
        }
        if trimmed.starts_with(':') {
            return make_reply(ReplyKind::Error, format!("unknown command: {trimmed}"), false);
        }
        self.run_statements(trimmed)
    }

    fn examples(&self) -> &'static [Example] {
        StlcExt::catalog_examples()
    }

    fn syntax(&self) -> Vec<crate::backbone::render::document::Block> {
        StlcExt::syntax_spec()
            .iter()
            .map(|s| {
                let text = format!("{}: {} ::= {}", s.title, s.meta, s.productions.join(" | "));
                crate::backbone::render::document::Block::math(text.clone(), text.clone(), text)
            })
            .collect()
    }

    fn rules(&self) -> Vec<crate::backbone::render::document::Block> {
        let items = [
            "Tipagem estendida: T-Unit (Γ ⊢ unit : Unit), T-Let (let x = t₁ in t₂), T-Pair ((t₁, t₂) : T₁ × T₂), T-Proj (t.ℓⱼ : Tⱼ), T-Ref/T-Deref/T-Assign, T-Raise/T-Try",
            "Avaliação estendida: E-LetV (let x = v in t ⟶ [x ↦ v]t), E-ProjPair ((v₁, v₂).1/2), E-ProjRcd ({ℓᵢ = vᵢ}.ℓⱼ), E-CaseVariant, E-RefV/E-DerefLoc/E-Assign, E-TryV/E-TryRaise",
        ];
        items
            .iter()
            .map(|line| crate::backbone::render::document::Block::math(*line, *line, *line))
            .collect()
    }

    fn definitions(&self) -> Vec<(String, String)> {
        Vec::new()
    }
}
