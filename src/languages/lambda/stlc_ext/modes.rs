//! Os modos do `stlc-ext` (`parse`, `type`, `small`, `big`, `latex`, `full`).
//!
//! O motor genérico (`Language`) pede semântica sem estado; aqui o armazenamento
//! `μ` é parte da execução, então os modos são escritos à mão, mas com as mesmas
//! derivações dos fragmentos: a de tipos (`typ`) e a natural (`eval_in`) já são
//! árvores de regras, e o passo pequeno é uma lista de passos com o armazenamento
//! ao lado.

use crate::backbone::render::document::Block;
use crate::backbone::runtime::driver::Command;
use crate::backbone::semantics::Rule;
use crate::backbone::syntax::context::Context;
use crate::backbone::ToLatex;
use crate::features::exceptions::raised_value;
use crate::features::term::FamilyTerm;

use super::semantics::{describe_in, ExtStore, Outcome};
use super::syntax::parse_ext_source;
use super::term::*;

/// Os modos que o `stlc-ext` define.
pub const MODES: [Command; 6] =
    [Command::Parse, Command::Type, Command::Small, Command::Big, Command::Latex, Command::Full];

pub fn defines(command: Command) -> bool {
    MODES.contains(&command)
}

pub fn execute(command: Command, source: &str, fuel: usize, max_steps: usize) -> Result<Vec<Block>, String> {
    if !defines(command) {
        return Err(command.unavailable("stlc-ext"));
    }
    let term = parse_ext_source(source).map_err(|e| format!("syntax error: {e}"))?;
    match command {
        Command::Parse => Ok(vec![term_block(&term)]),
        Command::Type => typing(source, &term),
        Command::Small => Ok(vec![small_step(&term, fuel, max_steps)]),
        Command::Big => big_step(source, &term),
        Command::Latex => Ok(latex(source, &term)),
        Command::Full => Ok(full(source, &term, fuel, max_steps)),
        _ => unreachable!("filtered by `defines`"),
    }
}

fn term_block(term: &Term) -> Block {
    Block::math(format!("{term}\n"), term.to_latex(), term.to_latex())
}

fn typing(source: &str, term: &Term) -> Result<Vec<Block>, String> {
    let derivation = typ(&Context::empty(), term)
        .map_err(|e| format!("type error: {}", describe_in(source, &e, term)))?;
    Ok(vec![Block::math(
        format!("type: {}\n{}", derivation.conclusion.ty, derivation.to_text()),
        derivation.to_katex_tree(),
        derivation.to_latex_tree(),
    )])
}

fn store_text(store: &ExtStore) -> String {
    let cells: Vec<String> = store.cells().iter().enumerate().map(|(i, v)| format!("@{i} = {v}")).collect();
    cells.join(", ")
}

fn big_step(source: &str, term: &Term) -> Result<Vec<Block>, String> {
    let mut store = ExtStore::new();
    let derivation = eval_in(term, &mut store)
        .map_err(|e| format!("evaluation error: {}", describe_in(source, &e, term)))?;
    let mut text = format!("value: {}\n{}", derivation.conclusion.value, derivation.to_text());
    if !store.is_empty() {
        text.push_str(&format!("\nstore: {}\n", store_text(&store)));
    }
    Ok(vec![Block::math(text, derivation.to_katex_tree(), derivation.to_latex_tree())])
}

/// Os passos pequenos, cada um com a regra mais externa e, quando o armazenamento
/// mudou, o armazenamento novo. Termina com o resultado.
fn small_step(term: &Term, fuel: usize, max_steps: usize) -> Block {
    let mut store = ExtStore::new();
    let mut current = term.clone();
    let mut lines = vec![format!("{current}")];
    let mut steps = 0usize;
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
        let before = store.clone();
        match step_in(&current, &mut store) {
            Some((rule, next, _)) => {
                steps += 1;
                if steps <= max_steps {
                    let mut line = format!("→ {next}   [{}]", rule.name());
                    if store != before {
                        line.push_str(&format!("   μ = {{{}}}", store_text(&store)));
                    }
                    lines.push(line);
                }
                current = next;
            }
            None => break Outcome::Stuck(current.clone()),
        }
    };
    if steps > max_steps {
        lines.push(format!("… ({} more steps)", steps - max_steps));
    }
    lines.push(format!("result: {outcome}"));
    if !store.is_empty() {
        lines.push(format!("store: {}", store_text(&store)));
    }
    Block::Text(lines.join("\n") + "\n")
}

fn latex(source: &str, term: &Term) -> Vec<Block> {
    let mut out = Vec::new();
    match typ(&Context::empty(), term) {
        Ok(d) => {
            let tex = d.to_latex_tree();
            out.push(Block::math(format!("% typing\n\\[\n{tex}\n\\]\n\n"), d.to_katex_tree(), tex));
        }
        Err(e) => out.push(Block::Error(format!("% type error: {}\n\n", describe_in(source, &e, term)))),
    }
    match eval_in(term, &mut ExtStore::new()) {
        Ok(d) => {
            let tex = d.to_latex_tree();
            out.push(Block::math(format!("% big-step\n\\[\n{tex}\n\\]\n\n"), d.to_katex_tree(), tex));
        }
        Err(e) => out.push(Block::Error(format!("% evaluation error: {}\n\n", describe_in(source, &e, term)))),
    }
    out
}

fn stage(out: &mut Vec<Block>, title: &str, body: Result<Vec<Block>, String>) {
    out.push(Block::Heading(title.to_string()));
    match body {
        Ok(blocks) => out.extend(blocks),
        Err(e) => out.push(Block::Error(format!("{e}\n"))),
    }
}

fn full(source: &str, term: &Term, fuel: usize, max_steps: usize) -> Vec<Block> {
    let mut out = Vec::new();
    stage(&mut out, "term", Ok(vec![term_block(term)]));
    stage(&mut out, "type", typing(source, term));
    stage(&mut out, "small-step", Ok(vec![small_step(term, fuel, max_steps)]));
    stage(&mut out, "big-step", big_step(source, term));
    out
}
