//! Cola entre o interpretador (`simple_languages`) e o JavaScript.
//!
//! Toda a lógica vive no crate principal ([`registry::session`] e o trait
//! [`Interpreter`]); aqui só há conversões de tipos via `serde-wasm-bindgen`.
//! 
//! @author:    n-rosenthal
//! @date:      2026-12-15
//! @version:   1.2.1

use std::str::FromStr;

use serde::Serialize;
use simple_languages::common::document::Block;
use simple_languages::common::driver::Command;
use simple_languages::common::interpreter::{Interpreter, Reply as CoreReply};
use simple_languages::common::language::Example;
use simple_languages::registry;
use wasm_bindgen::prelude::*;

#[wasm_bindgen(start)]
pub fn start() {
    console_error_panic_hook::set_once();
}

#[derive(Serialize)]
pub struct BlockDto {
    pub kind: String,
    pub text: String,
    pub web: String,
    pub tex: String,
}

impl From<&Block> for BlockDto {
    fn from(b: &Block) -> Self {
        Self {
            kind: b.kind().to_string(),
            text: b.text().to_string(),
            web: b.web().to_string(),
            tex: b.tex().to_string(),
        }
    }
}

#[derive(Serialize)]
pub struct ExampleDto {
    pub title: String,
    pub source: String,
}

impl From<&Example> for ExampleDto {
    fn from(e: &Example) -> Self {
        Self {
            title: e.title.to_string(),
            source: e.source.to_string(),
        }
    }
}

#[derive(Serialize)]
pub struct DefinitionDto {
    pub name: String,
    pub term: String,
}

#[derive(Serialize)]
pub struct ReplyDto {
    pub kind: String,
    pub text: String,
    pub blocks: Vec<BlockDto>,
    pub quit: bool,
}

impl From<CoreReply> for ReplyDto {
    fn from(reply: CoreReply) -> Self {
        Self {
            kind: reply.kind.name().to_string(),
            text: reply.text,
            blocks: reply.blocks.iter().map(BlockDto::from).collect(),
            quit: reply.quit,
        }
    }
}

fn to_js<T: Serialize>(value: &T) -> Result<JsValue, JsError> {
    serde_wasm_bindgen::to_value(value).map_err(|e| JsError::new(&e.to_string()))
}

#[wasm_bindgen]
pub fn languages() -> Vec<String> {
    registry::names().into_iter().map(String::from).collect()
}

#[wasm_bindgen]
pub fn report(language: &str, source: &str) -> Result<String, JsError> {
    registry::report(language, source)
        .ok_or_else(|| JsError::new(&format!("unknown language `{language}`")))
}

#[wasm_bindgen]
pub fn modes() -> Vec<String> {
    Command::ALL.iter().map(|c| c.name().to_string()).collect()
}

#[wasm_bindgen]
pub struct Playground {
    inner: Box<dyn Interpreter>,
}

impl Playground {
    pub fn open(language: &str) -> Option<Playground> {
        registry::session(language).map(|inner| Playground { inner })
    }

    pub fn change_mode(&mut self, name: &str) -> Result<(), String> {
        self.inner.select_mode(Command::from_str(name)?)
    }
}

#[wasm_bindgen]
impl Playground {
    #[wasm_bindgen(constructor)]
    pub fn new(language: &str) -> Result<Playground, JsError> {
        Playground::open(language)
            .ok_or_else(|| JsError::new(&format!("unknown language `{language}`")))
    }

    pub fn language(&self) -> String {
        self.inner.language().to_string()
    }

    pub fn description(&self) -> String {
        self.inner.description().to_string()
    }

    #[wasm_bindgen(js_name = supportsDefinitions)]
    pub fn supports_definitions(&self) -> bool {
        self.inner.supports_definitions()
    }

    pub fn mode(&self) -> String {
        self.inner.mode().name().to_string()
    }

    #[wasm_bindgen(js_name = availableModes)]
    pub fn available_modes(&self) -> Vec<String> {
        self.inner.modes().iter().map(|c| c.name().to_string()).collect()
    }

    #[wasm_bindgen(js_name = needsMore)]
    pub fn needs_more(&self, text: &str) -> bool {
        self.inner.needs_more(text)
    }

    #[wasm_bindgen(js_name = setMode)]
    pub fn set_mode(&mut self, name: &str) -> Result<(), JsError> {
        self.change_mode(name).map_err(|message| JsError::new(&message))
    }

    pub fn fuel(&self) -> usize {
        self.inner.fuel()
    }

    #[wasm_bindgen(js_name = setFuel)]
    pub fn set_fuel(&mut self, fuel: usize) -> usize {
        self.inner.set_fuel(fuel)
    }

    pub fn submit(&mut self, line: &str) -> Result<JsValue, JsError> {
        let dto = ReplyDto::from(self.inner.submit(line));
        to_js(&dto)
    }

    pub fn examples(&self) -> Result<JsValue, JsError> {
        let dtos: Vec<ExampleDto> = self.inner.examples().iter().map(ExampleDto::from).collect();
        to_js(&dtos)
    }

    pub fn syntax(&self) -> Result<JsValue, JsError> {
        let dtos: Vec<BlockDto> = self.inner.syntax().iter().map(BlockDto::from).collect();
        to_js(&dtos)
    }

    pub fn rules(&self) -> Result<JsValue, JsError> {
        let dtos: Vec<BlockDto> = self.inner.rules().iter().map(BlockDto::from).collect();
        to_js(&dtos)
    }

    pub fn definitions(&self) -> Result<JsValue, JsError> {
        let dtos: Vec<DefinitionDto> = self
            .inner
            .definitions()
            .into_iter()
            .map(|(name, term)| DefinitionDto { name, term })
            .collect();
        to_js(&dtos)
    }
}