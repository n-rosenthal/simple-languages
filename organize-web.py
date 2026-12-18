#!/usr/bin/env python3
from pathlib import Path
import re
import shutil
import subprocess
import sys

ROOT = Path(".")
WEB = ROOT / "web"
WWW = WEB / "www"


def write_file(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content.lstrip(), encoding="utf-8")
    print(f"wrote {path.relative_to(ROOT)}")


def setup_cargo_and_scripts() -> None:
    cargo_toml = r"""
[package]
name = "simple-languages-web"
version = "0.1.1"
edition = "2021"
description = "Front-end WebAssembly para os interpretadores das simple languages"

[lib]
crate-type = ["cdylib", "rlib"]

[dependencies]
simple-languages = { path = ".." }
wasm-bindgen = "0.2"
console_error_panic_hook = "0.1"
serde = { version = "1", features = ["derive"] }
serde-wasm-bindgen = "0.6"

[profile.release]
opt-level = "s"
lto = true
codegen-units = 1
panic = "abort"

[workspace]
"""
    write_file(WEB / "Cargo.toml", cargo_toml)

    build_sh = r"""#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
wasm-pack build web --target web --out-dir www/pkg --release

if [ "${1:-}" = "serve" ]; then
  echo "http://127.0.0.1:8080"
  exec python3 -m http.server 8080 -d web/www
fi
"""
    build_path = WEB / "build.sh"
    write_file(build_path, build_sh)
    build_path.chmod(0o755)


def setup_lib_rs() -> None:
    lib_rs = r"""
//! Ponte fina entre `simple_languages` e JavaScript/WebAssembly.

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
pub fn modes() -> Vec<String> {
    Command::ALL.iter().map(|c| c.name().to_string()).collect()
}

#[wasm_bindgen]
pub fn report(language: &str, source: &str) -> Result<String, JsError> {
    registry::report(language, source)
        .ok_or_else(|| JsError::new(&format!("unknown language `{language}`")))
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
        to_js(&ReplyDto::from(self.inner.submit(line)))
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
"""
    write_file(WEB / "src/lib.rs", lib_rs)


def clean_main_js_duplicates() -> None:
    main_path = WWW / "main.js"
    if not main_path.exists():
        return
    src = main_path.read_text(encoding="utf-8")
    pattern = re.compile(
        r"\n?[ \t]*const extrasBar = document\.getElementById\(\"rv-extras-bar\"\);[\s\S]*?"
        r"challengesContainer:\s*challengesPanel,\s*\n[ \t]*\}\);\s*\n?",
    )
    matches = list(pattern.finditer(src))
    if len(matches) > 1:
        keep_start, _ = matches[-1].span()
        parts = []
        last_idx = 0
        for m in matches[:-1]:
            s, e = m.span()
            if e <= keep_start:
                parts.append(src[last_idx:s])
                last_idx = e
        parts.append(src[last_idx:])
        main_path.write_text("".join(parts), encoding="utf-8")
        print("cleaned duplicate extras block in web/www/main.js")


def main() -> None:
    setup_cargo_and_scripts()
    setup_lib_rs()
    clean_main_js_duplicates()

    subprocess.run(["cargo", "test", "--manifest-path", str(WEB / "Cargo.toml")], check=True)
    if shutil.which("wasm-pack"):
        subprocess.run([str(WEB / "build.sh")], check=True)
    else:
        print("aviso: 'wasm-pack' não encontrado; testes nativos de web/ passaram.")


if __name__ == "__main__":
    try:
        main()
    except subprocess.CalledProcessError as exc:
        sys.exit(exc.returncode)
