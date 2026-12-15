#!/usr/bin/env python3
"""Aplica nos arquivos DO SEU projeto as edições pequenas que o pacote exige.

    python3 apply.py /caminho/do/projeto          # aplica
    python3 apply.py /caminho/do/projeto --dry    # só mostra o que faria
    python3 apply.py /caminho/do/projeto --sync   # também copia os arquivos de common/ que faltam

Cada edição é idempotente: se já estiver aplicada, diz "já aplicada"; se o
trecho-âncora não existir no seu arquivo (você o modificou), diz "MANUAL" e
mostra o que acrescentar. Nada é sobrescrito às cegas.
"""
import sys
from pathlib import Path

EDITS = [
    ("src/common/mod.rs", "pub mod outline;",
     "pub mod document;\n",
     "pub mod document;\npub mod outline;\npub mod report;\n"),

    ("src/common/semantics/step.rs", "pub redex: Option<Path>",
     "pub struct Transition<R, S> {\n    pub rule: R,\n    pub from: S,\n    pub to: S,\n}\n",
     "pub struct Transition<R, S> {\n    pub rule: R,\n    pub from: S,\n    pub to: S,\n"
     "    /// Onde, em `from`, a regra foi aplicada: a lista de índices de filho\n"
     "    /// (na ordem de [`Outline`](crate::common::outline::Outline)) da raiz até\n"
     "    /// o redex. Vazio = a raiz. `None` nas semânticas que não registram isso.\n"
     "    pub redex: Option<Path>,\n}\n\n"
     "/// Um caminho da raiz de um termo até um subtermo: índices de filho.\n"
     "pub type Path = Vec<usize>;\n"),

    ("src/common/semantics/step.rs", "pub fn at(mut self",
     "    pub fn new(rule: R, from: S, to: S) -> Self {\n        Self { rule, from, to }\n    }\n",
     "    pub fn new(rule: R, from: S, to: S) -> Self {\n        Self { rule, from, to, redex: None }\n    }\n\n"
     "    /// Registra onde (em `from`) a regra foi aplicada.\n"
     "    pub fn at(mut self, path: Path) -> Self {\n        self.redex = Some(path);\n        self\n    }\n"),

    ("src/common/semantics/mod.rs", "Outcome, Path,",
     "Outcome, Step,", "Outcome, Path, Step,"),

    ("src/common/language.rs", "fn outline(",
     "        term.clone()\n    }\n}\n",
     "        term.clone()\n    }\n\n"
     "    /// O AST de `term` (rótulos e filhos na ordem do texto), para a página\n"
     "    /// mostrar a árvore e destacar o redex de cada passo. O padrão é não\n"
     "    /// oferecer a visão.\n"
     "    fn outline(_term: &Self::Term) -> Option<crate::common::outline::Outline> {\n        None\n    }\n\n"
     "    /// Onde cada subtermo de `source` está no texto (mesma forma que\n"
     "    /// [`Language::outline`]), para mostrar erros de tipo sob o trecho\n"
     "    /// culpado. O padrão não oferece posições.\n"
     "    fn spans(_source: &str) -> Option<crate::common::outline::SpanTree> {\n        None\n    }\n}\n"),

    ("src/common/semantics/typing.rs", "fn error_path(",
     "    /// Só o tipo, descartando a derivação.\n",
     "    /// Onde (caminho de filhos, como em `Outline`) está o subtermo culpado\n"
     "    /// pelo erro de tipo de `term`; `None` se a linguagem não localiza erros.\n"
     "    fn error_path(_term: &Self::Term) -> Option<Vec<usize>> {\n        None\n    }\n\n"
     "    /// Só o tipo, descartando a derivação.\n"),

    ("src/common/driver.rs", "fn report(&self, source: &str) -> String;",
     "    fn run(&self, command: Command, source: &str) -> Result<String, String>;\n}\n",
     "    fn run(&self, command: Command, source: &str) -> Result<String, String>;\n"
     "    /// O relatório estruturado em JSON (ver `common::report`).\n"
     "    fn report(&self, source: &str) -> String;\n}\n"),

    ("src/common/driver.rs", "report_json::<L>",
     "        execute::<L>(command, source)\n    }\n",
     "        execute::<L>(command, source)\n    }\n\n"
     "    fn report(&self, source: &str) -> String {\n"
     "        crate::common::report::report_json::<L>(source, &Options::default())\n    }\n"),

    ("src/registry.rs", "pub fn report(",
     "/// Uma sessão interativa nova da linguagem `name`.\n",
     "/// O relatório JSON de `source` na linguagem `name`.\n"
     "pub fn report(name: &str, source: &str) -> Option<String> {\n"
     "    find(name).map(|runner| runner.report(source))\n}\n\n"
     "/// Uma sessão interativa nova da linguagem `name`.\n"),

    ("web/src/lib.rs", "pub fn report(",
     "#[wasm_bindgen]\npub fn modes()",
     "/// O relatório estruturado (JSON) de `source`: abas, passos e árvores.\n"
     "#[wasm_bindgen]\npub fn report(language: &str, source: &str) -> Result<String, JsError> {\n"
     "    simple_languages::registry::report(language, source)\n"
     "        .ok_or_else(|| JsError::new(&format!(\"unknown language `{language}`\")))\n}\n\n"
     "#[wasm_bindgen]\npub fn modes()"),
]

def sync(root, dry, write):
    """Compara `src/common/` do seu projeto com o que o pacote espera (a pasta
    `baseline/`, o `common/` **antes** das edições abaixo). Arquivo que falta é
    copiado (com --sync); arquivo diferente só é listado: é seu, você decide."""
    base = Path(__file__).resolve().parent / "baseline"
    missing, different = [], []
    for f in sorted(p for p in base.rglob("*") if p.is_file()):
        rel = f.relative_to(base)
        mine = root / rel
        if not mine.exists():
            missing.append(rel)
            if write and not dry:
                mine.parent.mkdir(parents=True, exist_ok=True)
                mine.write_bytes(f.read_bytes())
        elif mine.read_bytes() != f.read_bytes():
            different.append(rel)
    for rel in missing:
        print(f"{'copiado ' if write and not dry else 'FALTA   '} {rel}")
    for rel in different:
        print(f"diferente {rel}  (seu; confira com baseline/{rel})")
    if missing and not write:
        print("\n-> faltam arquivos de common/; rode de novo com --sync para copiá-los.")
    print(f"common/: {len(missing)} faltando, {len(different)} diferentes\n")
    return len(missing) if not write else 0


def main():
    if len(sys.argv) < 2:
        raise SystemExit(__doc__)
    root, dry = Path(sys.argv[1]), "--dry" in sys.argv
    manual = sync(root, dry, "--sync" in sys.argv)
    for rel, done, old, new in EDITS:
        path = root / rel
        if not path.exists():
            print(f"MANUAL  {rel}: arquivo não encontrado"); manual += 1; continue
        text = path.read_text()
        if done in text:
            print(f"já aplicada  {rel}  ({done!r})"); continue
        if text.count(old) != 1:
            print(f"MANUAL  {rel}: âncora achada {text.count(old)}x; acrescente à mão:\n{new}"); manual += 1; continue
        if not dry:
            path.write_text(text.replace(old, new, 1))
        print(f"{'aplicaria' if dry else 'APLICADA'}  {rel}")
    print(f"\n{manual} edição(ões) manual(is)" if manual else "\ntudo certo")
    sys.exit(1 if manual else 0)

main()
