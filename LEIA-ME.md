# Do `arith-family` até aqui: um pacote, quatro passos

Este tarball **substitui** `lambda-order` e `report` (que você ainda não mesclou)
e contém tudo desde o `arith-family`.

## 0. O que mudou desde a sua última mesclagem
Você ainda não tinha mesclado o `arith-family` nem os pacotes seguintes, então este
tarball leva o projeto **do estado anterior ao `arith-family`** até o atual. Como não vi
os seus arquivos de `src/common/`, o pacote traz em `baseline/` o `common/` que ele
espera; o `apply.py` compara com o seu e, com `--sync`, copia só o que faltar
(nunca sobrescreve arquivo seu: lista os "diferentes" para você conferir).

## 1. Extrair por cima do projeto (sem apagar nada)
```sh
tar xzf simple-languages-tudo.tar.gz -C /caminho/do/projeto
```
Isso sobrescreve apenas arquivos que são **meus**: `src/arith/`, `src/lambda/`,
`src/stlc/`, `src/common/outline.rs`, `src/common/report.rs`, `org/arith.org`,
`Makefile`, `examples/lambda.rs`, `web/www/report-view.js`, `web/www/style-report.css`.
(Apague antes `src/arith/` e `src/lambda/` se quiser remover arquivos antigos que
não existem mais, como `src/arith/types.rs` da versão antiga.)

## 2. Aplicar as edições nos SEUS arquivos de `common/`
```sh
python3 apply.py /caminho/do/projeto --dry    # mostra o que faria (e o que falta em common/)
python3 apply.py /caminho/do/projeto --sync   # copia o que falta de common/ e aplica as edições
```
Se aparecer `diferente  src/common/...`, é um arquivo seu que difere do esperado:
compare com `baseline/src/common/...` antes de decidir (o script não o toca).
São 10 edições pequenas (`common/mod.rs`, `semantics/{step,mod,typing}.rs`,
`language.rs`, `driver.rs`, `registry.rs`, `web/src/lib.rs`). É idempotente; se um
trecho-âncora não existir no seu arquivo, imprime `MANUAL` e o texto a acrescentar.
Eu a validei revertendo as edições no meu projeto e reaplicando: o resultado é idêntico.

## 3. As duas coisas que o script não faz (são suas)
`src/lib.rs`: `pub mod arith; pub mod common; pub mod lambda; pub mod registry; pub mod stlc;`
(sem `typed_arith` nem `arith_extensions`; `stlc` só se você o mantém). Os caminhos
públicos de `arith` mudaram: o que era `crate::arith::{Term, Type, ...}` agora é
`crate::arith::integer::{...}`; confira `examples/`, `tests/` e `web/` que os usam.
Os que importam `common::machine_language`/`semantics::Machine` passam a
`crate::common::machine::...`.

`src/registry.rs` — imports e linhas (mesma ordem em RUNNERS e SESSIONS):
```rust
use crate::arith::{Arith, ArithExtensions, ArithExtensionsMixed, ArithExtensionsRtl, TypedArith, UntypedArith};
use crate::lambda::{LambdaName, LambdaNormal, LambdaRtl, LambdaValue};
use crate::stlc::{Stlc, StlcRtl};
// RUNNERS:  runner::<Arith>, runner::<UntypedArith>, runner::<TypedArith>,
//           runner::<ArithExtensions>, runner::<ArithExtensionsRtl>, runner::<ArithExtensionsMixed>,
//           runner::<LambdaValue>, runner::<LambdaRtl>, runner::<LambdaName>, runner::<LambdaNormal>,
//           runner::<Stlc>, runner::<StlcRtl>,
// SESSIONS: (Arith::NAME, session_of::<Arith>), ... (um por linha acima, mesma ordem)
```
e no teste de nomes: `"arith", "untyped-arith", "typed-arith", "arith-extensions",
"arith-extensions-rtl", "arith-extensions-mixed", "lambda", "lambda-rtl",
"lambda-name", "lambda-normal", "stlc", "stlc-rtl"`.
Se você **removeu** o `stlc`: tire `Stlc`/`StlcRtl` daí, apague `src/stlc/`, e ajuste
`tests/interpreter.rs` e `web/src/lib.rs`, que ainda o citam.

## 4. Conferir
```sh
cargo build && cargo test           # esperado: 255 unitários + 29 de integração
make check                          # (precisa de git e emacs) org/arith.org == src/arith/
cd web && ./build_and_serve.sh      # as abas e o stepper (wasm: eu não consegui testar)
```
No `main.js`: `import { report } from "./pkg/<seu_pacote>.js"` e
`import { renderReport } from "./report-view.js"`; um `<div id="report">`;
`renderReport(el, JSON.parse(report(lang, src)))`; e
`<link rel="stylesheet" href="style-report.css">` no `index.html`.

## O que entrou (resumo)
- `arith/`: a família fundida + `arith.org` (agora com `spans.rs`).
- `lambda/`: ordem de avaliação (`lambda-rtl`).
- `stlc/`: `stlc` e `stlc-rtl`, redex exato, spans e erros de tipo com `^`.
- `common/outline.rs` (AST e `SpanTree`), `common/report.rs` (relatório JSON).
- `Transition.redex`, `Language::{outline,spans}`, `Typing::error_path`.

## Não verificado
O wasm e o navegador. Dependências em `common/` que o seu projeto já tem:
`semantics/order.rs`, `semantics/substitution.rs`, `Language::Definitions`,
`common/machine/`, `Step/BigStep/Typing::rules()`.
