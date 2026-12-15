# Interface com análise embutida + trait `Syntax` (binders como serviço)

Pacote **incremental**: vale sobre o estado depois do `simple-languages-tudo`.

## O que muda
- **Relatório JSON** (`src/common/report.rs`): cada passo do small-step traz
  `redex_span` (o redex exato no texto do estado) e `result_span` (o contractum no
  estado seguinte); a máquina traz `start`, `rows[{rule,instr,config{next,stack,env,frames}}]`
  e `truncated`. Só acrescenta campos.
- **Página** (`web/www/main.js`, `report-view.js`, `style-report.css`):
  - a análise (abas) fica **dentro de cada entrada do log**; a saída textual antiga vira
    um `details` recolhido; o painel solto desapareceu;
  - a aba que abre primeiro segue o modo (`:small`, `:type`, `:big`, `:machine`); em `full`,
    abre `Tipo` se houver erro de tipo e `Small-step` nos outros casos;
  - small-step: controle deslizante, setas ←/→, redex marcado no texto de cada estado,
    "aplicada: regra, redex → resultado";
  - Máquina: tabela `# | regra | instrução | pilha | ambiente | quadros`;
  - derivações: clique na conclusão para recolher/expandir as premissas;
  - o foco do campo de entrada usa a cor de destaque (antes parecia um erro).
- **`Syntax`** (`src/common/syntax.rs`, novo): `children`, `rebuild`, `binder`, `as_var`,
  `var`, `same_node` → `free_vars`, `substitute` (sem captura) e `alpha_eq` prontos.
  `lambda/terms.rs` e `stlc/terms.rs` o implementam e os métodos antigos viraram
  delegações de uma linha (cerca de 100 linhas duplicadas a menos em cada uma).
  Conferi o genérico contra o código antigo em 40 000 termos gerados (inclusive com
  captura de variável): nenhuma divergência.

## Como aplicar
```sh
tar xzf simple-languages-ui-syntax.tar.gz -C /caminho/do/projeto
```
Uma linha sua, em `src/common/mod.rs` (depois de `pub mod report;`):
```rust
pub mod syntax;
```
Depois:
```sh
cargo test --no-fail-fast
./web/build_and_serve.sh      # Ctrl+Shift+R no navegador
```
`web/www/main.js` foi montado em cima do arquivo que você me enviou; se você o mexeu
depois, compare com `diff` antes de sobrescrever.

## Para estender uma linguagem
Uma construção nova que liga nomes só precisa declarar o binder, por exemplo
`let x = e1 in e2`: `Binder { name: x, scope: &[1] }` (o `e1` fica fora do escopo).
