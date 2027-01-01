"""
status: 'on-going'
last-updated: '2026-11-13'
version: '1.0.1'
"""

está é uma versão inicial da documentação do projeto `simple-languages`.

# `simple-languages`
`simple-languages` é um projeto de pesquisa e estudos em linguagens de programação, teoria dos tipos,  semântica e especificação formais. baseando-se inicialmente no [Types and Programming Languages](https://www.cis.upenn.edu/~bcpierce/tapl/) (Pierce /et al/, 1998), tentamos implementar uma base comum à diversas linguagens distintas; a partir desta base, implementamos as linguagens expostas no livro, bem como outros conceitos. por fim, as linguagens são compiladas para uma linguagem de máquina abstrata (sobre uma máquina de pilha).

todas as linguagens são expostas em um /front-end/ em WASM e podem ser testadas online (é necessário, no entanto, no presente momento, servir você mesmo o servidor local); as implementações contam com interpretadores e compiladores próprios, além de demonstrações da sintaxe, do sistema de tipos e da avaliação.

enquanto projeto de estudos, este repositório também busca armazenar o aprendizado do autor sobre o TAPL, bem como de outras fontes; a ideia é que o conhecimento seja partilhado com outros desenvolvedores e que sirva de base para as implementações.

## o que há aqui

o código está organizado em três camadas (ver `docs/2026-12-17-language-families-design.md`):

- `src/backbone/`: a maquinaria comum (sintaxe e binders, semântica, regras e derivações, renderização, máquina de pilha, o trait `Language`);
- `src/features/`: os *fragmentos*, pedaços de linguagem reutilizáveis (`Bools`, `Nats`, `Lambda`, `Lets`, `Pairs`, `Records`, `Variants`, `Refs`, `Exceptions`, `Recursive`, `Fix`, `Polymorphism`, ...), cada um com sintaxe, passo pequeno, passo grande, tipagem, impressão e LaTeX;
- `src/languages/`: as linguagens, cada uma uma composição de fragmentos, agrupadas em famílias.

| família | linguagens |
|---|---|
| `arith` | `arith`, `untyped-arith`, `typed-arith`, `arith-extensions` (e variantes de ordem) |
| `lambda` | `lambda`, `lambda-name`, `lambda-normal`, `stlc`, `stlc-rtl`, `system-f`, `f-sub`, `f-omega`, `f-sub-omega`, `stlc-ext`, `nameless` |

o `stlc-ext` (unit, `let`, pares, registros, variantes, referências, exceções, tipos recursivos, `fix`/`letrec` e subtipos) o `system-f` (polimorfismo universal, TAPL cap. 23, e tipos existenciais, cap. 24) o `f-sub` (quantificação limitada, cap. 26) e o `f-omega` (operadores de tipo, cap. 29) e o `f-sub-omega` (os dois juntos, cap. 31) são os que mais usam os fragmentos; `docs/fragmentos.org` explica cada um.

## como usar

```
cargo test                                    # testes, leis genéricas e o golden de todas as linguagens
cargo run --bin tapl -- stlc-ext              # REPL (`:type`, `:small`, `:big`, `:latex`, `:laws`, `:full`)
cargo run --bin tapl -- system-f full "(ΛX. λx:X. x) [Bool] true"
cargo run --bin tapl -- f-sub full "(ΛX<:Bool. λx:X. x) [Bool] true"
cargo run --bin tapl -- system-f full "head [Bool] (cons [Bool] true nil [Bool])"
cargo run --bin tapl -- f-omega full "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)"
cargo run --bin tapl -- f-sub-omega full "(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. Top->X] (λb:Top. true)"
cargo run --bin tapl -- system-f full "let {X, x} = {*Bool, true} as ∃X. X in true"
```

as leis genéricas (progresso, preservação, passo pequeno × passo grande) rodam para qualquer linguagem registrada em `src/registry.rs`; uma linguagem nova só precisa implementar `Language`.

