# Erros com posição em big-step e compilação

Pacote **incremental**: vale sobre o estado depois de `ui-syntax` (e do patch de `nameless_terms`).

## O que muda
Os erros de **big-step** e de **compilação** passam a dizer em qual subtermo aconteceram, como já
acontecia com os de tipo. O relatório JSON ganha `path`, `start`, `end`, `line`, `column` e
`rendered` (o trecho com `^`) nos campos `big`, `program` e `machine` quando falham, e a página
mostra o `rendered` nessas abas.

| linguagem | erro | culpado |
|---|---|---|
| `arith`, `typed-arith`, extensões | `if` com condição que não é booleana | a condição |
| `arith` | operandos de tipo errado | o operador (o nó inteiro) |
| `typed-arith`, extensões | operando que não é número/booleano (`succ true`, `1 + true`) | o operando |
| `lambda`, `stlc` | variável livre (big-step e compilação) | a variável |
| `lambda`, `stlc` | aplicar algo que não é função | a função |
| `lambda`, `stlc` | falha dentro de um corpo já instanciado | a aplicação (o corpo instanciado não existe no texto) |

A ordem de avaliação conta: em `lambda-rtl` e `stlc-rtl` o argumento é avaliado primeiro, então o
primeiro erro é o do argumento (`(λz. z) y` aponta `y`, caminho `[1]`).

## Como aplicar
```sh
cd /caminho/do/projeto
git status --short                      # recomendo começar limpo: o pacote sobrescreve arquivos meus
tar xzf simple-languages-located-errors.tar.gz -C .
python3 apply-located.py .              # 2 edições nos seus arquivos de common/ (idempotente; --dry só mostra)
cargo test --no-fail-fast
./web/build_and_serve.sh                # Ctrl+Shift+R no navegador
```
`apply-located.py` acrescenta o gancho `error_path` (padrão `None`) aos traits `BigStep`
(`common/semantics/big_step.rs`) e `Compile` (`common/machine/machine_language.rs`). Se uma âncora
não existir no seu arquivo, ele imprime `MANUAL` e o texto a acrescentar.

## Arquivos que o pacote sobrescreve (são meus)
`src/common/outline.rs`, `src/common/report.rs`, `src/{lambda,stlc}/{big_step,compile}.rs`,
`src/arith/{integer,natural}/big_step.rs`, `web/www/report-view.js`.

## Detalhe técnico
O avaliador de big-step é recursivo e, em debug, a pilha de 2 MB dos testes já era justa para
`omega_hits_the_depth_limit` (MAX_DEPTH = 200). Para não piorar isso, a propagação do caminho usa o
macro `under!` (em `outline.rs`) em vez de `.map_err(...)?`, que copiava o `Result` inteiro a cada
chamada; medi o limiar de pilha antes e depois e ele ficou igual.
