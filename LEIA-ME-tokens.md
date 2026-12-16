# Termos coloridos por significado + ligação texto ↔ árvore

Pacote **incremental**: vale sobre o estado depois de `located-errors`.

## O que muda
- **Rust:** o lexer de cada família (`arith`, `typed-arith` e extensões, `lambda`, `stlc`) classifica
  cada trecho: palavra-chave, operador, binder (`λ`), parâmetro, variável, tipo, literal, pontuação
  (`TokenClass` em `common/outline.rs`; gancho `Language::highlights`, padrão `None`). Em `stlc`, o
  que está entre `:` e `.` é tipo. O relatório JSON ganha `tokens: [[início, fim, classe], ...]`, e o
  small-step ganha `start_tokens`, `to_tokens` por passo e as posições (`span`) dos nós do AST de cada
  passo.
- **Página:**
  - o eco da entrada no log, o estado do small-step e a aba Termo mostram o termo colorido;
  - passar o mouse num nó da árvore destaca o trecho no texto, e passar num token destaca o menor nó
    que o contém (o redex do passo continua marcado em amarelo);
  - as cores são variáveis de CSS (`--tk-*`), com versão para modo escuro.

## Como aplicar
```sh
cd /caminho/do/projeto
git status --short                       # comece limpo: o pacote sobrescreve arquivos meus
tar xzf simple-languages-tokens.tar.gz -C .
python3 apply-tokens.py .                # 1 edição no seu common/language.rs (idempotente; --dry só mostra)
cargo test --no-fail-fast
./web/build_and_serve.sh                 # Ctrl+Shift+R no navegador
```
`web/www/main.js` é o seu arquivo com as minhas mudanças (eco colorido); se você o alterou depois do
pacote anterior, compare com `git diff` antes de aceitar.

## Arquivos que o pacote sobrescreve (são meus)
`src/common/outline.rs`, `src/common/report.rs`, `src/arith/{integer,natural}/{spans,language}.rs`,
`src/lambda/{spans,language}.rs`, `src/stlc/{spans,language}.rs`,
`web/www/{main.js,report-view.js,style-report.css}`.

## Para uma linguagem nova
Implemente `Language::highlights` com `highlights_of::<Scanner, Lexer, Kind>(source, |tokens, i| classe)`;
sem isso o termo aparece sem cores e o resto continua funcionando.
