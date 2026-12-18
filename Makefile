# Documentação literária de `arith`: org/arith.org é a fonte de src/languages/arith/.
#
#   make tangle   org/arith.org -> src/languages/arith/**.rs   (sobrescreve; faça commit antes)
#   make check    tangle e falha se o código em src/languages/arith/ mudou (git diff)
#   make test     cargo test
#   make html     exporta org/arith.org para org/arith.html
#   make wasm     recompila o front-end WebAssembly, sem subir o servidor

EMACS ?= emacs
ORG   := org/arith.org

.PHONY: tangle check test html wasm

tangle:
	$(EMACS) --batch -l org --eval '(org-babel-tangle-file "$(ORG)")'

check: tangle
	git diff --exit-code -- src/languages/arith

test:
	cargo test

html:
	$(EMACS) --batch -l org --eval '(setq org-confirm-babel-evaluate nil)' \
	  --eval '(with-current-buffer (find-file-noselect "$(ORG)") (org-html-export-to-html))'

wasm:
	SERVE=0 web/build_and_serve.sh
