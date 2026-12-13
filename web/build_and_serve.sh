#!/usr/bin/env bash
# web/build-and-serve.sh — compila o front-end WebAssembly e serve www/ em http://localhost:8000
#
# Uso (a partir de web/):
#   chmod +x build-and-serve.sh
#   ./build-and-serve.sh            # build release + servidor
#   MODE=debug ./build-and-serve.sh # build debug (mais rápido para iterar)
#   PORT=9000 ./build-and-serve.sh  # outra porta
#   SERVE=0 ./build-and-serve.sh    # só compila, não sobe o servidor
#
# Pré-requisito: o crate principal (..) precisa compilar (`cargo build` na raiz).

set -euo pipefail

cd "$(dirname "$0")"

MODE="${MODE:-release}"
PORT="${PORT:-8008}"
SERVE="${SERVE:-1}"
CRATE="simple_languages_web"
TARGET="wasm32-unknown-unknown"

# --- ferramentas (uma vez) ---------------------------------------------------
rustup target add "$TARGET"

# o wasm-bindgen-cli precisa ter a MESMA versão do crate `wasm-bindgen` no Cargo.lock
if [ -f Cargo.lock ]; then
  WB_VERSION="$(grep -A1 '^name = "wasm-bindgen"$' Cargo.lock | sed -n 's/^version = "\(.*\)"/\1/p' | head -n1)"
else
  WB_VERSION="$(grep -A1 '^name = "wasm-bindgen"$' Cargo.lock | sed -n 's/^version = "\(.*\)"/\1/p' | head -n1)"
fi

if ! command -v wasm-bindgen >/dev/null 2>&1 \
   || { [ -n "$WB_VERSION" ] && [ "$(wasm-bindgen --version | awk '{print $2}')" != "$WB_VERSION" ]; }; then
  if [ -n "$WB_VERSION" ]; then
    cargo install wasm-bindgen-cli --version "$WB_VERSION" --locked
  else
    cargo install wasm-bindgen-cli --locked
  fi
fi

# --- compilar ----------------------------------------------------------------
if [ "$MODE" = "release" ]; then
  cargo build --release --target "$TARGET"
else
  cargo build --target "$TARGET"
fi

# --- gerar o JS de ligação em www/pkg ----------------------------------------
mkdir -p www/pkg
wasm-bindgen "target/$TARGET/$MODE/$CRATE.wasm" --target web --out-dir www/pkg

echo
echo "Gerado em www/pkg:"
ls -lh www/pkg

# --- servir ------------------------------------------------------------------
# file:// não funciona: o navegador bloqueia o carregamento do .wasm.
if [ "$SERVE" = "1" ]; then
  echo
  echo "Abra http://localhost:$PORT  (Ctrl+C para parar)"
  exec python3 -m http.server "$PORT" --directory www
fi