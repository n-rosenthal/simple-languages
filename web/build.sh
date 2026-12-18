#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
wasm-pack build web --target web --out-dir www/pkg --release

if [ "${1:-}" = "serve" ]; then
  echo "http://127.0.0.1:8080"
  exec python3 -m http.server 8080 -d web/www
fi
