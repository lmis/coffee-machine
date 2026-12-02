#!/bin/sh
# Builds the browser test bench: firmware, touchscreen and physics compiled to WebAssembly.
# Serve the web/ folder afterwards, e.g.  python3 -m http.server -d web
set -e
cd "$(dirname "$0")/.."
GOOS=js GOARCH=wasm go build -trimpath -ldflags="-s -w" -o web/coffee.wasm ./cmd/websim
cp "$(go env GOROOT)/lib/wasm/wasm_exec.js" web/
ls -l web/coffee.wasm
