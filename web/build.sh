#!/bin/sh
# Builds the browser simulator: the real controller + physics, compiled to WebAssembly.
# Serve the web/ folder afterwards, e.g.  python3 -m http.server -d web
set -e
cd "$(dirname "$0")/.."
GOOS=js GOARCH=wasm go build -trimpath -ldflags="-s -w" -o web/coffee.wasm ./cmd/websim
root=$(go env GOROOT)
cp "$root/lib/wasm/wasm_exec.js" web/ 2>/dev/null || cp "$root/misc/wasm/wasm_exec.js" web/
ls -l web/coffee.wasm
