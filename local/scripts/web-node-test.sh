#!/bin/sh
# The Node tests of the WebAssembly engine (make web-wasm).
# usage: web-node-test.sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"

RK86_MODULE=$root/_build/web/rk86.mjs node --test local/web/test/shim.test.mjs
