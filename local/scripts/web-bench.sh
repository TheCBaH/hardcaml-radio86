#!/bin/sh
# The throughput of the engine, its decoding and the console's loop under the native build and under
# js_of_ocaml and Melange in Node, and the size of the two JavaScript builds, all optimised (make
# web-wasm builds the module).
# usage: web-bench.sh [clocks]   (RK86_OUT as make web-bench sets it)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
clocks=${1:-16000000}
# the native engine is built under TMPDIR, which must be in the private tree
TMPDIR=${RK86_OUT:?}/rk86/private/tmp
export TMPDIR
mkdir -p "$TMPDIR"

bench=local/web/engine/bench
opam exec -- dune build --profile release --build-dir _build-release \
    ./$bench/engine_bench_native.exe ./$bench/engine_bench_js.bc.js @$bench/mel/melange
build=_build-release/default/$bench
jsoo=$build/engine_bench_js.bc.js
mel=$build/mel/out/$bench/mel/engine_bench_mel.mjs

echo "native"
"$build/engine_bench_native.exe" "$clocks"
echo "js_of_ocaml"
node local/web/test/run.mjs _build/web/rk86.mjs "$jsoo" "$clocks"
echo "melange"
node local/web/test/run.mjs _build/web/rk86.mjs "$mel" "$clocks"

node local/web/test/bundle-size.mjs js_of_ocaml "$jsoo"
node local/web/test/bundle-size.mjs melange "$mel"
