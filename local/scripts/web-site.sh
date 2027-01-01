#!/bin/sh
# The site of the web console, _build/web/site: the page, the worker's js_of_ocaml build, the module of
# make web-wasm and the hosted ROM files. It holds ROM bytes: only web-site-check.sh says what of it may
# be published.
# usage: web-site.sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
out=$root/_build/web/site
worker=local/web/worker/rk86_worker_js.bc.js
emulator=thirdparty/emu80v4/dist/rk86

opam exec -- dune build --profile release --build-dir _build-release "./$worker"
rm -rf "$out"
mkdir -p "$out/roms" "$out/tapes"
for file in index.html styles.css main.mjs renderer.mjs download.mjs keys.mjs pane.mjs worker.mjs worker_host.mjs; do
    cp "local/web/app/$file" "$out/$file"
done
cp local/web/wasm/rk86_engine.mjs _build/web/rk86.mjs _build/web/rk86.wasm "$out/"
# dune's outputs are read-only
cat "_build-release/default/$worker" > "$out/rk86_worker.js"
cp "$emulator/sgr.bin" "$out/roms/"
cp "$emulator/sdcard/GAMES/TETRIS1.RK" "$emulator/sdcard/GAMES/XONIX.RK" "$out/tapes/"
commit=${RK86_COMMIT:-$(git rev-parse HEAD 2> /dev/null || echo unknown)}
for file in about.html.in:about.html worker.mjs:worker.mjs; do
    sed "s/@COMMIT@/$commit/g" "local/web/app/${file%:*}" > "$out/${file#*:}"
done
echo "web-site: $out"
