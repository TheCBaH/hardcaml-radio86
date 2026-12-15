#!/bin/sh
# The site of make web-site in headless Chromium (local/web/e2e), its exported session replayed
# natively. The sessions and screens are in the private tree.
# usage: web-e2e.sh   (RK86_OUT as make web-e2e sets it)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
dir=${RK86_OUT:?}/rk86/private/e2e
# the native engine is built under TMPDIR, which must be in the private tree
TMPDIR=$RK86_OUT/rk86/private/tmp
export TMPDIR
rm -rf "$dir"
mkdir -p "$dir" "$TMPDIR"

opam exec -- dune build local/bin/rk86_console.exe local/bin/rk86_cells_check.exe
for tape in TETRIS1 XONIX; do
    local/scripts/web-reference.sh $tape "$dir/$tape.reference"
done

# the image's global playwright; Chromium's sockets need a shorter TMPDIR than ours
env -u TMPDIR NODE_PATH="$(npm root -g)" node local/web/e2e/site.mjs _build/web/site "$dir"
for suffix in -blur ""; do
    _build/default/local/bin/rk86_cells_check.exe --engine batched --bundle "$dir/session$suffix.tar" \
        --frames "$dir/frames$suffix.txt"
done
