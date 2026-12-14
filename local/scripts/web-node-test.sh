#!/bin/sh
# The Node tests of the WebAssembly engine (make web-wasm): the shim, and the adapters of
# local/web/engine as js_of_ocaml and Melange build them against the native batched engine. The
# call scripts, images and results are in the private tree.
# usage: web-node-test.sh   (RK86_OUT as make web-node-test sets it)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
dir=${RK86_OUT:?}/rk86/private/adapter
# the native engine is built under TMPDIR, which must be in the private tree
TMPDIR=$RK86_OUT/rk86/private/tmp
export TMPDIR
rm -rf "$dir"
mkdir -p "$dir" "$TMPDIR"

RK86_MODULE=$root/_build/web/rk86.mjs RK86_TEST_MODULE=$root/_build/web/rk86-test.mjs \
    node --test local/web/test/shim.test.mjs

check=local/web/engine/check
opam exec -- dune build local/rk86/engine/callscript/rk86_callscript.exe \
    ./$check/engine_check_native.exe ./$check/engine_check_js.bc.js @$check/mel/melange
tool=$root/_build/default/local/rk86/engine/callscript/rk86_callscript.exe
build=$root/_build/default/$check

run() { # build, module, arguments of the check program
    kind=$1
    wasm=$root/_build/web/$2.mjs
    shift 2
    case $kind in
        native) "$build/engine_check_native.exe" "$@" ;;
        jsoo) node local/web/test/run.mjs "$wasm" "$build/engine_check_js.bc.js" "$@" ;;
        mel) node local/web/test/run.mjs "$wasm" "$build/mel/out/$check/mel/engine_check_mel.mjs" "$@" ;;
    esac
}

same() { # what, expected, actual
    cmp -s "$2" "$3" && return 0
    echo "web-node-test: $1 differ:" >&2
    diff "$2" "$3" | head -10 >&2
    exit 1
}

for recipe in $("$tool" recipes); do
    [ "$recipe" = bench ] && continue
    "$tool" record "$recipe" "$dir" > "$dir/$recipe.raw"
    # the recipes that move the clock run on the test build
    module=rk86
    if grep -q '^seed ' "$dir/$recipe.calls"; then module=rk86-test; fi
    run native $module adapter "$dir/$recipe.calls" > "$dir/$recipe.native"
    # the calls whose results both levels print
    grep -E '^(run|ram|close)' "$dir/$recipe.raw" > "$dir/$recipe.raw.both"
    grep -E '^(run|ram|close)' "$dir/$recipe.native" > "$dir/$recipe.native.both"
    same "$recipe: the C ABI and the native adapter" "$dir/$recipe.raw.both" "$dir/$recipe.native.both"
    for kind in jsoo mel; do
        run $kind $module adapter "$dir/$recipe.calls" > "$dir/$recipe.$kind"
        same "$recipe: the native and $kind adapters" "$dir/$recipe.native" "$dir/$recipe.$kind"
    done
    echo "web-node-test: $recipe: $(wc -l < "$dir/$recipe.native") calls, identical"
done

# a wrong byte read from RAM must not pass, though every batch agrees
for kind in jsoo mel; do
    run $kind rk86 adapter --corrupt-read "$dir/boot.calls" > "$dir/boot.$kind.corrupt"
    if cmp -s "$dir/boot.native" "$dir/boot.$kind.corrupt"; then
        echo "web-node-test: $kind: a corrupted read went unnoticed" >&2
        exit 1
    fi
done
