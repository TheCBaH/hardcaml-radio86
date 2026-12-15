#!/bin/sh
# The Node tests of the web build (make web-wasm): the engine's shim, the page's renderer and download, the
# adapters of local/web/engine as js_of_ocaml and Melange build them against the native batched engine,
# and the console's worker of local/web/worker, whose exports are replayed natively. The call scripts,
# images, sessions and results are in the private tree.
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
    node --test local/web/test/shim.test.mjs local/web/test/renderer.test.mjs local/web/test/download.test.mjs

check=local/web/engine/check
opam exec -- dune build local/rk86/engine/callscript/rk86_callscript.exe \
    ./$check/engine_check_native.exe ./$check/engine_check_cyclesim.exe ./$check/engine_check_js.bc.js \
    @$check/mel/melange
tool=$root/_build/default/local/rk86/engine/callscript/rk86_callscript.exe
build=$root/_build/default/$check

run() { # build, module, arguments of the check program
    kind=$1
    wasm=$root/_build/web/$2.mjs
    shift 2
    case $kind in
        native) "$build/engine_check_native.exe" "$@" ;;
        cyclesim) "$build/engine_check_cyclesim.exe" "$@" ;;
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
    # the recipes that are short enough for Cyclesim, the reference of every stop
    kinds="jsoo mel"
    if "$tool" recipes --cyclesim | grep -qx "$recipe"; then kinds="cyclesim $kinds"; fi
    for kind in $kinds; do
        run $kind $module adapter "$dir/$recipe.calls" > "$dir/$recipe.$kind"
        same "$recipe: the native and $kind adapters" "$dir/$recipe.native" "$dir/$recipe.$kind"
    done
    echo "web-node-test: $recipe: $(wc -l < "$dir/$recipe.native") calls, identical"
done

# a wrong byte read from RAM or a wrong hit bit must not pass, though every batch agrees
for kind in jsoo mel; do
    run $kind rk86 adapter --corrupt-read "$dir/boot.calls" > "$dir/boot.$kind.corrupt"
    if cmp -s "$dir/boot.native" "$dir/boot.$kind.corrupt"; then
        echo "web-node-test: $kind: a corrupted read went unnoticed" >&2
        exit 1
    fi
done
for kind in cyclesim jsoo mel; do
    run $kind rk86 adapter --corrupt-hits "$dir/hits.calls" > "$dir/hits.$kind.corrupt"
    if cmp -s "$dir/hits.native" "$dir/hits.$kind.corrupt"; then
        echo "web-node-test: $kind: a corrupted hit set went unnoticed" >&2
        exit 1
    fi
done

# the console's loop over each adapter against the native one, at several slices: the script's clocks
# are matched, so the outputs are equal. The runs go in batches of the machine's cores.
pids=
running=0
join() {
    for pid in $pids; do wait "$pid"; done
    pids=
    running=0
}
spawn() { # output, then a command
    out=$1
    shift
    "$@" > "$out" &
    pids="$pids $!"
    running=$((running + 1))
    [ $running -lt "$(nproc)" ] || join
}

spawn "$dir/loop.native" run native rk86 loop 160000 fixed
for boundary in 31 32; do
    spawn "$dir/loop$boundary.native" run native rk86-test loop-seeded $boundary 160000 fixed
done
for kind in jsoo mel; do
    for slice in 1000 160000 1000000; do
        for mode in fixed adaptive; do
            spawn "$dir/loop.$kind.$slice.$mode" run $kind rk86 loop $slice $mode
        done
    done
    for boundary in 31 32; do
        for mode in fixed adaptive; do
            spawn "$dir/loop$boundary.$kind.$mode" run $kind rk86-test loop-seeded $boundary 160000 $mode
        done
    done
done
join

for kind in jsoo mel; do
    for slice in 1000 160000 1000000; do
        for mode in fixed adaptive; do
            same "loop at $slice $mode: the native and $kind builds" \
                "$dir/loop.native" "$dir/loop.$kind.$slice.$mode"
        done
    done
    echo "web-node-test: loop: $kind identical at slices 1000, 160000 and 1000000, fixed and adaptive"
    for boundary in 31 32; do
        for mode in fixed adaptive; do
            same "loop across 2^$boundary, $mode: the native and $kind builds" \
                "$dir/loop$boundary.native" "$dir/loop$boundary.$kind.$mode"
        done
        echo "web-node-test: loop: $kind identical across 2^$boundary"
    done
done

# the worker under each build, driven as the page drives it: the frames it posted against a native
# replay of the session it exported. A tape must also reach the screen of a native run that has it as
# its image from power on.
worker=local/web/worker
opam exec -- dune build ./$worker/rk86_worker_js.bc.js @$worker/mel/melange \
    local/bin/rk86_console.exe local/bin/rk86_cells_check.exe
check_cells=$root/_build/default/local/bin/rk86_cells_check.exe

session() { # scenario, build, program
    out=$dir/worker/$2/$1
    mkdir -p "$out"
    [ "$1" = boot ] || cp "$dir/worker/$1.reference" "$out/reference.txt"
    node local/web/test/worker.mjs "$root/_build/web/rk86.mjs" "$3" "$1" "$out"
    # one for each export: session.tar with frames.txt, and those with a suffix
    for tar in "$out"/session*.tar; do
        frames=${tar%.tar}.txt
        "$check_cells" --engine batched --bundle "$tar" --frames "$out/frames${frames#"$out/session"}"
    done
}

mkdir -p "$dir/worker"
for tape in TETRIS1 XONIX; do
    spawn "$dir/worker/$tape.console" local/scripts/web-reference.sh $tape "$dir/worker/$tape.reference"
done
join
for scenario in boot TETRIS1 XONIX; do
    spawn "$dir/worker/$scenario.jsoo" session $scenario jsoo \
        "$root/_build/default/$worker/rk86_worker_js.bc.js"
    spawn "$dir/worker/$scenario.mel" session $scenario mel \
        "$root/_build/default/$worker/mel/out/$worker/mel/rk86_worker_mel.mjs"
done
join
for scenario in boot TETRIS1 XONIX; do
    cat "$dir/worker/$scenario.jsoo" "$dir/worker/$scenario.mel"
done
