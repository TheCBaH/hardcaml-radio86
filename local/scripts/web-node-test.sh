#!/bin/sh
# The Node tests of the web build (make web-wasm): the engine's shim, the page's renderer and download, the
# adapters of local/web/engine as js_of_ocaml and Melange build them against the native batched engine,
# and the console's worker of local/web/worker, whose exports are replayed natively, and whose every frame
# and note is the same under both. The call scripts, images, sessions and results are in the private tree.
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
    node --test local/web/test/shim.test.mjs local/web/test/renderer.test.mjs local/web/test/download.test.mjs local/web/test/pane.test.mjs local/web/test/keys.test.mjs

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

# the reads between the runs of the second and third sessions of a script leave the third's alone
interleaved() { # file
    awk '/^close/ { n++; next } /^run/ { r[n] = r[n] $0 "\n" } END { exit !(n == 3 && r[1] == r[2]) }' "$1" ||
        { echo "web-node-test: $1: reads changed a batch or a clock" >&2; exit 1; }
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
    grep -E '^(run|ram|rom|shadowed|close)' "$dir/$recipe.raw" > "$dir/$recipe.raw.both"
    grep -E '^(run|ram|rom|shadowed|close)' "$dir/$recipe.native" > "$dir/$recipe.native.both"
    same "$recipe: the C ABI and the native adapter" "$dir/$recipe.raw.both" "$dir/$recipe.native.both"
    # the recipes that are short enough for Cyclesim, the reference of every stop
    kinds="jsoo mel"
    if "$tool" recipes --cyclesim | grep -qx "$recipe"; then kinds="cyclesim $kinds"; fi
    for kind in $kinds; do
        run $kind $module adapter "$dir/$recipe.calls" > "$dir/$recipe.$kind"
        if [ "$kind" = cyclesim ]; then
            # it reads no ROM and no shadow flag: those lines say so, one for each of the native ones
            for k in native cyclesim; do
                grep -E '^(rom|shadowed)' "$dir/$recipe.$k" > "$dir/$recipe.$k.memory" || true
                grep -vE '^(rom|shadowed)' "$dir/$recipe.$k" > "$dir/$recipe.$k.rest"
            done
            sed -E 's/^(rom|shadowed) .*/\1 unavailable/' "$dir/$recipe.native.memory" > "$dir/$recipe.expected.memory"
            same "$recipe: what Cyclesim cannot read" "$dir/$recipe.expected.memory" "$dir/$recipe.cyclesim.memory"
            same "$recipe: the native and cyclesim adapters" "$dir/$recipe.native.rest" "$dir/$recipe.cyclesim.rest"
        else
            same "$recipe: the native and $kind adapters" "$dir/$recipe.native" "$dir/$recipe.$kind"
        fi
        [ "$recipe" != memory ] || interleaved "$dir/$recipe.$kind"
    done
    echo "web-node-test: $recipe: $(wc -l < "$dir/$recipe.native") calls, identical"
done

# a switched engine against one of the new tier from boot
for kind in native jsoo mel; do
    run $kind rk86 tiers > "$dir/tiers.$kind"
    ! grep -q DIFFERS "$dir/tiers.$kind"
    ! grep -q 'changes nothing: false' "$dir/tiers.$kind"
    same "tiers: the native and $kind builds" "$dir/tiers.native" "$dir/tiers.$kind"
done
echo "web-node-test: tiers: $(wc -l < "$dir/tiers.native") switches, as from boot"

# the console's loop switched in place against one of the new tier from boot
for kind in native jsoo mel; do
    run $kind rk86 retier > "$dir/retier.$kind"
    ! grep -q DIFFERS "$dir/retier.$kind"
    same "retier: the native and $kind builds" "$dir/retier.native" "$dir/retier.$kind"
done
echo "web-node-test: retier: $(wc -l < "$dir/retier.native") switched loops, as from boot"

# the ROM and the shadow flag of the native engine against the build's monitor and the decoder
run native rk86 memory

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
for kind in native jsoo mel; do
    for damage in rom shadow; do
        run $kind rk86 adapter --corrupt-$damage "$dir/memory.calls" > "$dir/memory.$kind.corrupt"
        if cmp -s "$dir/memory.native" "$dir/memory.$kind.corrupt"; then
            echo "web-node-test: $kind: a corrupted $damage read went unnoticed" >&2
            exit 1
        fi
    done
done

# an accessor that a run requires and the engine lacks fails the run, and so does one it expects absent
refused() { # what, kind, arguments of the adapter
    what=$1
    kind=$2
    shift 2
    if run "$kind" rk86 adapter "$@" "$dir/memory.calls" > /dev/null 2>&1; then
        echo "web-node-test: $kind: $what went unnoticed" >&2
        exit 1
    fi
}
for kind in native jsoo mel cyclesim; do
    refused "a missing RAM" $kind --without ram
done
for kind in native jsoo mel; do
    refused "a missing ROM" $kind --without rom
    refused "a missing shadow flag" $kind --without shadow
    refused "a ROM that is not expected" $kind --caps ram,shadow
    refused "a shadow flag that is not expected" $kind --caps ram,rom
done
refused "a ROM required of Cyclesim" cyclesim --caps ram,rom
refused "a shadow flag required of Cyclesim" cyclesim --caps ram,shadow
refused "RAM that Cyclesim is expected not to have" cyclesim --caps rom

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

session() { # scenario, build, program, live
    out=$dir/worker/$2.$4/$1
    mkdir -p "$out"
    case $1 in TETRIS1 | XONIX) cp "$dir/worker/$1.reference" "$out/reference.txt" ;; esac
    node local/web/test/worker.mjs --live "$4" "$root/_build/web/rk86.mjs" "$3" "$1" "$out"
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
for scenario in boot debug TETRIS1 XONIX; do
    for live in false true; do
        spawn "$dir/worker/$scenario.jsoo.$live" session $scenario jsoo \
            "$root/_build/default/$worker/rk86_worker_js.bc.js" $live
        spawn "$dir/worker/$scenario.mel.$live" session $scenario mel \
            "$root/_build/default/$worker/mel/out/$worker/mel/rk86_worker_mel.mjs" $live
    done
done
join
for scenario in boot debug TETRIS1 XONIX; do
    cat "$dir/worker/$scenario.jsoo".* "$dir/worker/$scenario.mel".*
done

# every frame and note of a workload, in order, on the machine's own clock: the same under both builds and by
# both kinds of round
turns() { # build, arguments of turns.mjs: options, workload, mode, output
    case $1 in
        jsoo) program=$root/_build/default/$worker/rk86_worker_js.bc.js ;;
        mel) program=$root/_build/default/$worker/mel/out/$worker/mel/rk86_worker_mel.mjs ;;
    esac
    shift
    options=
    while case $1 in --*) true ;; *) false ;; esac; do options="$options $1" && shift; done
    # shellcheck disable=SC2086
    node local/web/test/turns.mjs $options "$root/_build/web/rk86.mjs" "$program" "$@"
}

# two files of turns.mjs: what differs is said by its line only, for they hold screens
equal() { # what, files
    status=0
    cmp "$2" "$3" > "$dir/turns/cmp.log" 2>&1 || status=$?
    [ $status -eq 0 ] && return 0
    echo "web-node-test: $1 differ: $(sed 's/.*differ: //' "$dir/turns/cmp.log")" >&2
    exit 1
}

# a file without one of its frames, the first, a middle or the last, must differ from it
each_counts() { # file
    n=$(grep -c '^frame ' "$1")
    [ "$n" -ge 3 ] || { echo "web-node-test: $1: $n frames" >&2; exit 1; }
    for lost in 1 $((n / 2 + 1)) "$n"; do
        awk -v lost="$lost" '/^frame / && ++k == lost { next } { print }' "$1" > "$1.lost"
        status=0
        cmp -s "$1" "$1.lost" || status=$?
        [ $status -eq 1 ] || { echo "web-node-test: $1: lost frame $lost: cmp gave $status" >&2; exit 1; }
    done
}

# a game left at its title is no workload, though its tape has started
unstarted() { # workload
    status=0
    turns jsoo --no-start "$1" frames "$dir/turns/$1.unstarted" 2>&1 || status=$?
    [ $status -eq 4 ] || { echo "web-node-test: $1 at its title: turns gave $status" >&2; exit 1; }
}

mkdir -p "$dir/turns"
for workload in boot TETRIS1 XONIX; do
    for kind in jsoo mel; do
        spawn "$dir/turns/$workload.$kind.log" turns $kind --live=false --expect=general \
            $workload frames "$dir/turns/$workload.$kind"
        spawn "$dir/turns/$workload.$kind.live.log" turns $kind --live=true --expect=live \
            $workload frames "$dir/turns/$workload.$kind.live"
    done
done
for workload in TETRIS1 XONIX; do
    spawn "$dir/turns/$workload.unstarted.log" unstarted $workload
done
join
for workload in boot TETRIS1 XONIX; do
    equal "$workload: the frames under jsoo and mel" "$dir/turns/$workload.jsoo" "$dir/turns/$workload.mel"
    for kind in jsoo mel; do
        equal "$workload: the frames of general and live rounds under $kind" \
            "$dir/turns/$workload.$kind" "$dir/turns/$workload.$kind.live"
    done
    each_counts "$dir/turns/$workload.jsoo"
    cat "$dir/turns/$workload.jsoo.log"
done
