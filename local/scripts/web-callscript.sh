#!/bin/sh
# The call scripts (local/rk86/engine/callscript): each recipe is recorded on the native engine, then
# replayed natively and by the WebAssembly build under Node (make web-wasm); every call must return the
# same. The scripts, images, results and dumps are in the private tree.
# usage: web-callscript.sh   (RK86_OUT as make web-callscript sets it)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
dir=${RK86_OUT:?}/rk86/private/callscript
# the native engine is built under TMPDIR, which must be in the private tree
TMPDIR=$RK86_OUT/rk86/private/tmp
export TMPDIR
rm -rf "$dir"
mkdir -p "$dir/dump" "$TMPDIR"
opam exec -- dune build local/rk86/engine/callscript/rk86_callscript.exe
tool=$root/_build/default/local/rk86/engine/callscript/rk86_callscript.exe
driver=$root/local/web/wasm/callscript.mjs

# the recipes that move the clock run on the test build
module_of() { # script
    if grep -q '^seed ' "$1"; then
        echo "$root/_build/web/rk86-test.mjs"
    else
        echo "$root/_build/web/rk86.mjs"
    fi
}

# fails with the first line where the builds differ, their results there and the bytes dumped
same() { # recipe
    cmp -s "$dir/$1.native" "$dir/$1.wasm" && return 0
    line=$(diff "$dir/$1.native" "$dir/$1.wasm" | sed -n '1s/[acd,].*//p')
    echo "web-callscript: $1: the builds differ at line $line; call, native, wasm:" >&2
    for file in "$dir/$1.calls" "$dir/$1.native" "$dir/$1.wasm"; do
        sed -n "${line}p" "$file" >&2
    done
    "$tool" replay --dump "$line" "$dir/dump" "$dir/$1.calls" > /dev/null
    node "$driver" --dump "$line" "$dir/dump" "$(module_of "$dir/$1.calls")" "$dir/$1.calls" > /dev/null
    exit 1
}

for recipe in $("$tool" recipes); do
    "$tool" record "$recipe" "$dir" > "$dir/$recipe.recorded"
    "$tool" replay "$dir/$recipe.calls" > "$dir/$recipe.native"
    cmp "$dir/$recipe.recorded" "$dir/$recipe.native"
    node "$driver" "$(module_of "$dir/$recipe.calls")" "$dir/$recipe.calls" > "$dir/$recipe.wasm"
    same "$recipe"
    # passing over the quiet clocks returns the same
    "$tool" replay --skip "$dir/$recipe.calls" > "$dir/$recipe.native-skip"
    node "$driver" --skip "$(module_of "$dir/$recipe.calls")" "$dir/$recipe.calls" > "$dir/$recipe.wasm-skip"
    for build in native-skip wasm-skip; do
        cmp "$dir/$recipe.native" "$dir/$recipe.$build" || {
            echo "web-callscript: $recipe: $build differs from a run of every clock" >&2
            exit 1
        }
    done
    echo "web-callscript: $recipe: $(wc -l < "$dir/$recipe.native") calls, identical"
done

# the engine alone over 16 M clocks of the console tier: clocks per second of each build
"$tool" replay --time "$dir/bench.calls" > /dev/null
node "$driver" --time "$(module_of "$dir/bench.calls")" "$dir/bench.calls" > /dev/null

# a wrong byte read from RAM must not pass, though every batch agrees
node "$driver" --corrupt-read "$(module_of "$dir/boot.calls")" "$dir/boot.calls" > "$dir/boot.corrupt"
if cmp -s "$dir/boot.native" "$dir/boot.corrupt"; then
    echo "web-callscript: a corrupted read went unnoticed" >&2
    exit 1
fi

# a wrong hit bit must not pass either
node "$driver" --corrupt-hits "$(module_of "$dir/hits.calls")" "$dir/hits.calls" > "$dir/hits.corrupt"
if cmp -s "$dir/hits.native" "$dir/hits.corrupt"; then
    echo "web-callscript: a corrupted hit set went unnoticed" >&2
    exit 1
fi

# a wrong ROM byte or shadow flag must not pass either, and reads between runs change no batch
for damage in rom shadow; do
    node "$driver" --corrupt-$damage "$(module_of "$dir/memory.calls")" "$dir/memory.calls" > "$dir/memory.corrupt"
    if cmp -s "$dir/memory.native" "$dir/memory.corrupt"; then
        echo "web-callscript: a corrupted $damage read went unnoticed" >&2
        exit 1
    fi
done
for file in "$dir/memory.native" "$dir/memory.wasm"; do
    awk '/^close/ { n++; next } /^run/ { r[n] = r[n] $0 "\n" } END { exit !(n == 3 && r[1] == r[2]) }' "$file" || {
        echo "web-callscript: $file: reads changed a batch or a clock" >&2
        exit 1
    }
done
