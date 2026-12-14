#!/bin/sh
# The call scripts (local/rk86/engine/callscript): each recipe is recorded on the native engine and
# replayed, with byte-identical results. The scripts, images and results are in the private tree.
# usage: web-callscript.sh   (RK86_OUT and TMPDIR as make web-callscript sets them)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
dir=${RK86_OUT:?}/rk86/private/callscript
rm -rf "$dir"
mkdir -p "$dir"
opam exec -- dune build local/rk86/engine/callscript/rk86_callscript.exe
tool=$root/_build/default/local/rk86/engine/callscript/rk86_callscript.exe

for recipe in $("$tool" recipes); do
    "$tool" record "$recipe" "$dir" > "$dir/$recipe.recorded"
    "$tool" replay "$dir/$recipe.calls" > "$dir/$recipe.native"
    cmp "$dir/$recipe.recorded" "$dir/$recipe.native"
    echo "web-callscript: $recipe: $(wc -l < "$dir/$recipe.native") calls, identical"
done
