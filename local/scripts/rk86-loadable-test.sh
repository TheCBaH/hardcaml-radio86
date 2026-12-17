#!/bin/sh
# The loadable-ROM build of the machine, which is not shipped (design D7): the gates that run apart from
# the unit tests of its circuit (dune runtest). Under Verilator, the stub takes the monitor and the font
# only if their SHA-1 are right, and the same call scripts as the shipped build's give the same results
# with the ROMs loaded and with no font (the console is font-blind). Under Cyclesim, the dots of the video
# path are those of the constant build through RESET and a tape, and differ with no font. The call
# scripts, the images and the results hold ROM bytes or screens: they stay in the private tree, and
# only counts and verdicts are printed.
# usage: rk86-loadable-test.sh   (RK86_OUT as make rk86-loadable-test sets it)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
dir=${RK86_OUT:?}/rk86/private/loadable
# the engines are built under TMPDIR, which must be in the private tree before dune starts
TMPDIR=$RK86_OUT/rk86/private/tmp
export TMPDIR
rm -rf "$dir"
mkdir -p "$dir" "$TMPDIR"

opam exec -- dune build @local/rk86/loadable/gates/rk86_loadable
opam exec -- dune build local/rk86/engine/callscript/rk86_callscript.exe
tool=$root/_build/default/local/rk86/engine/callscript/rk86_callscript.exe

# the recipes of the call scripts but the one that times the engine alone
for recipe in $("$tool" recipes | grep -vx bench); do
    "$tool" record "$recipe" "$dir" > "$dir/$recipe.recorded"
    "$tool" replay "$dir/$recipe.calls" > "$dir/$recipe.constant"
    "$tool" replay --roms loadable "$dir/$recipe.calls" > "$dir/$recipe.loadable"
    "$tool" replay --roms zero-font "$dir/$recipe.calls" > "$dir/$recipe.zero-font"
    for build in loadable zero-font; do
        cmp -s "$dir/$recipe.constant" "$dir/$recipe.$build" || {
            line=$(diff "$dir/$recipe.constant" "$dir/$recipe.$build" | sed -n '1s/[acd,].*//p')
            echo "rk86-loadable-test: $recipe: the $build build differs at line $line" >&2
            exit 1
        }
    done
    echo "rk86-loadable-test: $recipe: $(wc -l < "$dir/$recipe.constant") calls, identical with the ROMs loaded and with no font"
done
