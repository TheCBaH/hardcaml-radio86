#!/bin/sh
# Long runs of the RK86 under Verilator: each case's RAM image goes in through the simulation build's
# loader and its keys are typed by a script, for a number of CRTC fields, with no waveform. The
# fields are dumped, and the last must be the screen Cyclesim shows at the case's checkpoint
# (rk86_run reference). Everything written holds ROM bytes and screens and stays under
# out/rk86/private/long; only counts, times and verdicts are printed.
# usage: rk86-verilator.sh [-n fields] [case...]    (default: 150 fields of boot and go_break)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
fields=150
if [ "${1:-}" = -n ]; then
    fields=$2
    shift 2
fi
[ $# -gt 0 ] || set -- boot go_break
out=$root/out/rk86/private/long
run="opam exec -- dune exec --no-print-directory --"
cd "$root"
mkdir -p "$out"
bench=$(local/scripts/rk86-verilator-build.sh "$out" frames)
for name in "$@"; do
    echo "rk86-verilator: $name, $fields fields"
    case=local/rk86/cases/$name.case
    $run rk86_run bench-plan "$case" --out "$out"
    "$bench" "+image=$out/$name.ram" "+keys=$out/$name.keys" "+frames=$fields" \
        "+dump=$out/$name.fields" "+screen=$out/$name.screen"
    $run rk86_run reference "$case" --out "$out"
    cmp "$out/$name.screen" "$out/$name.rtl.sel" ||
        { echo "rk86-verilator: $name: the last field is not Cyclesim's" >&2; exit 1; }
    echo "rk86-verilator: $name: the last field is Cyclesim's, $(wc -c < "$out/$name.fields") bytes dumped"
done
# and without its keys the run shows another screen
name=go_break
"$bench" "+image=$out/$name.ram" "+frames=$fields" "+screen=$out/unkeyed.screen" > /dev/null
if cmp -s "$out/unkeyed.screen" "$out/$name.rtl.sel"; then
    echo "rk86-verilator: a run without keys shows the screen of one with them" >&2
    exit 1
fi
echo "rk86-verilator: ok"
