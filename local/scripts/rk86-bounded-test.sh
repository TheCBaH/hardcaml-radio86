#!/bin/sh
# The memory of the analysis of a long run: the go_break case runs under Verilator for a number of fields
# with its waveform, and the waveform is exported and replayed (rk86_observe observe --export and replay),
# run through the models, and run in lockstep with Rivet's model. Each reports its peak resident set
# (--report-rss), which must stay under a fixed bound however long the trace is. A waveform of a
# field is about 11 MB and its export doubles it, and the events are 400 MB for 35: the run is deleted
# as it goes, the figures are printed. Everything holds ROM bytes: it stays under out/rk86/private.
# usage: rk86-bounded-test.sh [fields]    (default 30)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
fields=${1:-30}
bound_kb=${RK86_BOUND_KB:-100000}
out=$root/out/rk86/private/bounded
run="opam exec -- dune exec --no-print-directory --"
cd "$root"
rm -rf "$out"
mkdir -p "$out"
bench=$(local/scripts/rk86-verilator-build.sh "$root/out/rk86/private/long" frames)
$run rk86_run bench-plan local/rk86/cases/go_break.case --out "$out"
"$bench" "+image=$out/go_break.ram" "+keys=$out/go_break.keys" "+frames=$fields" "+vcd=$out/trace.vcd"
echo "rk86-bounded-test: $fields fields, a waveform of $(wc -c < "$out/trace.vcd") bytes, bound $bound_kb kB"

# the peak of a command, from its --report-rss line
peak() { # label, command...
    label=$1
    shift
    "$@" > "$out/stdout" 2> "$out/stderr" || { cat "$out/stdout" "$out/stderr" >&2; exit 1; }
    kb=$(sed -n 's/^peak rss \([0-9]*\) kB$/\1/p' "$out/stderr")
    [ -n "$kb" ] || { echo "rk86-bounded-test: $label: no peak reported" >&2; exit 1; }
    echo "rk86-bounded-test: $label: peak $kb kB"
    [ "$kb" -lt "$bound_kb" ] || { echo "rk86-bounded-test: $label: over the bound" >&2; exit 1; }
}
rk() { $run rk86_observe "$@"; }

peak observe-export rk observe --binding top-verilator --trace "$out/trace.vcd" --export "$out/export" --report-rss
echo "rk86-bounded-test: export: $(du -sk "$out/export" | cut -f1) kB, events.jsonl $(wc -c < "$out/export/events.jsonl") bytes"
peak replay rk replay "$out/export" --report-rss
rm -r "${out:?}/export"
peak models rk observe --binding top-verilator --trace "$out/trace.vcd" --ram "$out/go_break.ram" \
    --out "$out/models" --report-rss
peak lockstep rk lockstep --binding top-verilator --trace "$out/trace.vcd" --ram "$out/go_break.ram" --report-rss
cat "$out/stdout"
rm -r "$out/trace.vcd" "$out/models"
echo "rk86-bounded-test: ok"
