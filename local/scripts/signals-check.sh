#!/bin/sh
# Every signal registry against a waveform its producer writes now: local/manifest.json (the System
# top in Cyclesim), thirdparty/vm80a/manifest.json (the released vm80a_sim) and the bindings of
# observatory/rk86/bindings.ml. A binding without a waveform here fails: add its producer.
# usage: signals-check.sh <release dir printed by retrocpu-fetch.sh>
set -eu
rel=$(echo "$1"/retrocpu-vm80a-sim-*)
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/signals
run="opam exec -- dune exec --no-print-directory --"
mkdir -p "$out"
cd "$root"

fx=$rel/fixtures
$run i8080_rtl_run run --hex --image "$fx/mvi-sta-hlt.run.img" --stim "$fx/mvi-sta-hlt.stim" \
    --vcd "$out/cpu.vcd" > /dev/null
args=$(sed -e "s|@A@|$fx|g; s|@O@|$out|g" "$fx/mvi-sta-hlt.args")
# shellcheck disable=SC2086
"$rel/bin/vm80a_sim" $args +fst="$out/vm80a.fst" > /dev/null 2>&1
$run ./observatory/test/rk86_fixture_vcd.exe "$out/fixture.vcd"
# the RK86 tops run the monitor: their waveforms hold ROM bytes
rk86=$root/out/rk86/private/signals
mkdir -p "$rk86"
$run ./local/bin/rk86_run.exe run --cycles 2000 --vcd "$rk86/top-min.vcd" \
    --stim-out "$rk86/stim.txt" --ram-out "$rk86/ram.bin" > /dev/null
bench=$(local/scripts/rk86-verilator-build.sh "$root/out/rk86/private/verilator")
"$bench" "+stim=$rk86/stim.txt" "+image=$rk86/ram.bin" "+vcd=$rk86/top-min-verilator.vcd"

check() {
    $run ./local/bin/signals_check.exe --cpu-manifest local/manifest.json \
        --vm80a-manifest thirdparty/vm80a/manifest.json "$@"
}
check cpu="$out/cpu.vcd" vm80a="$out/vm80a.fst" fixture="$out/fixture.vcd" \
    top-min="$rk86/top-min.vcd" top-min-verilator="$rk86/top-min-verilator.vcd"

# the command does fail: the waveform of another producer, and a registry without a waveform
if check cpu="$out/vm80a.fst" vm80a="$out/vm80a.fst" > "$out/planted.txt" 2>&1; then
    echo "signals-check: a wrong waveform and a missing one were accepted" >&2
    exit 1
fi
grep -q '^signals-check: fixture: no waveform of its producer$' "$out/planted.txt"
grep -q '^a: outputs.a (width 16) is not declared$' "$out/planted.txt"
echo "signals-check: ok"
