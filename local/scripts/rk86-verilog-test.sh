#!/bin/sh
# The emitted Verilog of the RK86 test top under Verilator against Cyclesim: the boot to the monitor
# prompt, the status read that waits on READY while a second master takes the bus, and the boot under
# DMA requests until the controller has run a while. Cyclesim records the inputs it applied and the
# Verilator bench replays them over the same RAM image. Both waveforms are observed through their
# bindings, exported and replayed, and their events, commit streams, status reads and CPU registers
# must be identical. Everything written holds ROM bytes: it stays under out/rk86/private, and only
# counts and verdicts are printed.
# usage: rk86-verilog-test.sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/rk86/private/verilator
run="opam exec -- dune exec --no-print-directory --"
cd "$root"
bench=$(local/scripts/rk86-verilator-build.sh "$out")

parity() { # directory
    $run rk86_observe parity --binding top-min --trace "$1/cyclesim.vcd" \
        --other-binding top-min-verilator --other "$1/verilator.vcd"
}

for scenario in boot-to-prompt status-read-ready-grant dma-bursts; do
    d=$out/$scenario
    rm -rf "${d:?}"
    mkdir -p "$d"
    echo "rk86-verilog-test: $scenario"
    $run rk86_run run --scenario "$scenario" --vcd "$d/cyclesim.vcd" --stim-out "$d/stim.txt" \
        --ram-out "$d/ram.bin"
    "$bench" "+stim=$d/stim.txt" "+image=$d/ram.bin" "+vcd=$d/verilator.vcd"
    $run rk86_observe observe --binding top-min --trace "$d/cyclesim.vcd" \
        --export "$d/cyclesim.export"
    $run rk86_observe observe --binding top-min-verilator --trace "$d/verilator.vcd" \
        --export "$d/verilator.export"
    $run rk86_observe replay "$d/cyclesim.export"
    $run rk86_observe replay "$d/verilator.export"
    parity "$d"
    rm -r "${d:?}/cyclesim.export" "${d:?}/verilator.export"
done

# the comparison does fail: the same inputs over a RAM image whose byte at 2000, which the second
# master reads, is changed
d=$out/status-read-ready-grant
cp "$d/ram.bin" "$d/planted.bin"
printf '\001' | dd of="$d/planted.bin" bs=1 seek=8192 conv=notrunc 2> /dev/null
"$bench" "+stim=$d/stim.txt" "+image=$d/planted.bin" "+vcd=$d/verilator.vcd"
if parity "$d" > "$d/planted.txt"; then
    echo "rk86-verilog-test: a changed RAM image was not noticed" >&2
    exit 1
fi
grep -q '^commit stream: DIFFER' "$d/planted.txt"
# the waveforms of the long runs are large
rm "${out:?}"/*/*.vcd
echo "rk86-verilog-test: ok"
