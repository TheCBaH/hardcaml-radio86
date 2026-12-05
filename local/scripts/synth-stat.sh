#!/bin/sh
# Synthesis figures of the emitted Verilog under yosys: cells, flip-flops and logic depth after the
# generic `synth`, and LUTs, flip-flops and RAM after `synth_ice40`, for i8080_core and i8080_system.
# usage: synth-stat.sh [i8080_rtl_run command]   (default: the one dune builds here)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/synth
run=${1:-opam exec -- dune exec --no-print-directory -- i8080_rtl_run}
mkdir -p "$out"

for top in core system; do
    v=$out/i8080_$top.v
    $run verilog --top $top --output "$v"
    yosys -q -l "$out/$top.generic.log" -p "read_verilog $v; synth -top i8080_$top; ltp -noff; stat" > /dev/null
    yosys -q -l "$out/$top.ice40.log" -p "read_verilog $v; synth_ice40 -top i8080_$top; stat" > /dev/null
    depth=$(sed -n 's/^Longest topological path in .* (length=\([0-9]*\)):$/\1/p' "$out/$top.generic.log" | tail -n 1)
    # each log has the synth script's own statistics and ours: read the last block only
    last() { tac "$1" | sed '/Printing statistics/q' | tac; }
    last "$out/$top.generic.log" > "$out/$top.generic.stat"
    last "$out/$top.ice40.log" > "$out/$top.ice40.stat"
    cells=$(sed -n 's/^ *Number of cells: *\([0-9]*\)$/\1/p' "$out/$top.generic.stat")
    ffs=$(awk '$1 ~ /^\$_S?DFF/ { n += $2 } END { print n + 0 }' "$out/$top.generic.stat")
    luts=$(awk '$1 == "SB_LUT4" { n += $2 } END { print n + 0 }' "$out/$top.ice40.stat")
    iffs=$(awk '$1 ~ /^SB_DFF/ { n += $2 } END { print n + 0 }' "$out/$top.ice40.stat")
    carry=$(awk '$1 == "SB_CARRY" { n += $2 } END { print n + 0 }' "$out/$top.ice40.stat")
    ram=$(awk '$1 ~ /^SB_RAM/ { n += $2 } END { print n + 0 }' "$out/$top.ice40.stat")
    printf 'i8080_%s: generic %s cells, %s flip-flops, depth %s; ice40 %s LUT4, %s DFF, %s CARRY, %s RAM40\n' \
        "$top" "$cells" "$ffs" "$depth" "$luts" "$iffs" "$carry" "$ram"
done
