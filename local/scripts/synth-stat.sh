#!/bin/sh
# Synthesis figures of the emitted Verilog under yosys: cells, flip-flops and logic depth after the
# generic `synth`, LUTs, flip-flops and RAM after `synth_ice40`, and after `synth_xilinx -family xc7`
# with the share of an XC7A35T (the Arty A7-35T's Artix-7: 20800 LUTs, 41600 flip-flops), for
# i8080_core and i8080_system.
# usage: synth-stat.sh [i8080_rtl_run command]   (default: the one dune builds here)
# ($YOSYS replaces the yosys on PATH, which the devcontainer image takes from devcontainer.openxc7)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/synth
yosys=${YOSYS:-yosys}
run=${1:-opam exec -- dune exec --no-print-directory -- i8080_rtl_run}
mkdir -p "$out"
"$yosys" -V

fail() {
    echo "synth-stat: $*" >&2
    exit 1
}

# "<type> <count>" for each cell type of a statistics block. Fails unless the block is of one module and
# its types add up to its cell total, so that another layout cannot read as zeros.
types() {
    awk '
        /^=== / { modules++ }
        NF == 2 && $2 == "cells" { total = $1; list = 1; next }
        list && NF == 2 && $1 ~ /^[0-9]+$/ { sum += $1; print $2, $1; next }
        { list = 0 }
        END { exit !(modules == 1 && total > 0 && sum == total) }' "$1" || fail "$1: unexpected statistics"
}

for top in core system; do
    v=$out/i8080_$top.v
    $run verilog --top $top --output "$v"
    "$yosys" -q -l "$out/$top.generic.log" -p "read_verilog $v; synth -top i8080_$top; ltp -noff; stat" > /dev/null
    "$yosys" -q -l "$out/$top.ice40.log" -p "read_verilog $v; synth_ice40 -top i8080_$top; stat" > /dev/null
    "$yosys" -q -l "$out/$top.xc7.log" -p "read_verilog $v; synth_xilinx -family xc7 -top i8080_$top; stat" > /dev/null
    depth=$(sed -n 's/^Longest topological path in .* (length=\([0-9]*\)):$/\1/p' "$out/$top.generic.log" | tail -n 1)
    [ -n "$depth" ] || fail "$out/$top.generic.log: no longest path"
    # each log has the synth script's own statistics and ours: read the last block only
    for kind in generic ice40 xc7; do
        tac "$out/$top.$kind.log" | sed '/Printing statistics/q' | tac > "$out/$top.$kind.stat"
    done
    generic=$(types "$out/$top.generic.stat")
    ice40=$(types "$out/$top.ice40.stat")
    xc7=$(types "$out/$top.xc7.stat")
    cells=$(echo "$generic" | awk '{ n += $2 } END { print n + 0 }')
    ffs=$(echo "$generic" | awk '$1 ~ /^\$_S?DFF/ { n += $2 } END { print n + 0 }')
    luts=$(echo "$ice40" | awk '$1 == "SB_LUT4" { n += $2 } END { print n + 0 }')
    iffs=$(echo "$ice40" | awk '$1 ~ /^SB_DFF/ { n += $2 } END { print n + 0 }')
    carry=$(echo "$ice40" | awk '$1 == "SB_CARRY" { n += $2 } END { print n + 0 }')
    ram=$(echo "$ice40" | awk '$1 ~ /^SB_RAM/ { n += $2 } END { print n + 0 }')
    printf 'i8080_%s: generic %s cells, %s flip-flops, depth %s; ice40 %s LUT4, %s DFF, %s CARRY, %s RAM40\n' \
        "$top" "$cells" "$ffs" "$depth" "$luts" "$iffs" "$carry" "$ram"
    echo "$xc7" | awk -v top="i8080_$top" '
        $1 ~ /^LUT[1-6]$/ { lut += $2 }
        $1 ~ /^FD[RSCP]E$/ { ff += $2 }
        $1 == "CARRY4" { carry += $2 }
        $1 ~ /^MUXF[78]$/ { muxf += $2 }
        $1 ~ /^RAMB(18|36)E1$/ { bram += $2 * ($1 == "RAMB36E1" ? 1 : 0.5) }
        $1 ~ /^DSP48E1$/ { dsp += $2 }
        END {
            printf "%s: xc7a35t %d LUT (%.1f%% of 20800), %d FF (%.1f%% of 41600), %d CARRY4, %d MUXF7/8, %g BRAM36, %d DSP48\n",
                top, lut, 100 * lut / 20800, ff, 100 * ff / 41600, carry, muxf, bram, dsp
        }'
done
