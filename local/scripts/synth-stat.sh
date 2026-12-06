#!/bin/sh
# Synthesis figures of the emitted Verilog under yosys: cells, flip-flops and logic depth after the
# generic `synth`, LUTs, flip-flops and RAM after `synth_ice40`, and after `synth_xilinx -family xc7`
# with the share of an XC7A35T (the Arty A7-35T's Artix-7: 20800 LUTs, 41600 flip-flops), for
# i8080_core and i8080_system, and of the RK86: the machine (`rk86_run verilog --top synthesis`), and
# its monitor ROM, font ROM and RAM each alone. The xc7 line also has the depth of ABC's LUT mapping, the
# basis of the 16 MHz estimate printed for the machine. The RK86's Verilog holds ROM bytes and stays
# under out/rk86/private/synth; its logs and statistics, which rom-scan.sh must pass, are under
# out/rk86/synth, which no workflow uploads.
# usage: synth-stat.sh [i8080_rtl_run command]   (default: the one dune builds here)
# ($YOSYS replaces the yosys on PATH, which the devcontainer image takes from devcontainer.openxc7;
# $RK86_RUN replaces the rk86_run command)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/synth
yosys=${YOSYS:-yosys}
run=${1:-opam exec -- dune exec --no-print-directory -- i8080_rtl_run}
rk86_run=${RK86_RUN:-opam exec -- dune exec --no-print-directory -- rk86_run}
rk86=$root/out/rk86
mkdir -p "$out" "$rk86/synth" "$rk86/private/synth"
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

# the figures of a module of one Verilog file: <directory for the logs> <name of the files> <Verilog> <module>
measure() {
    dir=$1 name=$2 v=$3 module=$4
    "$yosys" -q -l "$dir/$name.generic.log" -p "read_verilog $v; synth -top $module; ltp -noff; stat" > /dev/null
    "$yosys" -q -l "$dir/$name.ice40.log" -p "read_verilog $v; synth_ice40 -top $module; stat" > /dev/null
    "$yosys" -q -l "$dir/$name.xc7.log" -p "read_verilog $v; synth_xilinx -family xc7 -top $module; stat" > /dev/null
    depth=$(sed -n 's/^Longest topological path in .* (length=\([0-9]*\)):$/\1/p' "$dir/$name.generic.log" | tail -n 1)
    [ -n "$depth" ] || fail "$dir/$name.generic.log: no longest path"
    # the deepest of ABC's LUT mappings of the design
    levels=$(sed -n 's/^ABC: Mapping (K=[0-9]*) .* lev = *\([0-9]*\) (.*$/\1/p' "$dir/$name.xc7.log" | sort -n | tail -n 1)
    levels=${levels:-0}
    # each log has the synth script's own statistics and ours: read the last block only
    for kind in generic ice40 xc7; do
        tac "$dir/$name.$kind.log" | sed '/Printing statistics/q' | tac > "$dir/$name.$kind.stat"
    done
    generic=$(types "$dir/$name.generic.stat")
    ice40=$(types "$dir/$name.ice40.stat")
    xc7=$(types "$dir/$name.xc7.stat")
    cells=$(echo "$generic" | awk '{ n += $2 } END { print n + 0 }')
    ffs=$(echo "$generic" | awk '$1 ~ /^\$_S?DFF/ { n += $2 } END { print n + 0 }')
    luts=$(echo "$ice40" | awk '$1 == "SB_LUT4" { n += $2 } END { print n + 0 }')
    iffs=$(echo "$ice40" | awk '$1 ~ /^SB_DFF/ { n += $2 } END { print n + 0 }')
    carry=$(echo "$ice40" | awk '$1 == "SB_CARRY" { n += $2 } END { print n + 0 }')
    ram=$(echo "$ice40" | awk '$1 ~ /^SB_RAM/ { n += $2 } END { print n + 0 }')
    printf '%s: generic %s cells, %s flip-flops, depth %s; ice40 %s LUT4, %s DFF, %s CARRY, %s RAM40\n' \
        "$module" "$cells" "$ffs" "$depth" "$luts" "$iffs" "$carry" "$ram"
    echo "$xc7" | awk -v top="$module" -v levels="$levels" '
        $1 ~ /^LUT[1-6]$/ { lut += $2 }
        $1 ~ /^FD[RSCP]E$/ { ff += $2 }
        $1 == "CARRY4" { carry += $2 }
        $1 ~ /^MUXF[78]$/ { muxf += $2 }
        $1 ~ /^RAMB(18|36)E1$/ { bram += $2 * ($1 == "RAMB36E1" ? 1 : 0.5) }
        $1 ~ /^DSP48E1$/ { dsp += $2 }
        END {
            printf "%s: xc7a35t %d LUT (%.1f%% of 20800), %d FF (%.1f%% of 41600), %d CARRY4, %d MUXF7/8, %g BRAM36, %d DSP48, %d LUT levels\n",
                top, lut, 100 * lut / 20800, ff, 100 * ff / 41600, carry, muxf, bram, dsp, levels
        }'
    LEVELS=$levels
}

for top in core system; do
    v=$out/i8080_$top.v
    $run verilog --top $top --output "$v"
    measure "$out" $top "$v" i8080_$top
done

# The RK86. The estimate is of the LUT levels alone: no placement, routing or timing analysis ran, and
# a level takes 1.0 ns here, a LUT with an average net on Artix-7.
level_ns=1.0
period_ns=62.5
for part in machine:synthesis:rk86_top monitor:monitor:rk86_monitor_rom font:font:rk86_font_rom ram:ram:rk86_ram; do
    name=${part%%:*} rest=${part#*:}
    top=${rest%%:*} module=${rest#*:}
    v=$rk86/private/synth/$name.v
    $rk86_run verilog --top "$top" --output "$v"
    measure "$rk86/synth" "$name" "$v" "$module"
    if [ "$name" = machine ]; then
        echo "$LEVELS $level_ns $period_ns" | awk '{
            printf "rk86_top: 16 MHz estimate: %d LUT levels at %.1f ns = %.1f ns of a %.1f ns period (%.1fx), without routing\n",
                $1, $2, $1 * $2, $3, $3 / ($1 * $2) }'
    fi
done
"$root/local/scripts/rom-scan.sh" "$rk86/synth"
