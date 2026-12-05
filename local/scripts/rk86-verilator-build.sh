#!/bin/sh
# The RK86 test top as Verilator builds it, with local/verilog/rk86_bench_main.cpp. Its Verilog and
# objects hold ROM bytes: the directory belongs under out/rk86/private.
# usage: rk86-verilator-build.sh <directory>    prints the bench's path
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
mkdir -p "$1"
dir=$(cd "$1" && pwd)
cd "$root"
opam exec -- dune exec --no-print-directory -- rk86_run verilog --top top-min --output "$dir/rk86_top_min.v"
verilator --cc --exe --build -j 0 -O3 --x-assign 0 --x-initial 0 --noassert -Wno-fatal \
    --trace --trace-depth 1 --top-module rk86_top_min -CFLAGS -O3 --Mdir "$dir/obj" -o rk86_bench \
    "$dir/rk86_top_min.v" "$root/local/verilog/rk86_bench_main.cpp" > "$dir/verilator.log" 2>&1 ||
    { cat "$dir/verilator.log" >&2; exit 1; }
echo "$dir/obj/rk86_bench"
