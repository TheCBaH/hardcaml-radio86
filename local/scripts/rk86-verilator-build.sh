#!/bin/sh
# The RK86 as Verilator builds its simulation build, with a bench of local/verilog: rk86_bench_main.cpp,
# which replays a Cyclesim run and writes its waveform, or, as $2, frames, rk86_frames_main.cpp, which
# runs for a number of fields without one. Its Verilog and objects hold ROM bytes: the directory
# belongs under out/rk86/private.
# usage: rk86-verilator-build.sh <directory> [bench|frames]    prints the bench's path
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
mkdir -p "$1"
dir=$(cd "$1" && pwd)
kind=${2:-bench}
case $kind in
bench) main=rk86_bench_main trace="--trace --trace-depth 1" ;;
frames) main=rk86_frames_main trace="--trace --trace-depth 1" ;;
*) echo "rk86-verilator-build: no bench $kind" >&2; exit 2 ;;
esac
cd "$root"
opam exec -- dune exec --no-print-directory -- rk86_run verilog --top top --output "$dir/rk86_top.v"
# shellcheck disable=SC2086
verilator --cc --exe --build -j 0 -O3 --x-assign 0 --x-initial 0 --noassert -Wno-fatal \
    $trace --top-module rk86_top -CFLAGS -O3 --Mdir "$dir/obj-$kind" -o "rk86_$kind" \
    "$dir/rk86_top.v" "$root/local/verilog/$main.cpp" > "$dir/verilator-$kind.log" 2>&1 ||
    { cat "$dir/verilator-$kind.log" >&2; exit 1; }
echo "$dir/obj-$kind/rk86_$kind"
