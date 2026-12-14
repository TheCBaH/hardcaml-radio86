#!/bin/sh
# The batched engine's model and sample stub compiled by Emscripten: _build/web/rk86.mjs and
# rk86.wasm. They hold the ROMs of the circuit: never upload them outside the site.
# usage: web-wasm.sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
out=$root/_build/web
opam exec -- dune build local/rk86/gen_model/rk86_gen_model.exe
tool=$root/_build/default/local/rk86/gen_model/rk86_gen_model.exe
rm -rf "$out/obj" "$out/rk86.mjs" "$out/rk86.wasm"
mkdir -p "$out"
"$tool" "$out"
ram=$("$tool" --ram-member)

# the sources of the model and of Verilator's runtime, as the generated makefile lists them
list() {
    printf 'include Vrk86_top_classes.mk\nl:;@echo $(%s)\n' "$1" | make -s -C "$out/obj" -f - l
}
runtime=$(verilator --getenv VERILATOR_ROOT)/include
sources=$out/rk86_samples_stub.cpp
for class in $(list VM_CLASSES_FAST) $(list VM_CLASSES_SLOW) $(list VM_SUPPORT_FAST) $(list VM_SUPPORT_SLOW); do
    sources="$sources $out/obj/$class.cpp"
done
for class in $(list VM_GLOBAL_FAST) $(list VM_GLOBAL_SLOW); do
    sources="$sources $runtime/$class.cpp"
done

# shellcheck disable=SC2086
em++ -O3 -std=gnu++17 -fno-exceptions \
    -DVL_IGNORE_UNKNOWN_ARCH -include stdint.h \
    -DVM_COVERAGE=0 -DVM_SC=0 -DVM_TIMING=0 -DVM_TRACE=0 -DVM_TRACE_FST=0 -DVM_TRACE_VCD=0 \
    -DRK86_RAM="$ram" \
    -I"$out/obj" -I"$runtime" -I"$runtime/vltstd" \
    $sources \
    -sMODULARIZE -sEXPORT_ES6 -sEXPORT_NAME=createRk86 -sENVIRONMENT=worker,node \
    -sALLOW_MEMORY_GROWTH -sSTACK_SIZE=1MB \
    -sEXPORTED_FUNCTIONS=@"$root/local/web/wasm/exports.txt" \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
    -o "$out/rk86.mjs"

node local/web/wasm/check-exports.mjs "$out/rk86.mjs" local/web/wasm/exports.txt \
    local/verilog/rk86_samples_stub.cpp
