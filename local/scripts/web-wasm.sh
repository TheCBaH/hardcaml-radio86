#!/bin/sh
# The batched engine's model and sample stub compiled by Emscripten: _build/web/rk86.mjs and
# rk86.wasm, and rk86-test.mjs with the test functions of the stub. They hold the ROMs of the
# circuit: never upload them outside the site.
# usage: web-wasm.sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
out=$root/_build/web
wasm=$root/local/web/wasm
opam exec -- dune build local/rk86/gen_model/rk86_gen_model.exe
tool=$root/_build/default/local/rk86/gen_model/rk86_gen_model.exe
rm -rf "$out/obj" "$out/o" "$out"/rk86*.mjs "$out"/rk86*.wasm
mkdir -p "$out/o"
"$tool" "$out"
ram=$("$tool" --ram-member)

# the sources of the model and of Verilator's runtime, as the generated makefile lists them
list() {
    printf 'include Vrk86_top_classes.mk\nl:;@echo $(%s)\n' "$1" | make -s -C "$out/obj" -f - l
}
runtime=$(verilator --getenv VERILATOR_ROOT)/include
sources=
for class in $(list VM_CLASSES_FAST) $(list VM_CLASSES_SLOW) $(list VM_SUPPORT_FAST) $(list VM_SUPPORT_SLOW); do
    sources="$sources $out/obj/$class.cpp"
done
for class in $(list VM_GLOBAL_FAST) $(list VM_GLOBAL_SLOW); do
    sources="$sources $runtime/$class.cpp"
done

compile() {
    em++ -O3 -std=gnu++17 -fno-exceptions \
        -DVL_IGNORE_UNKNOWN_ARCH -include stdint.h \
        -DVM_COVERAGE=0 -DVM_SC=0 -DVM_TIMING=0 -DVM_TRACE=0 -DVM_TRACE_FST=0 -DVM_TRACE_VCD=0 \
        -DRK86_RAM="$ram" \
        -I"$out/obj" -I"$runtime" -I"$runtime/vltstd" \
        "$@"
}

objects=
for source in $sources; do
    object=$out/o/$(basename "$source" .cpp).o
    compile -c "$source" -o "$object"
    objects="$objects $object"
done

# the stub compiled into a module: its name, its list of exports, then the flags of the build
module() {
    name=$1
    exports=$2
    shift 2
    # shellcheck disable=SC2086
    compile "$@" "$out/rk86_samples_stub.cpp" $objects \
        -sMODULARIZE -sEXPORT_ES6 -sEXPORT_NAME=createRk86 -sENVIRONMENT=worker,node \
        -sALLOW_MEMORY_GROWTH -sSTACK_SIZE=1MB \
        -sEXPORTED_FUNCTIONS=@"$exports" \
        -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
        -o "$out/$name.mjs"
}

check() {
    node "$wasm/check-exports.mjs" "$out/$1.mjs" local/verilog/rk86_samples_stub.cpp \
        "$wasm/exports.txt" ${2:+"$2"}
}

module rk86 "$wasm/exports.txt"
check rk86
cat "$wasm/exports.txt" "$wasm/exports.test.txt" > "$out/exports.test.txt"
module rk86-test "$out/exports.test.txt" -DRK86_TEST
check rk86-test "$wasm/exports.test.txt"
