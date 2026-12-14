#!/bin/sh
# The consumer of the pure libraries, built natively, by js_of_ocaml and by Melange: under node the two
# JavaScript builds must print what the native one does.
set -eu
cd "$(dirname "$0")/../.."
check=local/web/check
opam exec -- dune build ./$check/consumer_main.exe ./$check/consumer_main.bc.js @$check/mel/melange
build=_build/default/$check
native=$($build/consumer_main.exe)
printf '%s\n' "$native"
for js in "$build/consumer_main.bc.js" "$build/mel/out/$check/mel/consumer_mel.mjs"; do
    out=$(node "$js")
    if [ "$out" != "$native" ]; then
        printf '%s differs from the native build:\n%s\n' "$js" "$out" >&2
        exit 1
    fi
    echo "web-check: $js"
done
