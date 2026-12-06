#!/bin/sh
# The entry point of rk86_console. A native backend builds its files under TMPDIR, which must be inside the
# private output tree before the process starts (Core reads it at start-up), so it is set here, under the
# output root the binary itself resolves (--out, $RK86_OUT, the repository's out).
# usage: rk86-console.sh <rk86_console arguments>
# ($RK86_CONSOLE replaces the binary of the dune build)
set -eu
console=${RK86_CONSOLE:-}
if [ -z "$console" ]; then
    root=$(cd "$(dirname "$0")/../.." && pwd)
    console=$root/_build/default/local/bin/rk86_console.exe
    [ -x "$console" ] || console=$(command -v rk86_console) || {
        echo "rk86-console: no rk86_console (make build)" >&2
        exit 2
    }
fi
out=$("$console" "$@" --print-out-root)
mkdir -p "$out/rk86/private/tmp"
TMPDIR=$out/rk86/private/tmp
export TMPDIR
exec "$console" "$@"
