#!/bin/sh
# The RTL's run of each case (Cyclesim, no waveform) beside MAME's (rk86-mame.sh must have run), and
# the comparison of the two: rk86_observe compare writes out/rk86/summary/<case>.json. The runs hold
# screens and ROM bytes and stay under out/rk86/private/rtl; only verdicts are printed.
# usage: rk86-compare.sh [case...]    (default: the cases of rk86-mame.sh)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
[ $# -gt 0 ] || set -- boot modify modify_long go_break dump_synthetic dump_rom go_prompt stamp_boot stamp_long settle_after_late_write
rtl=out/rk86/private/rtl
mame=out/rk86/private/mame
mkdir -p "$rtl" out/rk86/summary
opam exec -- dune build local/bin/rk86_run.exe observatory/bin/rk86_observe.exe
bin=_build/default

# the longest runs first, a few at a time
jobs=${RK86_JOBS:-$(nproc)}
printf '%s\n' "$@" |
    xargs -P "$jobs" -I{} sh -c "
        rm -f '$rtl'/{}.rtl.*
        $bin/local/bin/rk86_run.exe reference local/rk86/cases/{}.case --out '$rtl' ||
            { echo 'rk86-compare: {}: the RTL run failed' >&2; exit 255; }
        echo 'rk86-compare: {}: RTL run done'"

failed=0
for name in "$@"; do
    $bin/observatory/bin/rk86_observe.exe compare "local/rk86/cases/$name.case" \
        --mame "$mame" --rtl "$rtl" --out out || failed=1
done
[ "$failed" = 0 ] || {
    echo "rk86-compare: cases differ" >&2
    exit 1
}
echo "rk86-compare: ok"
