#!/bin/sh
# The RTL's run of each case (Cyclesim, no waveform) beside MAME's (rk86-mame.sh must have run), and
# the comparison of the two: rk86_observe compare writes out/rk86/summary/<case>.json. The runs hold
# screens and ROM bytes and stay under out/rk86/private/rtl; only verdicts are printed.
# usage: rk86-compare.sh [case...]    (default: the cases of rk86-mame.sh)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
[ $# -gt 0 ] || set -- boot modify modify_long go_break dump_synthetic dump_rom go_prompt stamp_boot stamp_long settle_after_late_write test/arming tetris1 xonix
rtl=out/rk86/private/rtl
mame=out/rk86/private/mame
mkdir -p "$rtl" out/rk86/summary
opam exec -- dune build local/bin/rk86_run.exe observatory/bin/rk86_observe.exe
bin=_build/default

# the game cases (those with a response), and the negative case that runs beside them: the RTL's
# alone, without a key
games=
for name in "$@"; do
    grep -q '^response ' "local/rk86/cases/$name.case" && games="$games $name"
done
negative=test/tetris1_nokey
runs=$*
[ -z "$games" ] || runs="$runs $negative"

# the longest runs first, a few at a time
jobs=${RK86_JOBS:-$(nproc)}
printf '%s\n' $runs |
    xargs -P "$jobs" -I{} sh -c "
        b=\$(basename {})
        rm -f '$rtl'/\$b.rtl.*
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

# The guard: every case has a summary, and the game cases' say the program responded (response_ok).
# The case without a key shows a valid capture with no response, status 1 of rk86_observe response,
# not 2, which a missing or wrong capture gives, so a failed capture cannot pass for the expected
# failure. Copies of that run with a snapshot missing and with a key changing during the wait give 2.
for name in "$@"; do
    [ -f "out/rk86/summary/$(basename "$name").json" ] || {
        echo "rk86-compare: $name: no summary" >&2
        exit 1
    }
done
[ -n "$games" ] || {
    echo "rk86-compare: ok"
    exit 0
}

# the arming fixture counts its passes at 1000: at A that is the hits before it, which are the ignored
# ones and the n - 1 that count, on each machine, so the hits before the release were skipped
for name in "$@"; do
    [ "$name" = test/arming ] || continue
    n=$(sed -n 's/^checkpoint 0103 \([0-9]*\)$/\1/p' local/rk86/cases/test/arming.case)
    for side in "$rtl/arming.rtl" "$mame/arming"; do
        ignored=$(sed -n 's/^gmark ignored \([0-9]*\)$/\1/p' "$side.lines")
        counter=$(od -An -tu1 -j4096 -N2 "$side.ram" | awk '{ print $1 + 256 * $2 }')
        [ "$counter" = $((ignored + n - 1)) ] || {
            echo "rk86-compare: arming: $side: counter $counter, ignored $ignored, n $n" >&2
            exit 1
        }
    done
done
obs=$bin/observatory/bin/rk86_observe.exe
nokey=$(basename "$negative")
status() {
    "$obs" response "local/rk86/cases/$negative.case" "$1" > /dev/null 2>&1 && echo 0 || echo $?
}
for name in $games; do
    grep -q '"response_ok":1' "out/rk86/summary/$(basename "$name").json" || {
        echo "rk86-compare: $name: the program did not respond" >&2
        exit 1
    }
done
[ "$(status "$rtl")" = 1 ] || {
    echo "rk86-compare: $nokey: not a valid run with no response" >&2
    exit 1
}
copy=$rtl/negative-copy
rm -rf "${copy:?}"
mkdir -p "$copy"
cp "$rtl/$nokey".rtl.* "$copy"
rm "$copy/$nokey.rtl.response.ram"
[ "$(status "$copy")" = 2 ] || {
    echo "rk86-compare: $nokey: a missing snapshot is not status 2" >&2
    exit 1
}
cp "$rtl/$nokey".rtl.* "$copy"
press=$(sed -n 's/^gmark press \([0-9]*\) none$/\1/p' "$copy/$nokey.rtl.lines")
echo "ginput $((press + 1)) 1" >> "$copy/$nokey.rtl.lines"
[ "$(status "$copy")" = 2 ] || {
    echo "rk86-compare: $nokey: a key during the wait is not status 2" >&2
    exit 1
}
rm -rf "${copy:?}"
echo "rk86-compare: ok"
