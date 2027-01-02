#!/bin/sh
# The speed of two builds of the web console against each other. Their frames and notes must be equal first;
# then they take turns, so that the host's own changes meet both. For each pair: every workload and the
# debugger at full speed in Node and in Chromium, and the time from a key to the screen at 100%. The first
# failure ends it, with the side and the check, and without a ratio; rounds of the console on another path
# than the side's are one. Figures only are printed; the
# frames are in the private tree.
# usage: web-compare.sh BASELINE CANDIDATE [PAIRS]   (after make web-site; RK86_OUT as the Makefile sets it)
#   A side is SHA:MODE, see web-variant.sh.
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
[ $# -ge 2 ] || { echo "usage: web-compare.sh BASELINE CANDIDATE [PAIRS]" >&2; exit 2; }
baseline=$1
candidate=$2
pairs=${3:-5}
dir=${RK86_OUT:?}/rk86/private/compare
rm -rf "$dir"
mkdir -p "$dir"
NODE_PATH=$(npm root -g)
export NODE_PATH

spec() { if [ "$1" = baseline ]; then echo "$baseline"; else echo "$candidate"; fi; }
fail() { # side, workload, check
    echo "web-compare: $1 $(spec "$1"): $2: $3 failed" >&2
    exit 1
}

for side in baseline candidate; do
    local/scripts/web-variant.sh "$(spec $side)" "$dir/$side"
done

# the options are words
# shellcheck disable=SC2046
turns() { # side, workload, mode, output
    node local/web/test/turns.mjs $(cat "$dir/$1.node") "$dir/$1/rk86.mjs" "$dir/$1/rk86_worker.js" "$2" "$3" "$4"
}

# nothing is timed yet, so both sides run at once
for workload in boot TETRIS1 XONIX; do
    turns baseline $workload frames "$dir/$workload.baseline" &
    pid=$!
    status=0
    turns candidate $workload frames "$dir/$workload.candidate" || status=$?
    wait $pid || fail baseline $workload frames
    [ $status -eq 0 ] || fail candidate $workload frames
    cmp -s "$dir/$workload.baseline" "$dir/$workload.candidate" || {
        echo "web-compare: $workload: not equal: the frames or notes of the two sides differ" >&2
        exit 1
    }
done
echo "web-compare: every frame and note is equal"

# shellcheck disable=SC2046
browser() { # side, program of local/web/e2e, workload, output
    node "local/web/e2e/$2.mjs" $(cat "$dir/$1.browser") "$dir/$1" "$3" "$4"
}

results=$dir/results.jsonl
figures=$dir/figures.json
run() { # pair, side, workload, kind, then a command that writes the figures
    pair=$1 side=$2 workload=$3 kind=$4
    shift 4
    rm -f "$figures"
    "$@" > "$dir/run.log" 2>&1 || { cat "$dir/run.log" >&2; fail "$side" "$workload" "$kind"; }
    echo "$pair $side $kind: $(tail -n 1 "$dir/run.log")"
    printf '{"pair":%d,"side":"%s","kind":"%s","figures":%s}\n' "$pair" "$side" "$kind" "$(cat "$figures")" >> "$results"
}

pair=1
while [ $pair -le "$pairs" ]; do
    order="baseline candidate"
    [ $((pair % 2)) -eq 1 ] || order="candidate baseline"
    for workload in boot TETRIS1 XONIX debugger; do
        for side in $order; do
            run $pair $side $workload node turns $side $workload time "$figures"
        done
        for side in $order; do
            run $pair $side $workload chromium browser $side speed $workload "$figures"
        done
        [ $workload != debugger ] || continue
        for side in $order; do
            run $pair $side $workload keys browser $side probes $workload "$figures"
        done
    done
    pair=$((pair + 1))
done
echo
echo "baseline $baseline, candidate $candidate"
node local/web/test/ratios.mjs "$results" "$pairs"
