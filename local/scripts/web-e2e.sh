#!/bin/sh
# The site of make web-site in headless Chromium (local/web/e2e), its exported session replayed
# natively, and a game at 100%, of which no frame may be missing. The sessions and screens are in the
# private tree.
# usage: web-e2e.sh   (RK86_OUT as make web-e2e sets it)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
dir=${RK86_OUT:?}/rk86/private/e2e
# the native engine is built under TMPDIR, which must be in the private tree
TMPDIR=$RK86_OUT/rk86/private/tmp
export TMPDIR
rm -rf "$dir"
mkdir -p "$dir" "$TMPDIR"

opam exec -- dune build local/bin/rk86_console.exe local/bin/rk86_cells_check.exe
for tape in TETRIS1 XONIX; do
    local/scripts/web-reference.sh $tape "$dir/$tape.reference"
done

# the image's global playwright; Chromium's sockets need a shorter TMPDIR than ours
browser() { # program of local/web/e2e, arguments
    program=$1
    shift
    env -u TMPDIR NODE_PATH="$(npm root -g)" node "local/web/e2e/$program.mjs" "$@"
}
check=_build/default/local/bin/rk86_cells_check.exe

browser site _build/web/site "$dir"
for suffix in -blur ""; do
    $check --engine batched --bundle "$dir/session$suffix.tar" \
        --frames "$dir/frames$suffix.txt"
done

browser probes_test _build/web/site

browser paced _build/web/site TETRIS1 "$dir/paced"
paced() { # frames
    "$check" --engine batched --bundle "$dir/paced.tar" --frames "$1" --until "$(cat "$dir/paced.clock")"
}
paced "$dir/paced.txt"
# without its first, a middle or its last frame the recording must be refused, for that frame
n=$(wc -l < "$dir/paced.txt")
[ "$n" -ge 3 ]
lost() { # the number of a frame
    sed "${1}d" "$dir/paced.txt" > "$dir/lost$1.txt"
    clock=$(sed -n "${1}p" "$dir/paced.txt" | cut -d ' ' -f 1)
    status=0
    paced "$dir/lost$1.txt" > "$dir/lost$1.log" 2>&1 || status=$?
    [ $status -eq 1 ] && grep -q "the frame at $clock is missing" "$dir/lost$1.log" && return 0
    echo "web-e2e: lost frame $1: the check gave $status" >&2
    return 1
}
pids=
for frame in 1 $((n / 2 + 1)) "$n"; do
    lost "$frame" &
    pids="$pids $!"
done
for pid in $pids; do wait "$pid"; done
echo "web-e2e: each of three lost frames was missed"

# the check of the path tells the two kinds of round apart, for a worker told which to take and for its default
path() { # status, runtime, mode
    status=0
    local/scripts/web-path-check.sh "$2" "HEAD:$3" _build/web/site/rk86_worker.js || status=$?
    [ $status -eq "$1" ] || { echo "web-e2e: $2 $3: the path check gave $status, not $1" >&2; exit 1; }
}
for runtime in node chromium; do
    path 0 $runtime false
    path 0 $runtime default=live
    path 3 $runtime default=general
done

# a game left at its title is refused
for tape in TETRIS1 XONIX; do
    status=0
    browser paced --no-start _build/web/site $tape "$dir/unstarted" || status=$?
    [ $status -eq 4 ] || { echo "web-e2e: $tape at its title: paced gave $status" >&2; exit 1; }
done
