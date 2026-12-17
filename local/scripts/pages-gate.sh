#!/bin/sh
# Whether the commit $SHA of this checkout may be published to Pages: approved=true or false in
# $GITHUB_OUTPUT. The branch must still be at it, and build.yml and rk86.yml must have succeeded for it
# on that branch; a commit whose paths started no rk86.yml run gets one. It fails when a run does.
# usage: pages-gate.sh   (SHA, GH_TOKEN and the GITHUB_* variables of the deploy job)
# ($PAGES_GATE_API and $PAGES_GATE_DEPLOY replace the two functions that reach GitHub, for the tests;
# $PAGES_GATE_POLLS waits of $PAGES_GATE_INTERVAL seconds are all there are)
set -eu
export LC_ALL=C

api() { # METHOD path [-f field=value]...
    if [ -n "${PAGES_GATE_API:-}" ]; then
        "$PAGES_GATE_API" "$@"
    else
        gh api -X "$@"
    fi
}
deploy() {
    if [ -n "${PAGES_GATE_DEPLOY:-}" ]; then
        "$PAGES_GATE_DEPLOY"
    else
        echo approved=true >> "$GITHUB_OUTPUT"
    fi
}

refuse() { # status, why
    echo "pages-gate: $2" >&2
    echo approved=false >> "$GITHUB_OUTPUT"
    exit "$1"
}
skip() { refuse 0 "$1: nothing is published"; }
block() { refuse 1 "blocked: $1"; }

SHA=${SHA:-}
expr "x$SHA" : 'x[0-9a-f]\{40\}$' > /dev/null || skip "SHA is not a commit"
[ "$SHA" = "$(git rev-parse HEAD)" ] || skip "SHA is not the commit checked out"
[ "$SHA" = "${GITHUB_SHA:-}" ] || skip "SHA is not the commit of this run"
branch=$GITHUB_REF_NAME
repo=repos/$GITHUB_REPOSITORY

json() { # program, arguments: over the JSON on stdin
    program=$1
    shift
    python3 -I -c "import json, sys
d = json.load(sys.stdin)
$program" "$@"
}

# "id status conclusion" of the newest run of a workflow for $SHA on the branch, after the run of an id
newest() { # workflow, event, id
    listing=$(api GET "$repo/actions/workflows/$1/runs" \
        -f "head_sha=$SHA" -f "branch=$branch" -f "event=$2" -f per_page=100)
    printf '%s' "$listing" | json '
sha, branch, event, after = sys.argv[1:]
runs = [r for r in d["workflow_runs"]
        if (r["head_sha"], r["head_branch"], r["event"]) == (sha, branch, event) and r["id"] > int(after)]
if runs:
    r = max(runs, key=lambda r: r["id"])
    print(r["id"], r["status"], r["conclusion"] or "-")' "$SHA" "$branch" "$2" "$3"
}

polls=${PAGES_GATE_POLLS:-180}
pause() { # what is waited for
    [ "$polls" -gt 0 ] || block "$1: timed out"
    polls=$((polls - 1))
    sleep "${PAGES_GATE_INTERVAL:-60}"
}

# the run of a workflow has concluded with success, and in it each job named
require() { # workflow, event, after, the first listing, job pattern...
    workflow=$1 event=$2 after=$3 run=$4
    shift 4
    while :; do
        id= status= conclusion=
        read -r id status conclusion <<END || :
$run
END
        [ "$status" != completed ] || break
        pause "$workflow"
        run=$(newest "$workflow" "$event" "$after")
    done
    [ "$conclusion" = success ] || block "$workflow: run $id concluded $conclusion"
    jobs=$(api GET "$repo/actions/runs/$id/jobs" -f filter=latest -f per_page=100)
    for job; do
        printf '%s' "$jobs" | json '
import fnmatch
found = [j for j in d["jobs"] if fnmatch.fnmatchcase(j["name"], sys.argv[1])]
sys.exit(not (found and all(j["conclusion"] == "success" for j in found)))' "$job" ||
            block "$workflow: no successful job $job in run $id"
    done
}

tip() {
    ref=$(api GET "$repo/git/ref/heads/$branch")
    now=$(printf '%s' "$ref" | json 'print(d["object"]["sha"])')
    [ "$now" = "$SHA" ] || skip "$branch has moved on to $now"
}

run=$(newest build.yml push 0)
[ -n "$run" ] || block "build.yml: no push run for $SHA on $branch"
require build.yml push 0 "$run" 'test (*, ubuntu-24.04)' 'test (*, ubuntu-24.04-arm)'

run=$(newest rk86.yml push 0)
if [ -n "$run" ]; then
    require rk86.yml push 0 "$run" rk86 engines
else
    # its paths were not touched, which says nothing of an earlier push that failed
    tip
    last=$(newest rk86.yml workflow_dispatch 0)
    last=${last%% *}
    echo "pages-gate: no rk86.yml run for $SHA: starting one"
    api POST "$repo/actions/workflows/rk86.yml/dispatches" -f "ref=$branch" > /dev/null
    require rk86.yml workflow_dispatch "${last:-0}" "" rk86 engines
fi

# read again after the last wait
tip
deploy
echo "pages-gate: $SHA of $branch may be published"
