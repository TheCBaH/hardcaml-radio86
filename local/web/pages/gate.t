pages-gate.sh over canned API data: what it reads, when it starts an rk86.yml run and when it approves.
The fake API answers a query from the file named for it, the nth time from that file's .n if there is
one, and keeps a line of what was asked.

  $ gate=$PWD/../../scripts/pages-gate.sh
  $ git init -q work
  $ git -C work -c user.name=t -c user.email=t@t commit -q --allow-empty -m c
  $ export SHA=$(git -C work rev-parse HEAD)
  $ export GITHUB_SHA=$SHA GITHUB_REF_NAME=devel GITHUB_REPOSITORY=o/r
  $ export GITHUB_OUTPUT=$PWD/out CANNED=$PWD/canned
  $ export PAGES_GATE_API=$PWD/api PAGES_GATE_DEPLOY=$PWD/publish
  $ export PAGES_GATE_POLLS=3 PAGES_GATE_INTERVAL=0
  $ cat > api <<'END'
  > #!/bin/sh
  > case "$1 $2" in
  > "GET "*workflows/*/runs) w=${2%/runs}; event=${8#event=}; key=${w##*/}.$event; say="runs ${w##*/} $event" ;;
  > "GET "*/jobs) w=${2%/jobs}; key=jobs.${w##*/}; say="jobs ${w##*/}" ;;
  > "GET "*git/ref/heads/*) key=tip; say=tip ;;
  > "POST "*/dispatches) echo "dispatch $4" >> "$CANNED/calls"; exit 0 ;;
  > *) echo "unexpected $*" >&2; exit 1 ;;
  > esac
  > echo "$say" >> "$CANNED/calls"
  > n=$(grep -c -x -F "$say" "$CANNED/calls")
  > [ -f "$CANNED/$key.$n" ] && key=$key.$n
  > cat "$CANNED/$key"
  > END
  $ printf '#!/bin/sh\necho publish >> "$CANNED/calls"\n' > publish
  $ chmod +x api publish

A run of the listing, a job list and the tip:

  $ run() { # id, status, conclusion, [branch, [event]]
  >   printf '{"id":%s,"status":"%s","conclusion":%s,"head_sha":"%s","head_branch":"%s","event":"%s"}' \
  >     $1 $2 "$3" $SHA ${4:-devel} ${5:-push}
  > }
  $ runs() { printf '{"workflow_runs":[%s]}' "$(IFS=,; echo "$*")"; }
  $ job() { printf '{"name":"%s","conclusion":"%s"}' "$1" ${2:-success}; }
  $ jobs() { printf '{"jobs":[%s]}' "$(IFS=,; echo "$*")"; }
  $ ok='"success"' bad='"failure"'
  $ tip() { printf '{"object":{"sha":"%s"}}' $1; }
  $ newer=0000000000000000000000000000000000000001

All runs green, then a case changes what it is about:

  $ green() {
  >   rm -rf canned && mkdir canned && : > canned/calls && : > out
  >   runs "$(run 1 completed "$ok")" > canned/build.yml.push
  >   jobs "$(job 'test (5.4.1, ubuntu-24.04)')" "$(job 'test (5.4.1, ubuntu-24.04-arm)')" > canned/jobs.1
  >   runs "$(run 2 completed "$ok")" > canned/rk86.yml.push
  >   runs > canned/rk86.yml.workflow_dispatch
  >   jobs "$(job rk86)" "$(job engines)" > canned/jobs.2
  >   jobs "$(job rk86)" "$(job engines)" > canned/jobs.7
  >   tip $SHA > canned/tip
  > }
  $ gate() { (cd work && "$gate" > ../log 2>&1); echo "exit $?"; cat out canned/calls; grep -v 'may be' log | sed 's/for [0-9a-f]\{40\}/for SHA/'; }

  $ green && gate
  exit 0
  runs build.yml push
  jobs 1
  runs rk86.yml push
  jobs 2
  tip
  publish

A SHA that is none, or not this run's and checkout's, asks nothing:

  $ green && SHA= gate
  exit 0
  approved=false
  pages-gate: SHA is not a commit: nothing is published
  $ green && SHA=devel gate
  exit 0
  approved=false
  pages-gate: SHA is not a commit: nothing is published
  $ green && SHA=$newer GITHUB_SHA=$newer gate
  exit 0
  approved=false
  pages-gate: SHA is not the commit checked out: nothing is published
  $ green && GITHUB_SHA=$newer gate
  exit 0
  approved=false
  pages-gate: SHA is not the commit of this run: nothing is published

A branch that has moved on:

  $ green && tip $newer > canned/tip && gate
  exit 0
  approved=false
  runs build.yml push
  jobs 1
  runs rk86.yml push
  jobs 2
  tip
  pages-gate: devel has moved on to 0000000000000000000000000000000000000001: nothing is published

A failed or cancelled run, and a job that is missing or failed:

  $ green && runs "$(run 2 completed "$bad")" > canned/rk86.yml.push && gate
  exit 1
  approved=false
  runs build.yml push
  jobs 1
  runs rk86.yml push
  pages-gate: blocked: rk86.yml: run 2 concluded failure
  $ green && runs "$(run 1 completed '"cancelled"')" > canned/build.yml.push && gate
  exit 1
  approved=false
  runs build.yml push
  pages-gate: blocked: build.yml: run 1 concluded cancelled
  $ green && jobs "$(job 'test (5.4.1, ubuntu-24.04-arm)')" > canned/jobs.1 && gate
  exit 1
  approved=false
  runs build.yml push
  jobs 1
  pages-gate: blocked: build.yml: no successful job test (*, ubuntu-24.04) in run 1
  $ green && jobs "$(job rk86)" "$(job engines skipped)" > canned/jobs.2 && gate
  exit 1
  approved=false
  runs build.yml push
  jobs 1
  runs rk86.yml push
  jobs 2
  pages-gate: blocked: rk86.yml: no successful job engines in run 2

No build.yml run:

  $ green && runs > canned/build.yml.push && gate
  exit 1
  approved=false
  runs build.yml push
  pages-gate: blocked: build.yml: no push run for SHA on devel

A pending run is waited for, up to the last poll:

  $ green && runs "$(run 2 in_progress null)" > canned/rk86.yml.push.1 && gate
  exit 0
  runs build.yml push
  jobs 1
  runs rk86.yml push
  runs rk86.yml push
  jobs 2
  tip
  publish
  $ green && runs "$(run 1 queued null)" > canned/build.yml.push && gate
  exit 1
  approved=false
  runs build.yml push
  runs build.yml push
  runs build.yml push
  runs build.yml push
  pages-gate: blocked: build.yml: timed out

Without an rk86.yml push run, a green run of another branch for the same commit does not count: one is
started and waited for, and the tip read again:

  $ fallback() { # conclusion of the started run
  >   green
  >   runs "$(run 3 completed "$ok" main)" > canned/rk86.yml.push
  >   runs "$(run 7 completed "$1" devel workflow_dispatch)" > canned/rk86.yml.workflow_dispatch
  >   runs > canned/rk86.yml.workflow_dispatch.1
  >   runs > canned/rk86.yml.workflow_dispatch.2
  > }
  $ fallback "$ok" && gate
  exit 0
  runs build.yml push
  jobs 1
  runs rk86.yml push
  tip
  runs rk86.yml workflow_dispatch
  dispatch ref=devel
  runs rk86.yml workflow_dispatch
  runs rk86.yml workflow_dispatch
  jobs 7
  tip
  publish
  pages-gate: no rk86.yml run for SHA: starting one

The started run fails, as after a failed push followed by one that starts none:

  $ fallback "$bad" && gate
  exit 1
  approved=false
  runs build.yml push
  jobs 1
  runs rk86.yml push
  tip
  runs rk86.yml workflow_dispatch
  dispatch ref=devel
  runs rk86.yml workflow_dispatch
  runs rk86.yml workflow_dispatch
  pages-gate: no rk86.yml run for SHA: starting one
  pages-gate: blocked: rk86.yml: run 7 concluded failure

The branch advances while it runs:

  $ fallback "$ok" && tip $newer > canned/tip.2 && gate
  exit 0
  approved=false
  runs build.yml push
  jobs 1
  runs rk86.yml push
  tip
  runs rk86.yml workflow_dispatch
  dispatch ref=devel
  runs rk86.yml workflow_dispatch
  runs rk86.yml workflow_dispatch
  jobs 7
  tip
  pages-gate: no rk86.yml run for SHA: starting one
  pages-gate: devel has moved on to 0000000000000000000000000000000000000001: nothing is published

An earlier started run of this commit is not taken for the new one:

  $ fallback "$ok" && runs "$(run 4 completed "$bad" devel workflow_dispatch)" > canned/rk86.yml.workflow_dispatch.1 &&
  > runs "$(run 4 completed "$bad" devel workflow_dispatch)" > canned/rk86.yml.workflow_dispatch.2 && gate
  exit 0
  runs build.yml push
  jobs 1
  runs rk86.yml push
  tip
  runs rk86.yml workflow_dispatch
  dispatch ref=devel
  runs rk86.yml workflow_dispatch
  runs rk86.yml workflow_dispatch
  jobs 7
  tip
  publish
  pages-gate: no rk86.yml run for SHA: starting one
