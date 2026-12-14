#!/bin/sh
# The Rivet commit that scripts/rivet-tool.sh builds must be the one the opam pins install, and each
# native package and its Melange twin must be pinned to the same commit.
set -eu
here=$(cd "$(dirname "$0")/.." && pwd)
. "$here/scripts/rivet.pin"
fail() { echo "$1 does not pin $2 to $3" >&2; exit 1; }
check() { # package repository commit
    grep -Eq "[\",]$1 git\+$2#$3[\",]" "$here/.devcontainer/devcontainer.json" ||
        fail .devcontainer/devcontainer.json "$1" "$3"
    for f in hardcaml-radio86.opam.template hardcaml-radio86.opam; do
        grep -Eq "\[\"$1\.[^\"]*\" \"git\+$2#$3\"\]" "$here/$f" || fail "$f" "$1" "$3"
    done
}
for p in rivet rivet-melange; do check "$p" "$RIVET_REPO" "$RIVET_COMMIT"; done
for p in err_trace err_trace-melange; do check "$p" "$ERR_TRACE_REPO" "$ERR_TRACE_COMMIT"; done
echo "pin-check: Rivet $RIVET_COMMIT, err_trace $ERR_TRACE_COMMIT"
