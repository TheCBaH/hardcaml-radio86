#!/bin/sh
# The check of what an RK86 run publishes about itself, <output directory>/rk86/summary/<name>.json: each
# file must be a summary as Rk86_summary (observatory/rk86/summary) reads it, is rewritten as parsed and
# then passes rom-scan. One bad file fails them all.
# usage: summary-check.sh [output directory]
# ($SUMMARY_CHECKER replaces the checker dune builds here; without its file for every summary nothing passes)
set -eu
export LC_ALL=C
root=$(cd "$(dirname "$0")/../.." && pwd)
mkdir -p "${1:-$root/out}"
out=$(cd "${1:-$root/out}" && pwd -P)
dir=$out/rk86/summary

fail() {
    echo "summary-check: $*" >&2
    exit 1
}
checker() {
    if [ -n "${SUMMARY_CHECKER:-}" ]; then
        "$SUMMARY_CHECKER" "$@"
    else
        (cd "$root" && opam exec -- dune exec --no-print-directory -- \
            ./observatory/rk86/summary/rk86_summary_check.exe "$@")
    fi
}

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
set --
for file in "$dir"/*.json; do
    [ -e "$file" ] || [ -L "$file" ] || continue
    base=${file##*/}
    [ -f "$file" ] && [ "$(readlink -f "$file")" = "$dir/$base" ] || fail "$base: not a plain file"
    expr "$base" : '[a-z][a-z0-9_]*\.json$' > /dev/null || fail "$base: not a summary name"
    set -- "$@" "$file"
done
checker "$work" "$@" || fail "the check failed"
verdict=$("$root/local/scripts/rom-scan.sh" "$work") || fail "the scan failed"
[ "$verdict" = "rom-scan: clean $# files" ] || fail "no verdict on $# files"
for file in "$work"/*.json; do
    [ ! -e "$file" ] || cp "$file" "$dir/${file##*/}"
done
echo "summary-check: $# summaries"
