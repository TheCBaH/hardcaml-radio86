#!/bin/sh
# The one shape of what an RK86 run publishes about itself, <output directory>/rk86/summary/<name>.json:
#   {"case": "boot", "ranges": [{"first": 0, "last": 30207}], "match": true, "counts": {"frames": 2}}
# Names are lower-case identifiers and the rest numbers and a boolean: no field holds free text. Each file
# is rewritten as parsed (a repeated key cannot carry anything) and passed through rom-scan. One bad file
# fails them all.
# usage: summary-check.sh [output directory]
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
schema='
def name: type == "string" and test("\\A[a-z][a-z0-9_]{0,39}\\z");
def nat($max): type == "number" and . >= 0 and . <= $max and . == floor;
def span: type == "object" and keys == ["first", "last"]
  and (.first | nat(65535)) and (.last | nat(65535)) and .first <= .last;
def summary: type == "object" and keys == ["case", "counts", "match", "ranges"]
  and (.case | name)
  and (.match | type == "boolean")
  and (.ranges | type == "array" and length <= 16 and all(.[]; span))
  and (.counts | type == "object" and length <= 16 and all(to_entries[]; (.key | name) and (.value | nat(1e15))));
if length == 1 and (.[0] | summary) then .[0] else error("shape") end'

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
count=0
for file in "$dir"/*.json; do
    [ -e "$file" ] || [ -L "$file" ] || continue
    base=${file##*/}
    [ -f "$file" ] && [ "$(readlink -f "$file")" = "$dir/$base" ] || fail "$base: not a plain file"
    expr "$base" : '[a-z][a-z0-9_]*\.json$' > /dev/null || fail "$base: not a summary name"
    jq -s -c -S "$schema" "$file" > "$work/$base" 2> /dev/null || fail "$base: not a summary"
    count=$((count + 1))
done
verdict=$("$root/local/scripts/rom-scan.sh" "$work") || fail "the scan failed"
[ "$verdict" = "rom-scan: clean $count files" ] || fail "no verdict on $count files"
for file in "$work"/*.json; do
    [ ! -e "$file" ] || cp "$file" "$dir/${file##*/}"
done
echo "summary-check: $count summaries"
