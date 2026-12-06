#!/bin/sh
# The publication boundary: of the output directory CI uploads only upload/ (and the summaries that
# summary-check.sh passes). This fills upload/ from the allowlist below, the CPU artifacts, once rom-scan
# has passed every copy; on any failure upload/ stays empty. Nothing under rk86/ is listed.
# usage: stage-uploads.sh [output directory]
# ($ROM_SCAN replaces the scanner; without its verdict on every file nothing is staged)
set -eu
export LC_ALL=C
root=$(cd "$(dirname "$0")/../.." && pwd)
scan=${ROM_SCAN:-$root/local/scripts/rom-scan.sh}
mkdir -p "${1:-$root/out}"
out=$(cd "${1:-$root/out}" && pwd -P)
upload=$out/upload staging=$out/.staging

fail() {
    echo "stage-uploads: $*" >&2
    exit 1
}
rm -rf "$upload" "$staging"
mkdir "$upload" "$staging"
list=$(mktemp)
trap 'rm -rf "$list" "$staging"' EXIT

cd "$out"
for match in \
    *.export *.jsonl *.txt *.perfetto.json pre \
    rtl/*.vcd rtl/*.pin.trace rtl/*.run.txt rtl/*.jsonl rtl/*.txt rtl/*.perfetto.json rtl/*.export rtl/i8080_core.v \
    verilog/*.v verilog/*.tb.txt \
    exerciser/*.txt exerciser/*.log \
    synth/*.log synth/*.stat; do
    if [ -e "$match" ] || [ -L "$match" ]; then
        find "$match" ! -type d
    fi
done > "$list"
sort -u -o "$list" "$list"

count=0
while IFS= read -r file; do
    # a link, in the file or above it, could lead anywhere
    [ -f "$file" ] && [ "$(readlink -f "./$file")" = "$out/$file" ] || fail "$file: not a plain file"
    mkdir -p "$staging/$(dirname "./$file")"
    cp "./$file" "$staging/$file"
    count=$((count + 1))
done < "$list"

verdict=$(cd "$staging" && "$scan" .) || fail "the scan failed, nothing staged"
[ "$verdict" = "rom-scan: clean $count files" ] || fail "no verdict on $count files, nothing staged"
rmdir "$upload"
mv "$staging" "$upload"
echo "stage-uploads: $count files staged"
