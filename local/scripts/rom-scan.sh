#!/bin/sh
# The backstop behind stage-uploads.sh: fails if a file holds eight consecutive bytes of the RK86 monitor
# or font (raw, as spaced hex or as unspaced hex), the monitor's banner, or a line that starts with its
# prompt. Windows of fewer than three different bytes are ordinary data and are skipped; shorter pieces and
# other encodings pass. The matched bytes are never printed.
# usage: rom-scan.sh <file or directory>...
set -eu
export LC_ALL=C
root=$(cd "$(dirname "$0")/../.." && pwd)
rom=$root/thirdparty/emu80v4/dist/rk86

die() {
    echo "rom-scan: $*" >&2
    exit 2
}
[ $# -gt 0 ] || die "usage: rom-scan.sh <file or directory>..."
# without the exact references there is nothing to compare with
for ref in rk86.rom:50c70fe53a10df7fe176056d8d874dbbafb9e9ed sgr.bin:8652787603bee9b4da204745e3b2aa07a4783dfc; do
    file=$rom/${ref%:*}
    [ -f "$file" ] && [ "$(sha1sum < "$file")" = "${ref#*:}  -" ] ||
        die "${ref%:*}: missing or not the pinned file (git submodule update --init)"
done

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
# the monitor as used, with the byte at 0090 restored
{ head -c 144 "$rom/rk86.rom" && printf '\360' && tail -c +146 "$rom/rk86.rom"; } > "$work/restored"

windows() {
    od -An -v -tx1 "$1" | tr -s ' ' '\n' | awk '
        NF { b[++n] = $1 }
        END {
            for (i = 1; i + 7 <= n; i++) {
                split("", seen); distinct = 0; spaced = ""; joined = ""
                for (j = i; j < i + 8; j++) {
                    if (!(b[j] in seen)) { seen[b[j]] = 1; distinct++ }
                    spaced = spaced (j > i ? " " : "") b[j]
                    joined = joined b[j]
                }
                if (distinct >= 3) { print spaced; print joined }
            }
        }'
}
for file in "$rom/rk86.rom" "$work/restored" "$rom/sgr.bin"; do
    windows "$file"
done > "$work/patterns"
# the monitor's strings, read from it rather than written here
string() { dd if="$rom/rk86.rom" bs=1 skip="$(($1))" count="$2" 2> /dev/null; }
banner=$(string 0x75b 10)
prompt=$(string 0x768 3)

for arg; do
    [ -e "$arg" ] || die "$arg: no such file"
    find "$arg" ! -type d
done > "$work/files"

found=0 count=0
check() { # what grep-arguments...
    what=$1 st=0
    shift
    grep -a -q "$@" || st=$?
    case $st in
    0)
        echo "rom-scan: $file: $what" >&2
        found=1
        ;;
    1) ;;
    *) die "$file: grep failed" ;;
    esac
}
while IFS= read -r file; do
    [ -f "$file" ] && [ -r "$file" ] || die "$file: not a readable file"
    od -An -v -tx1 "$file" > "$work/od"
    # three views: the bytes as spaced hex, the text with its separators made single spaces, the text
    {
        tr -s ' \n' '  ' < "$work/od"
        echo
        tr 'A-F' 'a-f' < "$file" | tr -s '\t\r\n,' '    '
        echo
        tr 'A-F' 'a-f' < "$file"
    } > "$work/views"
    check "monitor or font bytes" -F -f "$work/patterns" "$work/views"
    check "the monitor's banner" -F -e "$banner" "$file"
    check "the monitor's prompt" -e "^$prompt" "$file"
    count=$((count + 1))
done < "$work/files"
[ $found = 0 ] || exit 1
echo "rom-scan: clean $count files"
