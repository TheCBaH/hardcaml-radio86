#!/bin/sh
# What may be published of the site: exactly the files of local/web/site.manifest, each hosted file with the
# digest PROVENANCE.md records and the ROM bytes of the others attributed in about.html. A file that the
# manifest does not mark as holding ROM bytes must pass rom-scan.
# usage: web-site-check.sh [site directory]
set -eu
export LC_ALL=C
root=$(cd "$(dirname "$0")/../.." && pwd)
site=${1:-$root/_build/web/site}
manifest=$root/local/web/site.manifest
provenance=$root/PROVENANCE.md

fail() {
    echo "web-site-check: $*" >&2
    exit 1
}
[ -d "$site" ] || fail "no site directory"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

sed -e '/^#/d' -e '/^$/d' "$manifest" > "$work/manifest"
awk '{ print $1 }' "$work/manifest" | sort > "$work/listed"
(cd "$site" && find . ! -type d | sed 's|^\./||' | sort) > "$work/found"
extra=$(comm -13 "$work/listed" "$work/found")
[ -z "$extra" ] || fail "not in the manifest:" $extra
missing=$(comm -23 "$work/listed" "$work/found")
[ -z "$missing" ] || fail "missing:" $missing

# the digests of the row of PROVENANCE.md whose first cell names $1
digests() {
    awk -F'|' -v name="\`$1\`" 'index($2, name)' "$provenance" |
        grep -o '`[0-9a-f]\{40,64\}`' | tr -d '`'
}
about=$site/about.html
# about.html names the file $1 and every digest of $2
attributed() {
    grep -q -F "<code>$1</code>" "$about" || fail "about.html: no entry for $1"
    recorded=$(digests "$2") || fail "PROVENANCE.md: no digest of $2"
    for digest in $recorded; do
        grep -q -F "$digest" "$about" || fail "about.html: no $digest for $1"
    done
    # the monitor is not Emu80's file: the restored byte is said
    [ "$2" != dist/rk86/rk86.rom ] || grep -q F890 "$about" || fail "about.html: the F890 byte is not said"
}

! grep -q '@COMMIT@' "$site/worker.mjs" || fail "worker.mjs: the commit is not written in"
! grep -q -w -e live -e onRound "$site/worker.mjs" || fail "worker.mjs: chooses the console's rounds"

set --
while read -r path source holds; do
    file=$site/$path
    [ -f "$file" ] && [ ! -L "$file" ] || fail "$path: not a plain file"
    case $source in
    build) ;;
    provenance:*)
        name=${source#provenance:}
        expected=$(digests "$name" | head -n 1)
        case ${#expected} in
        40) actual=$(sha1sum < "$file") ;;
        64) actual=$(sha256sum < "$file") ;;
        *) fail "PROVENANCE.md: no digest of $name" ;;
        esac
        [ "$actual" = "$expected  -" ] || fail "$path: not the file of PROVENANCE.md"
        holds="$name $holds"
        ;;
    *) fail "$path: unknown digest source $source" ;;
    esac
    if [ -z "$holds" ]; then
        set -- "$@" "$file"
    else
        [ -n "$(awk -F'|' -v name="\`$path\`" 'index($2, name)' "$provenance")" ] ||
            fail "PROVENANCE.md: $path is not listed as published"
        for name in $holds; do
            attributed "$path" "$name"
        done
    fi
done < "$work/manifest"

"$root/local/scripts/rom-scan.sh" "$@" > /dev/null || fail "ROM bytes in a file that may not hold them"
echo "web-site-check: $(wc -l < "$work/listed") files"
