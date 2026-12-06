#!/bin/sh
# rom_audit_corrupt: a bios.rom with one byte changed stops rk86-mame.sh at MAME's ROM audit, before
# any boot: no plan, no marker lines, no log of a run.
# usage: rk86-mame-audit-test.sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/rk86/private
run="opam exec -- dune exec --no-print-directory --"
cd "$root"

bad=$out/roms-corrupt
rm -rf "${bad:?}"
$run rk86_run roms --out "$bad/radio86"
byte=$(od -An -tu1 -j100 -N1 "$bad/radio86/bios.rom" | tr -d ' ')
printf "$(printf '\\%03o' $(((byte + 1) % 256)))" |
    dd of="$bad/radio86/bios.rom" bs=1 seek=100 conv=notrunc 2> /dev/null
cmp -s "$bad/radio86/bios.rom" "$out/roms/radio86/bios.rom" 2> /dev/null && {
    echo "rk86-mame-audit-test: the ROM was not changed" >&2
    exit 1
}

mkdir -p "$out/mame"
rm -f "$out/mame"/boot.*
if RK86_MAME_ROMS=$bad local/scripts/rk86-mame.sh boot > "$out/mame/audit-test.txt" 2>&1; then
    echo "rk86-mame-audit-test: a corrupt ROM set was accepted" >&2
    exit 1
fi
grep -q 'ROM audit failed' "$out/mame/audit-test.txt"
if [ -n "$(ls "$out/mame"/boot.* 2> /dev/null)" ]; then
    echo "rk86-mame-audit-test: a run started after a failed audit" >&2
    exit 1
fi
rm -rf "${bad:?}"
echo "rk86-mame-audit-test: ok"
