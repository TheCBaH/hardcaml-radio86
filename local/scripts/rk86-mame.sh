#!/bin/sh
# MAME's radio86 (Debian's mame, from the image) over the RK86 cases, headless: the ROM set laid out
# from Rk86.Roms and audited, then each case run by local/rk86/mame/rk86.lua and its output checked
# (rk86_run mame-check). Everything written holds ROM bytes or screens: it stays under
# out/rk86/private, and only verdicts are printed.
# usage: rk86-mame.sh [case...]    (default: the cases of the smoke test; a case is a name under
# local/rk86/cases, with a directory part for those of the tests)
set -eu
MAME=${MAME:-/usr/games/mame}
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/rk86/private
run="opam exec -- dune exec --no-print-directory --"
cd "$root"

[ -x "$MAME" ] || {
    echo "rk86-mame: $MAME is not executable: the image has no mame package" >&2
    exit 1
}
[ $# -gt 0 ] || set -- boot modify modify_long go_break dump_synthetic dump_rom go_prompt stamp_boot stamp_long settle_after_late_write test/arming tetris1 xonix

# RK86_MAME_ROMS: a ROM set laid out elsewhere (the audit test's corrupt one)
roms=${RK86_MAME_ROMS:-$out/roms}
if [ -z "${RK86_MAME_ROMS:-}" ]; then
    rm -rf "${roms:?}"
    $run rk86_run roms --out "$roms/radio86"
fi
work=$out/mame
mkdir -p "$work"

# MAME boots on wrong checksums with a warning: the audit has to say good before anything runs
audit() {
    "$MAME" -rompath "$roms" -verifyroms radio86 > "$work/audit.txt" 2>&1 &&
        grep -q 'romset radio86 is good' "$work/audit.txt"
}
if ! audit; then
    echo "rk86-mame: the ROM audit failed" >&2
    exit 1
fi

# MAME's SDL wants a runtime directory and no display
XDG_RUNTIME_DIR=$(mktemp -d)
SDL_VIDEODRIVER=dummy
SDL_AUDIODRIVER=dummy
export XDG_RUNTIME_DIR SDL_VIDEODRIVER SDL_AUDIODRIVER
trap 'rm -rf "$XDG_RUNTIME_DIR"' EXIT

for name in "$@"; do
    echo "rk86-mame: $name"
    case=local/rk86/cases/$name.case
    name=$(basename "$name")
    rm -f "$work/$name".*
    $run rk86_run mame-plan "$case" --out "$work"
    (
        cd "$work"
        RK86_PLAN=$work/$name.plan RK86_OUT=$work timeout 600 "$MAME" radio86 -rompath "$roms" \
            -video none -sound none -nothrottle -skip_gameinfo -debug -debugger none \
            -autoboot_script "$root/local/rk86/mame/rk86.lua" > "$work/$name.log" 2>&1
    ) || {
        echo "rk86-mame: $name: MAME failed" >&2
        exit 1
    }
    $run rk86_run mame-check "$case" --out "$work"
done
echo "rk86-mame: ok"
