#!/bin/sh
# The last frame of a native run that has a hosted tape as its image from power on, as a line of
# Cells_log, for a build that loads the tape to reach. Dune has built the two programs.
# usage: web-reference.sh TAPE FILE   (RK86_OUT and TMPDIR in the private tree)
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
bin=$root/_build/default/local/bin
session=web-$1
rm -rf "${RK86_OUT:?}/rk86/private/sessions/$session"
"$bin/rk86_console.exe" --headless --engine batched \
    --load "thirdparty/emu80v4/dist/rk86/sdcard/GAMES/$1.RK" --clocks 48000000 --record "$session"
"$bin/rk86_cells_check.exe" --engine batched --bundle "$RK86_OUT/rk86/private/sessions/$session" > "$2"
