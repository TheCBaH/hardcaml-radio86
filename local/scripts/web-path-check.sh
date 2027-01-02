#!/bin/sh
# Which console rounds a build of the web console takes, in one runtime: a short run at the prompt.
# usage: web-path-check.sh node|chromium SHA:MODE [WORKER]   (after make web-site; RK86_OUT as the Makefile sets it)
#   The side is as in web-variant.sh. Exits with 0 when every round took the path of the mode, with 3 when
#   they took the other, and with something else when the run failed.
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
runtime=$1
shift
dir=${RK86_OUT:?}/rk86/private/path/$runtime
case $runtime in
node) program="local/web/test/turns.mjs" ;;
chromium) program="local/web/e2e/speed.mjs" ;;
*) echo "web-path-check: $runtime: not a runtime" >&2; exit 2 ;;
esac
side=$1
shift
mkdir -p "$dir"
local/scripts/web-variant.sh "$side" "$dir/site" "$@"
[ -s "$dir/site.node" ] || { echo "web-path-check: $side does not count its rounds" >&2; exit 2; }
status=0
# the options are words
# shellcheck disable=SC2046
if [ "$runtime" = node ]; then
    node "$program" $(cat "$dir/site.node") "$dir/site/rk86.mjs" "$dir/site/rk86_worker.js" boot time "$dir/figures.json"
else
    # Chromium's sockets need a short TMPDIR
    env -u TMPDIR NODE_PATH="$(npm root -g)" \
        node "$program" $(cat "$dir/site.browser") "$dir/site" boot "$dir/figures.json"
fi || status=$?
echo "web-path-check: $runtime $side: $status"
exit $status
