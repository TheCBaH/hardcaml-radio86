#!/bin/sh
# One side of web-compare.sh: the site of the checked-out commit with the worker of another, in DIR. It is for
# measuring, never published. Both sides have the checked-out engine and page, and take these from make
# web-site.
# usage: web-variant.sh SHA:MODE DIR [WORKER]
#   MODE says which console rounds the worker is told to take, and which it must then take: false the general
#   ones and true the live ones; default=general and default=live tell it nothing, as on the site. A commit
#   from before the live round can only be default=general, and its rounds are not counted.
#   WORKER is the commit's worker where it is built already.
# The options of the check are left in DIR.node, for turns.mjs, and DIR.browser.
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"

fail() {
    echo "web-variant: $*" >&2
    exit 1
}
[ $# -eq 2 ] || [ $# -eq 3 ] || fail "usage: web-variant.sh SHA:MODE DIR [WORKER]"
side=$1
out=$2
case $side in *:*) ;; *) fail "$side: not SHA:MODE" ;; esac
mode=${side#*:}
sha=$(git rev-parse --verify --quiet "${side%%:*}^{commit}") ||
    fail "${side%%:*}: not a commit of this clone, which may be shallow"
git merge-base --is-ancestor "$sha" HEAD || fail "$sha is not the checked-out commit or an ancestor of it"
case $mode in
false) live=false expect=general ;;
true) live=true expect=live ;;
default=general | default=live) live=undefined expect=${mode#*=} ;;
*) fail "$mode: not a mode" ;;
esac
if [ $# -eq 3 ] || git show "$sha:local/web/core/worker.mli" | grep -q on_round; then
    counted=true
else
    counted=false
    [ "$mode" = default=general ] || fail "$mode: $sha is from before the live round"
fi
pins() { git ls-tree -r "$1" | awk '$1 == "160000"'; }
[ "$(pins "$sha")" = "$(pins HEAD)" ] || fail "$sha pins other submodules"
site=$root/_build/web/site
[ -f "$site/rk86.wasm" ] || fail "no site: make web-site first"

build() { # output
    # outside the checkout, whose dune project and repository would take it in
    source=$(mktemp -d /tmp/rk86-variant.XXXXXX)
    trap 'rm -rf "$source"' EXIT
    git archive "$sha" | tar -x -C "$source"
    for path in $(pins HEAD | cut -f 2); do
        rm -rf "${source:?}/$path"
        cp -R "$path" "$source/$path"
    done
    worker=local/web/worker/rk86_worker_js.bc.js
    (cd "$source" && opam exec -- dune build --root . --profile release "./$worker")
    cat "$source/_build/default/$worker" > "$1"
}

rm -rf "$out"
mkdir -p "$out"
cp -R "$site/." "$out/"
if [ $# -eq 3 ]; then cat "$3" > "$out/rk86_worker.js"; else build "$out/rk86_worker.js"; fi
if $counted; then
    sed -e "s/'@COMMIT@'/'$sha'/" -e "s/'@LIVE@'/$live/" local/web/e2e/worker_test.mjs > "$out/worker.mjs"
    echo "--expect $expect" > "$out.browser"
    case $live in
    undefined) echo "--expect $expect" ;;
    *) echo "--live $live --expect $expect" ;;
    esac > "$out.node"
else
    sed "s/^const build = .*/const build = '$sha';/" "$site/worker.mjs" > "$out/worker.mjs"
    : > "$out.browser"
    : > "$out.node"
fi
echo "web-variant: $side: $out"
