#!/bin/sh
# One side of web-compare.sh: the site of the checked-out commit with the worker of another, in DIR. It is for
# measuring, never published. Both sides have the checked-out engine and page, and take these from make
# web-site.
# usage: web-variant.sh SHA:MODE DIR
#   MODE is default=general: the worker as it is, whose rounds are the general ones.
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"

fail() {
    echo "web-variant: $*" >&2
    exit 1
}
[ $# -eq 2 ] || fail "usage: web-variant.sh SHA:MODE DIR"
side=$1
out=$2
case $side in *:*) ;; *) fail "$side: not SHA:MODE" ;; esac
mode=${side#*:}
sha=$(git rev-parse --verify --quiet "${side%%:*}^{commit}") ||
    fail "${side%%:*}: not a commit of this clone, which may be shallow"
git merge-base --is-ancestor "$sha" HEAD || fail "$sha is not the checked-out commit or an ancestor of it"
case $mode in default=general) ;; *) fail "$mode: not a mode of $sha" ;; esac
pins() { git ls-tree -r "$1" | awk '$1 == "160000"'; }
[ "$(pins "$sha")" = "$(pins HEAD)" ] || fail "$sha pins other submodules"
site=$root/_build/web/site
[ -f "$site/rk86.wasm" ] || fail "no site: make web-site first"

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

rm -rf "$out"
mkdir -p "$out"
cp -R "$site/." "$out/"
cat "$source/_build/default/$worker" > "$out/rk86_worker.js"
sed "s/^const build = .*/const build = '$sha';/" "$site/worker.mjs" > "$out/worker.mjs"
echo "web-variant: $side: $out"
