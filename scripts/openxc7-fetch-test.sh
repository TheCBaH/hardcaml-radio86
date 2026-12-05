#!/bin/sh
# A tampered openXC7 archive is rejected and nothing from it is unpacked.
# usage: openxc7-fetch-test.sh <directory printed by openxc7-fetch.sh>
set -eu
here=$(cd "$(dirname "$0")" && pwd)
. "$here/openxc7.pin"
case $(uname -m) in
x86_64 | amd64) arch=x86_64 ;;
aarch64 | arm64) arch=aarch64 ;;
*) echo "openxc7-fetch-test: unsupported machine" >&2; exit 2 ;;
esac
rel=$1
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/assets"
name=openxc7-linux-$arch-musl.tar.xz
# flip the last byte of the archive
f=$work/assets/$name
size=$(wc -c < "$rel/../download/$name")
head -c $((size - 1)) "$rel/../download/$name" > "$f"
printf 'X' >> "$f"
if OPENXC7_ASSETS=$work/assets "$here/openxc7-fetch.sh" "$work/dest" > "$work/out" 2> "$work/err"; then
    echo "openxc7-fetch-test: a tampered archive was accepted" >&2
    exit 1
fi
grep -q 'SHA-256' "$work/err"
if [ -e "$work/dest/$OPENXC7_TAG/$arch" ]; then
    echo "openxc7-fetch-test: something was unpacked from the tampered archive" >&2
    exit 1
fi
echo "openxc7-fetch-test: a tampered archive is rejected: $(cat "$work/err")"
