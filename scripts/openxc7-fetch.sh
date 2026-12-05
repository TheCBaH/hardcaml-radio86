#!/bin/sh
# Fetch the pinned openXC7 tool archive for this arch, verify it, unpack it.
# usage: openxc7-fetch.sh [dest]        (default .openxc7)
#   OPENXC7_ASSETS=<dir>  take the archive from a local directory
#                         instead of downloading (still verified)
# Prints the unpack directory (yosys is in its bin/) on success. Fails if the hash
# differs from scripts/openxc7.pin; nothing is unpacked from an unverified file.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
. "$here/openxc7.pin"
dest=${1:-.openxc7}
case $(uname -m) in
x86_64 | amd64) arch=x86_64 ;;
aarch64 | arm64) arch=aarch64 ;;
*) echo "openxc7-fetch: unsupported machine $(uname -m)" >&2; exit 2 ;;
esac
mkdir -p "$dest"; dest=$(cd "$dest" && pwd)
out=$dest/$OPENXC7_TAG/$arch
dl=$dest/$OPENXC7_TAG/download
mkdir -p "$dl"
name=openxc7-linux-$arch-musl.tar.xz
want=$(eval echo "\$OPENXC7_SHA256_$arch")
f=$dl/$name
if [ -n "${OPENXC7_ASSETS:-}" ]; then
    cp "$OPENXC7_ASSETS/$name" "$f"
elif [ ! -f "$f" ]; then
    curl -fsSL --retry 6 --retry-all-errors --retry-delay 10 -o "$f.part" \
        "https://github.com/$OPENXC7_REPO/releases/download/$OPENXC7_TAG/$name"
    mv "$f.part" "$f"
fi
got=$(sha256sum "$f" | cut -d' ' -f1)
if [ "$got" != "$want" ]; then
    mv "$f" "$f.rejected"
    echo "openxc7-fetch: $name: SHA-256 $got, pinned $want" >&2
    exit 1
fi
if [ ! -f "$out/.unpacked" ]; then
    mkdir -p "$out"
    tar -xJf "$f" -C "$out"
    : > "$out/.unpacked"
fi
echo "$out"
