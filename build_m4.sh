#!/usr/bin/env bash
# Copyright (c) Meta Platforms, Inc. and affiliates.
# All rights reserved.
#
# This source code is licensed under the BSD-style license found in the
# LICENSE file in the root directory of this source tree.

set -euo pipefail

out=$1
version=1.4.21
# Same GNU release archive as fbsource/third-party/m4/1.4.21/source.tar.gz.
sha256=38ae59f7a30bf9c108193cc5c25fbb06014f21e230c7ede2eff614f7b7c37ed8
tmp=
rc=
for sig in 1 2 3 13 15; do eval "trap 'exit $((sig + 128))' $sig"; done
trap 'rc=$?; set +e; if [[ -n "$tmp" ]]; then rm -rf -- "$tmp"; fi; exit "$rc"' EXIT
tmp=$(mktemp -d "${TMPDIR:-/tmp}/glean-m4.XXXXXXXX")
archive="$tmp/m4.tar.gz"
if [[ -n ${M4_SOURCE_ARCHIVE:-} ]]; then
    cp "$M4_SOURCE_ARCHIVE" "$archive"
else
    url="https://ftp.gnu.org/gnu/m4/m4-$version.tar.gz"
    if command -v curl >/dev/null; then
        curl --fail --location --silent --show-error --output "$archive" "$url"
    else
        wget -O "$archive" "$url"
    fi
fi
if command -v sha256sum >/dev/null; then
    digest=$(sha256sum "$archive")
else
    digest=$(shasum -a 256 "$archive")
fi
if [[ ${digest%% *} != "$sha256" ]]; then
    printf 'GNU M4 %s source archive checksum mismatch\n' "$version" >&2
    exit 1
fi

tar -xzf "$archive" -C "$tmp"
(
    cd "$tmp/m4-$version"
    unset MAKEFLAGS MFLAGS
    ./configure --disable-nls --disable-dependency-tracking --without-libsigsegv-prefix
    make -j2
)
mkdir -p "$(dirname "$out")"
install -m 755 "$tmp/m4-$version/src/m4" "$out.tmp"
mv -f "$out.tmp" "$out"
