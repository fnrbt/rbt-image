#!/usr/bin/env bash
# Build the reference decoder (stb_image + libwebp 1.5.0 from source) into tests/.cache/ref.
# Not part of the package: it exists only for the conformance gate and the benchmark.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../.." && pwd)
cache=$repo/tests/.cache/ref
mkdir -p "$cache"
if [ ! -f "$cache/libwebp/src/libwebp.a" ]; then
    rm -rf "$cache/libwebp"
    git clone -q --depth 1 --branch v1.5.0 https://github.com/webmproject/libwebp "$cache/libwebp"
    make -C "$cache/libwebp" -f makefile.unix -j2 src/libwebp.a src/demux/libwebpdemux.a sharpyuv/libsharpyuv.a >/dev/null
fi
gcc -O2 -o "$cache/refdecode" "$here/refdecode.c" -I"$cache/libwebp/src" \
    "$cache/libwebp/src/demux/libwebpdemux.a" "$cache/libwebp/src/libwebp.a" "$cache/libwebp/sharpyuv/libsharpyuv.a" -lm -lpthread
echo "$cache/refdecode"
