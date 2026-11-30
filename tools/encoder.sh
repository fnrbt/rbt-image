#!/usr/bin/env bash
# Encoder gate: encode every decodable corpus image in six variants (4:2:0 q30/85/97, 4:4:4, optimal Huffman, grey),
# decode them with this library and stb_image (no warnings, within 3 levels of each other, PSNR floors), then check that
# every file is byte for byte what libjpeg-turbo (Pillow) writes for the same pixels, and that ffmpeg decodes them silently.
# Needs the references of tools/conformance.sh (tests/.cache/ref). Set HEAVY to a wrapper for the dotnet steps.
set -uo pipefail
repo=$(cd "$(dirname "$0")/.." && pwd)
cd "$repo"
out=tests/.cache/enc
rm -rf "$out"; mkdir -p "$out"
[ -x tests/.cache/ref/refdecode ] || tools/ref/build.sh > /dev/null || { echo "reference build failed"; exit 2; }
tools/ref/build-pillow.sh > tests/.cache/ref/pillow.log 2>&1 || { echo "Pillow reference unavailable"; exit 2; }
${HEAVY:-} dotnet build tests/Rbt.Image.Tests/Rbt.Image.Tests.fsproj -c Release -v q -nologo > tests/.cache/build.log 2>&1 \
    || { grep -E "error" tests/.cache/build.log | sort -u | head -40; exit 2; }
bin=tests/Rbt.Image.Tests/bin/Release/net10.0/Rbt.Image.Tests.dll
status=0
${HEAVY:-} dotnet "$bin" encoder-corpus "$out" "$@" | tail -40 || status=1
tests/.cache/ref/pillow-venv/bin/python -I tools/ref/enc-parity.py "$out" | tail -30 || status=1
exit $status
