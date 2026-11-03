#!/usr/bin/env bash
# Conformance gate.
#   1. Build the C reference decoder (tools/ref) if needed.
#   2. Decode every corpus image with it into tests/.cache/refout (<rel>.rimg, or <rel>.err),
#      and every JPEG with libjpeg-turbo (Pillow venv, tools/ref/ljt-ref.py) into refout-ljt.
#   3. Build the tests and run the comparison twice: SIMD paths, then scalar (--scalar).
# Exit 0 only when both runs report no FAIL. Usage: tools/conformance.sh [--refs-only | --filter s] [-v]
# Set HEAVY to a wrapper (e.g. ~/Dev/browser/tools/heavy.sh -m 4) to run dotnet under limits.
set -uo pipefail
repo=$(cd "$(dirname "$0")/.." && pwd)
corpus=$repo/tests/corpus
cache=$repo/tests/.cache/refout
ref=$repo/tests/.cache/ref/refdecode
[ -x "$ref" ] || "$repo/tools/ref/build.sh" >/dev/null || { echo "reference build failed"; exit 2; }
mkdir -p "$cache"
find "$corpus" -type f \( -iname '*.png' -o -iname '*.jpg' -o -iname '*.jpeg' -o -iname '*.gif' -o -iname '*.bmp' -o -iname '*.webp' \) | while read -r f; do
    rel=${f#"$corpus"/}
    out=$cache/$rel.rimg
    err=$cache/$rel.err
    if [ ! -e "$out" ] && [ ! -e "$err" ] || [ "$f" -nt "$out" -a "$f" -nt "$err" ]; then
        mkdir -p "$(dirname "$out")"
        rm -f "$out" "$err"
        if ! msg=$(timeout 20 "$ref" decode "$f" "$out" 2>&1); then
            rm -f "$out"; echo "${msg:-reference decoder crashed or timed out}" > "$err"
        fi
    fi
done
# libjpeg-turbo references for JPEG (the gate's primary JPEG reference; see Conformance.fs).
if "$repo/tools/ref/build-pillow.sh" > "$repo/tests/.cache/ref/pillow.log" 2>&1; then
    "$repo/tests/.cache/ref/pillow-venv/bin/python" -I "$repo/tools/ref/ljt-ref.py" "$corpus" "$repo/tests/.cache/refout-ljt" > /dev/null
else
    echo "libjpeg-turbo reference unavailable (tools/ref/build-pillow.sh failed, see tests/.cache/ref/pillow.log): JPEG files are compared with stb_image only"
fi
[ "${1:-}" = "--refs-only" ] && exit 0
cd "$repo"
${HEAVY:-} dotnet build tests/Rbt.Image.Tests/Rbt.Image.Tests.fsproj -c Release -v q -nologo > tests/.cache/build.log 2>&1 \
    || { grep -E "error" tests/.cache/build.log | sort -u | head -40; exit 2; }
bin=tests/Rbt.Image.Tests/bin/Release/net10.0/Rbt.Image.Tests.dll
status=0
${HEAVY:-} dotnet "$bin" conformance "$@" > tests/.cache/conformance-simd.txt; s1=$?
${HEAVY:-} dotnet "$bin" conformance --scalar "$@" > tests/.cache/conformance-scalar.txt; s2=$?
grep -E "^(FAIL|INFO)" tests/.cache/conformance-simd.txt
sed -n '/^directory/,$p' tests/.cache/conformance-simd.txt
tail -1 tests/.cache/conformance-scalar.txt
if ! diff <(grep -E '^(PASS|FAIL|INFO)' tests/.cache/conformance-simd.txt | sed 's/ [0-9.]*ms//') \
          <(grep -E '^(PASS|FAIL|INFO)' tests/.cache/conformance-scalar.txt | sed 's/ [0-9.]*ms//') > tests/.cache/simd-vs-scalar.diff; then
    echo "SIMD and scalar results differ: tests/.cache/simd-vs-scalar.diff"; status=1
fi
[ $s1 -eq 0 ] && [ $s2 -eq 0 ] || status=1
exit $status
