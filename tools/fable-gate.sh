#!/usr/bin/env bash
# Fable gate: compile the library with Fable (tests/fable), decode a subset of the
# conformance corpus under Node and on .NET (scalar), and compare the per-file results.
# Lossless formats must be identical; JPEG differences are reported (also required equal
# unless explained). Set HEAVY to a wrapper for the dotnet steps.
set -uo pipefail
repo=$(cd "$(dirname "$0")/.." && pwd)
cd "$repo"
out=tests/.cache/fable
rm -rf "$out/js"; mkdir -p "$out"
c=tests/corpus
{
  ls $c/png/pngsuite/[!x]*.png
  ls $c/png/apng/*.png 2>/dev/null
  ls $c/jpeg/generated/*baseline*.jpg $c/jpeg/generated/*progressive*.jpg $c/jpeg/generated/*cmyk*.jpg $c/jpeg/generated/*gray*.jpg
  ls $c/gif/suite/*.gif
  ls $c/webp/libwebp-test-data/lossless*.webp $c/webp/libwebp-test-data/vp80-0[0-2]*.webp $c/webp/libwebp-test-data/alpha*.webp
  ls $c/real/*.png $c/real/*.jpg $c/real/*.gif $c/real/*.webp $c/real/*.ico
  ls $c/bmp/bmpsuite/g/*.bmp $c/ico/*.ico 2>/dev/null
  # HEIC: the small corpus files decode to pixels (HEVC intra, libheif's float32 colour conversion); the large Nokia ones would take minutes under Node.
  ls $c/heic/gen-*.heic $c/heic/nokia-C025.heic 2>/dev/null
} > $out/files.txt
echo "files: $(wc -l < $out/files.txt)"
${HEAVY:-} dotnet tool restore > $out/tool.log 2>&1 || { cat $out/tool.log; exit 2; }
${HEAVY:-} dotnet fable tests/fable --outDir $out/js --noCache > $out/fable.log 2>&1 || { tail -40 $out/fable.log; exit 2; }
grep -iE "warning|error" $out/fable.log | grep -v "^$" | head -20
echo '{"type":"module"}' > $out/js/package.json
${HEAVY:-} dotnet run --project tests/fable/Rbt.Image.FableTests.fsproj -c Release -- $out/files.txt > $out/dotnet.txt 2> $out/dotnet.err || { tail $out/dotnet.err; exit 2; }
timeout 1800 node --stack-size=8000 $out/js/Main.js $out/files.txt > $out/node.txt 2> $out/node.err || { tail $out/node.err; exit 2; }
echo ".NET: $(cat $out/dotnet.err)   Node: $(cat $out/node.err)"
if diff $out/dotnet.txt $out/node.txt > $out/diff.txt; then
    echo "fable gate: $(wc -l < $out/node.txt) files identical on .NET and Node"; exit 0
else
    echo "fable gate: differences:"; cat $out/diff.txt | head -40
    grep -c '^<' $out/diff.txt
    exit 1
fi
