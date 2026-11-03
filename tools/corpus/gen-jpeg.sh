#!/usr/bin/env bash
# Generate tests/corpus/jpeg/generated from two source images with IJG libjpeg 9f
# (cjpeg, jpegtran) and cmykjpeg.c. Usage: gen-jpeg.sh <ijg-build-dir> <cmykjpeg> <photo.ppm>
# Every subsampling, baseline/progressive/optimized, restart intervals, grayscale,
# CMYK/YCCK with the Adobe marker, odd sizes, arithmetic coding (expected unsupported).
set -euo pipefail
ijg=$1; cmyk=$2; photo=$3
out=$(cd "$(dirname "$0")/../.." && pwd)/tests/corpus/jpeg/generated
mkdir -p "$out"
crop() { # crop a P6 ppm: crop in out x y w h
python3 -I - "$@" <<'PY'
import sys
src, dst, x0, y0, w, h = sys.argv[1], sys.argv[2], *map(int, sys.argv[3:7])
d = open(src, 'rb').read()
parts = d.split(maxsplit=4)
W, H = int(parts[1]), int(parts[2]); px = parts[4]
rows = [px[(y0 + y) * W * 3 + x0 * 3:(y0 + y) * W * 3 + (x0 + w) * 3] for y in range(h)]
open(dst, 'wb').write(b'P6\n%d %d\n255\n' % (w, h) + b''.join(rows))
PY
}
tmp=$(mktemp -d)
cp "$ijg/testimg.ppm" "$tmp/small.ppm"            # 227x149
crop "$photo" "$tmp/odd.ppm" 37 21 601 403         # odd size, partial MCUs
crop "$photo" "$tmp/tiny.ppm" 100 100 13 7
for src in small odd tiny; do
  for s in 1x1 2x1 1x2 2x2 4x1 4x2; do
    "$ijg/cjpeg" -quality 85 -sample $s "$tmp/$src.ppm" > "$out/${src}_${s}_baseline.jpg"
    "$ijg/cjpeg" -quality 85 -sample $s -progressive "$tmp/$src.ppm" > "$out/${src}_${s}_progressive.jpg"
  done
  "$ijg/cjpeg" -quality 95 -optimize "$tmp/$src.ppm" > "$out/${src}_optimized.jpg"
  "$ijg/cjpeg" -quality 75 -sample 2x2 -restart 1 "$tmp/$src.ppm" > "$out/${src}_restart_1row.jpg"
  "$ijg/cjpeg" -quality 75 -sample 2x2 -restart 3B "$tmp/$src.ppm" > "$out/${src}_restart_3blocks.jpg"
  "$ijg/cjpeg" -quality 75 -sample 1x1 -restart 1B -progressive "$tmp/$src.ppm" > "$out/${src}_restart_progressive.jpg"
  "$ijg/cjpeg" -quality 90 -grayscale "$tmp/$src.ppm" > "$out/${src}_gray.jpg"
  "$ijg/cjpeg" -quality 90 -grayscale -progressive "$tmp/$src.ppm" > "$out/${src}_gray_progressive.jpg"
  "$ijg/cjpeg" -quality 100 -sample 1x1 "$tmp/$src.ppm" > "$out/${src}_q100.jpg"
  "$ijg/cjpeg" -quality 20 "$tmp/$src.ppm" > "$out/${src}_q20.jpg"
  "$ijg/cjpeg" -quality 85 -arithmetic "$tmp/$src.ppm" > "$out/${src}_arithmetic.jpg"
  "$cmyk" "$tmp/$src.ppm" "$out/${src}_cmyk.jpg" cmyk 90 0
  "$cmyk" "$tmp/$src.ppm" "$out/${src}_ycck.jpg" ycck 90 0
  "$cmyk" "$tmp/$src.ppm" "$out/${src}_ycck_progressive.jpg" ycck 90 1
  "$ijg/jpegtran" -restart 2 "$out/${src}_2x2_baseline.jpg" > "$out/${src}_jpegtran_restart2.jpg"
done
rm -rf "$tmp"
ls "$out" | wc -l
