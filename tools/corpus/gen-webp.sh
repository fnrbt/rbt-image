#!/usr/bin/env bash
# Generate tests/corpus/webp/edge with libwebp 1.5.0's own tools (cwebp, img2webp, webpmux),
# built from the reference checkout in tests/.cache/ref/libwebp (tools/ref/build.sh).
#   - animations: explicit offsets, blend / no-blend, dispose none / background, lossy and
#     lossless frames with alpha (webpmux), and an encoder-optimised one (img2webp -mixed)
#   - EXIF orientation 6 on a still image
#   - truncated lossy, lossy+alpha, lossless and animated files (the reference fails on
#     them: the gate only checks robustness, see tests/conformance-overrides.tsv)
# Deterministic: the frames are synthesised here. Usage: tools/corpus/gen-webp.sh
set -euo pipefail
repo=$(cd "$(dirname "$0")/../.." && pwd)
ref=$repo/tests/.cache/ref/libwebp
out=$repo/tests/corpus/webp/edge
[ -d "$ref" ] || { echo "run tools/ref/build.sh first"; exit 2; }
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cp -r "$ref" "$tmp/libwebp"
make -C "$tmp/libwebp" -f makefile.unix -j2 EXTRA_FLAGS=-DWEBP_USE_THREAD DWEBP_LIBS= CWEBP_LIBS= \
    examples/cwebp examples/webpmux examples/img2webp >/dev/null
bin=$tmp/libwebp/examples
mkdir -p "$out"

# Synthetic RGBA frames (PAM): gradients, rings and partial transparency that move.
python3 -I - "$tmp" <<'PY'
import sys, math
d = sys.argv[1]
def pam(name, w, h, f):
    px = bytearray()
    for y in range(h):
        for x in range(w):
            px += bytes(f(x, y))
    open(f"{d}/{name}.pam", "wb").write(
        b"P7\nWIDTH %d\nHEIGHT %d\nDEPTH 4\nMAXVAL 255\nTUPLTYPE RGB_ALPHA\nENDHDR\n" % (w, h) + px)
for k in range(4):
    def f(x, y, k=k):
        r = (x * 255 // 47 + 40 * k) % 256
        g = (y * 255 // 35) % 256
        b = int(128 + 127 * math.sin((x + y + 9 * k) / 5.0))
        cx, cy = 24 + 3 * k, 18
        dist = math.hypot(x - cx, y - cy)
        a = 255 if dist < 9 else (0 if dist > 16 else int(255 * (16 - dist) / 7))
        if k == 3 and x < 8: a = 0
        return (r, g, b, a)
    pam(f"f{k}", 48, 36, f)
def full(x, y):
    return ((x * 5) % 256, (y * 7) % 256, (x * y) % 256, 255 if (x // 8 + y // 8) % 2 else 160)
pam("full", 64, 48, full)
def photo(x, y):
    v = int(128 + 60 * math.sin(x / 7.0) * math.cos(y / 9.0) + 50 * math.sin((x + 2 * y) / 23.0))
    return (max(0, min(255, v)), max(0, min(255, 255 - v)), (x * 3 + y) % 256, 255)
pam("photo", 320, 240, photo)
def photoa(x, y):
    r, g, b, _ = photo(x, y)
    return (r, g, b, (x + y) % 256)
pam("photoa", 320, 240, photoa)
# EXIF (TIFF, little endian) with orientation 6.
import struct
tiff = b"II*\x00" + struct.pack("<I", 8) + struct.pack("<H", 1) + struct.pack("<HHII", 0x0112, 3, 1, 6) + struct.pack("<I", 0)
open(f"{d}/orient6.exif", "wb").write(tiff)
PY

c() { "$bin/cwebp" -quiet "$@"; }
c -q 70 "$tmp/f0.pam" -o "$tmp/f0l.webp"            # lossy + alpha
c -lossless "$tmp/f1.pam" -o "$tmp/f1n.webp"         # lossless
c -q 50 -alpha_filter best "$tmp/f2.pam" -o "$tmp/f2l.webp"
c -lossless -exact "$tmp/f3.pam" -o "$tmp/f3n.webp"
c -lossless "$tmp/full.pam" -o "$tmp/fulln.webp"
c -q 80 "$tmp/full.pam" -o "$tmp/fulll.webp"

# Canvas 64x48. Frame options: +duration+x+y+dispose(0|1)(+b blend | -b no blend).
"$bin/webpmux" -frame "$tmp/fulll.webp" +100+0+0+0+b \
    -frame "$tmp/f0l.webp" +80+4+6+0+b \
    -frame "$tmp/f1n.webp" +60+10+8+1+b \
    -frame "$tmp/f2l.webp" +70+16+12+0+b \
    -frame "$tmp/f3n.webp" +90+2+2+1-b \
    -frame "$tmp/f1n.webp" +40+14+10+0+b \
    -loop 3 -bgcolor 255,0,0,255 -o "$out/anim-blend-dispose.webp"
"$bin/webpmux" -frame "$tmp/f0l.webp" +50+0+0+1+b \
    -frame "$tmp/f1n.webp" +50+8+6+1+b \
    -frame "$tmp/f2l.webp" +50+12+10+1+b \
    -frame "$tmp/fulln.webp" +50+0+0+1+b \
    -frame "$tmp/f3n.webp" +50+6+4+0+b \
    -loop 0 -o "$out/anim-dispose-background.webp"
"$bin/webpmux" -frame "$tmp/f0l.webp" +30+0+0+0-b \
    -frame "$tmp/f1n.webp" +30+0+0+0-b \
    -frame "$tmp/f2l.webp" +30+16+12+0-b \
    -o "$out/anim-no-blend.webp"
"$bin/img2webp" -loop 2 -mixed -d 70 "$tmp/f0.pam" "$tmp/f1.pam" "$tmp/f2.pam" "$tmp/f3.pam" -o "$out/anim-img2webp-mixed.webp" >/dev/null
"$bin/img2webp" -loop 0 -lossy -q 60 -d 40 "$tmp/f3.pam" "$tmp/f2.pam" "$tmp/f1.pam" "$tmp/f0.pam" -o "$out/anim-img2webp-lossy.webp" >/dev/null

# Still images.
c -q 75 "$tmp/photo.pam" -o "$tmp/photo-lossy.webp"
c -q 75 -alpha_q 90 "$tmp/photoa.pam" -o "$tmp/photo-alpha.webp"
c -lossless "$tmp/photoa.pam" -o "$tmp/photo-lossless.webp"
"$bin/webpmux" -set exif "$tmp/orient6.exif" "$tmp/photo-lossy.webp" -o "$out/exif-orientation-6.webp"
c -q 90 -sharp_yuv -f 60 -sharpness 3 -sns 80 -segments 4 "$tmp/photo.pam" -o "$out/lossy-strong-filter.webp"
c -q 30 -f 40 -strong "$tmp/photo.pam" -o "$out/lossy-q30.webp"
c -q 85 -f 30 -nostrong -partition_limit 50 "$tmp/photoa.pam" -o "$out/lossy-alpha-simple.webp"
c -lossless -z 9 "$tmp/photoa.pam" -o "$out/lossless-z9.webp"
c -near_lossless 40 "$tmp/photo.pam" -o "$out/near-lossless-40.webp"

# Truncated copies.
cut() { python3 -I -c "import sys; d=open(sys.argv[1],'rb').read(); open(sys.argv[2],'wb').write(d[:int(len(d)*float(sys.argv[3]))])" "$@"; }
cut "$tmp/photo-lossy.webp" "$out/trunc-lossy-60.webp" 0.6
cut "$tmp/photo-lossy.webp" "$out/trunc-lossy-header.webp" 0.02
cut "$tmp/photo-alpha.webp" "$out/trunc-lossy-alpha-80.webp" 0.8
cut "$tmp/photo-alpha.webp" "$out/trunc-lossy-alpha-30.webp" 0.3
cut "$tmp/photo-lossless.webp" "$out/trunc-lossless-50.webp" 0.5
cut "$tmp/photo-lossless.webp" "$out/trunc-lossless-5.webp" 0.05
cut "$out/anim-blend-dispose.webp" "$out/trunc-anim-70.webp" 0.7
echo "generated $(ls "$out" | wc -l) files in $out"
