#!/usr/bin/env python3
"""Generate the APNG and PNG edge-case corpus (python3 standard library only).

    tools/corpus/gen-apng.py [repo]

Writes tests/corpus/png/apng/*.png and tests/corpus/png/edge/*.png. For each file whose
expected result can be computed here it also writes <name>.frames.rimg: the expected frames
(straight RGBA, composited on the full canvas) in the reference decoders' RIMG layout,
"RIMG" width height frames loop, then per frame delay_ms and width*height*4 bytes. The
conformance harness compares every frame (and delay) with it instead of with stb_image,
which shows only the default image of an APNG and fails on truncated files.

The compositing model is APNG 1.0 as browsers implement it: the canvas starts transparent
black; dispose BACKGROUND clears the frame rectangle, PREVIOUS restores it (on the first
frame PREVIOUS acts as BACKGROUND); blend OVER is straight-alpha source-over with the
arithmetic of Rbt.Image (libwebp's BlendPixelNonPremult; over a transparent pixel the
source is taken as is). Truncated image data: the complete rows decoded so far (for
Adam7, of the passes decoded so far), the rest transparent; the animation ends there.
"""
import os
import struct
import sys
import zlib

repo = sys.argv[1] if len(sys.argv) > 1 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..")
apng_dir = os.path.join(repo, "tests", "corpus", "png", "apng")
edge_dir = os.path.join(repo, "tests", "corpus", "png", "edge")
os.makedirs(apng_dir, exist_ok=True)
os.makedirs(edge_dir, exist_ok=True)

ADAM7 = [(0, 0, 8, 8), (4, 0, 8, 8), (0, 4, 4, 8), (2, 0, 4, 4), (0, 2, 2, 4), (1, 0, 2, 2), (0, 1, 1, 2)]


def chunk(typ, data):
    c = typ.encode("ascii") + data
    return struct.pack(">I", len(data)) + c + struct.pack(">I", zlib.crc32(c) & 0xFFFFFFFF)


def ihdr(w, h, depth=8, color=6, interlace=0):
    return chunk("IHDR", struct.pack(">IIBBBBB", w, h, depth, color, 0, 0, interlace))


# ---- images: lists of (r, g, b, a) ------------------------------------------------------

def pattern(w, h, seed, alpha=None):
    px = []
    for y in range(h):
        for x in range(w):
            r = (x * 37 + y * 11 + seed * 53) & 255
            g = (x * 5 + y * 29 + seed * 17) & 255
            b = ((x ^ y) * 13 + seed * 91) & 255
            a = 255 if alpha is None else alpha(x, y)
            px.append((r, g, b, a))
    return px


def solid(w, h, c):
    return [c] * (w * h)


def paeth(a, b, c):
    p = a + b - c
    pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
    if pa <= pb and pa <= pc:
        return a
    return b if pb <= pc else c


def filter_rows(rows, bpp):
    """Filter raw rows (bytes) with a rotating filter type; returns the filtered stream."""
    out = bytearray()
    prev = bytes(len(rows[0])) if rows else b""
    for k, row in enumerate(rows):
        ft = k % 5
        f = bytearray(len(row))
        for i in range(len(row)):
            a = row[i - bpp] if i >= bpp else 0
            b = prev[i]
            c = prev[i - bpp] if i >= bpp else 0
            pred = (0, a, b, (a + b) >> 1, paeth(a, b, c))[ft]
            f[i] = (row[i] - pred) & 255
        out.append(ft)
        out += f
        prev = row
    return bytes(out)


def raw_stream(px, w, h, color=6, interlace=0):
    """The filtered (uncompressed) image data for RGBA pixels, colour type 6 or 2."""
    ch = 4 if color == 6 else 3

    def row_bytes(xs, y):
        b = bytearray()
        for x in xs:
            b += bytes(px[y * w + x][:ch])
        return bytes(b)

    if not interlace:
        return filter_rows([row_bytes(range(w), y) for y in range(h)], ch)
    out = b""
    for (xs, ys, dx, dy) in ADAM7:
        cols = list(range(xs, w, dx))
        rows = list(range(ys, h, dy))
        if cols and rows:
            out += filter_rows([row_bytes(cols, y) for y in rows], ch)
    return out


def decoded_rows(stream_prefix_len, w, h, color, interlace):
    """Which pixels are set after `stream_prefix_len` decompressed bytes: a list of bools."""
    ch = 4 if color == 6 else 3
    done = [False] * (w * h)
    if not interlace:
        stride = w * ch + 1
        for y in range(min(h, stream_prefix_len // stride)):
            for x in range(w):
                done[y * w + x] = True
        return done
    off = 0
    for (xs, ys, dx, dy) in ADAM7:
        cols = list(range(xs, w, dx))
        rows = list(range(ys, h, dy))
        if not cols or not rows:
            continue
        stride = len(cols) * ch + 1
        for k, y in enumerate(rows):
            if off + (k + 1) * stride <= stream_prefix_len:
                for x in cols:
                    done[y * w + x] = True
        off += len(rows) * stride
    return done


# ---- compositing ----------------------------------------------------------------------

def blend_over(s, d):
    sr, sg, sb, sa = s
    dr, dg, db, da = d
    if sa == 255:
        return s
    if sa == 0:
        return d
    if da == 0:
        return s
    dfa = (da * (256 - sa)) >> 8
    ba = sa + dfa
    scale = (1 << 24) // ba
    ch = lambda sc, dc: ((sc * sa + dc * dfa) * scale) >> 24
    return (ch(sr, dr), ch(sg, dg), ch(sb, db), ba)


def delay_ms(num, den):
    den = den or 100
    return (num * 1000 + den // 2) // den


class Frame:
    def __init__(self, w, h, px, x=0, y=0, dispose=0, blend=0, delay=(1, 10)):
        self.w, self.h, self.px, self.x, self.y = w, h, px, x, y
        self.dispose, self.blend, self.delay = dispose, blend, delay


def composite(cw, ch, frames, masks=None):
    canvas = [(0, 0, 0, 0)] * (cw * ch)
    out = []
    for k, f in enumerate(frames):
        mask = masks[k] if masks else None
        dispose = 1 if (k == 0 and f.dispose == 2) else f.dispose
        saved = list(canvas)
        for yy in range(f.h):
            for xx in range(f.w):
                ci = (f.y + yy) * cw + f.x + xx
                s = f.px[yy * f.w + xx]
                if mask is not None and not mask[yy * f.w + xx]:
                    s = (0, 0, 0, 0)
                canvas[ci] = s if f.blend == 0 else blend_over(s, canvas[ci])
        out.append((delay_ms(*f.delay), list(canvas)))
        if dispose == 1:
            for yy in range(f.h):
                for xx in range(f.w):
                    canvas[(f.y + yy) * cw + f.x + xx] = (0, 0, 0, 0)
        elif dispose == 2:
            for yy in range(f.h):
                for xx in range(f.w):
                    ci = (f.y + yy) * cw + f.x + xx
                    canvas[ci] = saved[ci]
    return out


def write_rimg(path, w, h, frames, loop):
    with open(path, "wb") as f:
        f.write(b"RIMG" + struct.pack("<IIII", w, h, len(frames), loop))
        for delay, px in frames:
            f.write(struct.pack("<I", delay))
            f.write(bytes(c for p in px for c in p))


# ---- APNG writer ------------------------------------------------------------------------

def fctl(seq, f):
    return chunk("fcTL", struct.pack(">IIIIIHHBB", seq, f.w, f.h, f.x, f.y, f.delay[0], f.delay[1], f.dispose, f.blend))


def apng(cw, ch, frames, plays=0, default=None, color=6, interlace=0, seq_gap_at=None, num_frames=None):
    """frames: animation frames. default: pixels of a default image that is not part of the
    animation (IDAT without fcTL); None makes frames[0] the default image."""
    out = b"\x89PNG\r\n\x1a\n" + ihdr(cw, ch, 8, color, interlace)
    out += chunk("acTL", struct.pack(">II", num_frames if num_frames is not None else len(frames), plays))
    seq = 0
    pieces = []
    if default is not None:
        out += chunk("IDAT", zlib.compress(raw_stream(default, cw, ch, color, interlace), 9))
    for k, f in enumerate(frames):
        if seq_gap_at is not None and k == seq_gap_at:
            seq += 1
        out += fctl(seq, f)
        seq += 1
        data = zlib.compress(raw_stream(f.px, f.w, f.h, color, interlace), 9)
        if k == 0 and default is None:
            # Split the IDAT in two chunks.
            half = len(data) // 2
            out += chunk("IDAT", data[:half]) + chunk("IDAT", data[half:])
        else:
            # fdAT, split in pieces of 50 bytes.
            for i in range(0, len(data), 50):
                out += chunk("fdAT", struct.pack(">I", seq) + data[i:i + 50])
                seq += 1
    out += chunk("IEND", b"")
    return out


def save(dirname, name, data, w=None, h=None, frames=None, loop=0):
    with open(os.path.join(dirname, name + ".png"), "wb") as f:
        f.write(data)
    if frames is not None:
        write_rimg(os.path.join(dirname, name + ".frames.rimg"), w, h, frames, loop)


def opaque_only(frames):
    return frames


W, H = 24, 20

# 1. Default image is frame 0; dispose none, blend source, full frames.
fs = [Frame(W, H, pattern(W, H, s), delay=(s + 1, 10)) for s in range(3)]
save(apng_dir, "apng-basic", apng(W, H, fs, plays=0), W, H, composite(W, H, fs), 0)

# 2. Sub-frames with offsets and dispose BACKGROUND.
fs = [Frame(W, H, pattern(W, H, 1)),
      Frame(8, 6, solid(8, 6, (255, 0, 0, 255)), x=3, y=2, dispose=1, delay=(1, 4)),
      Frame(10, 5, pattern(10, 5, 2), x=14, y=15, dispose=1, delay=(3, 0)),
      Frame(5, 5, solid(5, 5, (0, 0, 255, 255)), x=0, y=0, delay=(250, 1000))]
save(apng_dir, "apng-dispose-background", apng(W, H, fs, plays=3), W, H, composite(W, H, fs), 3)

# 3. Dispose PREVIOUS (also on the first frame, where it acts as BACKGROUND).
fs = [Frame(W, H, pattern(W, H, 3), dispose=2),
      Frame(W, H, pattern(W, H, 4)),
      Frame(9, 9, solid(9, 9, (0, 255, 0, 255)), x=5, y=5, dispose=2),
      Frame(6, 4, solid(6, 4, (255, 255, 0, 255)), x=10, y=1, dispose=2),
      Frame(4, 4, solid(4, 4, (255, 0, 255, 255)), x=1, y=14)]
save(apng_dir, "apng-dispose-previous", apng(W, H, fs), W, H, composite(W, H, fs), 0)

# 4. Blend OVER with partial alpha.
alpha = lambda x, y: (x * 23 + y * 7) & 255
fs = [Frame(W, H, pattern(W, H, 5, lambda x, y: 255 if (x + y) % 3 else 0)),
      Frame(W, H, pattern(W, H, 6, alpha), blend=1),
      Frame(12, 10, pattern(12, 10, 7, lambda x, y: 128), x=6, y=4, blend=1, dispose=1),
      Frame(12, 10, pattern(12, 10, 8, alpha), x=2, y=8, blend=1, dispose=2),
      Frame(W, H, pattern(W, H, 9, lambda x, y: 64 + x), blend=1)]
save(apng_dir, "apng-blend-over", apng(W, H, fs), W, H, composite(W, H, fs), 0)

# 5. The default image is not part of the animation.
fs = [Frame(W, H, pattern(W, H, 10, lambda x, y: 200)),
      Frame(7, 7, solid(7, 7, (10, 20, 30, 255)), x=17, y=13, blend=1),
      Frame(W, H, pattern(W, H, 11))]
save(apng_dir, "apng-default-excluded", apng(W, H, fs, default=solid(W, H, (255, 0, 0, 255))), W, H, composite(W, H, fs), 0)

# 6. Interlaced RGB frames with offsets, mixed operations.
fs = [Frame(W, H, pattern(W, H, 12)),
      Frame(13, 11, pattern(13, 11, 13), x=11, y=9, dispose=1),
      Frame(3, 17, pattern(3, 17, 14), x=1, y=2, dispose=2),
      Frame(W, 1, pattern(W, 1, 15), x=0, y=19)]
save(apng_dir, "apng-interlaced-rgb", apng(W, H, fs, color=2, interlace=1), W, H, composite(W, H, fs), 0)

# 7. Sequence number gap before frame 2: the animation is frames 0 and 1.
fs = [Frame(W, H, pattern(W, H, 16)), Frame(W, H, pattern(W, H, 17)), Frame(W, H, pattern(W, H, 18))]
save(apng_dir, "apng-sequence-gap", apng(W, H, fs, seq_gap_at=2), W, H, composite(W, H, fs[:2]), 0)

# 8. acTL with one frame: a still image.
fs = [Frame(W, H, pattern(W, H, 19))]
save(apng_dir, "apng-single-frame", apng(W, H, fs), W, H, [(0, fs[0].px)], 1)

# 9. More frames than acTL announces: only num_frames are shown.
fs = [Frame(W, H, pattern(W, H, 20 + s)) for s in range(4)]
save(apng_dir, "apng-extra-frames", apng(W, H, fs, num_frames=2), W, H, composite(W, H, fs[:2]), 0)


# 10/11. Truncated APNGs: cut inside the image data of the third frame.
def truncated_apng(name, color, interlace):
    fs = [Frame(W, H, pattern(W, H, 30)), Frame(W, H, pattern(W, H, 31), blend=1),
          Frame(W, H, pattern(W, H, 32, lambda x, y: 255 - x * 5), blend=1), Frame(W, H, pattern(W, H, 33))]
    full = apng(W, H, fs, color=color, interlace=interlace)
    # Find the fdAT chunks of frame 2 (sequence numbers after the third fcTL).
    third = -1
    p, count = 8, 0
    while p < len(full):
        ln, = struct.unpack(">I", full[p:p + 4])
        if full[p + 4:p + 8] == b"fcTL":
            count += 1
            if count == 3:
                third = p
        p += 12 + ln
    # Cut in the middle of frame 2's zlib stream (after about 40% of it).
    data = zlib.compress(raw_stream(fs[2].px, W, H, color, interlace), 9)
    keep = int(len(data) * 0.4)
    # Position in the file of the byte `keep` of the stream: walk the fdAT pieces.
    p = third + 12 + 26
    left = keep
    while True:
        ln, = struct.unpack(">I", full[p:p + 4])
        payload = ln - 4
        if left <= payload:
            cut = p + 12 + left
            break
        left -= payload
        p += 12 + ln
    prefix = zlib.decompressobj().decompress(data[:keep])
    mask = decoded_rows(len(prefix), W, H, color, interlace)
    frames = composite(W, H, fs[:3], masks=[None, None, mask])
    save(apng_dir, name, full[:cut], W, H, frames, 0)


truncated_apng("apng-truncated", 6, 0)
truncated_apng("apng-truncated-interlaced", 6, 1)


# ---- PNG edge cases (still images) ---------------------------------------------------------

def still(w, h, px, color=6, interlace=0, idat_split=None, extra=b""):
    data = zlib.compress(raw_stream(px, w, h, color, interlace), 9)
    out = b"\x89PNG\r\n\x1a\n" + ihdr(w, h, 8, color, interlace) + extra
    if idat_split:
        for i in range(0, len(data), idat_split):
            out += chunk("IDAT", data[i:i + idat_split])
    else:
        out += chunk("IDAT", data)
    return out + chunk("IEND", b""), data


EW, EH = 40, 33


def truncated_still(name, interlace, fraction):
    px = pattern(EW, EH, 40 + interlace)
    full, data = still(EW, EH, px, interlace=interlace, idat_split=100)
    keep = int(len(data) * fraction)
    # The file up to byte `keep` of the stream (IDAT pieces of 100 bytes after IHDR).
    start = 8 + 25
    pieces, left = 0, keep
    while left > 100:
        left -= 100
        pieces += 1
    cut = start + pieces * 112 + 8 + left
    prefix = zlib.decompressobj().decompress(data[:keep])
    mask = decoded_rows(len(prefix), EW, EH, 6, interlace)
    frame = [p if m else (0, 0, 0, 0) for p, m in zip(px, mask)]
    save(edge_dir, name, full[:cut], EW, EH, [(0, frame)], 1)


truncated_still("truncated", 0, 0.5)
truncated_still("truncated-interlaced", 1, 0.5)
truncated_still("truncated-interlaced-early", 1, 0.08)

# No IEND: the image is complete.
px = pattern(EW, EH, 50)
full, _ = still(EW, EH, px)
save(edge_dir, "no-iend", full[:-12], EW, EH, [(0, px)], 1)

# The zlib stream ends (final block) before the image is complete: the rows present.
px = pattern(EW, EH, 51)
raw = raw_stream(px, EW, EH)
stride = EW * 4 + 1
short = zlib.compress(raw[:stride * 20], 9)
out = b"\x89PNG\r\n\x1a\n" + ihdr(EW, EH) + chunk("IDAT", short) + chunk("IEND", b"")
save(edge_dir, "short-stream", out, EW, EH, [(0, px[:EW * 20] + [(0, 0, 0, 0)] * (EW * (EH - 20)))], 1)

# A bad filter type on row 10: rows 0..9.
raw = bytearray(raw_stream(px, EW, EH))
raw[10 * stride] = 7
out = b"\x89PNG\r\n\x1a\n" + ihdr(EW, EH) + chunk("IDAT", zlib.compress(bytes(raw), 9)) + chunk("IEND", b"")
save(edge_dir, "bad-filter", out, EW, EH, [(0, px[:EW * 10] + [(0, 0, 0, 0)] * (EW * (EH - 10)))], 1)

# CRC error in an IDAT: must fail (libpng rejects it).
full, _ = still(EW, EH, px)
bad = bytearray(full)
bad[8 + 25 + 8 + 5] ^= 0x10
save(edge_dir, "idat-crc-error", bytes(bad))

# Corrupt deflate data with a correct CRC (an invalid code part-way): no crash.
data = bytearray(zlib.compress(raw_stream(px, EW, EH), 9))
for i in range(len(data) // 2, len(data) // 2 + 6):
    data[i] = 0xFF
out = b"\x89PNG\r\n\x1a\n" + ihdr(EW, EH) + chunk("IDAT", bytes(data)) + chunk("IEND", b"")
save(edge_dir, "corrupt-deflate", out)

# A huge IHDR with a tiny stream: must fail cleanly (limit or truncation).
out = b"\x89PNG\r\n\x1a\n" + ihdr(1 << 30, 1 << 30) + chunk("IDAT", zlib.compress(b"\0" * 64)) + chunk("IEND", b"")
save(edge_dir, "huge-dimensions", out)

# A chunk length beyond the end of the file.
out = b"\x89PNG\r\n\x1a\n" + ihdr(EW, EH) + struct.pack(">I", 0x7FFFFF00) + b"IDAT" + zlib.compress(raw_stream(px, EW, EH))[:50]
save(edge_dir, "bad-chunk-length", out)

print("wrote", apng_dir, "and", edge_dir)
