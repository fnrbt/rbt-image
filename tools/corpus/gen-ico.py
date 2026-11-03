#!/usr/bin/env python3
"""Generate the ICO / CUR conformance corpus (python3 standard library only).

    tools/corpus/gen-ico.py [repo]

Writes tests/corpus/ico/<name>.ico (or .cur) and <name>.expected.png: the pixels of the
entry Rbt.Image picks with no size bound (the largest; ties: the highest bit depth), as
straight RGBA. A BMP entry's alpha: a 32-bit entry uses its alpha bytes unless they are
all zero; otherwise the AND mask gives it (1 = transparent).
"""
import os
import struct
import sys
import zlib

repo = sys.argv[1] if len(sys.argv) > 1 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..")
out_dir = os.path.join(repo, "tests", "corpus", "ico")
os.makedirs(out_dir, exist_ok=True)


def png_rgba(w, h, px):
    def chunk(t, d):
        c = t + d
        return struct.pack(">I", len(d)) + c + struct.pack(">I", zlib.crc32(c) & 0xFFFFFFFF)
    raw = b"".join(b"\0" + bytes(c for p in px[y * w:(y + 1) * w] for c in p) for y in range(h))
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 6, 0, 0, 0))
            + chunk(b"IDAT", zlib.compress(raw, 9)) + chunk(b"IEND", b""))


def image(w, h, seed, alpha=None):
    return [((x * 31 + seed * 40) & 255, (y * 23 + seed * 7) & 255, ((x + y) * 9 + seed) & 255,
             255 if alpha is None else alpha(x, y)) for y in range(h) for x in range(w)]


def circle_mask(w, h):
    """1 = transparent outside a circle."""
    cx, cy, r2 = (w - 1) / 2, (h - 1) / 2, (min(w, h) / 2) ** 2
    return [1 if (x - cx) ** 2 + (y - cy) ** 2 > r2 else 0 for y in range(h) for x in range(w)]


def palette_for(bpp, seed, count=None):
    n = count or (1 << bpp)
    return [((i * 67 + seed) & 255, (i * 29 + seed * 3) & 255, (i * 151) & 255) for i in range(n)]


class Entry:
    def __init__(self, w, h, bpp, data, expected):
        self.w, self.h, self.bpp, self.data, self.expected = w, h, bpp, data, expected


def bmp_entry(w, h, bpp, seed, mask=None, alpha=None, colors_used=0, zero_alpha=False):
    """A DIB entry. Returns Entry with the expected straight RGBA pixels."""
    mask = mask or [0] * (w * h)
    pal = palette_for(bpp, seed, colors_used or None) if bpp <= 8 else None
    stride = ((w * bpp + 31) // 32) * 4
    xor = bytearray()
    expected = [None] * (w * h)
    for row in range(h - 1, -1, -1):   # bottom-up
        line = bytearray(stride)
        for x in range(w):
            i = row * w + x
            if bpp <= 8:
                ix = (x * 7 + row * 3 + seed) % len(pal)
                per = 8 // bpp
                line[x // per] |= ix << (8 - bpp * (x % per + 1))
                r, g, b = pal[ix]
                a = 255
            else:
                r, g, b = ((x * 31 + seed * 40) & 255, (row * 23 + seed * 7) & 255, ((x + row) * 9 + seed) & 255)
                a = 255
                if bpp == 32:
                    a = 0 if zero_alpha else (alpha(x, row) if alpha else 255)
                o = x * (bpp // 8)
                line[o:o + 3] = bytes((b, g, r))
                if bpp == 32:
                    line[o + 3] = a
            expected[i] = [r, g, b, a]
        xor += line
    use_mask = bpp < 32 or zero_alpha
    for i in range(w * h):
        if use_mask:
            expected[i][3] = 0 if mask[i] else 255
    mstride = ((w + 31) // 32) * 4
    andm = bytearray()
    for row in range(h - 1, -1, -1):
        line = bytearray(mstride)
        for x in range(w):
            if mask[row * w + x]:
                line[x >> 3] |= 0x80 >> (x & 7)
        andm += line
    ncolors = len(pal) if pal else 0
    hdr = struct.pack("<IiiHHIIiiII", 40, w, 2 * h, 1, bpp, 0, len(xor) + len(andm), 0, 0, colors_used, 0)
    palbytes = b"".join(bytes((b, g, r, 0)) for (r, g, b) in pal) if pal else b""
    return Entry(w, h, bpp, hdr + palbytes + bytes(xor) + bytes(andm), [tuple(p) for p in expected])


def png_entry(w, h, seed):
    px = image(w, h, seed, lambda x, y: (x * 5 + y * 3) & 255)
    return Entry(w, h, 32, png_rgba(w, h, px), px)


def write(name, entries, chosen, cur=False, ext=None):
    count = len(entries)
    out = struct.pack("<HHH", 0, 2 if cur else 1, count)
    offset = 6 + 16 * count
    body = b""
    for k, e in enumerate(entries):
        planes_or_x, bits_or_y = (k + 1, k + 2) if cur else (1, e.bpp)
        ncolors = (1 << e.bpp) if e.bpp < 8 else 0
        out += struct.pack("<BBBBHHII", e.w & 255, e.h & 255, ncolors, 0, planes_or_x, bits_or_y, len(e.data), offset + len(body))
        body += e.data
    path = os.path.join(out_dir, name + (ext or (".cur" if cur else ".ico")))
    with open(path, "wb") as f:
        f.write(out + body)
    c = entries[chosen]
    with open(os.path.join(out_dir, name + ".expected.png"), "wb") as f:
        f.write(png_rgba(c.w, c.h, c.expected))


soft = lambda x, y: (x * 8 + y * 4) & 255
write("multi-size", [bmp_entry(16, 16, 8, 1, circle_mask(16, 16)), bmp_entry(32, 32, 32, 2, alpha=soft),
                     bmp_entry(24, 24, 4, 3, circle_mask(24, 24))], 1)
write("depth-tie", [bmp_entry(32, 32, 4, 4, circle_mask(32, 32)), bmp_entry(32, 32, 32, 5, alpha=soft),
                    bmp_entry(32, 32, 8, 6, circle_mask(32, 32))], 1)
write("png-entry", [bmp_entry(16, 16, 32, 7, alpha=soft), png_entry(48, 48, 8)], 1)
write("mono", [bmp_entry(32, 32, 1, 9, circle_mask(32, 32))], 0)
write("zero-alpha", [bmp_entry(32, 32, 32, 10, circle_mask(32, 32), zero_alpha=True)], 0)
write("rgb24-odd-width", [bmp_entry(20, 13, 24, 11, circle_mask(20, 13)), bmp_entry(5, 5, 24, 12)], 0)
write("big-png", [bmp_entry(64, 64, 8, 13, circle_mask(64, 64)), png_entry(256, 256, 14)], 1)
write("cursor", [bmp_entry(32, 32, 8, 15, circle_mask(32, 32))], 0, cur=True)
write("short-palette", [bmp_entry(32, 32, 8, 16, circle_mask(32, 32), colors_used=16)], 0)
write("four-bit-only", [bmp_entry(48, 48, 4, 17, circle_mask(48, 48)), bmp_entry(16, 16, 4, 18)], 0)
print("wrote", out_dir)
