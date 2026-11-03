#!/usr/bin/env python3
"""Generate small deterministic GIF and BMP edge cases (python3 standard library only).

    tools/corpus/gen-edge.py [repo]

Writes tests/corpus/gif/edge/*.gif and tests/corpus/bmp/edge/*.bmp: truncated data, frame
rectangles outside the canvas, huge dimensions, bad codes and offsets. They test robustness
(no crash, no hang, bounded allocation); tests/conformance-overrides.tsv says which are
compared with stb_image and which only must not crash.
"""
import os
import struct
import sys

repo = sys.argv[1] if len(sys.argv) > 1 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..")
gif_dir = os.path.join(repo, "tests", "corpus", "gif", "edge")
bmp_dir = os.path.join(repo, "tests", "corpus", "bmp", "edge")
os.makedirs(gif_dir, exist_ok=True)
os.makedirs(bmp_dir, exist_ok=True)


def lzw_encode(indices, min_size):
    """GIF LZW (LSB-first codes, clear first, end-of-information last)."""
    clear, eoi = 1 << min_size, (1 << min_size) + 1
    out, acc, nbits = bytearray(), 0, 0

    def put(code, width):
        nonlocal acc, nbits
        acc |= code << nbits
        nbits += width
        while nbits >= 8:
            out.append(acc & 255)
            acc >>= 8
            nbits -= 8

    width = min_size + 1
    table = {bytes([i]): i for i in range(clear)}
    nxt = eoi + 1
    put(clear, width)
    cur = b""
    for ix in indices:
        s = cur + bytes([ix])
        if s in table:
            cur = s
            continue
        put(table[cur], width)
        if nxt < 4096:
            table[s] = nxt
            nxt += 1
            if nxt > (1 << width) and width < 12:
                width += 1
        else:
            put(clear, width)
            table = {bytes([i]): i for i in range(clear)}
            nxt, width = eoi + 1, min_size + 1
        cur = bytes([ix])
    if cur:
        put(table[cur], width)
    put(eoi, width)
    if nbits:
        out.append(acc & 255)
    return bytes(out)


def sub_blocks(data):
    out = bytearray()
    for i in range(0, len(data), 255):
        piece = data[i:i + 255]
        out.append(len(piece))
        out += piece
    out.append(0)
    return bytes(out)


PALETTE = bytes(c for i in range(256) for c in ((i * 7) & 255, (i * 13) & 255, (i * 29) & 255))


def gif(w, h, images, loop=None):
    out = b"GIF89a" + struct.pack("<HHBBB", w, h, 0xF7, 0, 0) + PALETTE
    if loop is not None:
        out += b"\x21\xFF\x0BNETSCAPE2.0\x03\x01" + struct.pack("<H", loop) + b"\x00"
    for (x, y, iw, ih, indices, delay, dispose, transparent) in images:
        flags = (dispose << 2) | (1 if transparent is not None else 0)
        out += b"\x21\xF9\x04" + struct.pack("<BHB", flags, delay, transparent or 0) + b"\x00"
        out += b"\x2C" + struct.pack("<HHHHB", x, y, iw, ih, 0) + b"\x08" + sub_blocks(lzw_encode(indices, 8))
    return out + b"\x3B"


def save(d, name, data):
    with open(os.path.join(d, name), "wb") as f:
        f.write(data)


pix = lambda w, h, s: [(x * 3 + y * 5 + s) & 255 for y in range(h) for x in range(w)]

full = gif(32, 32, [(0, 0, 32, 32, pix(32, 32, 0), 10, 0, None)])
save(gif_dir, "complete.gif", full)
save(gif_dir, "truncated-lzw.gif", full[:len(full) // 2])
save(gif_dir, "no-trailer.gif", full[:-1])
anim = gif(32, 32, [(0, 0, 32, 32, pix(32, 32, 0), 10, 0, None), (4, 4, 20, 20, pix(20, 20, 9), 10, 2, 3)], loop=0)
save(gif_dir, "truncated-second-frame.gif", anim[:len(anim) - 120])
# Frames partly and wholly outside the canvas (clipped).
save(gif_dir, "frame-outside.gif", gif(16, 16, [(8, 8, 16, 16, pix(16, 16, 1), 10, 0, None),
                                                (40, 40, 4, 4, pix(4, 4, 2), 10, 0, None)], loop=0))
# A huge frame rectangle with almost no data: bounded by the limits.
save(gif_dir, "huge-frame.gif", b"GIF89a" + struct.pack("<HHBBB", 16, 16, 0xF7, 0, 0) + PALETTE
     + b"\x2C" + struct.pack("<HHHHB", 0, 0, 65535, 65535, 0) + b"\x08" + sub_blocks(lzw_encode([1, 2, 3], 8)) + b"\x3B")
# A huge canvas.
save(gif_dir, "huge-canvas.gif", b"GIF89a" + struct.pack("<HHBBB", 65535, 65535, 0xF7, 0, 0) + PALETTE
     + b"\x2C" + struct.pack("<HHHHB", 0, 0, 2, 2, 0) + b"\x08" + sub_blocks(lzw_encode([1, 2, 3, 4], 8)) + b"\x3B")
# Minimum code size 12 (invalid) and an image that is only a clear code.
save(gif_dir, "bad-min-code.gif", b"GIF89a" + struct.pack("<HHBBB", 4, 4, 0xF7, 0, 0) + PALETTE
     + b"\x2C" + struct.pack("<HHHHB", 0, 0, 4, 4, 0) + b"\x0C" + sub_blocks(b"\x00\x10\xff") + b"\x3B")
# Sub-block lengths that run past the end.
save(gif_dir, "bad-sub-block.gif", full[:800] + b"\xff\x01\x02")


# ---- BMP ----------------------------------------------------------------------------------

def bmp(w, h, bpp, pixels_bytes, compression=0, colors=0, palette=b"", offset=None, height_field=None):
    hdr = struct.pack("<IiiHHIIiiII", 40, w, h if height_field is None else height_field, 1, bpp, compression,
                      len(pixels_bytes), 2835, 2835, colors, 0)
    off = 14 + 40 + len(palette) if offset is None else offset
    body = hdr + palette + pixels_bytes
    return b"BM" + struct.pack("<IHHI", 14 + len(body), 0, 0, off) + body


def rows24(w, h):
    stride = (w * 3 + 3) & ~3
    out = bytearray()
    for y in range(h):
        line = bytearray(stride)
        for x in range(w):
            line[3 * x:3 * x + 3] = bytes(((x * 9) & 255, (y * 7) & 255, ((x ^ y) * 5) & 255))
        out += line
    return bytes(out)


good = bmp(33, 21, 24, rows24(33, 21))
save(bmp_dir, "complete.bmp", good)
save(bmp_dir, "truncated-rows.bmp", good[:len(good) - 1000])
save(bmp_dir, "header-only.bmp", good[:54])
save(bmp_dir, "huge-width.bmp", bmp(0x7FFFFFFF, 1, 24, b"\0" * 64))
save(bmp_dir, "huge-both.bmp", bmp(1 << 20, 1 << 20, 32, b"\0" * 64))
save(bmp_dir, "offset-past-end.bmp", bmp(4, 4, 24, rows24(4, 4), offset=1 << 30))
save(bmp_dir, "colors-used-huge.bmp", bmp(4, 4, 8, bytes(16), colors=0xFFFFFFFF, palette=bytes(1024)))
pal = b"".join(bytes(((i * 5) & 255, (i * 11) & 255, (i * 3) & 255, 0)) for i in range(256))
rle = bytes([10, 1, 0, 0, 5, 2, 0, 2, 3, 1, 4, 3, 0, 3, 7, 8, 9, 0]) + bytes([20, 4]) * 50
save(bmp_dir, "rle8-truncated.bmp", bmp(16, 16, 8, rle[:41], compression=1, palette=pal))
save(bmp_dir, "rle8-delta-past-end.bmp", bmp(16, 16, 8, bytes([0, 2, 255, 255, 4, 9, 0, 1]), compression=1, palette=pal))
save(bmp_dir, "rle4-absolute-overrun.bmp", bmp(16, 16, 4, bytes([0, 255]) + bytes(range(40)), compression=2, palette=pal[:64]))
print("wrote", gif_dir, "and", bmp_dir)
