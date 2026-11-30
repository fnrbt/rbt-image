#!/usr/bin/env python3
"""Generate tests/corpus/heic/gen-*.heic with the pinned heif-enc / x265 (tools/ref/build-heic.sh).

The pictures are synthetic (gradients, discs, stripes and seeded noise) so the files are ours to
distribute. Container-level variants (irot, imir, clap, a grid of tiles) are produced by rewriting
the ISOBMFF boxes of an encoded file (no pixel data is touched).

    python3 -I tools/corpus/gen-heic.py [outdir]
"""
import math, os, struct, subprocess, sys, tempfile

repo = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..'))
enc = os.path.join(repo, 'tests/.cache/ref/heic/refheic')
out = sys.argv[1] if len(sys.argv) > 1 else os.path.join(repo, 'tests/corpus/heic')
os.makedirs(out, exist_ok=True)


class Rng:
    def __init__(self, seed): self.s = seed & 0xFFFFFFFF
    def next(self):
        self.s = (self.s * 1664525 + 1013904223) & 0xFFFFFFFF
        return self.s >> 8


def picture(w, h, depth, chroma, seed):
    """Planes of a test picture: (Y, Cb, Cr) lists of rows of ints in [0, 2^depth)."""
    rng = Rng(seed)
    top = (1 << depth) - 1
    def luma(x, y):
        v = 0.25 + 0.5 * (x / max(1, w - 1)) * 0.6 + 0.2 * math.sin(y / 11.0)
        for cx, cy, r, b in ((w * 0.3, h * 0.4, min(w, h) * 0.22, 0.35), (w * 0.72, h * 0.6, min(w, h) * 0.15, -0.3)):
            if (x - cx) ** 2 + (y - cy) ** 2 < r * r: v += b
        if (x + 2 * y) // 7 % 5 == 0 and y > h * 0.75: v += 0.2
        v += ((rng.next() & 255) - 128) / 128.0 * 0.03
        return max(0, min(top, int(v * top)))
    sw, sh = (2, 2) if chroma == 420 else (1, 1) if chroma == 444 else (2, 1)
    Y = [[luma(x, y) for x in range(w)] for y in range(h)]
    cw, ch = (w + sw - 1) // sw, (h + sh - 1) // sh
    half = 1 << (depth - 1)
    Cb = [[max(0, min(top, half + int(math.sin(x * 0.07 + y * 0.03) * half * 0.5))) for x in range(cw)] for y in range(ch)]
    Cr = [[max(0, min(top, half + int(math.cos(x * 0.04 - y * 0.06) * half * 0.4))) for x in range(cw)] for y in range(ch)]
    return Y, Cb, Cr


def write_y4m(path, w, h, depth, chroma, seed, alpha=False):
    Y, Cb, Cr = picture(w, h, depth, chroma, seed)
    tag = {420: 'C420', 444: 'C444', 422: 'C422', 0: 'Cmono'}[chroma] + ('' if depth == 8 else 'p%d' % depth) + ('alpha' if alpha else '')
    planes = [Y] if chroma == 0 else [Y, Cb, Cr]
    if alpha:
        top = (1 << depth) - 1
        planes.append([[min(top, (x * top) // max(1, w - 1) if (x // 8 + y // 8) % 2 else top) for x in range(w)] for y in range(h)])
    with open(path, 'wb') as f:
        f.write(('YUV4MPEG2 W%d H%d F1:1 Ip A1:1 %s\nFRAME\n' % (w, h, tag)).encode())
        for plane in planes:
            for row in plane:
                f.write(bytes(row) if depth == 8 else b''.join(struct.pack('<H', v) for v in row))


# ---- ISOBMFF rewriting -------------------------------------------------------------------
def boxes(d, s, e):
    while s < e:
        size, typ = struct.unpack('>I4s', d[s:s + 8])
        hdr = 8
        if size == 1: size = struct.unpack('>Q', d[s + 8:s + 16])[0]; hdr = 16
        elif size == 0: size = e - s
        yield typ.decode('latin1'), s, hdr, size
        s += size


def box(typ, payload): return struct.pack('>I4s', len(payload) + 8, typ.encode()) + payload


def edit_meta(d, mutate):
    """Rewrite the meta box with mutate(children: dict type -> bytes (whole box)) and shift iloc offsets."""
    top = list(boxes(d, 0, len(d)))
    meta = next(b for b in top if b[0] == 'meta')
    _, ms, mh, msize = meta
    kids = [(t, d[s:s + sz]) for t, s, h, sz in boxes(d, ms + mh + 4, ms + msize)]
    kids = mutate(kids)
    body = d[ms + mh:ms + mh + 4] + b''.join(k for _, k in kids)
    new_meta = box('meta', body)
    delta = len(new_meta) - msize
    out = d[:ms] + new_meta + d[ms + msize:]
    # shift every iloc offset that points after the meta box (construction method 0 only)
    return shift_iloc(out, ms, delta)


def shift_iloc(d, meta_start, delta):
    d = bytearray(d)
    top = list(boxes(bytes(d), 0, len(d)))
    meta = next(b for b in top if b[0] == 'meta')
    _, ms, mh, msize = meta
    for t, s, h, sz in boxes(bytes(d), ms + mh + 4, ms + msize):
        if t != 'iloc': continue
        p = s + h
        ver = d[p]; p += 4
        osz, lsz = d[p] >> 4, d[p] & 15; bsz, isz = d[p + 1] >> 4, d[p + 1] & 15; p += 2
        if ver < 2: cnt = struct.unpack('>H', d[p:p + 2])[0]; p += 2
        else: cnt = struct.unpack('>I', d[p:p + 4])[0]; p += 4
        def rd(n, q): return int.from_bytes(d[q:q + n], 'big')
        def wr(n, q, v): d[q:q + n] = v.to_bytes(n, 'big')
        for _ in range(cnt):
            p += 2 if ver < 2 else 4
            method = 0
            if ver in (1, 2): method = struct.unpack('>H', d[p:p + 2])[0] & 15; p += 2
            p += 2
            base_at = p; base = rd(bsz, p); p += bsz
            ec = struct.unpack('>H', d[p:p + 2])[0]; p += 2
            for e in range(ec):
                if ver in (1, 2) and isz: p += isz
                if method == 0:
                    if bsz: pass
                    else: wr(osz, p, rd(osz, p) + delta)
                p += osz + lsz
            if method == 0 and bsz: wr(bsz, base_at, base + delta)
    return bytes(d)


def find(kids, typ): return next(k for t, k in kids if t == typ)


def add_props(d, props):
    """Append property boxes (list of whole boxes) to ipco and associate them with the primary item."""
    def mutate(kids):
        res = []
        for t, k in kids:
            if t == 'iprp':
                inner = [(it, d2) for it, d2 in [(x[0], k[x[1]:x[1] + x[3]]) for x in boxes(k, 8, len(k))]]
                new_inner = []
                for it, kk in inner:
                    if it == 'ipco':
                        n_old = len(list(boxes(kk, 8, len(kk))))
                        kk = box('ipco', kk[8:] + b''.join(props))
                    new_inner.append((it, kk))
                n_new = len(props)
                fin = []
                for it, kk in new_inner:
                    if it == 'ipma':
                        ver = kk[8]; flags = int.from_bytes(kk[9:12], 'big')
                        p = 12; cnt = struct.unpack('>I', kk[p:p + 4])[0]; p += 4
                        ents = []
                        pitm = primary_id(d)
                        for _ in range(cnt):
                            iid = struct.unpack('>H', kk[p:p + 2])[0] if ver == 0 else struct.unpack('>I', kk[p:p + 4])[0]
                            p += 2 if ver == 0 else 4
                            n = kk[p]; p += 1
                            sz = 2 if flags & 1 else 1
                            assoc = kk[p:p + n * sz]; p += n * sz
                            if iid == pitm:
                                for i in range(n_new):
                                    idx = n_old + 1 + i
                                    assoc += (struct.pack('>H', 0x8000 | idx) if flags & 1 else bytes([0x80 | idx]))
                                n += n_new
                            ents.append((iid, n, assoc))
                        body = kk[8:12] + struct.pack('>I', len(ents))
                        for iid, n, assoc in ents:
                            body += (struct.pack('>H', iid) if ver == 0 else struct.pack('>I', iid)) + bytes([n]) + assoc
                        kk = box('ipma', body)
                    fin.append(kk)
                k = box('iprp', b''.join(fin))
            res.append((t, k))
        return res
    return edit_meta(d, mutate)


def primary_id(d):
    top = list(boxes(d, 0, len(d)))
    _, ms, mh, msize = next(b for b in top if b[0] == 'meta')
    for t, s, h, sz in boxes(d, ms + mh + 4, ms + msize):
        if t == 'pitm':
            return struct.unpack('>H', d[s + h + 4:s + h + 6])[0] if d[s + h] == 0 else struct.unpack('>I', d[s + h + 4:s + h + 8])[0]


def irot(a): return box('irot', bytes([a & 3]))
def imir(axis): return box('imir', bytes([axis & 1]))
def clap(wn, hn, hon, von, hod=1, vod=1):
    return box('clap', struct.pack('>IIIIiIiI', wn, 1, hn, 1, hon, hod, von, vod))


def add_exif(d, orientation=1):
    """Add an Exif item (cdsc reference to the primary item) whose data sits after the end of the file."""
    pid = primary_id(d)
    tiff = b'MM\x00*' + struct.pack('>I', 8) + struct.pack('>H', 1) + struct.pack('>HHIHH', 0x0112, 3, 1, orientation, 0) + bytes(4)
    payload = struct.pack('>I', 0) + tiff                    # exif_tiff_header_offset, then the TIFF header
    old_len = len(d)
    def fb(typ, ver, flags, body): return box(typ, bytes([ver]) + flags.to_bytes(3, 'big') + body)
    def mutate(kids):
        ids = []
        res = []
        for t, k in kids:
            if t == 'iinf':
                ids = [struct.unpack('>H', x[12:14])[0] for x in (k[a:a + sz] for _, a, _, sz in boxes(k, 14, len(k)))]
                new_id = max(ids) + 1
                infe = fb('infe', 2, 0, struct.pack('>HH', new_id, 0) + b'Exif\0')
                k = box('iinf', k[8:12] + struct.pack('>H', len(ids) + 1) + k[14:] + infe)
            res.append((t, k))
        new_id = max(ids) + 1
        cdsc = box('cdsc', struct.pack('>HHH', new_id, 1, pid))
        out_kids, done = [], False
        for t, k in res:
            if t == 'iref':
                k = box('iref', k[8:] + cdsc); done = True
            if t == 'iloc':
                assert k[12] == 0x44 and k[13] == 0x40, 'iloc layout (4 byte offsets, lengths and base offsets)'
                cnt = struct.unpack('>H', k[14:16])[0]
                ent = struct.pack('>HHIH', new_id, 0, old_len, 1) + struct.pack('>II', 0, len(payload))   # the base offset is shifted with the others
                k = box('iloc', k[8:14] + struct.pack('>H', cnt + 1) + k[16:] + ent)
            out_kids.append((t, k))
        if not done: out_kids.append(('iref', fb('iref', 0, 0, cdsc)))
        return out_kids
    return edit_meta(d, mutate) + payload


def tile_parts(path):
    """(ispe payload, hvcC box, item data) of a single-image file written by heif-enc."""
    d = open(path, 'rb').read()
    top = list(boxes(d, 0, len(d)))
    mdat = next(b for b in top if b[0] == 'mdat')
    meta = next(b for b in top if b[0] == 'meta')
    ispe = hvcc = None
    def walk(s, e):
        nonlocal ispe, hvcc
        for t, st, h, sz in boxes(d, s, e):
            if t == 'iprp' or t == 'ipco': walk(st + h, st + sz)
            elif t == 'ispe' and ispe is None: ispe = d[st + h:st + sz]
            elif t == 'hvcC' and hvcc is None: hvcc = d[st:st + sz]
    walk(meta[1] + meta[2] + 4, meta[1] + meta[3])
    return ispe, hvcc, d[mdat[1] + mdat[2]:mdat[1] + mdat[3]]


def build_grid(tiles, rows, cols, out_w, out_h, dst):
    """A HEIF file whose primary item is a grid of the given single-image files (row-major)."""
    parts = [tile_parts(os.path.join(out, t)) for t in tiles]
    n = len(parts)
    gid = n + 1
    def fb(typ, ver, flags, payload): return box(typ, bytes([ver]) + flags.to_bytes(3, 'big') + payload)
    desc = bytes([0, 0, rows - 1, cols - 1]) + struct.pack('>HH', out_w, out_h)
    infe = b''.join(fb('infe', 2, 1, struct.pack('>HH', i + 1, 0) + b'hvc1\0') for i in range(n))
    infe += fb('infe', 2, 0, struct.pack('>HH', gid, 0) + b'grid\0')
    iinf = fb('iinf', 0, 0, struct.pack('>H', n + 1) + infe)
    iref = fb('iref', 0, 0, box('dimg', struct.pack('>HH', gid, n) + b''.join(struct.pack('>H', i + 1) for i in range(n))))
    ipco = box('ipco', box('ispe', parts[0][0]) + parts[0][1] + fb('ispe', 0, 0, struct.pack('>II', out_w, out_h)))
    ipma_e = b''.join(struct.pack('>HB', i + 1, 2) + bytes([1, 0x82]) for i in range(n)) + struct.pack('>HB', gid, 1) + bytes([3])
    ipma = fb('ipma', 0, 0, struct.pack('>I', n + 1) + ipma_e)
    hdlr = fb('hdlr', 0, 0, struct.pack('>I', 0) + b'pict' + bytes(12) + b'\0')
    pitm = fb('pitm', 0, 0, struct.pack('>H', gid))
    idat = box('idat', desc)
    def meta(mdat_payload_at):
        ents, off = b'', mdat_payload_at
        for i, p in enumerate(parts):
            ents += struct.pack('>HHHH', i + 1, 0, 0, 1) + struct.pack('>II', off, len(p[2]))
            off += len(p[2])
        ents += struct.pack('>HHHH', gid, 1, 0, 1) + struct.pack('>II', 0, len(desc))
        iloc = fb('iloc', 1, 0, bytes([0x44, 0]) + struct.pack('>H', n + 1) + ents)
        return fb('meta', 0, 0, hdlr + pitm + iinf + iloc + iref + box('iprp', ipco + ipma) + idat)
    ftyp = box('ftyp', b'heic' + bytes(4) + b'mif1heic')
    size = len(meta(0))
    data = ftyp + meta(len(ftyp) + size + 8) + box('mdat', b''.join(p[2] for p in parts))
    open(os.path.join(out, dst), 'wb').write(data)
    print(dst, len(data))


def encode(name, w, h, depth=8, chroma=420, quality=60, params=(), seed=1, extra=(), alpha=False):
    with tempfile.TemporaryDirectory() as t:
        y4m = os.path.join(t, 'in.y4m')
        write_y4m(y4m, w, h, depth, chroma, seed, alpha)
        cmd = [enc, 'encode', y4m, os.path.join(out, name), str(quality)]
        cmd += list(params) + list(extra)
        r = subprocess.run(cmd, capture_output=True, text=True)
        if r.returncode != 0: raise SystemExit('%s failed: %s' % (name, r.stderr))
    print(name, os.path.getsize(os.path.join(out, name)))


def rewrite(src, dst, props):
    d = open(os.path.join(out, src), 'rb').read()
    open(os.path.join(out, dst), 'wb').write(add_props(d, props))
    print(dst, os.path.getsize(os.path.join(out, dst)))


if __name__ == '__main__':
    encode('gen-420-8bit-37x29.heic', 37, 29, quality=70)                       # odd size, not a multiple of the minimum CB
    encode('gen-420-8bit-130x66.heic', 130, 66, quality=50, params=['x265:ctu=16'])   # CTB 16, partial CTBs on both edges
    encode('gen-420-8bit-200x120-ctb32.heic', 200, 120, quality=60, params=['x265:ctu=32'], seed=2)
    encode('gen-420-8bit-192x128-ctb64.heic', 192, 128, quality=55, params=['x265:ctu=64'], seed=3, extra=['thumb=64'])  # with thumbnail
    encode('gen-420-10bit-96x64.heic', 96, 64, depth=10, quality=60, seed=4)
    encode('gen-444-8bit-80x48.heic', 80, 48, chroma=444, quality=60, params=['chroma=444'], seed=5)
    encode('gen-422-8bit-72x40.heic', 72, 40, chroma=422, quality=60, params=['chroma=422'], seed=13)
    encode('gen-400-8bit-64x48.heic', 64, 48, chroma=0, quality=60, seed=14)
    encode('gen-420-12bit-64x48.heic', 64, 48, depth=12, quality=60, seed=15)
    encode('gen-444-10bit-48x32.heic', 48, 32, depth=10, chroma=444, quality=60, params=['chroma=444'], seed=16)
    encode('gen-420-8bit-alpha-64x48.heic', 64, 48, quality=60, seed=17, alpha=True)
    encode('gen-420-8bit-tskip.heic', 96, 64, quality=60, params=['x265:tskip=1', 'x265:tskip-fast=0'], seed=18)
    encode('gen-420-8bit-constrained-intra-no-strong.heic', 96, 64, quality=60, params=['x265:constrained-intra=1', 'x265:strong-intra-smoothing=0'], seed=19)
    encode('gen-420-8bit-640x480.heic', 640, 480, quality=40, seed=30)
    encode('gen-420-8bit-scaling-list.heic', 96, 64, quality=60, params=['x265:scaling-list=default'], seed=6)
    encode('gen-420-8bit-no-tskip-no-signhide.heic', 96, 64, quality=60, params=['x265:tskip=0', 'x265:signhide=0'], seed=7)
    encode('gen-420-8bit-aq-cuqpdelta.heic', 128, 96, quality=60, params=['x265:aq-mode=3', 'x265:cutree=0'], seed=8)
    encode('gen-420-8bit-slices.heic', 128, 96, quality=60, params=['x265:slices=3', 'x265:ctu=16'], seed=9)
    encode('gen-420-8bit-no-sao-no-deblock.heic', 96, 64, quality=60, params=['x265:sao=0', 'x265:no-deblock=1'], seed=10)
    encode('gen-420-8bit-deblock-offsets.heic', 96, 64, quality=60, params=['x265:deblock=3:-2'], seed=21)
    encode('gen-420-8bit-no-wpp.heic', 96, 64, quality=60, params=['x265:wpp=0'], seed=11)
    encode('gen-420-8bit-lossless.heic', 64, 48, quality=100, params=['x265:lossless=1'], seed=12)
    # a grid of six 64x48 tiles (3 columns x 2 rows) cropped to 180x90: a picture that is not a whole number of tiles
    for i in range(6):
        encode('tile%d.tmp.heic' % i, 64, 48, quality=60, params=['x265:ctu=32'], seed=20 + i)
    build_grid(['tile%d.tmp.heic' % i for i in range(6)], 2, 3, 180, 90, 'gen-grid-3x2-180x90.heic')
    for i in range(6): os.remove(os.path.join(out, 'tile%d.tmp.heic' % i))
    # container variants of one encoding
    rewrite('gen-420-8bit-130x66.heic', 'gen-irot90.heic', [irot(1)])
    rewrite('gen-420-8bit-130x66.heic', 'gen-irot270-imir1.heic', [irot(3), imir(1)])
    rewrite('gen-420-8bit-130x66.heic', 'gen-imir0.heic', [imir(0)])
    rewrite('gen-420-8bit-130x66.heic', 'gen-clap-irot180.heic', [clap(100, 50, -6, 4), irot(2)])
    # the grid with the container transformations (tile-wise downscale on decode has to turn and crop them)
    rewrite('gen-grid-3x2-180x90.heic', 'gen-grid-irot90.heic', [irot(1)])
    rewrite('gen-grid-3x2-180x90.heic', 'gen-grid-irot270-imir1.heic', [irot(3), imir(1)])
    rewrite('gen-grid-3x2-180x90.heic', 'gen-grid-clap-irot1.heic', [clap(160, 80, -4, 1), irot(1)])
    # 4:2:2 (the chroma planes are subsampled in one direction only): a turned picture, plain and as a grid
    rewrite('gen-422-8bit-72x40.heic', 'gen-422-irot90.heic', [irot(1)])
    rewrite('gen-422-8bit-72x40.heic', 'gen-422-irot270-imir1.heic', [irot(3), imir(1)])
    for i in range(4):
        encode('tile%d.tmp.heic' % i, 64, 48, chroma=422, quality=60, params=['chroma=422', 'x265:ctu=32'], seed=40 + i)
    build_grid(['tile%d.tmp.heic' % i for i in range(4)], 2, 2, 120, 90, 'gen-422-grid-2x2-120x90.heic')
    for i in range(4): os.remove(os.path.join(out, 'tile%d.tmp.heic' % i))
    rewrite('gen-422-grid-2x2-120x90.heic', 'gen-422-grid-irot90.heic', [irot(1)])
    rewrite('gen-422-grid-2x2-120x90.heic', 'gen-422-grid-irot270-imir1.heic', [irot(3), imir(1)])
    rewrite('gen-422-grid-2x2-120x90.heic', 'gen-422-grid-imir0.heic', [imir(0)])
    # an Exif item (orientation 1) for the primary item, next to no thumbnail
    d = open(os.path.join(out, 'gen-420-8bit-130x66.heic'), 'rb').read()
    open(os.path.join(out, 'gen-420-8bit-exif.heic'), 'wb').write(add_exif(d))
    print('gen-420-8bit-exif.heic')
