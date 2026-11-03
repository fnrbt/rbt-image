#!/usr/bin/env bash
# Generate tests/corpus/jpeg/edge: damaged and hostile variants of generated JPEGs
# (deterministic byte surgery, no encoder needed). Rules in tests/conformance-overrides.tsv.
set -euo pipefail
repo=$(cd "$(dirname "$0")/../.." && pwd)
python3 -I - "$repo/tests/corpus/jpeg" <<'PY'
import sys, os
base = sys.argv[1]
src = lambda n: open(os.path.join(base, 'generated', n), 'rb').read()
out = os.path.join(base, 'edge'); os.makedirs(out, exist_ok=True)
def put(name, data): open(os.path.join(out, name), 'wb').write(data)

def segments(d):
    """(marker, start, end) of each marker segment up to and including the first SOS."""
    p = 2; segs = []
    while p < len(d):
        assert d[p] == 0xFF
        m = d[p + 1]
        ln = (d[p + 2] << 8) | d[p + 3]
        segs.append((m, p, p + 2 + ln))
        p += 2 + ln
        if m == 0xDA: break
    return segs

def sos_offsets(d):
    return [i for i in range(len(d) - 1) if d[i] == 0xFF and d[i + 1] == 0xDA]

b = src('small_2x2_baseline.jpg')
p = src('small_2x2_progressive.jpg')
r = src('small_restart_1row.jpg')
# Truncation: baseline at 60 %, progressive in the middle of the third scan and after it.
put('trunc_baseline_60.jpg', b[:len(b) * 6 // 10])
s = sos_offsets(p)
put('trunc_progressive_scan3.jpg', p[:(s[2] + s[3]) // 2])
put('trunc_progressive_after3.jpg', p[:s[3]])
put('trunc_progressive_last.jpg', p[:len(p) - 40])
# Ends right after the SOS header: frame and tables, no entropy data.
put('trunc_after_sos.jpg', b[:segments(b)[-1][2]])
# Ends before any scan: header only (must fail).
put('trunc_header_only.jpg', b[:segments(b)[-1][1]])
# No EOI.
put('no_eoi.jpg', b[:-2])
# Restart file: garbage in one interval, one RST marker removed, one RST renumbered.
rst = [i for i in range(len(r) - 1) if r[i] == 0xFF and 0xD0 <= r[i + 1] <= 0xD7]
g = bytearray(r)
for i in range(rst[3] + 2, rst[3] + 40): g[i] = (g[i] * 7 + 13) & 0xFF if g[i] != 0xFF else 0x55
for i in range(len(g) - 1):  # remove accidental markers made by the garbage
    if rst[3] + 2 <= i < rst[3] + 40 and g[i] == 0xFF: g[i] = 0x55
put('restart_garbage.jpg', bytes(g))
put('restart_missing_rst.jpg', r[:rst[5]] + r[rst[5] + 2:])
g = bytearray(r); g[rst[6] + 1] = 0xD0 + ((g[rst[6] + 1] - 0xD0 + 3) & 7)
put('restart_wrong_rst.jpg', bytes(g))
# Corrupt entropy data without restarts (bad Huffman codes part-way).
g = bytearray(b); mid = len(b) // 2
for i in range(mid, mid + 64): g[i] = 0xFE
put('corrupt_mid_baseline.jpg', bytes(g))
# MJPEG style: no DHT (cjpeg's default tables are the Annex K ones).
put('no_dht.jpg', b''.join(b[s0:e] for (m, s0, e) in [(0, 0, 2)] + segments(b) if m != 0xC4) + b[segments(b)[-1][2]:])
# Hostile headers on top of the baseline file.
def sof_patch(f):
    g = bytearray(b)
    for (m, s0, e) in segments(b):
        if m == 0xC0: f(g, s0 + 4)  # g[q] = precision
    return bytes(g)
def setb(off, v): return lambda g, q: g.__setitem__(q + off, v)
put('hostile_huge.jpg', sof_patch(lambda g, q: g.__setitem__(slice(q + 1, q + 5), b'\xff\xff\xff\xff')))
put('hostile_zero_width.jpg', sof_patch(lambda g, q: g.__setitem__(slice(q + 3, q + 5), b'\x00\x00')))
put('hostile_sampling0.jpg', sof_patch(setb(7, 0x02)))       # comp 0: H=0
put('hostile_sampling5.jpg', sof_patch(setb(7, 0x52)))       # comp 0: H=5
put('hostile_sampling3.jpg', sof_patch(setb(7, 0x32)))       # H=3 with 1: fractional? (3 % 1 ok) - 3x2 vs 1x1
put('hostile_quant_slot.jpg', sof_patch(setb(8, 0x07)))      # Tq = 7
put('hostile_dup_ids.jpg', sof_patch(lambda g, q: g.__setitem__(q + 9, g[q + 6])))
put('hostile_precision12.jpg', sof_patch(setb(0, 12)))
put('hostile_dnl.jpg', sof_patch(lambda g, q: g.__setitem__(slice(q + 1, q + 3), b'\x00\x00')))
# SOS selecting an undefined Huffman slot / unknown component; bad progression.
def sos_patch(d, f):
    g = bytearray(d); s0 = segments(d)[-1][1]; f(g, s0 + 4); return bytes(g)   # g[q] = Ns
put('hostile_huff_slot.jpg', sos_patch(b, lambda g, q: g.__setitem__(q + 2, 0x33)))
put('hostile_sos_comp.jpg', sos_patch(b, lambda g, q: g.__setitem__(q + 1, 0x77)))
def first_sos_patch(d, f):
    g = bytearray(d); s0 = sos_offsets(d)[0]; f(g, s0 + 4); return bytes(g)
put('hostile_progression.jpg', first_sos_patch(p, lambda g, q: g.__setitem__(q + 1 + 2 * g[q] + 1, 5)))  # DC scan Se=5
PY
ls "$repo/tests/corpus/jpeg/edge" | wc -l
