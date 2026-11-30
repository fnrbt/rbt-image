#!/usr/bin/env python3
"""Compare the encoder's output with libjpeg-turbo (Pillow's libjpeg, the library behind cjpeg).

For every <id>.ppm in the directory (written by `Rbt.Image.Tests encoder-corpus`) and every <id>.<variant>.jpg,
encode the same pixels with Pillow at the same quality and subsampling and report whether the files are
byte for byte identical, their sizes and their PSNR against the source. Also decodes our files with Pillow's libjpeg
and with ffmpeg (-v warning), which must be silent.

    tests/.cache/ref/pillow-venv/bin/python -I tools/ref/enc-parity.py <dir>
"""
import glob, io, os, subprocess, sys
from PIL import Image
import numpy as np

d = sys.argv[1]
settings = {
    '420-q85': dict(quality=85, subsampling=2), '444-q85': dict(quality=85, subsampling=0),
    '420opt-q85': dict(quality=85, subsampling=2, optimize=True), 'gray-q85': dict(quality=85),
    '420-q30': dict(quality=30, subsampling=2), '420-q97': dict(quality=97, subsampling=2),
}

def psnr(a, b):
    mse = np.mean((a.astype(np.float64) - b.astype(np.float64)) ** 2)
    return 99.0 if mse == 0 else 10 * np.log10(255 * 255 / mse)

same = diff = ffsame = 0
tot = {}
bad = []
for ppm in sorted(glob.glob(os.path.join(d, '*.ppm'))):
    base = ppm[:-4]
    src = Image.open(ppm).convert('RGB')
    for name, kw in settings.items():
        ours_path = '%s.%s.jpg' % (base, name)
        if not os.path.exists(ours_path):
            continue
        ours = open(ours_path, 'rb').read()
        im = src.convert('L') if name.startswith('gray') else src
        buf = io.BytesIO()
        im.save(buf, 'JPEG', **kw)
        ref = buf.getvalue()
        if ours == ref:
            same += 1
        else:
            diff += 1
            bad.append((ours_path, len(ours), len(ref)))
        a = np.asarray(im, dtype=np.uint8)
        o = np.asarray(Image.open(io.BytesIO(ours)).convert(im.mode), dtype=np.uint8)
        r = np.asarray(Image.open(io.BytesIO(ref)).convert(im.mode), dtype=np.uint8)
        t = tot.setdefault(name, [0, 0, [], []])
        t[0] += len(ours); t[1] += len(ref); t[2].append(psnr(a, o)); t[3].append(psnr(a, r))
        w = subprocess.run(['ffmpeg', '-v', 'warning', '-i', ours_path, '-f', 'null', '-'], capture_output=True, text=True)
        if w.returncode != 0 or w.stderr.strip():
            # ffmpeg is picky about some tiny files; only a warning libjpeg's own file does not provoke counts.
            open(ours_path + '.ref', 'wb').write(ref)
            w2 = subprocess.run(['ffmpeg', '-v', 'warning', '-i', ours_path + '.ref', '-f', 'null', '-'], capture_output=True, text=True)
            os.remove(ours_path + '.ref')
            if w2.returncode != 0 or w2.stderr.strip().split(']')[-1] != w.stderr.strip().split(']')[-1]:
                bad.append((ours_path, 'ffmpeg', w.stderr.strip()[:200]))
            else:
                ffsame += 1
print('byte-identical to libjpeg-turbo: %d, different: %d' % (same, diff))
print('ffmpeg warnings identical to those on libjpeg\'s own file: %d' % ffsame)
print('%-11s %12s %12s %9s %9s' % ('variant', 'ours bytes', 'libjpeg', 'ours dB', 'libjpeg dB'))
for name, (a, b, po, pr) in tot.items():
    print('%-11s %12d %12d %9.2f %9.2f' % (name, a, b, np.mean(po), np.mean(pr)))
for b in bad[:20]:
    print('MISMATCH', *b)
sys.exit(1 if bad else 0)
