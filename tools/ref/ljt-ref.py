"""libjpeg-turbo reference for the JPEG conformance gate (run with the Pillow venv from
tools/ref/build-pillow.sh). For each JPEG under <corpus> writes <out>/<rel>.rimg (RIMG as
refdecode: straight RGBA, one frame) or <out>/<rel>.err.

Pillow decodes with libjpeg-turbo's defaults (islow IDCT, fancy upsampling, jdcolor.c) and
applies no EXIF orientation. Grey and RGB come out as decoded. CMYK and YCCK come out of
libjpeg as CMYK components (YCCK converted by libjpeg); they are turned into RGB with the
browser / stb_image formula for Adobe (inverted) CMYK, r = c * k / 255 rounded as
stb__blinn_8x8, the same formula the decoder uses (Color.cmykInverted).
Usage: ljt-ref.py <corpus> <out> [rel-path-filter]
"""
import os, struct, sys
from PIL import Image, ImageFile
import numpy as np

# Truncated / damaged files: libjpeg's own recovery (missing coefficients are zero).
ImageFile.LOAD_TRUNCATED_IMAGES = True

corpus, out = sys.argv[1], sys.argv[2]
filt = sys.argv[3] if len(sys.argv) > 3 else ''

def blinn(x, y):
    t = x * y + 128
    return (t + (t >> 8)) >> 8

def rgba_of(path):
    im = Image.open(path)
    im.load()
    a = np.asarray(im).astype(np.int32)
    if im.mode == 'L':
        rgb = np.stack([a, a, a], axis=2)
    elif im.mode == 'RGB':
        rgb = a
    elif im.mode == 'CMYK':
        # Pillow inverts Adobe CMYK (rawmode CMYK;I); undo it to get the stored values.
        s = 255 - a if 'adobe' in im.info else a
        k = s[:, :, 3]
        rgb = np.stack([blinn(s[:, :, i], k) for i in range(3)], axis=2)
    else:
        raise ValueError('mode ' + im.mode)
    h, w = rgb.shape[:2]
    rgba = np.concatenate([rgb, np.full((h, w, 1), 255, np.int32)], axis=2).astype(np.uint8)
    return w, h, rgba

n = 0
for root, _, names in os.walk(corpus):
    for name in sorted(names):
        if not name.lower().endswith(('.jpg', '.jpeg')):
            continue
        src = os.path.join(root, name)
        rel = os.path.relpath(src, corpus)
        if filt not in rel:
            continue
        dst = os.path.join(out, rel + '.rimg')
        err = os.path.join(out, rel + '.err')
        mt = os.path.getmtime(src)
        if any(os.path.exists(p) and os.path.getmtime(p) >= mt for p in (dst, err)):
            continue
        os.makedirs(os.path.dirname(dst), exist_ok=True)
        for p in (dst, err):
            if os.path.exists(p): os.remove(p)
        try:
            w, h, rgba = rgba_of(src)
            with open(dst, 'wb') as f:
                f.write(b'RIMG' + struct.pack('<IIIII', w, h, 1, 1, 0))
                f.write(rgba.tobytes())
        except Exception as e:
            with open(err, 'w') as f:
                f.write('libjpeg-turbo (Pillow): %s\n' % e)
        n += 1
print('ljt-ref: %d references written' % n)
