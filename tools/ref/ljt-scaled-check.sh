#!/usr/bin/env bash
# DCT-scaled decoding (1/2, 1/4, 1/8) against libjpeg-turbo's (Pillow draft mode, the same
# scale_num/scale_denom browsers use). Compares Jpeg.decodeStream components (grey / RGB /
# CMYK as stored) with Pillow. Usage: tools/ref/ljt-scaled-check.sh [files...]  (HEAVY: wrapper)
set -uo pipefail
repo=$(cd "$(dirname "$0")/../.." && pwd)
cd "$repo"
"$repo/tools/ref/build-pillow.sh" > /dev/null || exit 2
py=tests/.cache/ref/pillow-venv/bin/python
out=tests/.cache/ljt-scaled
mkdir -p "$out"
if [ $# -gt 0 ]; then files=("$@"); else files=(tests/corpus/jpeg/generated/*.jpg tests/corpus/jpeg/libjpeg/*.jpg tests/corpus/jpeg/exif/*.jpg tests/corpus/real/*.jpg); fi
${HEAVY:-} dotnet build tests/Rbt.Image.Tests/Rbt.Image.Tests.fsproj -c Release -v q -nologo > "$out/build.log" 2>&1 || { tail "$out/build.log"; exit 2; }
status=0
for n in 4 2 1; do
    mkdir -p "$out/$n"
    ${HEAVY:-} dotnet tests/Rbt.Image.Tests/bin/Release/net10.0/Rbt.Image.Tests.dll jpeg-stream "$out/$n" --scale $n "${files[@]}" \
        | grep -E '^[^ ]+ (error|[0-9]+ [0-9]+ [0-9]+ )' > "$out/$n/list.txt"
    "$py" -I - "$out/$n" $n "${files[@]}" <<'PY' || status=1
import sys, os
from PIL import Image
import numpy as np
d, n = sys.argv[1], int(sys.argv[2]); files = {os.path.basename(f): f for f in sys.argv[3:]}
bad = same = skip = 0
for line in open(os.path.join(d, 'list.txt')):
    parts = line.split()
    name = parts[0]
    if parts[1] == 'error': continue
    w, h, c = int(parts[1]), int(parts[2]), int(parts[3])
    ours = np.fromfile(os.path.join(d, name + '.raw'), dtype=np.uint8).reshape(h, w, c).astype(int)
    im = Image.open(files[name])
    W, H = im.size
    # Pillow picks the largest scale 1/s (s in 8, 4, 2, 1) with s <= size // requested.
    im.draft(im.mode, (max(1, W * n // 8), max(1, H * n // 8)))
    im.load()
    if im.size != ((W * n + 7) // 8, (H * n + 7) // 8):
        skip += 1   # Pillow's draft cannot select this scale for so small an image
        continue
    a = np.asarray(im).astype(int)
    if a.ndim == 2: a = a[:, :, None]
    if im.mode == 'CMYK' and 'adobe' in im.info: a = 255 - a
    if a.shape != ours.shape:
        print('SHAPE %s 1/%d: libjpeg-turbo %s, ours %s' % (name, 8 // n, a.shape, ours.shape)); bad += 1; continue
    diff = np.abs(a - ours)
    if diff.max() == 0: same += 1
    else:
        bad += 1
        print('DIFF %s 1/%d: maxdiff=%d differing=%d' % (name, 8 // n, diff.max(), (diff.max(axis=2) > 0).sum()))
print('scale 1/%d: %d identical, %d differ, %d skipped (Pillow cannot select the scale)' % (8 // n, same, bad, skip))
sys.exit(1 if bad else 0)
PY
done
exit $status
