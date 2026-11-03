#!/usr/bin/env bash
# Build the libjpeg-turbo reference environment: a Python venv with Pillow (its wheels bundle
# libjpeg-turbo) in tests/.cache/ref/pillow-venv. pip only, no system packages.
set -euo pipefail
repo=$(cd "$(dirname "$0")/../.." && pwd)
venv=$repo/tests/.cache/ref/pillow-venv
if [ ! -x "$venv/bin/python" ] || ! "$venv/bin/python" -I -c "import PIL, numpy" 2>/dev/null; then
    rm -rf "$venv"
    python3 -m venv "$venv"
    "$venv/bin/pip" install -q pillow numpy
fi
"$venv/bin/python" -I -c "import PIL, PIL.features as f; assert f.check_feature('libjpeg_turbo'); print('pillow', PIL.__version__, 'libjpeg-turbo', f.version_feature('libjpeg_turbo'))"
