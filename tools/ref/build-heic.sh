#!/usr/bin/env bash
# Build the HEIC reference (libheif + libde265, and x265 for the corpus generator) from pinned
# sources into tests/.cache/ref/heic. Test reference only: nothing here is shipped or linked
# into the package. cmake and ninja come from pip into a venv, like build-pillow.sh; no system
# packages. Produces:
#   tests/.cache/ref/heic/refheic     decode / planes / info, RIMG output (refheic.c)
#   tests/.cache/ref/heic/bin/heif-enc, heif-dec  (generating corpus files, tools/corpus/gen-heic.sh)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../.." && pwd)
cache=$repo/tests/.cache/ref
root=$cache/heic
LIBHEIF_TAG=v1.20.2
LIBDE265_TAG=v1.0.16
X265_TAG=4.1
mkdir -p "$root"
venv=$cache/heic-venv
if [ ! -x "$venv/bin/cmake" ] || [ ! -x "$venv/bin/ninja" ]; then
    rm -rf "$venv"
    python3 -m venv "$venv"
    "$venv/bin/pip" install -q 'cmake<4' ninja
fi
export PATH="$venv/bin:$PATH"
prefix=$root/prefix
jobs=${JOBS:-4}
export PKG_CONFIG_PATH=$prefix/lib/pkgconfig:$prefix/lib64/pkgconfig

if [ ! -f "$prefix/lib/libde265.a" ]; then
    rm -rf "$root/libde265"
    git clone -q --depth 1 --branch $LIBDE265_TAG https://github.com/strukturag/libde265 "$root/libde265"
    cmake -S "$root/libde265" -B "$root/libde265/build" -G Ninja -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$prefix" -DBUILD_SHARED_LIBS=OFF -DENABLE_SDL=OFF -DENABLE_DECODER=OFF \
        -DENABLE_ENCODER=OFF -DCMAKE_POSITION_INDEPENDENT_CODE=ON >/dev/null
    cmake --build "$root/libde265/build" -j"$jobs" >/dev/null
    cmake --install "$root/libde265/build" >/dev/null
fi
if [ ! -f "$prefix/lib/libx265.a" ]; then
    # x265 multilib: 12 and 10 bit libraries, then the 8 bit one that links them, merged into one archive.
    rm -rf "$root/x265"
    git clone -q --depth 1 --branch $X265_TAG https://bitbucket.org/multicoreware/x265_git "$root/x265"
    common="-G Ninja -DCMAKE_BUILD_TYPE=Release -DENABLE_SHARED=OFF -DENABLE_CLI=OFF -DENABLE_ASSEMBLY=OFF -DCMAKE_POLICY_VERSION_MINIMUM=3.5"
    cmake -S "$root/x265/source" -B "$root/x265/build12" $common -DHIGH_BIT_DEPTH=ON -DMAIN12=ON -DEXPORT_C_API=OFF >/dev/null
    cmake --build "$root/x265/build12" -j"$jobs" >/dev/null
    cmake -S "$root/x265/source" -B "$root/x265/build10" $common -DHIGH_BIT_DEPTH=ON -DEXPORT_C_API=OFF >/dev/null
    cmake --build "$root/x265/build10" -j"$jobs" >/dev/null
    cmake -S "$root/x265/source" -B "$root/x265/build8" $common -DCMAKE_INSTALL_PREFIX="$prefix" \
        -DEXTRA_LIB="$root/x265/build10/libx265.a;$root/x265/build12/libx265.a" -DLINKED_10BIT=ON -DLINKED_12BIT=ON >/dev/null
    cmake --build "$root/x265/build8" -j"$jobs" >/dev/null
    cmake --install "$root/x265/build8" >/dev/null
    mv "$prefix/lib/libx265.a" "$prefix/lib/libx265_main.a"
    printf 'create %s\naddlib %s\naddlib %s\naddlib %s\nsave\nend\n' "$prefix/lib/libx265.a" "$prefix/lib/libx265_main.a" \
        "$root/x265/build10/libx265.a" "$root/x265/build12/libx265.a" | ar -M
fi
if [ ! -f "$prefix/lib/libheif.a" ]; then
    rm -rf "$root/libheif"
    git clone -q --depth 1 --branch $LIBHEIF_TAG https://github.com/strukturag/libheif "$root/libheif"
    cmake -S "$root/libheif" -B "$root/libheif/build" -G Ninja -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$prefix" -DBUILD_SHARED_LIBS=OFF -DBUILD_TESTING=OFF -DWITH_EXAMPLES=ON \
        -DWITH_LIBDE265=ON -DWITH_X265=ON -DWITH_AOM_DECODER=OFF -DWITH_AOM_ENCODER=OFF -DWITH_DAV1D=OFF \
        -DWITH_RAV1E=OFF -DWITH_SvtEnc=OFF -DWITH_JPEG_DECODER=OFF -DWITH_JPEG_ENCODER=OFF \
        -DWITH_OpenJPEG_DECODER=OFF -DWITH_OpenJPEG_ENCODER=OFF -DWITH_UNCOMPRESSED_CODEC=OFF \
        -DWITH_LIBSHARPYUV=OFF -DENABLE_PLUGIN_LOADING=OFF -DWITH_GDK_PIXBUF=OFF -DWITH_REDUCED_VISIBILITY=OFF \
        -DCMAKE_PREFIX_PATH="$prefix" >/dev/null
    cmake --build "$root/libheif/build" -j"$jobs" >/dev/null
    cmake --install "$root/libheif/build" >/dev/null
    mkdir -p "$root/bin"
    cp "$root/libheif/build/examples/heif-enc" "$root/libheif/build/examples/heif-dec" "$root/bin/" 2>/dev/null || true
fi
if [ -f "$here/refheic.c" ]; then
    g++ -O2 -o "$root/refheic" -x c++ "$here/refheic.c" -I"$prefix/include" -x none "$prefix/lib/libheif.a" "$prefix/lib/libde265.a" \
        "$prefix/lib/libx265.a" -lm -lpthread -ldl
    echo "$root/refheic"
fi
