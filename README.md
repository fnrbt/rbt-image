# Rbt.Image

Memory-safe image decoding in F# (and a JPEG encoder for renditions), for .NET and (through Fable) JavaScript. No native code, no P/Invoke.
Targets `net10.0` and `netstandard2.0`; dependencies are FSharp.Core, the BCL, and System.Memory on netstandard2.0.

Formats: PNG (with APNG), JPEG, GIF, BMP, ICO/CUR, WebP (lossy, lossless, alpha, animation), HEIC (iPhone photos:
HEVC intra pictures, grids of tiles, clean aperture, rotation, mirroring, alpha). AVIF and anything else is reported as
`UnsupportedFormat`. The HEIC output is identical to libheif 1.20 + libde265 (planes and 8-bit RGB), see `docs/heic-notes.md`.

## Use

```fsharp
open Rbt.Image

match ImageDecoder.Probe bytes with            // header only: format, display size, frames, alpha
| Ok info -> printfn "%A %dx%d" info.Format info.Width info.Height
| Error e -> ()

let options = { DecodeOptions.Default with MaxWidth = 1024; MaxHeight = 1024; Animate = true }
match ImageDecoder.Decode(bytes, options) with
| Ok img ->
    // img.Frames.[i].Bitmap.Pixels: uint32 0xAARRGGBB (B, G, R, A in memory), premultiplied,
    // stride = width; frames are whole canvases with blending and disposal applied.
    ()
| Error (UnsupportedFormat ImageFormat.Avif) -> ()   // show as a broken image
| Error e -> ()
```

- **Output:** BGRA premultiplied (`Premultiply = false` for straight alpha), the format of `Rbt.Renderer`'s framebuffer.
- **Downscale on decode:** `MaxWidth`/`MaxHeight` bound the displayed size (aspect kept, never enlarged).
  JPEG scales in the DCT (1/2, 1/4, 1/8) first; an area-averaging resampler finishes.
- **Opt-in resampling quality** (defaults are unchanged): `LinearLight = true` averages in linear light instead of on the
  stored values; `Sharpen = 1.0` unsharp-masks after a reduction, with an amount that grows with the reduction ratio
  (0.12 per halving, at most 0.6; other values scale it).
- **HEIC grids are downscaled tile by tile** when `MaxWidth`/`MaxHeight` ask for a smaller picture: each tile is converted and
  area-averaged into the output as it is decoded, so a 12 MP iPhone photo never allocates its full-size planes or RGBA canvas.
  The result equals downscaling the assembled picture (within one level in a few pixels, from the order of the float sums);
  geometry whose chroma phase the tile-wise path could not reproduce exactly (see `docs/heic-notes.md`) takes the whole-picture path.
  `Rbt.Image.Formats.Heic.tileWise <- false` turns it off.
- **EXIF orientation** is applied (JPEG, WebP) unless `ApplyOrientation = false`; `ImageInfo.Width/Height` are display sizes.
  HEIC: the `irot`/`imir` properties (mandatory display transformations of HEIF) are applied under the same switch, the clean
  aperture (`clap`) always; the EXIF item of a HEIC file is never applied on top. A grid of tiles is decoded on up to 8 threads
  on .NET (`Rbt.Image.Formats.Heic.maxThreads`, 1 = the calling thread); the pixels do not depend on it.
- **Animation:** `Animate = true` decodes every frame (up to `Limits.MaxFrames`), with delays as stored.
- **Limits:** `DecodeLimits` bounds the canvas pixel count, the total allocation of one decode and the frame count. There
  is no fixed size cap.
- **Errors:** a `DecodeError`, never an exception. Truncated or damaged data that still yields pixels returns the image
  with `IsPartial = true` (a truncated progressive JPEG shows its first scans, an interlaced PNG its first passes).

## Encode: JPEG and renditions

```fsharp
// A bitmap (what Decode returns, premultiplied) to a baseline JPEG. No EXIF or other metadata is written.
let jpeg =
    ImageEncoder.EncodeJpeg(bitmap, { JpegEncodeOptions.Default with Quality = 85 })   // Result<byte[], DecodeError>

// The whole job for thumbnails and previews: any supported format in, upright JPEG out.
match Rendition.make bytes { RenditionOptions.Default with MaxDimension = 256; Quality = 80 } with
| Ok r -> r.Bytes, r.Width, r.Height, r.Format       // Format = Jpeg, SourceFormat = what it came from
| Error e -> ()
```

- `JpegEncodeOptions`: `Quality` 1..100 (IJG scaling of the Annex K tables), `Subsampling` (`Yuv420` default, `Yuv444`),
  `Grayscale`, `OptimizeHuffman` (per-image tables), `Background` (transparent pixels are composited over it, white by default),
  `Premultiplied` (input is premultiplied, the decoder's default), `IccProfile` (embedded as chunked APP2; JFIF is the only other marker).
- The encoder follows libjpeg-turbo's defaults step by step (colour conversion, h2v2 downsampling, edge replication, dummy blocks,
  accurate integer DCT, quantisation, Huffman coding), so its output is **byte for byte what `cjpeg` writes** for the same pixels,
  with and without `-optimize` (`tools/encoder.sh` checks this on the whole corpus). It is deterministic and identical in
  Fable (checked by `tools/fable-gate.sh`). It is not SIMD: about 20 to 30 ms per megapixel at 4:2:0 on .NET (libjpeg-turbo with SIMD: 2 to 4).
- `Rendition.make` decodes with downscale-on-decode (a JPEG in the DCT, a HEIC grid tile by tile), applies orientation, and
  encodes. `RenditionOptions`: `MaxDimension` (0 = keep the size), `Quality`, `Subsampling`, `OptimizeHuffman` (on by default),
  `Background`, `KeepIccProfile` (on: the source's ICC profile from JPEG, PNG, WebP or HEIC is carried over so wide-gamut
  pictures keep their colours; pixels are never converted), `LinearLight`, `Sharpen`, `Limits`. Only the first frame of an
  animation is used. `Rendition.iccProfile bytes` reads the profile of a file.

## Building blocks (`Rbt.Image.Codecs`)

The codecs expose reusable modules for image formats and PDF filters. PDF-specific
CCITT, JBIG2 and JPX filter implementations live in `rbt-pdf`; shared primitives live here.

| Module | Contents |
|---|---|
| `Core.fs` | `DecodeContext` (allocation budget, dimension checks), `DecodeFailure`, bounds-checked `Bytes`, `Exif`, the `Simd` switch |
| `PixelBuffer.fs` | `PixelBuffer` (stride, offset), premultiply / unpremultiply, `compose` and `blendOverStraight` for animation frames, `fillRect`, EXIF `orient` |
| `Color.fs` | `Unpack` (1/2/4/8/16-bit samples, scaling to 8 bits), `Color` (YCbCr, YCCK, CMYK, gray, palette expansion) |
| `Resample.fs` | `fitSize`, area-averaging `downscale`, fractional `downscaleRegion` with edge clamping and premultiplied-alpha filtering; the `...With linear` variants (linear light), `sharpen` (unsharp mask), `StreamingDownscaler` (the same weights fed rectangle by rectangle, for tile-wise downscaling) |
| `BitReader.fs` | `LsbBitReader` (DEFLATE, GIF LZW, VP8L), `MsbBitReader` (JPEG with marker handling, TIFF/PDF LZW) |
| `Huffman.fs` | canonical Huffman tables from code lengths or JPEG counts, decodable from either bit order |
| `ArithmeticDecoder.fs` | Context-adaptive QM/MQ arithmetic decoding shared by PDF JBIG2 and JPEG 2000 tier-1 decoding; `Decoder(data, start, endExclusive).ReadBit(contexts, index)` |
| `Icc.fs` | ICC Gray/RGB matrix/TRC and RGB/CMYK `mft1`/`mft2` A2B0 LUT transforms to sRGB, explicit RGB/CMYK B2A0 LUT inverses; `tryParse`, `components`, `toRgb`, and allocation-free scalar `toRgbComponents` / `tryFromPcs4` |
| `Inflate.fs` | zlib and raw DEFLATE, into a fixed buffer or a bounded growing one (PNG, PDF FlateDecode) |
| `Lzw.fs` | one LZW decoder for the GIF variant (LSB-first) and the TIFF/PDF variant (MSB-first, EarlyChange) |
| `Predictors.fs` | PNG filters per row and over a buffer (PDF predictors 10-15), TIFF predictor 2 |
| `Rbsp.fs` | `RbspReader` (MSB-first bits, Exp-Golomb `ue`/`se`, `more_rbsp_data`), NAL unit splitting (length-prefixed and Annex B) and emulation prevention removal that records where bytes were removed |
| `Formats/Hevc.fs` | HEVC hvcC, VPS, SPS (incl. VUI, scaling lists, range/SCC extension flags), PPS (tiles, range extension) and I slice segment header parsing into complete record types |
| `Formats/HevcCabac.fs` | CABAC context layout, initial values (I slices), range / state tables, residual scan orders |
| `Formats/HevcDsp.fs` | exact integer inverse DCT 4..32 (scalar butterfly twin and a `Vector<int>` path) and DST 4x4, scaling factor matrices |
| `Formats/HevcPicture.fs` | the picture: uint16 planes, tile layout, per-block data (modes, QP, deblocking edges, SAO parameters) |
| `Formats/HevcFilter.fs` | deblocking filter and sample adaptive offset (band and edge), whole picture after decoding |
| `Formats/HevcSlice.fs` | slice data of I slices: CABAC, coding quadtree, intra prediction (35 modes, 4:0:0 to 4:4:4, 8 to 12 bit), residual coding, dequantisation, PCM, transquant bypass, transform skip, tiles, WPP, dependent slice segments, `decodePicture` |
| `Formats/Heif.fs` | ISOBMFF/HEIF boxes: ftyp, meta (hdlr, pitm, iinf, iloc v0-2 with idat, iref, iprp/ipco/ipma) and the ispe, hvcC, irot, imir, clap, colr, pixi, auxC properties; item data as ranges; `grid` descriptors |
| `Formats/HeicPixels.fs` | native planes of a HEIC image, crop / rotate / mirror on planes, YCbCr to 8-bit RGB the way libheif does it (float32 and fixed-point paths, matrix and range from `colr nclx` or the VUI) |
| `Formats/Heic.fs` | primary item resolution (single, grid, iden), transforms, display size and EXIF-style orientation, alpha auxiliary item, grid assembly (tiles on worker threads), `decode` and `probe` |
| `Formats/JpegEncode.fs` | the JPEG encoder: quantisation tables by quality, exact integer forward DCT (`fdct`, jfdctint.c), Annex K and optimal Huffman tables, JFIF and ICC markers, `encode` |
| `ImageEncoder.fs`, `Rendition.fs` | public API: `ImageEncoder.EncodeJpeg`, `Rendition.make`, `Rendition.iccProfile` |
| `Formats/Jpeg.fs` | JPEG files, raw DCT streams (`decodeStream`, PDF DCTDecode), and metadata-only `inspect` with stored dimensions, components, EXIF/ICC presence and Adobe/default colour transforms |

The arithmetic decoder is an F# port of
[PDF.js's JPEG 2000 Annex C implementation](https://github.com/mozilla/pdf.js/blob/v3.11.174/src/core/arithmetic_decoder.js).
Its Apache-2.0 notice and license are retained in the source and `src/licenses/`.
Adding a PDF filter does not add another general-purpose image decoding stack.

`Jpeg.inspect bytes` scans markers through EOI without decoding entropy or allocating
image planes. It returns stored dimensions and component count, not EXIF-rotated
display dimensions. It rejects unsupported precision, malformed marker structure,
ambiguous application metadata and application metadata after the first scan;
ordinary progressive scans and restart markers are supported. Use
`Codec.run (fun () -> Jpeg.inspect bytes)` to obtain a `Result`.
This inspection supports guarded platform decoding; PDF color-space, mask and
`/Decode` eligibility remains the PDF consumer's responsibility.

ICC transforms are an opt-in building block, currently consumed by the PDF
renderer. Profiles are parsed once; RGB/XYZ results use struct tuples. The
converter handles D50 PCS conversion, response curves and legacy lut16 Lab
encoding. Unsupported profile/tag formats and malformed profiles return `None`;
the caller decides its format-specific fallback. PDF `/Range`, `/Decode` and
`/Alternate` semantics do not belong in this library.

`tryToPcs` takes four scalar device components (unused components are zero) and
exposes unclipped D50 XYZ for Gray/RGB matrix/TRC and RGB/CMYK mft1/mft2 A2B0
profiles. `tryFromPcs` returns three normalized device values for invertible
RGB matrices with supported monotone curves, and explicit RGB `mft1`/`mft2`
B2A0 LUTs with XYZ or legacy Lab PCS. `tryFromPcs4` returns four normalized
CMYK device values (including independent K) only when an explicit valid 3→4
`mft1`/`mft2` B2A0 LUT exists. Both inverse APIs take unclipped D50 XYZ and
apply ICC PCS encoding, matrix (for XYZ), input tables, CLUT and output tables
in profile order. LUT inputs outside table bounds are clamped. Identity,
gamma, strictly increasing sampled curves and continuous monotone parametric
types 3/4 are supported for RGB matrix inversion. Missing, malformed or
unsupported B2A0 tags leave the forward LUT usable but expose no inverse;
LUT inversion is never approximated. Gray has no inverse. `mAB`/`mBA` LUTs
are not supported. `rgbToXyzD50` supplies the display sRGB forward transform.
These scalar APIs let a compositor preserve wide-gamut source colors until
the destination blending space is selected.

## Portability

The package ships its sources under `fable/`. Decoding takes `byte[]` with offset/length.
The native `downscaleRegion` API accepts a zero-copy `ReadOnlyMemory<uint32>` slice;
Fable takes `uint32[]`. Pixels are tightly packed premultiplied ARGB.
The portable code path uses int32 arithmetic and 32-bit bit buffers. Native SIMD paths
retain scalar twins; netstandard2.0 selects those twins where newer runtime APIs are unavailable.
The net10.0 fast paths remain selectable at run time with `Simd.setEnabled`.

## Gates

All dotnet steps take a wrapper in `HEAVY` (for example `HEAVY="~/Dev/browser/tools/heavy.sh -t 1800 -m 4"`).

| Script | What it checks |
|---|---|
| `tools/conformance.sh` | every file of `tests/corpus` against the reference decoders (stb_image 2.30, libwebp 1.5.0, built from `tools/ref`); lossless pixel-exact, JPEG within 1, HEIC identical to libheif; fast and portable paths |
| `tools/fable-gate.sh` | the library compiled by Fable, a corpus subset decoded under Node, identical to .NET; also JPEG encodes (three variants) and linear-light + sharpen reductions, hashed, identical |
| `tools/ref/build-heic.sh` | libheif 1.20.2 + libde265 1.0.16 (HEVC decoder) + x265 4.1 from pinned sources, the HEIC reference and corpus generator (`tests/.cache/ref/heic`); built by `conformance.sh` when the corpus has HEIC files; never shipped |
| `tools/encoder.sh` | the encoder on every decodable corpus image in six variants: decoded by this library and stb_image, PSNR, byte for byte equal to libjpeg-turbo (Pillow), silent in ffmpeg |
| `tools/fuzz.sh <n>` | mutation fuzzing per format, and `rendition` (Rendition.make on every format; its output must decode again): no crash, no hang, allocation within the budget |
| `Rbt.Image.Tests regress` | the inputs the fuzzer found, kept under `tests/regressions` |
| `Rbt.Image.Tests bench <dir>` | decode time per megapixel against the native reference |
| `Rbt.Image.Tests icc-test` | Embedded deterministic profiles against independent LittleCMS sRGB samples, including LUT boundaries and malformed profile rejection |
| `Rbt.Image.Tests heic-planes [--filter s \| <file>]` | HEIC native Y/Cb/Cr planes bit for bit against libheif's HEVC decoder (`refheic planes`) |
| `Rbt.Image.Tests heic-rgb <file>` | one HEIC against libheif's RGBA, and its decode time |
| `Rbt.Image.Tests heic-profile <file>...` | single-thread time split: slice data (parsing, transform, prediction), deblocking, SAO, colour conversion |
| `Rbt.Image.Tests heic-info <file>` | dump a HEIC file: container, grid, transforms, VPS/SPS/PPS and slice headers (`--summary`: one line of HEVC features per file) |
| `Rbt.Image.Tests heic-test` | HEIC container, NAL, bit reader and parameter set unit tests; damaged-file sweep; Probe against libheif for every corpus HEIC; truncation, orientation, alpha, limits, thread independence |
| `Rbt.Image.Tests render-test` | encoder, alpha compositing, ICC chunks, resampling options, streaming downscaler, tile-wise HEIC downscale against whole-picture downscale, `Rendition.make` on every format |
| `Rbt.Image.Tests heic-fit <file>...` | tile-wise downscale against downscaling the assembled picture: pixels that differ and by how much |
| `Rbt.Image.Tests encode-bench`, `rendition`, `down` | encode ms/MP; `Rendition.make` and bounded decodes with time and allocation (`--no-tiles` for the old path) |
| `Rbt.Image.Tests resample-test` | Fractional coverage, sliced source memory, edge clamping, premultiplied alpha, whole-image reduction and unchanged-size identity |

The corpus and its sources are described in `tests/corpus/README.md`.

## Publishing

A `vX.Y.Z` tag pushed to the Forge remote runs `.forge/actions.lua`, which packs and publishes `Rbt.Image` at that version.
