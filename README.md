# Rbt.Image

Memory-safe image decoding in F#, for .NET and (through Fable) JavaScript. No native code, no P/Invoke;
dependencies are FSharp.Core and the BCL.

Formats: PNG (with APNG), JPEG, GIF, BMP, ICO/CUR, WebP (lossy, lossless, alpha, animation).
AVIF and anything else is reported as `UnsupportedFormat`.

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
- **EXIF orientation** is applied (JPEG, WebP) unless `ApplyOrientation = false`; `ImageInfo.Width/Height` are display sizes.
- **Animation:** `Animate = true` decodes every frame (up to `Limits.MaxFrames`), with delays as stored.
- **Limits:** `DecodeLimits` bounds the canvas pixel count, the total allocation of one decode and the frame count. There
  is no fixed size cap.
- **Errors:** a `DecodeError`, never an exception. Truncated or damaged data that still yields pixels returns the image
  with `IsPartial = true` (a truncated progressive JPEG shows its first scans, an interlaced PNG its first passes).

## Building blocks (`Rbt.Image.Codecs`)

The codecs are made of public, reusable modules so other formats (PDF filters, later CCITT fax, JBIG2 and JPEG 2000)
can be built from them. Codec functions raise `DecodeFailure` for a clean failure; `Codec.run` turns that into a `Result`.

| Module | Contents |
|---|---|
| `Core.fs` | `DecodeContext` (allocation budget, dimension checks), `DecodeFailure`, bounds-checked `Bytes`, `Exif`, the `Simd` switch |
| `PixelBuffer.fs` | `PixelBuffer` (stride, offset), premultiply / unpremultiply, `compose` and `blendOverStraight` for animation frames, `fillRect`, EXIF `orient` |
| `Color.fs` | `Unpack` (1/2/4/8/16-bit samples, scaling to 8 bits), `Color` (YCbCr, YCCK, CMYK, gray, palette expansion) |
| `Resample.fs` | `fitSize`, area-averaging `downscale` |
| `BitReader.fs` | `LsbBitReader` (DEFLATE, GIF LZW, VP8L), `MsbBitReader` (JPEG with marker handling, TIFF/PDF LZW) |
| `Huffman.fs` | canonical Huffman tables from code lengths or JPEG counts, decodable from either bit order |
| `Inflate.fs` | zlib and raw DEFLATE, into a fixed buffer or a bounded growing one (PNG, PDF FlateDecode) |
| `Lzw.fs` | one LZW decoder for the GIF variant (LSB-first) and the TIFF/PDF variant (MSB-first, EarlyChange) |
| `Predictors.fs` | PNG filters per row and over a buffer (PDF predictors 10-15), TIFF predictor 2 |
| `Formats/Jpeg.fs` | JPEG files, and raw DCT streams (`decodeStream`, PDF DCTDecode) honouring the Adobe APP14 transform and a /ColorTransform override |

Where future codecs go: CCITT fax (`Codecs/CcittFax.fs`, on `MsbBitReader`), JBIG2 (`Codecs/Jbig2.fs`, with an MQ
arithmetic decoder `Codecs/MqDecoder.fs`, which JPEG 2000's tier-1 decoder also needs) and JPEG 2000
(`Formats/Jpeg2000.fs`). None of them exists yet.

## Portability

The package ships its sources under `fable/`. The public API uses `byte[]` with offset/length (no Span). The portable
code path uses int32 arithmetic and 32-bit bit buffers; .NET-only fast paths (Span, 64-bit bit buffers,
`System.Numerics`/`System.Runtime.Intrinsics`) live under `#if !FABLE_COMPILER`, each with a portable twin selected at
run time by `Simd.setEnabled`.

## Gates

All dotnet steps take a wrapper in `HEAVY` (for example `HEAVY="~/Dev/browser/tools/heavy.sh -t 1800 -m 4"`).

| Script | What it checks |
|---|---|
| `tools/conformance.sh` | every file of `tests/corpus` against the reference decoders (stb_image 2.30, libwebp 1.5.0, built from `tools/ref`); lossless pixel-exact, JPEG within 1; fast and portable paths |
| `tools/fable-gate.sh` | the library compiled by Fable, a corpus subset decoded under Node, identical to .NET |
| `tools/fuzz.sh <n>` | mutation fuzzing per format: no crash, no hang, allocation within the budget |
| `Rbt.Image.Tests regress` | the inputs the fuzzer found, kept under `tests/regressions` |
| `Rbt.Image.Tests bench <dir>` | decode time per megapixel against the native reference |

The corpus and its sources are described in `tests/corpus/README.md`.

## Publishing

A `vX.Y.Z` tag pushed to the Forge remote runs `.forge/actions.lua`, which packs and publishes `Rbt.Image` at that version.
