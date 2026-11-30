# HEIC: status and what real files use

## Status after phase 2 (pixels)

`ImageDecoder.Decode` returns real pixels for HEIC. What exists, where, and how it was checked:

| Area | Where | Notes |
|---|---|---|
| CABAC, all I-slice syntax elements | `Formats/HevcCabac.fs`, `HevcSlice.fs` | context init for initType 0 only; WPP save/sync, dependent-slice save/restore, tile starts; the next substream is found from the arithmetic decoder position (entry point offsets are parsed but not needed) |
| Coding quadtree, CU, PU, TU | `HevcSlice.fs` | 2Nx2N / NxN, PCM, transquant bypass, `cu_qp_delta` with QP prediction, `cu_chroma_qp_offset`, 4:0:0 4:2:0 4:2:2 4:4:4, 8 to 12 bit |
| Residual coding | `HevcSlice.fs` | sign data hiding, transform skip (up to the PPS size), rotation / implicit RDPCM / transform-skip contexts / persistent Rice adaptation (range extensions), scaling lists (default, explicit, predicted, DC) |
| Transforms | `HevcDsp.fs` | DCT 4..32 and DST 4x4, exact int32 (intermediate clip at 16 bits); scalar and `Vector<int>` paths give identical results |
| Intra prediction | `HevcSlice.fs` | 35 modes, reference substitution, [1 2 1] and strong smoothing, boundary filters, 4:2:2 mode mapping, cross-component prediction |
| Deblocking, SAO | `HevcFilter.fs` | whole picture after decoding (deblock, then SAO from a copy); slice / tile boundary flags, pcm / bypass exclusions, SAO offset scaling |
| Container to pixels | `Heic.fs`, `HeicPixels.fs` | grids (tiles on up to 8 threads on .NET), `clap`, `irot`, `imir`, alpha item, `iden` |
| Colour | `HeicPixels.fs` | libheif's conversion, see below |

Verification (libheif 1.20.2 + libde265 1.0.16, `tests/.cache/ref/heic/refheic`):

* `Rbt.Image.Tests heic-planes`: the native Y/Cb/Cr planes of **all 41 corpus files libheif can decode, and of soundboard.heic, are
  bit-exact** (4:0:0, 4:2:0, 4:2:2, 4:4:4; 8, 10 and 12 bit; CTB 16/32/64; WPP; several slices; lossless; transform skip; scaling lists).
* `tools/conformance.sh`: the 3 files libheif cannot decode fail with an error for us too, the other 41 have **RGBA identical to libheif
  (tolerance 0)** with the SIMD and with the scalar paths. `soundboard.heic` (not in the corpus) is identical as well.
* `tools/fable-gate.sh`: the Fable-compiled library decodes the small corpus files to the same pixels as .NET.
* `tools/fuzz.sh` on HEIC: 150,000 runs (seed 1) and, on the final code, 120,000 runs (seed 7): no crash, hang or over-allocation. The first run found three inputs where a corrupt CABAC initial offset
  (>= the range) let the decoder state run away into out-of-range indices; they are fixed (the offset is rejected) and kept in `tests/regressions/heic`.

libheif behaviour that the output reproduces (found by fitting its output on lossless sweeps, see `HeicPixels.fs`):

* Matrix and range: `colr nclx` when present, else the SPS VUI (`matrix_coefficients`, `video_full_range_flag`), else BT.601 **limited range**
  with libheif's literal coefficients (also used for matrix 2). Explicit matrices 1, 4, 5, 6, 7, 9, 10 derive the coefficients from Kr / Kb in float32.
* Generic path (everything except 4:2:0 full range): float32 arithmetic at the native bit depth, `(int)(v + 0.5f)`, clamp, then `>> (bitDepth - 8)`.
  Limited range scales luma by `1.1689f` and chroma by `1.1429f`.
* 4:2:0 **full range**: integer path on the planes reduced to 8 bit, coefficients rounded to 8 fractional bits, `(256 y + c * (C - 128) + 128) >> 8`.
* Chroma of 4:2:0 and 4:2:2 is replicated (nearest) for the conversion; clap, irot and imir act on the planes (not on RGB), so odd sizes agree.
* A `clap` whose left offset is odd (4:2:0, 4:2:2) or whose top offset is odd (4:2:0) makes libheif upsample the chroma to 4:4:4 first, bilinearly
  (`(9a + 3b + 3c + d + 8) >> 4`, `(3a + b + 2) >> 2` for 4:2:2), then crop. Reproduced. libheif's first and last row/column of that upsampling are
  inconsistent with its own filter (they look like a libheif defect), so such images differ there from libheif's output. No corpus file does that.
* `imir`: axis bit 0 flips top and bottom, 1 flips left and right (verified now against decoded mirrored files).
* Alpha: the `auxl` alpha item is decoded like an image and its luma used as alpha (8-bit values; scaled by shifting for deeper alpha), straight;
  `prem` references are un-premultiplied for the straight-alpha `RawImage`. Undecoded areas of a truncated picture are transparent black.

Known gaps and what is not verified (no corpus file or reference exercises them; the code follows the specification):

* Not implemented (reported as `UnsupportedFeature`): extended precision, CABAC bypass alignment, screen content tools (palette, current-picture reference,
  adaptive colour transform), separate colour planes, P/B slices, luma and chroma bit depths that differ, bit depth above 12.
* Implemented but **unverified against a reference**: tiles (`tiles_enabled_flag`, no file has them), PCM, cross-component prediction,
  chroma QP offset lists, transform-skip rotation / contexts, implicit RDPCM, persistent Rice adaptation, cabac_zero_words, matrix 0 (GBR), mono
  limited range, alpha deeper than 8 bit, alpha of another size than the image (nearest), `constrained_intra_pred` (a no-op in I slices),
  4:2:2 beyond the one corpus file, a `clap` after an `irot` (done on the planes whatever `ApplyOrientation` says).
* `MaxWidth` / `MaxHeight` downscale the whole RGBA canvas after decoding (the HEVC decode itself cannot be reduced); a per-tile reduction would
  save the full-size canvas of a 12 MP grid but was not done.
* Speed: see the table below. Single-thread hot spots are CABAC residual parsing (about 35 % of a soundboard-class picture), intra prediction
  (20 %) and the in-loop filters (20 %).

Speed (this machine, 10 cores, `Rbt.Image.Tests bench tests/.cache/bench-heic`; "native" is libheif + libde265 which decodes the tiles of a grid on threads):

| file | MP | libheif ms (threads) | ours ms, 8 threads | ours ms, 1 thread | ours/native (8 / 1 thread) |
|---|---|---|---|---|---|
| gen-420-8bit-640x480 | 0.31 | 7.4 | 8.3 | 8.1 | 1.1x / 1.0x |
| soundboard.heic (grid 8x6, irot) | 12.00 | 201.6 | 182.5 | 525.6 | 0.9x / 2.6x |
| all six (measured with the Nokia files, since removed) | 23.0 | 19.4 ms/MP | 20.5 ms/MP | 39.4 ms/MP | 1.06x / 2.04x |

(`--threads 1` selects the single-thread column; libheif's own tile threads cannot be switched off in `refheic`, the WPP files are decoded by
libde265 on one thread. Single-thread time of soundboard.heic: about 44 ms/MP, of which parsing the coefficients is 35 %, intra prediction 20 %,
deblocking + SAO 20 %, colour conversion 8 %, the inverse transform 8 %.)

Findings from phase 1 (container, parameter sets, slice headers) follow; they were written before the decoder existed and tell what real files use. Everything below was measured with
`Rbt.Image.Tests heic-info <file> [--summary]` on the corpus in `tests/corpus/heic` and on an iPhone-style
file (`soundboard.heic`, not in the corpus: unknown licence). libheif 1.20.2 with libde265 1.0.16
(`tools/ref/build-heic.sh`) is the reference; where this note says "libheif does X" it was read in its source
and checked with `tests/.cache/ref/heic/refheic`.

## The iPhone-style file (soundboard.heic, 1.2 MB)

| | |
|---|---|
| Container | `ftyp heic` (compatible `mif1 heic`), 51 items |
| Primary item | item 49, a `grid` (descriptor in `idat`, construction method 1): 8 columns x 6 rows, output 4000x3000 |
| Tiles | 48 hidden `hvc1` items of 512x512 (`dimg` references), each a complete HEVC picture (its own VPS/SPS/PPS in `hvcC`, `ispe`), 20-30 KB each, 6x8 tiles cover 4096x3072, the output is cropped to 4000x3000 (the grid output size, no `clap`) |
| Rotation | `irot` = 270 degrees anticlockwise on the **grid** item (the tiles have none). Display size 3000x4000. libheif output matches turning the picture 90 degrees clockwise |
| Other items | item 50: `hvc1` thumbnail 512x384 (`thmb` reference, also with `irot`), item 51: `Exif` (`cdsc` reference). No `colr` property, no alpha, no depth |
| Profile | Main (profile_idc 1), level 3.1, 4:2:0, 8 bit luma and chroma |
| CTB / blocks | CTB 32, min CB 16, **min TB 8, max TB 16**, `max_transform_hierarchy_depth_intra` 0 (inter 1). So there are no 4x4 luma transforms (no DST), a 32x32 CB always splits into four 16x16 TBs, and intra NxN (8x8 PBs) only occurs in 16x16 CBs |
| Tools on | SAO (luma and chroma, all tiles), strong intra smoothing, sign data hiding, `cu_qp_delta` (depth 0, so the quantization group is the 32x32 CTB), deblocking (with `deblocking_filter_override_enabled`, beta/tc offsets 0 in every slice), `temporal_mvp` and 1 short-term RPS in the SPS (inter tools; unused by I slices) |
| Tools off | scaling lists, transform skip, transquant bypass, PCM, AMP, tiles, WPP (`entropy_coding_sync`), dependent slices, `constrained_intra_pred`, `cabac_init_present`, long-term refs, every range-extension flag |
| Slices | exactly 1 slice segment per tile, NAL type 19 (IDR_W_RADL), `slice_qp` 28 in every tile (`init_qp` 26, `slice_qp_delta` +2), 0 entry points, `slice_segment_header_extension` absent, chroma QP offsets 0 (PPS and slice), `loop_filter_across_slices` 1 |
| VUI | video_full_range = 1, colour primaries 5, transfer 1, **matrix coefficients 5 (BT.601)**, no timing, no HRD |
| Colour conversion | libheif converts it with BT.601 **full range** (mean error 0.25 against the formula; BT.709 full 1.7, limited range 6): the VUI matrix and range are what to use when there is no `colr nclx` |

Consequences for phase 2: an iPhone photo needs only the most common intra subset (Main profile, 8 bit 4:2:0,
CTB 32, TB 8..16, SAO, deblocking, strong intra smoothing, sign data hiding, cu_qp_delta at CTB depth) and is
embarrassingly parallel by tile: 48 independent pictures. `EXIF` orientation inside such a file is redundant
with `irot` and must not be applied a second time (`Probe` reports the `irot`/`imir` orientation, the EXIF item is
not read).

## Corpus coverage (tests/corpus/heic, 28 files, all generated by tools/corpus/gen-heic.py)

`--summary` of every file is reproducible with
`dotnet tests/Rbt.Image.Tests/bin/Release/net10.0/Rbt.Image.Tests.dll heic-info tests/corpus/heic/*.heic --summary`.

| Feature | Files that exercise it |
|---|---|
| Profile Main (1) 4:2:0 8 bit, CTB 64, TB 4..32 | (none: x265 writes Main Still Picture or RExt; Profile Main itself has no file) |
| Main Still Picture (3) | all `gen-*` 8 bit files (x265) |
| RExt (4): 4:0:0, 4:2:2, 4:4:4, 10 and 12 bit | `gen-400-8bit`, `gen-422-8bit`, `gen-444-8bit`, `gen-444-10bit`, `gen-420-10bit`, `gen-420-12bit` |
| CTB 16 / 32 / 64 and sizes that are not multiples of the CTB or of 8 | `gen-420-8bit-130x66` (CTB 16, SPS 136x72 with a **conformance window**, the only files that crop that way), `-37x29` (libheif pads the picture to 64x64 and signals a **`clap`** with fractional offsets, as it does for every size that is not a multiple of 64), `-200x120-ctb32`, `-192x128-ctb64`, `-640x480` |
| Grid, output cropped from whole tiles | `gen-grid-3x2-180x90` (six 64x48 tiles, tile size 64x64 after coding, output 180x90) |
| `irot`, `imir`, `clap` | `gen-irot90`, `gen-irot270-imir1`, `gen-imir0`, `gen-clap-irot180` |
| Alpha (`auxl` + `auxC urn:mpeg:hevc:2015:auxid:1`) | `gen-420-8bit-alpha` |
| Thumbnail (`thmb`), Exif item (`cdsc`) | `gen-420-8bit-192x128-ctb64` (thumbnail), `gen-420-8bit-exif` (Exif item added by rewriting the boxes) |
| Scaling lists (default lists in the SPS) | `gen-420-8bit-scaling-list` |
| transform_skip | `gen-420-8bit-tskip` |
| Sign data hiding off | `gen-420-8bit-no-tskip-no-signhide` |
| `cu_qp_delta` (depth 0 and 1) | `gen-*` (x265 default depth 1 at CTB 64), `gen-420-8bit-slices` (depth 0) |
| Multiple slices per picture | `gen-420-8bit-slices` (3 slices, `slice_segment_address` 16 and 32, each with an entry point) |
| WPP (`entropy_coding_sync`) with entry points | `gen-420-8bit-slices`, and the x265 default of the larger `gen-*` files |
| SAO off, deblocking off, deblocking offsets | `gen-420-8bit-no-sao-no-deblock`, `gen-420-8bit-deblock-offsets` (beta -2, tc 3) |
| transquant bypass (lossless) | `gen-420-8bit-lossless` |
| constrained intra pred, strong intra smoothing off | `gen-420-8bit-constrained-intra-no-strong` |
| Multi-layer / odd files | none (see below) |

No longer covered by any corpus file (the Nokia heif_conformance files that exercised them are not redistributed, the repository
has no licence): a Profile Main (1) stream; an `iden` item with `irot` and a `imir` on its own; an EXIF orientation that disagrees
with `irot`/`imir`; the PPS multilayer extension (parsed and ignored); an AVC primary item, an essential `rref` property and an
image sequence without `meta` (all rejected as `UnsupportedFeature`); NAL length fields of zero as padding; large WPP pictures
with many entry points (2048x2048, 31 entry points; the `gen-*` WPP files have a few); `cu_qp_delta` with a chroma QP offset of 6
in 4:4:4. Those paths are only checked against the parsers' unit tests and the `gen-*` files.

Not covered by any file in the corpus, because x265 does not produce them (and no iPhone file
uses them): **tiles**, **PCM**, explicit (non-default) scaling lists, `dependent_slice_segments`, cross-component
prediction, chroma QP offset lists, every SPS range-extension flag (transform_skip_rotation/context, implicit and
explicit RDPCM, extended_precision_processing, intra_smoothing_disabled, high_precision_offsets,
persistent_rice_adaptation, cabac_bypass_alignment), SCC. The parsers read all of these (unit tests exercise the
SPS range-extension flags and tile boundaries); if phase 2 implements them it has no real-file conformance data
for them. 4:2:2 intra needs the chroma mode mapping and two chroma TBs per luma TB: `gen-422-8bit` covers it.

## What phase 2 had to implement (all of it is done, see the status above)

1. Must (iPhone and every corpus file): CABAC for I slices (SAO syntax, split_cu_flag, part mode, prev_intra_luma_pred,
   intra chroma mode, cu_qp_delta, transform tree, residual coding with sign data hiding), intra prediction for
   all 35 modes with filtering (including strong smoothing), DCT 4..32 and DST 4x4, dequantization with QP derivation
   (cu_qp_delta, chroma QP offsets and the chroma QP table), SAO (band and edge, picture/CTB boundaries,
   `slice_loop_filter_across_slices`), deblocking (slice-level override, beta/tc offsets, PCM/bypass exceptions).
2. Next (appears in the x265 files): transform_skip, transquant bypass, `cu_qp_delta` depth > 0, multiple
   slices with entry points, WPP context save/restore (entry points are in bytes of the *escaped* payload:
   `Nal.unescape` returns the removed positions so offsets can be mapped), CTB 16 and 64, sizes not a multiple
   of the CTB, 4:0:0 / 4:2:2 / 4:4:4, bit depths 10 and 12, default scaling lists (tables are in `Hevc.defaultScalingList`).
3. Later / unlikely: tiles, PCM, explicit scaling lists with prediction, range-extension tools, SCC. P/B slices are not
   needed (HEIC stills); `Hevc.parseSliceHeader` raises `UnsupportedFeature` for them.

## Container behaviour (matches libheif on all 40 corpus files libheif can open)

* Probe sizes and alpha agree with libheif for every corpus file (`heic-test` compares them with `refheic info`).
* `clap` is rounded like libheif (left truncated, top rounded, last column and row rounded); `irot`, `imir` and `clap`
  are applied in the order the property association lists them. `ImageInfo.Orientation` is the EXIF equivalent of the net
  rotation and mirroring; with an unusual order (`clap` after `irot`) the decoder needs `HeicInfo.Transforms`.
* `imir` axis bit 0 flips top and bottom, 1 flips left and right (libheif's reading of the stored bit; the standard's wording
  is ambiguous). Confirmed in phase 2: the decoded mirrored corpus files are identical to libheif's output.
* `iden` (identity) items resolve to their `dimg` input, with the item's own transformations applied after the input's.
* `ispe` must equal the SPS size after the conformance window (libheif tolerates a mismatch; no corpus file has one, we reject it).
* NAL length fields of zero (padding after the last NAL unit) are skipped.
* Items with an unknown essential property (`rref`, `avcC`), other codecs (AVC, JPEG), image sequences without `meta`,
  and the PPS colour mapping extension are `UnsupportedFeature`; the multilayer PPS extension is parsed and ignored (base layer only).
* Allocation: one RBSP copy of a slice NAL unit is accounted in the `DecodeContext` while its header is parsed and released after.

## Tools

* `tools/ref/build-heic.sh`: pinned libheif 1.20.2, libde265 1.0.16, x265 4.1 (multilib 8/10/12 bit), static, in `tests/.cache/ref/heic`.
  `refheic decode|planes|info|encode` (tools/ref/refheic.c): RGBA output for the conformance gate, native YCbCr planes (what the HEVC
  decoder produced, for isolating decoder errors from colour conversion), libheif's size/alpha view, and the encoder used by
  `tools/corpus/gen-heic.py`.
* `tools/conformance.sh`: every HEIC file is compared with libheif's RGBA (rule `HeicRef` in `Conformance.fs`, tolerance 0, orientation applied).
* `Rbt.Image.Tests heic-info`, `heic-test`, `heic-planes`, `heic-rgb`, `heic-profile`; `tools/fuzz.sh <n> heic`; `tools/fable-gate.sh` decodes the small
  corpus files (`gen-*`) to pixels under Node and compares with .NET, and runs the HEIC probe of every corpus file.
* `refheic bench <file> <n>` (median libheif decode time) was added for `Rbt.Image.Tests bench`; rebuilding `refheic` alone:
  `g++ -O2 -o tests/.cache/ref/heic/refheic -x c++ tools/ref/refheic.c -I<prefix>/include -x none <prefix>/lib/libheif.a <prefix>/lib/libde265.a <prefix>/lib/libx265.a -lm -lpthread -ldl`.

## Downscaling a grid tile by tile

`Heic.decodeFitted` (used by `ImageDecoder.Decode` when `MaxWidth`/`MaxHeight` ask for a smaller picture) never builds the
canvas. Tiles are decoded and converted to RGB on worker threads (row-major, at most two rows ahead), and the calling thread
adds each finished row to `Resample.StreamingDownscaler`, which uses the area weights of the whole canvas, so the seams between
tiles are those of downscaling the assembled picture. A clean aperture is the region of the canvas the weights cover; irot and
imir are applied to the small result (they commute with the area filter). The sums are added in column order whatever thread
decoded a tile, so the result does not depend on `maxThreads`.

libheif converts after cropping and turning the planes, with chroma replicated per 2x2 block of the *transformed* plane. A tile
converted on its own agrees with that only when the block grid is not shifted: tile, crop offset and (when turning or mirroring)
the cropped size must be even in the subsampled directions, and 4:2:2 is not turned. Anything else (a clean aperture at an odd
offset, which libheif upsamples first; an odd-sized 4:2:0 picture with irot; a second crop; an alpha item) takes the
whole-picture path, as before. In the cases it handles the output equals the whole-picture one up to one level in a few pixels
(the float sums are in another order); with `Sharpen` up to two.

Known, not from this work: a 4:2:2 grid with irot or imir fails in the whole-picture path (`toArgb` indexes the rotated chroma
plane with the unrotated format).
