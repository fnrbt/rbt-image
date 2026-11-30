# HEIC: what real files use

Findings from phase 1 (container, parameter sets, slice headers; no pixel decoding yet). They tell the HEVC
intra decoder of phase 2 what to implement first. Everything below was measured with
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

## Corpus coverage (tests/corpus/heic, 44 files, 1.9 MB)

`--summary` of every file is reproducible with
`dotnet tests/Rbt.Image.Tests/bin/Release/net10.0/Rbt.Image.Tests.dll heic-info tests/corpus/heic/*.heic --summary`.

| Feature | Files that exercise it |
|---|---|
| Profile Main (1) 4:2:0 8 bit, CTB 64, TB 4..32 | most Nokia files (`nokia-C017`, `-C025`, `-C053`, ...) |
| Main Still Picture (3) | all `gen-*` 8 bit files (x265) |
| RExt (4): 4:0:0, 4:2:2, 4:4:4, 10 and 12 bit | `gen-400-8bit`, `gen-422-8bit`, `gen-444-8bit`, `gen-444-10bit`, `gen-420-10bit`, `gen-420-12bit`, `nokia-MIAF002` (10 bit 2048x2048), `nokia-MIAF003` (4:4:4 2048x2048, chroma QP offset 6), `nokia-C047` |
| CTB 16 / 32 / 64 and sizes that are not multiples of the CTB or of 8 | `gen-420-8bit-130x66` (CTB 16, SPS 136x72 with a **conformance window**, the only files that crop that way), `-37x29` (libheif pads the picture to 64x64 and signals a **`clap`** with fractional offsets, as it does for every size that is not a multiple of 64), `-200x120-ctb32`, `-192x128-ctb64`, `-640x480` |
| Grid, output cropped from whole tiles | `gen-grid-3x2-180x90` (six 64x48 tiles, tile size 64x64 after coding, output 180x90), `nokia-C022` (2x2 of 1280x720, output 1440x960) |
| `irot`, `imir`, `clap` | `gen-irot90`, `gen-irot270-imir1`, `gen-imir0`, `gen-clap-irot180`, `nokia-C042` (imir), `nokia-MIAF007` (rotation + mirror, EXIF orientation 7), `nokia-C008` (an `iden` item with `irot`) |
| Alpha (`auxl` + `auxC urn:mpeg:hevc:2015:auxid:1`) | `gen-420-8bit-alpha`, `nokia-C006` |
| Thumbnail (`thmb`), Exif item (`cdsc`) | `gen-420-8bit-192x128-ctb64`, `nokia-C034` |
| Scaling lists (default lists in the SPS) | `gen-420-8bit-scaling-list` |
| transform_skip | `gen-420-8bit-tskip`, every Nokia file (`tskip=yes`) |
| Sign data hiding off | `gen-420-8bit-no-tskip-no-signhide` |
| `cu_qp_delta` (depth 0 and 1) | `gen-*` (x265 default depth 1 at CTB 64), `gen-420-8bit-slices` (depth 0), `nokia-C047`, `-MIAF002/003` |
| Multiple slices per picture | `gen-420-8bit-slices` (3 slices, `slice_segment_address` 16 and 32, each with an entry point) |
| WPP (`entropy_coding_sync`) with entry points | `gen-420-8bit-slices`, `nokia-C022`, `nokia-C047` (11 entry points), `nokia-MIAF002/003` (31) |
| SAO off, deblocking off, deblocking offsets | `gen-420-8bit-no-sao-no-deblock`, `gen-420-8bit-deblock-offsets` (beta -2, tc 3) |
| transquant bypass (lossless) | `gen-420-8bit-lossless` |
| constrained intra pred, strong intra smoothing off | `gen-420-8bit-constrained-intra-no-strong` |
| Multi-layer / odd files: PPS multilayer extension, AVC primary item, essential `rref`, image sequence without `meta` | `nokia-multilayer001/003/004`, `nokia-C044`, `nokia-C041` |

Not covered by any file in the corpus, because neither x265 nor the Nokia set produces them (and no iPhone file
uses them): **tiles**, **PCM**, explicit (non-default) scaling lists, `dependent_slice_segments`, cross-component
prediction, chroma QP offset lists, every SPS range-extension flag (transform_skip_rotation/context, implicit and
explicit RDPCM, extended_precision_processing, intra_smoothing_disabled, high_precision_offsets,
persistent_rice_adaptation, cabac_bypass_alignment), SCC. The parsers read all of these (unit tests exercise the
SPS range-extension flags and tile boundaries); if phase 2 implements them it has no real-file conformance data
for them. 4:2:2 intra needs the chroma mode mapping and two chroma TBs per luma TB: `gen-422-8bit` covers it.

## What phase 2 has to implement

1. Must (iPhone and every corpus file): CABAC for I slices (SAO syntax, split_cu_flag, part mode, prev_intra_luma_pred,
   intra chroma mode, cu_qp_delta, transform tree, residual coding with sign data hiding), intra prediction for
   all 35 modes with filtering (including strong smoothing), DCT 4..32 and DST 4x4, dequantization with QP derivation
   (cu_qp_delta, chroma QP offsets and the chroma QP table), SAO (band and edge, picture/CTB boundaries,
   `slice_loop_filter_across_slices`), deblocking (slice-level override, beta/tc offsets, PCM/bypass exceptions).
2. Next (appears in the Nokia and x265 files): transform_skip, transquant bypass, `cu_qp_delta` depth > 0, multiple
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
  is ambiguous). Phase 3 should confirm with a decoded mirrored file.
* `iden` (identity) items resolve to their `dimg` input, with the item's own transformations applied after the input's.
* `ispe` must equal the SPS size after the conformance window (libheif tolerates a mismatch; no corpus file has one, we reject it).
* NAL length fields of zero (padding after the last NAL unit, `nokia-C034`) are skipped.
* Items with an unknown essential property (`rref`, `avcC`), other codecs (AVC, JPEG), image sequences without `meta`,
  and the PPS colour mapping extension are `UnsupportedFeature`; the multilayer PPS extension is parsed and ignored (base layer only).
* Allocation: one RBSP copy of a slice NAL unit is accounted in the `DecodeContext` while its header is parsed and released after.

## Tools

* `tools/ref/build-heic.sh`: pinned libheif 1.20.2, libde265 1.0.16, x265 4.1 (multilib 8/10/12 bit), static, in `tests/.cache/ref/heic`.
  `refheic decode|planes|info|encode` (tools/ref/refheic.c): RGBA output for the conformance gate, native YCbCr planes (what the HEVC
  decoder produced, for isolating decoder errors from colour conversion), libheif's size/alpha view, and the encoder used by
  `tools/corpus/gen-heic.py`.
* `tools/conformance.sh`: HEIC files are listed and reported as INFO "HEVC pixel decoder not implemented yet" until the decoder exists;
  then they are compared with libheif (tolerance 2, to be settled; rule `HeicRef` in `Conformance.fs`).
* `Rbt.Image.Tests heic-info`, `heic-test`; `tools/fuzz.sh <n> heic` (200,000 runs clean); `tools/fable-gate.sh` includes the HEIC probe of every corpus file.
