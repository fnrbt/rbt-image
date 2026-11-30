/// HEIC tooling: `heic-info <file>` dumps the container and the HEVC parameter sets and slice
/// headers; `heic-test` runs the unit tests of the container and parameter set parsers and
/// checks Probe against libheif's view of every corpus file (tests/.cache/refout/*.info).
module Rbt.Image.Tests.Heic

open System
open System.IO
open Rbt.Image
open Rbt.Image.Codecs
open Rbt.Image.Formats

let private yn (b: bool) = if b then "yes" else "no"

let private chromaName (c: int) =
    match c with
    | 0 -> "4:0:0"
    | 1 -> "4:2:0"
    | 2 -> "4:2:2"
    | _ -> "4:4:4"

let private ptlText (p: Hevc.ProfileTierLevel) =
    sprintf "profile %d (space %d, %s tier) level %.1f compat=0x%08x progressive=%b interlaced=%b constraints=0x%012x"
        p.ProfileIdc p.ProfileSpace (if p.HighTier then "high" else "main") (float p.LevelIdc / 30.0) p.CompatibilityFlags
        p.ProgressiveSource p.InterlacedSource p.ConstraintFlags

let private printSps (s: Hevc.Sps) =
    printfn "  SPS id=%d vps=%d" s.Id s.VpsId
    printfn "    %s" (ptlText s.Ptl)
    printfn "    chroma %s%s  bit depth luma %d chroma %d" (chromaName s.ChromaFormatIdc) (if s.SeparateColourPlane then " separate planes" else "") s.BitDepthLuma s.BitDepthChroma
    let l, r, t, b = s.ConfWindow
    printfn "    picture %dx%d  conformance window l=%d r=%d t=%d b=%d (chroma units) -> cropped %dx%d" s.Width s.Height l r t b s.CroppedWidth s.CroppedHeight
    printfn "    CTB %d (log2 %d)  min CB %d  TB %d..%d  transform hierarchy depth inter %d intra %d" s.CtbSize s.Log2CtbSize (1 <<< s.Log2MinCbSize) (1 <<< s.Log2MinTbSize) (1 <<< s.Log2MaxTbSize) s.MaxTransformHierarchyDepthInter s.MaxTransformHierarchyDepthIntra
    printfn "    CTBs %dx%d  sub-layers %d  log2 max POC lsb %d" s.PicWidthInCtbs s.PicHeightInCtbs s.MaxSubLayers s.Log2MaxPocLsb
    printfn "    scaling_list_enabled=%s  amp=%s  sao=%s  strong_intra_smoothing=%s  temporal_mvp=%s  long_term_refs=%s  short-term RPS sets=%d"
        (yn s.ScalingListEnabled) (yn s.AmpEnabled) (yn s.SaoEnabled) (yn s.StrongIntraSmoothingEnabled) (yn s.TemporalMvpEnabled) (yn s.LongTermRefPicsPresent) s.ShortTermRps.Length
    match s.Pcm with
    | Some p -> printfn "    pcm: bit depth %d/%d, CB %d..%d, loop filter disabled=%s" p.BitDepthLuma p.BitDepthChroma (1 <<< p.Log2MinCbSize) (1 <<< p.Log2MaxCbSize) (yn p.LoopFilterDisabled)
    | None -> printfn "    pcm: no"
    let e = s.RangeExt
    printfn "    range extension: transform_skip_rotation=%s transform_skip_context=%s implicit_rdpcm=%s explicit_rdpcm=%s extended_precision=%s intra_smoothing_disabled=%s high_precision_offsets=%s persistent_rice=%s cabac_bypass_alignment=%s"
        (yn e.TransformSkipRotationEnabled) (yn e.TransformSkipContextEnabled) (yn e.ImplicitRdpcmEnabled) (yn e.ExplicitRdpcmEnabled)
        (yn e.ExtendedPrecisionProcessing) (yn e.IntraSmoothingDisabled) (yn e.HighPrecisionOffsetsEnabled) (yn e.PersistentRiceAdaptationEnabled) (yn e.CabacBypassAlignmentEnabled)
    match s.SccExt with
    | Some c -> printfn "    scc extension: curr_pic_ref=%s palette=%s" (yn c.CurrPicRefEnabled) (yn c.PaletteModeEnabled)
    | None -> ()
    match s.ScalingList with
    | Some sl when s.ScalingListEnabled ->
        let isDefault = (sl = Hevc.defaultScalingList)
        printfn "    scaling lists: %s" (if isDefault then "default (Table 7-5/7-6)" else "explicit")
    | _ -> ()
    match s.Vui with
    | Some v ->
        printfn "    VUI: full_range=%s primaries=%d transfer=%d matrix=%d aspect_idc=%d chroma_loc=%d/%d timing=%b hrd=%b tiles_fixed=%b min_spatial_segmentation=%d"
            (yn v.VideoFullRange) v.ColourPrimaries v.TransferCharacteristics v.MatrixCoefficients v.AspectRatioIdc
            v.ChromaSampleLocTopField v.ChromaSampleLocBottomField v.TimingInfo.IsSome v.HrdPresent v.TilesFixedStructure v.MinSpatialSegmentationIdc
    | None -> printfn "    VUI: none"

let private printPps (p: Hevc.Pps) =
    printfn "  PPS id=%d sps=%d" p.Id p.SpsId
    printfn "    init_qp=%d  cb_qp_offset=%d cr_qp_offset=%d  cu_qp_delta=%s (depth %d)  sign_data_hiding=%s  transform_skip=%s  transquant_bypass=%s"
        p.InitQp p.CbQpOffset p.CrQpOffset (yn p.CuQpDeltaEnabled) p.DiffCuQpDeltaDepth (yn p.SignDataHidingEnabled) (yn p.TransformSkipEnabled) (yn p.TransquantBypassEnabled)
    printfn "    constrained_intra_pred=%s  cabac_init_present=%s  dependent_slices=%s  output_flag_present=%s  extra_slice_header_bits=%d  slice_chroma_qp_offsets=%s"
        (yn p.ConstrainedIntraPred) (yn p.CabacInitPresent) (yn p.DependentSliceSegmentsEnabled) (yn p.OutputFlagPresent) p.NumExtraSliceHeaderBits (yn p.SliceChromaQpOffsetsPresent)
    printfn "    tiles=%s%s  entropy_coding_sync(WPP)=%s  loop_filter_across_tiles=%s  loop_filter_across_slices=%s"
        (yn p.TilesEnabled) (if p.TilesEnabled then sprintf " (%dx%d, %s)" p.NumTileColumns p.NumTileRows (if p.UniformSpacing then "uniform" else "explicit") else "")
        (yn p.EntropyCodingSyncEnabled) (yn p.LoopFilterAcrossTilesEnabled) (yn p.LoopFilterAcrossSlicesEnabled)
    printfn "    deblocking: control_present=%s override_enabled=%s disabled=%s beta_offset_div2=%d tc_offset_div2=%d"
        (yn p.DeblockingFilterControlPresent) (yn p.DeblockingFilterOverrideEnabled) (yn p.DeblockingFilterDisabled) p.BetaOffsetDiv2 p.TcOffsetDiv2
    printfn "    pps scaling list=%s  lists_modification=%s  log2_parallel_merge_level=%d  slice_header_extension=%s"
        (match p.ScalingList with Some _ -> "yes" | None -> "no") (yn p.ListsModificationPresent) p.Log2ParMrgLevel (yn p.SliceSegmentHeaderExtensionPresent)
    match p.RangeExt with
    | Some e ->
        printfn "    range extension: log2_max_transform_skip_size=%d cross_component_prediction=%s chroma_qp_offset_list=%s (depth %d, %d entries) sao_offset_scale=%d/%d"
            e.Log2MaxTransformSkipSize (yn e.CrossComponentPredictionEnabled) (yn e.ChromaQpOffsetListEnabled) e.DiffCuChromaQpOffsetDepth e.CbQpOffsetList.Length e.Log2SaoOffsetScaleLuma e.Log2SaoOffsetScaleChroma
    | None -> ()
    match p.SccExt with
    | Some c -> printfn "    scc extension: curr_pic_ref=%s act=%s" (yn c.CurrPicRefEnabled) (yn c.ResidualAdaptiveColourTransformEnabled)
    | None -> ()

let private printSlice (i: int) (h: Hevc.SliceHeader) =
    printfn "    slice %d: nal=%d first=%s dependent=%s address=%d type=%A qp=%d sao=%s/%s deblock_disabled=%s beta=%d tc=%d lf_across_slices=%s entry_points=%d data@%d"
        i h.NalType (yn h.FirstSliceSegmentInPic) (yn h.DependentSliceSegment) h.SegmentAddress h.SliceType h.SliceQpY (yn h.SaoLuma) (yn h.SaoChroma)
        (yn h.DeblockingFilterDisabled) h.BetaOffsetDiv2 h.TcOffsetDiv2 (yn h.LoopFilterAcrossSlicesEnabled) h.EntryPointOffsets.Length h.DataStart

let private printCoded (c: Heic.CodedImage) =
    printfn "  coded image item %d: %d bytes of item data, %d NAL units (%s)" c.ItemId (c.Data.End - c.Data.Start) c.Nals.Length
        (c.Nals |> List.countBy (fun n -> n.Type) |> List.map (fun (t, n) -> sprintf "type %d x%d" t n) |> String.concat ", ")
    let cfg = c.Config
    printfn "  hvcC: %s  chroma %s  bit depth %d/%d  length size %d  parallelism %d  min_spatial_segmentation %d  arrays %s"
        (ptlText cfg.Ptl) (chromaName cfg.ChromaFormatIdc) cfg.BitDepthLuma cfg.BitDepthChroma cfg.LengthSize cfg.ParallelismType cfg.MinSpatialSegmentationIdc
        (cfg.Arrays |> List.map (fun (t, _, n) -> sprintf "%d:%d" t n.Length) |> String.concat " ")
    for KeyValue(_, v) in c.ParameterSets.Vps do
        printfn "  VPS id=%d layers=%d sub-layers=%d  %s" v.Id (v.MaxLayersMinus1 + 1) v.MaxSubLayers (ptlText v.Ptl)
    for KeyValue(_, s) in c.ParameterSets.Sps do printSps s
    for KeyValue(_, p) in c.ParameterSets.Pps do printPps p
    printfn "  %d slice segment(s)" c.Slices.Length
    c.Slices |> List.truncate 4 |> List.iteri printSlice
    if c.Slices.Length > 4 then printfn "    ..."

let private printContainer (data: byte[]) (h: Heif.Heif) =
    printfn "ftyp: major=%s minor=%d compatible=%s" h.MajorBrand h.MinorVersion (String.concat " " h.CompatibleBrands)
    printfn "meta: handler=%s primary item=%d  items=%d  top-level boxes=%d" h.HandlerType h.PrimaryItem h.Items.Length h.TopLevelBoxes
    // Every visible item, and the first three hidden ones (the tiles of a grid look alike).
    let mutable hiddenShown = 0
    let listed =
        h.Items
        |> Array.filter (fun it ->
            if not it.Hidden then true
            else
                hiddenShown <- hiddenShown + 1
                hiddenShown <= 3)
    let shown = listed.Length
    for it in listed do
        let loc =
            match h.Locations.TryFind it.Id with
            | Some l -> sprintf "method %d, %d extent(s), %d bytes" l.ConstructionMethod l.Extents.Length (l.Extents |> Array.sumBy (fun e -> e.Length))
            | None -> "no location"
        printfn "  item %d: %s%s %s [%s]" it.Id it.Type (if it.Hidden then " (hidden)" else "") it.Name loc
        for (p, essential) in Heif.propertiesOf h it.Id do
            let text =
                match p with
                | Heif.Ispe(w, hh) -> sprintf "ispe %dx%d" w hh
                | Heif.HvcC _ -> "hvcC"
                | Heif.Irot a -> sprintf "irot %d deg anticlockwise" (a * 90)
                | Heif.Imir a -> sprintf "imir axis %d" a
                | Heif.Clap c -> sprintf "clap %d/%d x %d/%d offset %d/%d, %d/%d" c.WidthN c.WidthD c.HeightN c.HeightD c.HorizOffN c.HorizOffD c.VertOffN c.VertOffD
                | Heif.Colr(Heif.Nclx(a, b, c, f)) -> sprintf "colr nclx %d/%d/%d full_range=%s" a b c (yn f)
                | Heif.Colr(Heif.Icc(_, len)) -> sprintf "colr ICC profile %d bytes" len
                | Heif.Colr(Heif.OtherColour t) -> sprintf "colr %s" t
                | Heif.Pixi bits -> sprintf "pixi %s" (bits |> Array.map string |> String.concat ",")
                | Heif.AuxC urn -> sprintf "auxC %s" urn
                | Heif.Other t -> sprintf "%s" t
            printfn "      %s%s" text (if essential then " (essential)" else "")
    if h.Items.Length > shown then printfn "  ... %d more hidden items" (h.Items.Length - shown)
    for r in h.References do
        printfn "  iref %s: %d -> %s" r.Type r.From (r.To |> Array.truncate 8 |> Array.map string |> String.concat ",")

/// `heic-info <file>`: the container, the geometry, and the parameter sets and slice headers of
/// the primary image (or of its first tile).
let info (file: string) : int =
    let data = File.ReadAllBytes file
    printfn "== %s (%d bytes)" file data.Length
    match Codec.run (fun () -> Heic.analyze data) with
    | Error e ->
        printfn "error: %A" e
        1
    | Ok a ->
        printContainer data a.File
        printfn "primary: item %d, %s" a.PrimaryId (match a.Kind with Heic.Single _ -> "single image" | Heic.TiledGrid(g, t) -> sprintf "grid %dx%d tiles (%d columns x %d rows), output %dx%d" g.Columns g.Rows g.Columns g.Rows g.OutputWidth g.OutputHeight | Heic.OtherKind k -> "item type " + k)
        printfn "coded size %dx%d  transforms %A  display %dx%d  orientation %d  alpha %s%s" a.CodedWidth a.CodedHeight a.Transforms a.DisplayWidth a.DisplayHeight a.Orientation
            (match a.AlphaItem with Some i -> sprintf "item %d" i | None -> "none") (if a.AlphaPremultiplied then " (premultiplied)" else "")
        printfn "probe: %A" (ImageDecoder.Probe data)
        let ctx = DecodeContext()
        let first =
            match a.Kind with
            | Heic.Single id -> Some id
            | Heic.TiledGrid(_, tiles) -> List.tryHead tiles
            | Heic.OtherKind _ -> None
        match first with
        | None -> 0
        | Some id ->
            match Codec.run (fun () -> Heic.loadCodedImage ctx data a.File id) with
            | Error e ->
                printfn "coded image error: %A" e
                1
            | Ok c ->
                printCoded c
                match a.Kind with
                | Heic.TiledGrid(_, tiles) ->
                    // Check that the rest agree with the first tile, and summarise the slice headers of all tiles.
                    let mutable differs = 0
                    let all = ResizeArray<Heic.CodedImage>()
                    for t in tiles do
                        match Codec.run (fun () -> Heic.loadCodedImage ctx data a.File t) with
                        | Ok o ->
                            all.Add o
                            if o.Sps <> c.Sps || o.Pps <> c.Pps then differs <- differs + 1
                        | Error e -> printfn "    tile %d error: %A" t e
                    printfn "  all %d tiles: %d with parameter sets that differ from the first tile" tiles.Length differs
                    let slices = all |> Seq.collect (fun o -> o.Slices) |> Seq.toArray
                    let perTile = all |> Seq.map (fun o -> o.Slices.Length) |> Seq.toArray
                    if slices.Length > 0 then
                        printfn "  slices per tile %d..%d  NAL types %A  SliceQpY %d..%d  tiles with SAO luma/chroma %d/%d  deblocking disabled %d  non-default beta/tc %d  entry points %d"
                            (Array.min perTile) (Array.max perTile) (slices |> Array.map (fun s -> s.NalType) |> Array.distinct)
                            (slices |> Array.map (fun s -> s.SliceQpY) |> Array.min) (slices |> Array.map (fun s -> s.SliceQpY) |> Array.max)
                            (slices |> Array.filter (fun s -> s.SaoLuma) |> Array.length) (slices |> Array.filter (fun s -> s.SaoChroma) |> Array.length)
                            (slices |> Array.filter (fun s -> s.DeblockingFilterDisabled) |> Array.length)
                            (slices |> Array.filter (fun s -> s.BetaOffsetDiv2 <> 0 || s.TcOffsetDiv2 <> 0) |> Array.length)
                            (slices |> Array.sumBy (fun s -> s.EntryPointOffsets.Length))
                | _ -> ()
                0

/// One-line feature summary of the primary image (first tile) for tabulating.
let summary (file: string) : string =
    let data = File.ReadAllBytes file
    let name = Path.GetFileName file
    match Codec.run (fun () -> Heic.analyze data) with
    | Error e -> sprintf "%s: error %A" name e
    | Ok a ->
        let first =
            match a.Kind with
            | Heic.Single id -> Some id
            | Heic.TiledGrid(_, tiles) -> List.tryHead tiles
            | _ -> None
        match first |> Option.map (fun id -> Codec.run (fun () -> Heic.loadCodedImage (DecodeContext()) data a.File id)) with
        | Some(Ok c) ->
            let s, p = c.Sps, c.Pps
            let layout =
                match a.Kind with
                | Heic.TiledGrid(g, _) -> sprintf "grid %dx%d of %dx%d" g.Columns g.Rows s.CroppedWidth s.CroppedHeight
                | _ -> "single"
            let r = s.RangeExt
            sprintf "%s: %dx%d %s prof=%d lvl=%.1f %s %d/%d-bit ctb=%d tb=%d..%d scaling=%s tskip=%s sdh=%s cuqpd=%s tiles=%s wpp=%s slices/img=%d sao=%s dbk=%s pcm=%s strong=%s tqbypass=%s ext=[%s] orient=%d alpha=%s"
                name a.DisplayWidth a.DisplayHeight layout s.Ptl.ProfileIdc (float s.Ptl.LevelIdc / 30.0) (chromaName s.ChromaFormatIdc) s.BitDepthLuma s.BitDepthChroma
                s.CtbSize (1 <<< s.Log2MinTbSize) (1 <<< s.Log2MaxTbSize)
                (yn s.ScalingListEnabled) (yn p.TransformSkipEnabled) (yn p.SignDataHidingEnabled) (yn p.CuQpDeltaEnabled) (yn p.TilesEnabled) (yn p.EntropyCodingSyncEnabled)
                c.Slices.Length (yn s.SaoEnabled) (if p.DeblockingFilterDisabled then "off" else "on") (yn s.Pcm.IsSome) (yn s.StrongIntraSmoothingEnabled) (yn p.TransquantBypassEnabled)
                ([ if r.TransformSkipRotationEnabled then yield "ts_rot"
                   if r.TransformSkipContextEnabled then yield "ts_ctx"
                   if r.ImplicitRdpcmEnabled then yield "impl_rdpcm"
                   if r.ExplicitRdpcmEnabled then yield "expl_rdpcm"
                   if r.ExtendedPrecisionProcessing then yield "ext_prec"
                   if r.IntraSmoothingDisabled then yield "no_intra_smooth"
                   if r.PersistentRiceAdaptationEnabled then yield "rice_adapt"
                   if r.CabacBypassAlignmentEnabled then yield "bypass_align"
                   match p.RangeExt with
                   | Some e when e.CrossComponentPredictionEnabled -> yield "ccp"
                   | Some e when e.ChromaQpOffsetListEnabled -> yield "chroma_qp_list"
                   | _ -> () ] |> String.concat ",")
                a.Orientation (match a.AlphaItem with Some _ -> "yes" | None -> "no")
        | Some(Error e) -> sprintf "%s: coded image error %A" name e
        | None -> sprintf "%s: primary item is not an HEVC image" name

// ---------------------------------------------------------------------------------
// Unit tests.

let private failures = ref 0

let private check (name: string) (ok: bool) =
    if not ok then
        incr failures
        printfn "FAIL  %s" name

let private expectError (name: string) (accept: DecodeError -> bool) (r: Result<_, DecodeError>) =
    match r with
    | Ok _ -> check (name + " (should fail)") false
    | Error e -> check (sprintf "%s (got %A)" name e) (accept e)

let private isInvalidOrTruncated (e: DecodeError) =
    match e with
    | InvalidData _ | Truncated -> true
    | _ -> false

/// A bit writer for building syntax by hand.
type private BitWriter() =
    let bits = ResizeArray<int>()
    member _.Bit(b: int) = bits.Add b
    member this.Bits(n: int, v: int64) =
        for i in n - 1 .. -1 .. 0 do
            this.Bit(int ((v >>> i) &&& 1L))
    member this.Ue(v: int) =
        let x = int64 v + 1L
        let len = 64 - System.Numerics.BitOperations.LeadingZeroCount(uint64 x)
        this.Bits(len - 1, 0L)
        this.Bits(len, x)
    member this.Se(v: int) = this.Ue(if v > 0 then 2 * v - 1 else -2 * v)
    member this.Trailing() =
        this.Bit 1
        while bits.Count % 8 <> 0 do
            this.Bit 0
    member _.ToBytes() : byte[] =
        let n = (bits.Count + 7) / 8
        Array.init n (fun i ->
            let mutable v = 0
            for k in 0 .. 7 do
                v <- (v <<< 1) ||| (if i * 8 + k < bits.Count then bits.[i * 8 + k] else 0)
            byte v)

let private writePtl (w: BitWriter) =
    w.Bits(2, 0L); w.Bit 0; w.Bits(5, 1L)
    w.Bits(32, 0x60000000L)
    w.Bit 1; w.Bit 0; w.Bit 0; w.Bit 1
    w.Bits(44, 0L)
    w.Bits(8, 93L)

/// A minimal valid Main-profile SPS: 4:2:0 8-bit, 64x48, CTB 16, TB 4..16.
let private noExt (w: BitWriter) = w.Bit 0

let private buildSps (width: int) (height: int) (extra: BitWriter -> unit) =
    let w = BitWriter()
    w.Bits(4, 0L); w.Bits(3, 0L); w.Bit 1
    writePtl w
    w.Ue 0; w.Ue 1
    w.Ue width; w.Ue height
    w.Bit 0
    w.Ue 0; w.Ue 0; w.Ue 4
    w.Bit 1; w.Ue 1; w.Ue 0; w.Ue 0
    w.Ue 0; w.Ue 1        // min CB 8, CTB 16
    w.Ue 0; w.Ue 2        // TB 4..16
    w.Ue 1; w.Ue 1
    w.Bit 0               // scaling lists
    w.Bit 0; w.Bit 1; w.Bit 0   // amp, sao, pcm
    w.Ue 0                // short term rps
    w.Bit 0; w.Bit 0; w.Bit 1   // long term, tmvp, strong intra
    w.Bit 0               // vui
    extra w
    w.Trailing()
    w.ToBytes()

let private buildPps (extra: BitWriter -> unit) =
    let w = BitWriter()
    w.Ue 0; w.Ue 0
    w.Bit 0; w.Bit 0; w.Bits(3, 0L)
    w.Bit 1; w.Bit 0
    w.Ue 0; w.Ue 0; w.Se 0
    w.Bit 0; w.Bit 1; w.Bit 1; w.Ue 1   // constrained, transform skip, cu_qp_delta depth 1
    w.Se 0; w.Se 0
    w.Bit 0; w.Bit 0; w.Bit 0; w.Bit 0
    w.Bit 0; w.Bit 0      // tiles, wpp
    w.Bit 1               // loop filter across slices
    w.Bit 0               // deblocking control
    w.Bit 0; w.Bit 0
    w.Ue 0
    w.Bit 0
    extra w
    w.Trailing()
    w.ToBytes()

/// A box: size, type, content.
let private box (typ: string) (content: byte[]) =
    let n = content.Length + 8
    Array.concat [ [| byte (n >>> 24); byte (n >>> 16); byte (n >>> 8); byte n |]; Text.Encoding.ASCII.GetBytes typ; content ]

let private be16 (v: int) = [| byte (v >>> 8); byte v |]
let private be32 (v: int) = [| byte (v >>> 24); byte (v >>> 16); byte (v >>> 8); byte v |]
let private fullBox typ (version: int) (content: byte[]) = box typ (Array.append [| byte version; 0uy; 0uy; 0uy |] content)

/// A HEIF file with one hvc1 item (no real slice data) for container tests.
let private buildHeif (sps: byte[]) (pps: byte[]) (irot: int option) (extraProps: byte[] list) =
    let nal (t: int) (payload: byte[]) = Array.concat [ [| byte (t <<< 1); 1uy |]; payload ]
    let spsNal = nal 33 sps
    let ppsNal = nal 34 pps
    let hvcc =
        Array.concat
            [ [| 1uy; 1uy |]; be32 0x60000000; [| 0x90uy; 0uy; 0uy; 0uy; 0uy; 0uy |]; [| 93uy |]
              [| 0xF0uy; 0uy; 0xFCuy; 0xFDuy; 0xF8uy; 0xF8uy |]; be16 0; [| 0x0Fuy |]; [| 2uy |]
              [| 0xA1uy |]; be16 1; be16 spsNal.Length; spsNal
              [| 0xA2uy |]; be16 1; be16 ppsNal.Length; ppsNal ]
    let ispe = fullBox "ispe" 0 (Array.append (be32 0) (be32 0))
    let props = [ yield ispe; yield box "hvcC" hvcc; if irot.IsSome then yield box "irot" [| byte irot.Value |]; yield! extraProps ]
    let ipco = box "ipco" (Array.concat props)
    let assoc = [| for i in 1 .. props.Length -> byte (if i = 2 then 0x80 + i else i) |]
    let ipma = fullBox "ipma" 0 (Array.concat [ be32 1; be16 1; [| byte assoc.Length |]; assoc ])
    let sliceNal = nal 19 [| 0xACuy; 0xE0uy; 0x12uy; 0x34uy |]
    let itemData = Array.concat [ be32 sliceNal.Length; sliceNal ]
    let infe = fullBox "infe" 2 (Array.concat [ be16 1; be16 0; Text.Encoding.ASCII.GetBytes "hvc1"; [| 0uy |] ])
    let iinf = fullBox "iinf" 0 (Array.append (be16 1) infe)
    let hdlr = fullBox "hdlr" 0 (Array.concat [ be32 0; Text.Encoding.ASCII.GetBytes "pict"; Array.zeroCreate 12; [| 0uy |] ])
    let pitm = fullBox "pitm" 0 (be16 1)
    let ftyp = box "ftyp" (Array.concat [ Text.Encoding.ASCII.GetBytes "heic"; be32 0; Text.Encoding.ASCII.GetBytes "mif1"; Text.Encoding.ASCII.GetBytes "heic" ])
    let ilocFor (offset: int) =
        fullBox "iloc" 0 (Array.concat [ [| 0x44uy; 0uy |]; be16 1; be16 1; be16 0; be16 1; be32 offset; be32 itemData.Length ])
    let metaBody (offset: int) =
        fullBox "meta" 0 (Array.concat [ hdlr; pitm; iinf; ilocFor offset; box "iprp" (Array.append ipco ipma) ])
    let metaLen = (metaBody 0).Length
    let offset = ftyp.Length + metaLen + 8
    Array.concat [ ftyp; metaBody offset; box "mdat" itemData ]

/// Build the SPS/PPS and a file, fixing ispe to the SPS size.
let private goodFile (w: int) (h: int) (irot: int option) =
    let data = buildHeif (buildSps w h noExt) (buildPps noExt) irot []
    // Patch ispe (0 x 0 placeholder) to the real size.
    let mutable i = 0
    let mutable found = -1
    while found < 0 && i < data.Length - 4 do
        if data.[i] = byte 'i' && data.[i + 1] = byte 's' && data.[i + 2] = byte 'p' && data.[i + 3] = byte 'e' then found <- i
        i <- i + 1
    let p = found + 8
    let put (o: int) (v: int) =
        data.[o] <- byte (v >>> 24); data.[o + 1] <- byte (v >>> 16); data.[o + 2] <- byte (v >>> 8); data.[o + 3] <- byte v
    put p w
    put (p + 4) h
    data

let private unitTests () =
    // Bit reader and Exp-Golomb.
    let bw = BitWriter()
    for v in [ 0; 1; 2; 3; 7; 8; 255; 65535; 1000000 ] do bw.Ue v
    for v in [ 0; 1; -1; 2; -2; 100; -100 ] do bw.Se v
    bw.Bits(31, 0x5AAAAAAAL)
    bw.Trailing()
    let bytes = bw.ToBytes()
    let r = RbspReader(bytes)
    check "ue round trip" ([ 0; 1; 2; 3; 7; 8; 255; 65535; 1000000 ] |> List.forall (fun v -> r.ReadUe() = v))
    check "se round trip" ([ 0; 1; -1; 2; -2; 100; -100 ] |> List.forall (fun v -> r.ReadSe() = v))
    check "31-bit read" (r.ReadBits 31 = 0x5AAAAAAA)
    check "more_rbsp_data false at the trailing bits" (not (r.MoreRbspData()))
    expectError "ue with 31 leading zeros" isInvalidOrTruncated (Codec.run (fun () -> RbspReader(Array.zeroCreate 8).ReadUe()))
    expectError "read past the end" (fun e -> e = Truncated) (Codec.run (fun () -> RbspReader([| 0xFFuy |]).ReadBits 9))

    // Emulation prevention.
    let ctx = DecodeContext()
    let esc = [| 1uy; 0uy; 0uy; 3uy; 0uy; 0uy; 3uy; 3uy; 0uy; 0uy; 3uy |]
    let u = Nal.unescape ctx esc 0 esc.Length
    check "unescape data" (u.Data = [| 1uy; 0uy; 0uy; 0uy; 0uy; 3uy; 0uy; 0uy |])
    check "unescape positions" (u.Removed = [| 3; 6; 10 |])

    // NAL splitting.
    let lp = Array.concat [ be32 3; [| 0x40uy; 1uy; 9uy |]; be32 2; [| 0x42uy; 1uy |] ]
    check "length prefixed split" (Nal.splitLengthPrefixed lp 0 lp.Length 4 |> List.map (fun n -> n.Type) = [ 32; 33 ])
    expectError "NAL length beyond the data" isInvalidOrTruncated (Codec.run (fun () -> Nal.splitLengthPrefixed (be32 100) 0 4 4))
    expectError "zero temporal id plus 1" isInvalidOrTruncated (Codec.run (fun () -> Nal.splitLengthPrefixed (Array.append (be32 2) [| 0x40uy; 0uy |]) 0 6 4))
    let annexb = [| 0uy; 0uy; 0uy; 1uy; 0x40uy; 1uy; 7uy; 0uy; 0uy; 1uy; 0x42uy; 1uy; 5uy; 0uy |]
    check "Annex B split" (Nal.splitAnnexB annexb 0 annexb.Length |> List.map (fun n -> n.Type, n.End - n.Start) = [ 32, 3; 33, 3 ])

    // Parameter sets.
    let sps = Hevc.parseSps (buildSps 64 48 noExt)
    check "sps size" (sps.Width = 64 && sps.Height = 48 && sps.CtbSize = 16 && sps.Log2MaxTbSize = 4 && sps.Log2MinTbSize = 2)
    check "sps chroma and depth" (sps.ChromaFormatIdc = 1 && sps.BitDepthLuma = 8 && sps.Ptl.ProfileIdc = 1 && sps.Ptl.LevelIdc = 93)
    check "sps derived" (sps.PicWidthInCtbs = 4 && sps.PicHeightInCtbs = 3 && sps.SubWidthC = 2 && sps.SubHeightC = 2)
    expectError "sps size not a multiple of the minimum CB" isInvalidOrTruncated (Codec.run (fun () -> Hevc.parseSps (buildSps 63 48 noExt)))
    expectError "truncated sps" isInvalidOrTruncated (Codec.run (fun () -> Hevc.parseSps (Array.sub (buildSps 64 48 noExt) 0 10)))
    let withExt =
        buildSps 64 48 (fun w ->
            w.Bit 1; w.Bit 1; w.Bit 0; w.Bit 0; w.Bit 0; w.Bits(4, 0L)
            for b in [ 1; 1; 0; 0; 0; 1; 0; 1; 1 ] do w.Bit b)
    let e = (Hevc.parseSps withExt).RangeExt
    check "sps range extension flags" (e.TransformSkipRotationEnabled && e.TransformSkipContextEnabled && e.IntraSmoothingDisabled && e.PersistentRiceAdaptationEnabled && e.CabacBypassAlignmentEnabled && not e.ImplicitRdpcmEnabled)
    let pps = Hevc.parsePps (buildPps noExt)
    check "pps fields" (pps.TransformSkipEnabled && pps.CuQpDeltaEnabled && pps.DiffCuQpDeltaDepth = 1 && pps.SignDataHidingEnabled && pps.InitQp = 26 && not pps.TilesEnabled)
    check "default scaling list intra 8x8 last entry" (Hevc.defaultScalingList.Lists.[1].[0].[63] = 115uy && Hevc.defaultScalingList.Lists.[1].[3].[63] = 91uy)
    let t1, t2 = Hevc.tileBoundaries sps { pps with TilesEnabled = true; NumTileColumns = 2; NumTileRows = 1; UniformSpacing = true }
    check "uniform tile boundaries" (t1 = [| 0; 2; 4 |] && t2 = [| 0; 3 |])

    // Container.
    let good = goodFile 64 48 None
    let a = Heic.analyze good
    check "heif single image" (a.CodedWidth = 64 && a.CodedHeight = 48 && a.DisplayWidth = 64 && a.Orientation = 1 && a.AlphaItem.IsNone)
    check "heif detect" (ImageDecoder.DetectFormat good = ImageFormat.Heic)
    let rotated = goodFile 64 48 (Some 1)
    (match ImageDecoder.Probe rotated with
     | Ok i -> check "irot 90 swaps the display size and gives orientation 8" (i.Width = 48 && i.Height = 64 && i.Orientation = 8 && i.Format = ImageFormat.Heic)
     | Error e -> check (sprintf "probe rotated: %A" e) false)
    // The synthetic file's slice data is not real HEVC: decoding gives a partial picture or a clean error.
    (match ImageDecoder.Decode good with
     | Ok img -> check "decode of the synthetic file is partial" img.IsPartial
     | Error(InternalError m) -> check (sprintf "internal error decoding the synthetic file: %s" m) false
     | Error _ -> ())
    // Every truncation and every single-byte damage must be an error or a clean result, never an exception.
    let mutable internalErrors = 0
    for n in 0 .. good.Length - 1 do
        match ImageDecoder.Probe(Array.sub good 0 n) with
        | Error(InternalError m) -> internalErrors <- internalErrors + 1; printfn "internal error at truncation %d: %s" n m
        | _ -> ()
    for i in 0 .. good.Length - 1 do
        for v in [ 0uy; 0xFFuy; 0x80uy ] do
            let d = Array.copy good
            d.[i] <- v
            match ImageDecoder.Decode d with
            | Error(InternalError m) -> internalErrors <- internalErrors + 1; printfn "internal error with byte %d = %d: %s" i v m
            | _ -> ()
    check "no internal errors on damaged files" (internalErrors = 0)
    // Specific container damage.
    let patch (d: byte[]) (find: string) (offset: int) (value: byte) =
        let pat = Text.Encoding.ASCII.GetBytes find
        let mutable i = 0
        let mutable found = -1
        while found < 0 && i <= d.Length - pat.Length do
            if Array.sub d i pat.Length = pat then found <- i
            i <- i + 1
        let c = Array.copy d
        c.[found + offset] <- value
        c
    expectError "box size smaller than its header" isInvalidOrTruncated (Codec.run (fun () -> Heif.parse (patch good "meta" -1 3uy)))
    expectError "ispe contradicting the SPS" isInvalidOrTruncated (Codec.run (fun () -> Heic.analyze (patch good "ispe" 11 99uy)))
    expectError "primary item that does not exist" isInvalidOrTruncated (Codec.run (fun () -> Heic.analyze (patch good "pitm" 9 9uy)))
    expectError "iloc extent outside the file" isInvalidOrTruncated (Codec.run (fun () -> Heic.decode (patch good "iloc" 22 0x7Fuy) (DecodeContext())))
    check "AVIF brand stays AVIF"
        (ImageDecoder.DetectFormat(box "ftyp" (Array.concat [ Text.Encoding.ASCII.GetBytes "avif"; be32 0; Text.Encoding.ASCII.GetBytes "mif1" ])) = ImageFormat.Avif)

/// Probe against libheif: the sizes and alpha it reports for every corpus HEIC (tests/.cache/refout/<rel>.info,
/// written by tools/conformance.sh from refheic).
let private corpusProbe (repo: string) =
    let corpus = Path.Combine(repo, "tests", "corpus")
    let cache = Path.Combine(repo, "tests", ".cache", "refout")
    let files =
        if Directory.Exists corpus then
            Directory.EnumerateFiles(corpus, "*", SearchOption.AllDirectories)
            |> Seq.filter (fun p -> let e = Path.GetExtension(p).ToLowerInvariant() in e = ".heic" || e = ".heif" || e = ".hif")
            |> Seq.sort |> Seq.toArray
        else [||]
    let mutable compared = 0
    for f in files do
        let rel = Path.GetRelativePath(corpus, f).Replace('\\', '/')
        let data = File.ReadAllBytes f
        let probe = ImageDecoder.Probe data
        let infoPath = Path.Combine(cache, rel + ".info")
        let errPath = Path.Combine(cache, rel + ".err")
        match probe with
        | Error(InternalError m) -> check (sprintf "%s: internal error %s" rel m) false
        | _ ->
        if File.Exists infoPath then
            let t = (File.ReadAllText infoPath).Trim().Split(' ')
            let w, h, alpha = int t.[0], int t.[1], t.[2] = "1"
            match probe with
            | Ok i ->
                compared <- compared + 1
                check (sprintf "%s: probe %dx%d alpha=%b, libheif %dx%d alpha=%b" rel i.Width i.Height i.HasAlpha w h alpha)
                    (i.Width = w && i.Height = h && i.HasAlpha = alpha)
            | Error(UnsupportedFeature _ as e) when File.Exists errPath ->
                // A primary item in another codec (AVC, ...): libheif knows its size, but neither of us decodes it.
                printfn "INFO  %s: %A (libheif reports %dx%d but cannot decode it)" rel e w h
            | Error e -> check (sprintf "%s: probe failed (%A), libheif reports %dx%d" rel e w h) false
        elif File.Exists errPath then
            match probe with
            | Ok _ -> printfn "INFO  %s: probe succeeds where libheif fails (%s)" rel ((File.ReadAllText errPath).Trim())
            | Error _ -> ()
        else printfn "INFO  %s: no libheif reference (run tools/conformance.sh --refs-only)" rel
    printfn "heic-test: %d corpus files, %d compared with libheif" files.Length compared

/// Decoder behaviour on real files: truncation, options, alpha, orientation.
let private behaviour (repo: string) =
    let dir = Path.Combine(repo, "tests", "corpus", "heic")
    let load n = File.ReadAllBytes(Path.Combine(dir, n))
    if Directory.Exists dir then
        // A truncated file gives a partial picture (decoded CTBs, the rest transparent) or a clean error, never an exception.
        let full = load "gen-420-8bit-640x480.heic"
        for pct in [ 95; 80; 50; 20 ] do
            let cut = Array.sub full 0 (full.Length * pct / 100)
            match ImageDecoder.Decode cut with
            | Ok img ->
                check (sprintf "truncated at %d%%: partial" pct) img.IsPartial
                let px = img.Frames.[0].Bitmap.Pixels
                check (sprintf "truncated at %d%%: decoded part is opaque, the rest transparent" pct)
                    (px.[0] >>> 24 = 255u && px.[px.Length - 1] >>> 24 = 0u)
            | Error(InternalError m) -> check (sprintf "truncated at %d%%: internal error %s" pct m) false
            | Error _ -> ()
        // Rotation is applied unless ApplyOrientation is false; the size follows.
        let rot = load "gen-irot90.heic"
        (match ImageDecoder.Decode(rot, DecodeOptions.Default), ImageDecoder.Decode(rot, { DecodeOptions.Default with ApplyOrientation = false }) with
         | Ok a, Ok b ->
            let ba, bb = a.Frames.[0].Bitmap, b.Frames.[0].Bitmap
            check "irot applied: display size" (ba.Width = bb.Height && ba.Height = bb.Width)
            check "irot applied: the same pixels turned" (ba.Pixels.[0] = bb.Pixels.[(bb.Height - 1) * bb.Width] || ba.Pixels.[0] = bb.Pixels.[bb.Width - 1])
         | _ -> check "decode of gen-irot90" false)
        // Alpha comes from the auxiliary item, premultiplied by default.
        let alpha = load "gen-420-8bit-alpha-64x48.heic"
        (match ImageDecoder.Decode(alpha, { DecodeOptions.Default with Premultiply = false }), ImageDecoder.Decode(alpha, DecodeOptions.Default) with
         | Ok s, Ok p ->
            let sp, pp = s.Frames.[0].Bitmap.Pixels, p.Frames.[0].Bitmap.Pixels
            check "alpha: some pixels are not opaque" (sp |> Array.exists (fun v -> v >>> 24 < 255u))
            check "alpha: premultiplied output matches straight output" (Array.forall2 (fun (a: uint32) (b: uint32) -> Codecs.PixelBuffer.premultiplyPixel a = b) sp pp)
         | _ -> check "decode of the alpha file" false)
        // Downscaling bound.
        (match ImageDecoder.Decode(full, { DecodeOptions.Default with MaxWidth = 320; MaxHeight = 320 }) with
         | Ok img -> check "MaxWidth/MaxHeight bound the size" (img.Frames.[0].Bitmap.Width <= 320 && img.Frames.[0].Bitmap.Height <= 320)
         | Error e -> check (sprintf "downscaled decode: %A" e) false)
        // The allocation budget is honoured (also by the tile workers of a grid).
        let grid = load "gen-grid-3x2-180x90.heic"
        (match ImageDecoder.Decode(grid, { DecodeOptions.Default with Limits = { DecodeLimits.Default with MaxAllocationBytes = 100_000L } }) with
         | Error(LimitExceeded _) -> ()
         | r -> check (sprintf "allocation limit on a grid: %A" (r |> Result.map (fun i -> i.IsPartial))) false)
        // The thread count does not change the result.
        let one =
            Heic.maxThreads <- 1
            let r = ImageDecoder.Decode(grid)
            Heic.maxThreads <- 4
            let r4 = ImageDecoder.Decode(grid)
            match r, r4 with
            | Ok a, Ok b -> a.Frames.[0].Bitmap.Pixels = b.Frames.[0].Bitmap.Pixels
            | _ -> false
        check "grid decode identical on 1 and 4 threads" one
        // 4:2:2 turned by a quarter used to throw IndexOutOfRange in the colour conversion (chroma then subsampled
        // vertically only); it decodes, to the size of the turned picture (pixels: the conformance gate vs libheif).
        for name, w, h in [ "gen-422-irot90.heic", 40, 72; "gen-422-irot270-imir1.heic", 40, 72
                            "gen-422-grid-irot90.heic", 90, 120; "gen-422-grid-irot270-imir1.heic", 90, 120
                            "gen-422-grid-imir0.heic", 120, 90 ] do
            for opts in [ DecodeOptions.Default; { DecodeOptions.Default with MaxWidth = 50; MaxHeight = 50 } ] do
                match ImageDecoder.Decode(load name, opts) with
                | Ok img ->
                    let b = img.Frames.[0].Bitmap
                    check (sprintf "%s decodes (max %d)" name opts.MaxWidth) (b.Width <= w && b.Height <= h && (opts.MaxWidth > 0 || (b.Width = w && b.Height = h)))
                | Error e -> check (sprintf "%s: %A" name e) false
        // No exception leaves the entry points, whatever the arguments.
        check "Decode with null options is an error, not an exception" (match ImageDecoder.Decode(load "gen-irot90.heic", Unchecked.defaultof<DecodeOptions>) with Error _ -> true | Ok _ -> false)
        check "Rendition.make with null data is an error" (match Rendition.make null RenditionOptions.Default with Error _ -> true | Ok _ -> false)

let test (repo: string) : int =
    unitTests ()
    corpusProbe repo
    behaviour repo
    if failures.Value = 0 then
        printfn "heic-test: ok"
        0
    else
        printfn "heic-test: %d failure(s)" failures.Value
        1

/// Decode every corpus HEIC (or those matching `filter`, or one file) to native planes and compare them bit for bit
/// with what libheif's HEVC decoder (libde265) produced (`refheic planes`).
let planesTest (repo: string) (filter: string option) (explicitFile: string option) : int =
    let corpus = Path.Combine(repo, "tests", "corpus")
    let refheic = Path.Combine(repo, "tests", ".cache", "ref", "heic", "refheic")
    let scratch = Path.Combine(Path.GetTempPath(), "rbt-heic-planes-" + string (Diagnostics.Process.GetCurrentProcess().Id))
    Directory.CreateDirectory scratch |> ignore
    let files =
        match explicitFile with
        | Some f -> [| f |]
        | None ->
            Directory.EnumerateFiles(Path.Combine(corpus, "heic"), "*.heic")
            |> Seq.filter (fun p -> match filter with Some f -> p.Contains f | None -> true)
            |> Seq.sort |> Seq.toArray
    let mutable exact = 0
    let mutable bad = 0
    let mutable skipped = 0
    for f in files do
        let name = Path.GetFileName f
        let outp = Path.Combine(scratch, name + ".plns")
        let psi = Diagnostics.ProcessStartInfo(refheic, sprintf "planes \"%s\" \"%s\"" f outp)
        psi.RedirectStandardError <- true
        psi.RedirectStandardOutput <- true
        use p = Diagnostics.Process.Start psi
        let err = p.StandardError.ReadToEnd()
        p.WaitForExit()
        if p.ExitCode <> 0 || not (File.Exists outp) then
            skipped <- skipped + 1
            printfn "SKIP  %s: libheif cannot decode (%s)" name (err.Trim())
        else
            let d = File.ReadAllBytes outp
            File.Delete outp
            let u32 o = int (BitConverter.ToUInt32(d, o))
            let rw, rh, rchroma, rbd = u32 4, u32 8, u32 12, u32 16
            let bytes = File.ReadAllBytes f
            let sw = Diagnostics.Stopwatch.StartNew()
            let r = Codec.run (fun () -> let ctx = DecodeContext() in Heic.decodePlanes ctx bytes (Heic.analyze bytes))
            let ms = sw.Elapsed.TotalMilliseconds
            match r with
            | Error e ->
                bad <- bad + 1
                printfn "FAIL  %s: decode error %A" name e
            | Ok pl ->
                let problems = ResizeArray<string>()
                if pl.Width <> rw || pl.Height <> rh then problems.Add(sprintf "size %dx%d, libheif %dx%d" pl.Width pl.Height rw rh)
                if pl.ChromaFormat <> rchroma then problems.Add(sprintf "chroma %d, libheif %d" pl.ChromaFormat rchroma)
                if pl.BitDepthY <> rbd then problems.Add(sprintf "bit depth %d, libheif %d" pl.BitDepthY rbd)
                if problems.Count = 0 then
                    let mutable off = 20
                    let planes = [ "Y", pl.Y; "Cb", pl.Cb; "Cr", pl.Cr ]
                    for (pn, arr) in planes |> List.take (if rchroma = 0 then 1 else 3) do
                        let w, h = u32 off, u32 (off + 4)
                        off <- off + 8
                        if w * h <> arr.Length then problems.Add(sprintf "%s plane %dx%d, ours %d samples" pn w h arr.Length)
                        else
                            let mutable diff = 0
                            let mutable first = -1
                            let mutable maxd = 0
                            for i in 0 .. arr.Length - 1 do
                                let v = int (BitConverter.ToUInt16(d, off + 2 * i))
                                if v <> int arr.[i] then
                                    diff <- diff + 1
                                    maxd <- max maxd (abs (v - int arr.[i]))
                                    if first < 0 then first <- i
                            if diff > 0 then
                                problems.Add(sprintf "%s: %d of %d samples differ (max %d), first at (%d,%d): ours %d, libheif %d" pn diff arr.Length maxd (first % w) (first / w) arr.[first] (BitConverter.ToUInt16(d, off + 2 * first)))
                        off <- off + 2 * w * h
                if problems.Count = 0 then
                    exact <- exact + 1
                    printfn "EXACT %s %dx%d chroma=%d %d-bit %.1f ms%s" name pl.Width pl.Height pl.ChromaFormat pl.BitDepthY ms (if pl.Partial then " (partial)" else "")
                else
                    bad <- bad + 1
                    printfn "FAIL  %s: %s" name (String.Join("; ", problems))
    (try Directory.Delete(scratch, true) with _ -> ())
    printfn "heic-planes: %d exact, %d different, %d not decodable by libheif" exact bad skipped
    if bad = 0 then 0 else 1

/// Decode one HEIC file with this library (transformations applied) and compare the RGBA with libheif's (`refheic decode`),
/// then time the decode.
let rgbTest (repo: string) (file: string) : int =
    let refheic = Path.Combine(repo, "tests", ".cache", "ref", "heic", "refheic")
    let outp = Path.Combine(Path.GetTempPath(), "rbt-heic-rgb-" + string (Diagnostics.Process.GetCurrentProcess().Id) + ".rimg")
    let psi = Diagnostics.ProcessStartInfo(refheic, sprintf "decode \"%s\" \"%s\"" file outp)
    psi.RedirectStandardError <- true
    use p = Diagnostics.Process.Start psi
    let err = p.StandardError.ReadToEnd()
    p.WaitForExit()
    if p.ExitCode <> 0 then
        printfn "libheif cannot decode %s: %s" file (err.Trim())
        2
    else
        let refImg = Rimg.read outp
        File.Delete outp
        let bytes = File.ReadAllBytes file
        match ImageDecoder.Decode(bytes, { DecodeOptions.Default with Premultiply = false }) with
        | Error e ->
            printfn "FAIL %s: %A" file e
            1
        | Ok img ->
            let b = img.Frames.[0].Bitmap
            let rp = snd refImg.Frames.Head
            if b.Width <> refImg.Width || b.Height <> refImg.Height then
                printfn "FAIL size %dx%d, libheif %dx%d" b.Width b.Height refImg.Width refImg.Height
                1
            else
                let mutable bad = 0
                let mutable maxd = 0
                for i in 0 .. rp.Length - 1 do
                    if rp.[i] <> b.Pixels.[i] then
                        bad <- bad + 1
                        for s in [ 0; 8; 16; 24 ] do
                            maxd <- max maxd (abs (int ((rp.[i] >>> s) &&& 0xFFu) - int ((b.Pixels.[i] >>> s) &&& 0xFFu)))
                // time
                let times = ResizeArray<float>()
                for _ in 1 .. 7 do
                    let sw = Diagnostics.Stopwatch.StartNew()
                    ImageDecoder.Decode(bytes, DecodeOptions.Default) |> ignore
                    times.Add sw.Elapsed.TotalMilliseconds
                times.Sort()
                printfn "%s %dx%d: %d of %d pixels differ from libheif (max channel difference %d); decode %.0f ms (best %.0f, first %.0f)"
                    (Path.GetFileName file) b.Width b.Height bad rp.Length maxd times.[times.Count / 2] times.[0] 0.0
                if bad = 0 then 0 else 1

/// Where the time of a HEIC decode goes (single thread, after warm-up).
let profile (file: string) : int =
    Heic.maxThreads <- 1
    let bytes = File.ReadAllBytes file
    let run () =
        let ctx = DecodeContext()
        let sw = Diagnostics.Stopwatch.StartNew()
        let a = Heic.analyze bytes
        let pl = Heic.decodePlanes ctx bytes a
        let tPlanes = sw.Elapsed.TotalMilliseconds
        let px = HeicPixels.toArgb ctx pl { HeicPixels.defaultColour with FullRange = true }
        let tColour = sw.Elapsed.TotalMilliseconds - tPlanes
        ignore px
        tPlanes, tColour
    for _ in 1 .. 3 do run () |> ignore
    HevcSlice.Profile.Enabled <- true
    HevcSlice.Profile.Slice <- 0L
    HevcSlice.Profile.Deblock <- 0L
    HevcSlice.Profile.Sao <- 0L
    HevcSlice.Profile.Parse <- 0L
    HevcSlice.Profile.Transform <- 0L
    HevcSlice.Profile.Predict <- 0L
    let n = 5
    let mutable p = 0.0
    let mutable c = 0.0
    for _ in 1 .. n do
        let a, b = run ()
        p <- p + a
        c <- c + b
    let ms (t: int64) = float t * 1000.0 / float Diagnostics.Stopwatch.Frequency / float n
    printfn "%s: planes %.1f ms (slice data %.1f, deblock %.1f, sao %.1f, other %.1f), colour conversion %.1f ms"
        (Path.GetFileName file) (p / float n) (ms HevcSlice.Profile.Slice) (ms HevcSlice.Profile.Deblock) (ms HevcSlice.Profile.Sao)
        (p / float n - ms HevcSlice.Profile.Slice - ms HevcSlice.Profile.Deblock - ms HevcSlice.Profile.Sao) (c / float n)
    printfn "    inside slice data: coefficient parsing %.1f ms, inverse transform %.1f ms, intra prediction %.1f ms"
        (ms HevcSlice.Profile.Parse) (ms HevcSlice.Profile.Transform) (ms HevcSlice.Profile.Predict)
    0
