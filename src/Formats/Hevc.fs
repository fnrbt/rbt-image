/// HEVC (H.265) parameter sets and slice segment headers, the syntax that precedes the entropy
/// coded slice data: hvcC, VPS, SPS, PPS and the header of an I slice segment.
///
/// This is the shared groundwork of the HEIC decoder: the types carry every field a decoder
/// needs (not only the ones the parser itself uses) and are derived from the syntax tables of
/// ITU-T H.265 (v4 and later, with the range and screen content extensions). Fields keep the
/// spec's names without underscores. Failures are DecodeFailure (InvalidData, Truncated,
/// UnsupportedFeature), never other exceptions.
module Rbt.Image.Formats.Hevc

open Rbt.Image
open Rbt.Image.Codecs

// ---------------------------------------------------------------------------------
// Types.

/// profile_tier_level() of the general layer. Sub-layer values are skipped.
type ProfileTierLevel =
    { ProfileSpace: int
      HighTier: bool
      /// 1 Main, 2 Main 10, 3 Main Still Picture, 4 Range extensions, 5 High throughput, 9 SCC ...
      ProfileIdc: int
      /// Bit j set: the stream conforms to profile j.
      CompatibilityFlags: uint32
      ProgressiveSource: bool
      InterlacedSource: bool
      NonPackedConstraint: bool
      FrameOnlyConstraint: bool
      /// The 43 profile-specific constraint bits and the following bit (44 bits, first bit highest).
      ConstraintFlags: int64
      /// general_level_idc: 30 times the level number (93 = level 3.1).
      LevelIdc: int }

type SubLayerOrdering =
    { MaxDecPicBufferingMinus1: int
      MaxNumReorder: int
      MaxLatencyIncreasePlus1: int }

/// Default chroma/luma sample aspect and video signalling of the VUI. Fields absent in the stream are 0
/// (colour description: 2 = unspecified, as the spec infers).
type Vui =
    { AspectRatioIdc: int
      SarWidth: int
      SarHeight: int
      VideoFormat: int
      VideoFullRange: bool
      ColourPrimaries: int
      TransferCharacteristics: int
      MatrixCoefficients: int
      ChromaSampleLocTopField: int
      ChromaSampleLocBottomField: int
      FieldSeq: bool
      /// default display window offsets in chroma units (left, right, top, bottom)
      DefaultDisplayWindow: (int * int * int * int) option
      TimingInfo: (uint32 * uint32) option
      HrdPresent: bool
      /// bitstream_restriction: tiles_fixed_structure_flag, min_spatial_segmentation_idc.
      TilesFixedStructure: bool
      MinSpatialSegmentationIdc: int }

/// Scaling lists with every entry resolved (predicted from another list or from the default).
/// Lists.[sizeId].[matrixId] has 16 (sizeId 0) or 64 coefficients in up-right diagonal scan
/// order of the 4x4 / 8x8 base matrix; sizeId 2 and 3 matrices are upsampled to 16x16 / 32x32
/// by replicating each entry 2x2 / 4x4, with the DC entry replaced by Dc.
/// matrixId = 3 * (inter ? 1 : 0) + colour component (Y, Cb, Cr). For sizeId 3 all six are
/// present; 1, 2, 4 and 5 (chroma 32x32, used when ChromaArrayType is 3) copy the 16x16 matrix.
type ScalingList =
    { Lists: byte[][][]
      Dc: int[][] }

type ShortTermRps =
    { NumNegative: int
      NumPositive: int
      /// Negative then positive POC deltas relative to the current picture, with the used flags.
      DeltaPocS0: int[]
      UsedS0: bool[]
      DeltaPocS1: int[]
      UsedS1: bool[] }
    member r.NumDeltaPocs = r.NumNegative + r.NumPositive

type PcmParams =
    { BitDepthLuma: int
      BitDepthChroma: int
      Log2MinCbSize: int
      Log2MaxCbSize: int
      LoopFilterDisabled: bool }

type SpsRangeExtension =
    { TransformSkipRotationEnabled: bool
      TransformSkipContextEnabled: bool
      ImplicitRdpcmEnabled: bool
      ExplicitRdpcmEnabled: bool
      ExtendedPrecisionProcessing: bool
      IntraSmoothingDisabled: bool
      HighPrecisionOffsetsEnabled: bool
      PersistentRiceAdaptationEnabled: bool
      CabacBypassAlignmentEnabled: bool }

type SpsSccExtension =
    { CurrPicRefEnabled: bool
      PaletteModeEnabled: bool
      PaletteMaxSize: int
      DeltaPaletteMaxPredictorSize: int
      /// Number of sps_palette_predictor_initializer entries per component (0 when absent).
      NumPalettePredictorInitializers: int
      MotionVectorResolutionControlIdc: int
      IntraBoundaryFilteringDisabled: bool }

type Vps =
    { Id: int
      BaseLayerInternal: bool
      BaseLayerAvailable: bool
      MaxLayersMinus1: int
      MaxSubLayers: int
      TemporalIdNesting: bool
      Ptl: ProfileTierLevel
      SubLayerOrdering: SubLayerOrdering[]
      MaxLayerId: int
      NumLayerSets: int
      TimingInfo: (uint32 * uint32) option }

type Sps =
    { Id: int
      VpsId: int
      MaxSubLayers: int
      TemporalIdNesting: bool
      Ptl: ProfileTierLevel
      ChromaFormatIdc: int
      SeparateColourPlane: bool
      /// 0 for monochrome and for separate colour planes, else ChromaFormatIdc.
      ChromaArrayType: int
      /// pic_width_in_luma_samples / pic_height_in_luma_samples (before the conformance window).
      Width: int
      Height: int
      /// Conformance window offsets in chroma sample units (left, right, top, bottom).
      ConfWindow: int * int * int * int
      BitDepthLuma: int
      BitDepthChroma: int
      Log2MaxPocLsb: int
      SubLayerOrdering: SubLayerOrdering[]
      Log2MinCbSize: int
      Log2CtbSize: int
      Log2MinTbSize: int
      Log2MaxTbSize: int
      MaxTransformHierarchyDepthInter: int
      MaxTransformHierarchyDepthIntra: int
      ScalingListEnabled: bool
      /// The lists in force when scaling_list_enabled (default lists when none are sent). None otherwise.
      ScalingList: ScalingList option
      AmpEnabled: bool
      SaoEnabled: bool
      Pcm: PcmParams option
      ShortTermRps: ShortTermRps[]
      LongTermRefPicsPresent: bool
      LtRefPicPocLsbSps: int[]
      UsedByCurrPicLtSps: bool[]
      TemporalMvpEnabled: bool
      StrongIntraSmoothingEnabled: bool
      Vui: Vui option
      RangeExt: SpsRangeExtension
      SccExt: SpsSccExtension option }
    member s.SubWidthC = if s.ChromaFormatIdc = 1 || s.ChromaFormatIdc = 2 then 2 else 1
    member s.SubHeightC = if s.ChromaFormatIdc = 1 then 2 else 1
    member s.CtbSize = 1 <<< s.Log2CtbSize
    member s.PicWidthInCtbs = (s.Width + s.CtbSize - 1) >>> s.Log2CtbSize
    member s.PicHeightInCtbs = (s.Height + s.CtbSize - 1) >>> s.Log2CtbSize
    /// Conformance window in luma samples (left, right, top, bottom).
    member s.CropLuma =
        let l, r, t, b = s.ConfWindow
        l * s.SubWidthC, r * s.SubWidthC, t * s.SubHeightC, b * s.SubHeightC
    /// Output size after the conformance window.
    member s.CroppedWidth =
        let l, r, _, _ = s.CropLuma
        s.Width - l - r
    member s.CroppedHeight =
        let _, _, t, b = s.CropLuma
        s.Height - t - b

type PpsRangeExtension =
    { Log2MaxTransformSkipSize: int
      CrossComponentPredictionEnabled: bool
      ChromaQpOffsetListEnabled: bool
      DiffCuChromaQpOffsetDepth: int
      CbQpOffsetList: int[]
      CrQpOffsetList: int[]
      Log2SaoOffsetScaleLuma: int
      Log2SaoOffsetScaleChroma: int }

type PpsSccExtension =
    { CurrPicRefEnabled: bool
      ResidualAdaptiveColourTransformEnabled: bool
      SliceActQpOffsetsPresent: bool
      ActYQpOffset: int
      ActCbQpOffset: int
      ActCrQpOffset: int
      PalettePredictorInitializersPresent: bool
      NumPalettePredictorInitializers: int }

type Pps =
    { Id: int
      SpsId: int
      DependentSliceSegmentsEnabled: bool
      OutputFlagPresent: bool
      NumExtraSliceHeaderBits: int
      SignDataHidingEnabled: bool
      CabacInitPresent: bool
      NumRefIdxL0DefaultActive: int
      NumRefIdxL1DefaultActive: int
      InitQp: int
      ConstrainedIntraPred: bool
      TransformSkipEnabled: bool
      CuQpDeltaEnabled: bool
      DiffCuQpDeltaDepth: int
      CbQpOffset: int
      CrQpOffset: int
      SliceChromaQpOffsetsPresent: bool
      WeightedPred: bool
      WeightedBipred: bool
      TransquantBypassEnabled: bool
      TilesEnabled: bool
      EntropyCodingSyncEnabled: bool
      NumTileColumns: int
      NumTileRows: int
      UniformSpacing: bool
      /// Explicit tile column widths / row heights in CTBs, all but the last (empty when uniform).
      ColumnWidths: int[]
      RowHeights: int[]
      LoopFilterAcrossTilesEnabled: bool
      LoopFilterAcrossSlicesEnabled: bool
      DeblockingFilterControlPresent: bool
      DeblockingFilterOverrideEnabled: bool
      DeblockingFilterDisabled: bool
      BetaOffsetDiv2: int
      TcOffsetDiv2: int
      /// Present when pps_scaling_list_data_present_flag; overrides the SPS lists.
      ScalingList: ScalingList option
      ListsModificationPresent: bool
      Log2ParMrgLevel: int
      SliceSegmentHeaderExtensionPresent: bool
      RangeExt: PpsRangeExtension option
      SccExt: PpsSccExtension option }

/// hvcC: HEVCDecoderConfigurationRecord. The NAL units are ranges of the source bytes.
type HvcConfig =
    { ConfigurationVersion: int
      Ptl: ProfileTierLevel
      MinSpatialSegmentationIdc: int
      ParallelismType: int
      ChromaFormatIdc: int
      BitDepthLuma: int
      BitDepthChroma: int
      AvgFrameRate: int
      ConstantFrameRate: int
      NumTemporalLayers: int
      TemporalIdNested: bool
      /// Size in bytes of the NAL length prefix in item data (1, 2 or 4).
      LengthSize: int
      /// (NAL unit type, array_completeness, the NAL units)
      Arrays: (int * bool * NalUnit list) list }

type SliceType =
    | B = 0
    | P = 1
    | I = 2

type SliceHeader =
    { NalType: int
      FirstSliceSegmentInPic: bool
      NoOutputOfPriorPics: bool
      PpsId: int
      DependentSliceSegment: bool
      /// slice_segment_address (0 for the first segment).
      SegmentAddress: int
      SliceType: SliceType
      PicOutputFlag: bool
      ColourPlaneId: int
      PocLsb: int
      /// The RPS in force (None for IDR pictures).
      ShortTermRps: ShortTermRps option
      ShortTermRpsFromSps: bool
      NumLongTermPics: int
      TemporalMvpEnabled: bool
      SaoLuma: bool
      SaoChroma: bool
      /// SliceQpY = 26 + init_qp_minus26 + slice_qp_delta.
      SliceQpY: int
      SliceCbQpOffset: int
      SliceCrQpOffset: int
      SliceActYQpOffset: int
      SliceActCbQpOffset: int
      SliceActCrQpOffset: int
      CuChromaQpOffsetEnabled: bool
      /// Effective deblocking parameters (the PPS values unless the slice overrides them).
      DeblockingFilterDisabled: bool
      BetaOffsetDiv2: int
      TcOffsetDiv2: int
      LoopFilterAcrossSlicesEnabled: bool
      /// entry_point_offset_minus1 + 1 for each entry point: sizes in bytes of the substreams
      /// of the slice segment data, counting emulation prevention bytes.
      EntryPointOffsets: int[]
      /// Offset in the RBSP (the array given to the parser) of the first byte of slice_segment_data().
      DataStart: int }

// ---------------------------------------------------------------------------------
// Helpers.

let private ceilLog2 (n: int) =
    let mutable bits = 0
    while (1L <<< bits) < int64 n do
        bits <- bits + 1
    bits

// ---------------------------------------------------------------------------------
// profile_tier_level and hrd_parameters.

let private readPtl (r: RbspReader) (profilePresent: bool) (maxSubLayersMinus1: int) : ProfileTierLevel =
    let mutable space = 0
    let mutable tier = false
    let mutable idc = 0
    let mutable compat = 0u
    let mutable progressive = false
    let mutable interlaced = false
    let mutable nonPacked = false
    let mutable frameOnly = false
    let mutable constraints = 0L
    if profilePresent then
        space <- r.ReadBits 2
        tier <- r.ReadFlag()
        idc <- r.ReadBits 5
        compat <- r.ReadUInt32()
        progressive <- r.ReadFlag()
        interlaced <- r.ReadFlag()
        nonPacked <- r.ReadFlag()
        frameOnly <- r.ReadFlag()
        constraints <- r.ReadBits64 44
    let level = r.ReadBits 8
    let profilePresentFlags = Array.zeroCreate<bool> maxSubLayersMinus1
    let levelPresentFlags = Array.zeroCreate<bool> maxSubLayersMinus1
    for i in 0 .. maxSubLayersMinus1 - 1 do
        profilePresentFlags.[i] <- r.ReadFlag()
        levelPresentFlags.[i] <- r.ReadFlag()
    if maxSubLayersMinus1 > 0 then
        for _ in maxSubLayersMinus1 .. 7 do
            r.Skip 2L
    for i in 0 .. maxSubLayersMinus1 - 1 do
        if profilePresentFlags.[i] then r.Skip 88L
        if levelPresentFlags.[i] then r.Skip 8L
    { ProfileSpace = space; HighTier = tier; ProfileIdc = idc; CompatibilityFlags = compat
      ProgressiveSource = progressive; InterlacedSource = interlaced; NonPackedConstraint = nonPacked
      FrameOnlyConstraint = frameOnly; ConstraintFlags = constraints; LevelIdc = level }

let private skipSubLayerHrd (r: RbspReader) (cpbCnt: int) (subPic: bool) =
    for _ in 1 .. cpbCnt do
        r.ReadUe() |> ignore
        r.ReadUe() |> ignore
        if subPic then
            r.ReadUe() |> ignore
            r.ReadUe() |> ignore
        r.ReadBit() |> ignore

/// hrd_parameters(commonInfPresentFlag, maxNumSubLayersMinus1), parsed to skip it.
let private skipHrd (r: RbspReader) (common: bool) (maxSubLayersMinus1: int) =
    let mutable nal = false
    let mutable vcl = false
    let mutable subPic = false
    if common then
        nal <- r.ReadFlag()
        vcl <- r.ReadFlag()
        if nal || vcl then
            subPic <- r.ReadFlag()
            if subPic then r.Skip 19L
            r.Skip 8L
            if subPic then r.Skip 4L
            r.Skip 15L
    for _ in 0 .. maxSubLayersMinus1 do
        let fixedGeneral = r.ReadFlag()
        let fixedWithinCvs = if fixedGeneral then true else r.ReadFlag()
        let mutable lowDelay = false
        if fixedWithinCvs then r.ReadUe() |> ignore
        else lowDelay <- r.ReadFlag()
        let cpbCnt = if lowDelay then 1 else r.ReadUeRange("cpb_cnt_minus1", 0, 31) + 1
        if nal then skipSubLayerHrd r cpbCnt subPic
        if vcl then skipSubLayerHrd r cpbCnt subPic

// ---------------------------------------------------------------------------------
// VPS.

let private readOrdering (r: RbspReader) (maxSubLayers: int) : SubLayerOrdering[] =
    let present = r.ReadFlag()
    let arr = Array.zeroCreate<SubLayerOrdering> maxSubLayers
    for i in (if present then 0 else maxSubLayers - 1) .. maxSubLayers - 1 do
        let dec = r.ReadUeRange("max_dec_pic_buffering_minus1", 0, 16)
        let reorder = r.ReadUeRange("max_num_reorder_pics", 0, 16)
        let latency = r.ReadUe()
        arr.[i] <- { MaxDecPicBufferingMinus1 = dec; MaxNumReorder = reorder; MaxLatencyIncreasePlus1 = latency }
    // Without per-layer values the highest layer's apply to all.
    for i in 0 .. maxSubLayers - 2 do
        if not present then arr.[i] <- arr.[maxSubLayers - 1]
    arr

let parseVps (rbsp: byte[]) : Vps =
    let r = RbspReader(rbsp)
    let id = r.ReadBits 4
    let baseInternal = r.ReadFlag()
    let baseAvailable = r.ReadFlag()
    let maxLayersMinus1 = r.ReadBits 6
    let maxSub = r.ReadBits 3 + 1
    let nesting = r.ReadFlag()
    if r.ReadBits 16 <> 0xFFFF then invalid "hevc: vps_reserved_0xffff_16bits"
    let ptl = readPtl r true (maxSub - 1)
    let ordering = readOrdering r maxSub
    let maxLayerId = r.ReadBits 6
    // The remaining fields (layer sets, timing, HRD) are informational; a damaged tail does not
    // invalidate the parameter set because no decoding step uses it.
    let mutable layerSets = 1
    let mutable timing = None
    try
        layerSets <- r.ReadUeRange("vps_num_layer_sets_minus1", 0, 1023) + 1
        r.Skip(int64 (layerSets - 1) * int64 (maxLayerId + 1))
        if r.ReadFlag() then
            let units = r.ReadUInt32()
            let scale = r.ReadUInt32()
            timing <- Some(units, scale)
    with DecodeFailure _ -> ()
    { Id = id; BaseLayerInternal = baseInternal; BaseLayerAvailable = baseAvailable
      MaxLayersMinus1 = maxLayersMinus1; MaxSubLayers = maxSub; TemporalIdNesting = nesting; Ptl = ptl
      SubLayerOrdering = ordering; MaxLayerId = maxLayerId; NumLayerSets = layerSets; TimingInfo = timing }

// ---------------------------------------------------------------------------------
// Scaling lists (7.3.4, 7.4.5).

let private defaultList4x4 = Array.create 16 16uy

let private defaultIntra8x8 =
    [| 16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 17; 16; 17; 16; 17; 18; 17; 18; 18; 17; 18; 21; 19; 20
       21; 20; 19; 21; 24; 22; 22; 24; 24; 22; 22; 24; 25; 25; 27; 30; 27; 25; 25; 29; 31; 35; 35; 31
       29; 36; 41; 44; 41; 36; 47; 54; 54; 47; 65; 70; 65; 88; 88; 115 |]
    |> Array.map byte

let private defaultInter8x8 =
    [| 16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 17; 17; 17; 17; 17; 18; 18; 18; 18; 18; 18; 20; 20; 20
       20; 20; 20; 20; 24; 24; 24; 24; 24; 24; 24; 24; 25; 25; 25; 25; 25; 25; 25; 28; 28; 28; 28; 28
       28; 33; 33; 33; 33; 33; 41; 41; 41; 41; 54; 54; 54; 71; 71; 91 |]
    |> Array.map byte

let private defaultList (sizeId: int) (matrixId: int) : byte[] =
    if sizeId = 0 then Array.copy defaultList4x4
    elif matrixId < 3 then Array.copy defaultIntra8x8
    else Array.copy defaultInter8x8

/// The lists of Table 7-5 and 7-6, used when scaling_list_enabled_flag is set and no list is sent.
let defaultScalingList : ScalingList =
    { Lists = Array.init 4 (fun s -> Array.init 6 (fun m -> defaultList s m))
      Dc = Array.init 4 (fun _ -> Array.create 6 16) }

let private readScalingList (r: RbspReader) : ScalingList =
    let lists = Array.init 4 (fun s -> Array.init 6 (fun m -> defaultList s m))
    let dc = Array.init 4 (fun _ -> Array.create 6 16)
    for sizeId in 0 .. 3 do
        let step = if sizeId = 3 then 3 else 1
        let mutable matrixId = 0
        while matrixId < 6 do
            let predModeFlag = r.ReadFlag()
            if not predModeFlag then
                let delta = r.ReadUeRange("scaling_list_pred_matrix_id_delta", 0, matrixId / step)
                if delta = 0 then
                    lists.[sizeId].[matrixId] <- defaultList sizeId matrixId
                    dc.[sizeId].[matrixId] <- 16
                else
                    let refId = matrixId - delta * step
                    lists.[sizeId].[matrixId] <- Array.copy lists.[sizeId].[refId]
                    dc.[sizeId].[matrixId] <- dc.[sizeId].[refId]
            else
                let coefNum = if sizeId = 0 then 16 else 64
                let mutable next = 8
                if sizeId > 1 then
                    next <- r.ReadSeRange("scaling_list_dc_coef_minus8", -7, 247) + 8
                    dc.[sizeId].[matrixId] <- next
                let l = Array.zeroCreate<byte> coefNum
                for i in 0 .. coefNum - 1 do
                    let d = r.ReadSeRange("scaling_list_delta_coef", -128, 127)
                    next <- (next + d + 256) &&& 255
                    if next = 0 then invalid "hevc: scaling list entry 0"
                    l.[i] <- byte next
                lists.[sizeId].[matrixId] <- l
            matrixId <- matrixId + step
    // 32x32 chroma matrices (ChromaArrayType 3) copy the 16x16 ones.
    for m in [ 1; 2; 4; 5 ] do
        lists.[3].[m] <- Array.copy lists.[2].[m]
        dc.[3].[m] <- dc.[2].[m]
    { Lists = lists; Dc = dc }

// ---------------------------------------------------------------------------------
// Short-term reference picture sets (7.3.7, 7.4.8).

let private readShortTermRps (r: RbspReader) (idx: int) (numSets: int) (previous: ShortTermRps[]) : ShortTermRps =
    let interPred = if idx <> 0 then r.ReadFlag() else false
    if interPred then
        let deltaIdx = if idx = numSets then r.ReadUeRange("delta_idx_minus1", 0, idx - 1) + 1 else 1
        let refIdx = idx - deltaIdx
        let sign = r.ReadBit()
        let absDelta = r.ReadUeRange("abs_delta_rps_minus1", 0, 32767) + 1
        let deltaRps = (1 - 2 * sign) * absDelta
        let rf = previous.[refIdx]
        let n = rf.NumDeltaPocs
        let used = Array.zeroCreate<bool> (n + 1)
        let useDelta = Array.create (n + 1) true
        for j in 0 .. n do
            used.[j] <- r.ReadFlag()
            if not used.[j] then useDelta.[j] <- r.ReadFlag()
        let s0 = ResizeArray<int>()
        let u0 = ResizeArray<bool>()
        for j in rf.NumPositive - 1 .. -1 .. 0 do
            let d = rf.DeltaPocS1.[j] + deltaRps
            if d < 0 && useDelta.[rf.NumNegative + j] then
                s0.Add d
                u0.Add used.[rf.NumNegative + j]
        if deltaRps < 0 && useDelta.[n] then
            s0.Add deltaRps
            u0.Add used.[n]
        for j in 0 .. rf.NumNegative - 1 do
            let d = rf.DeltaPocS0.[j] + deltaRps
            if d < 0 && useDelta.[j] then
                s0.Add d
                u0.Add used.[j]
        let s1 = ResizeArray<int>()
        let u1 = ResizeArray<bool>()
        for j in rf.NumNegative - 1 .. -1 .. 0 do
            let d = rf.DeltaPocS0.[j] + deltaRps
            if d > 0 && useDelta.[j] then
                s1.Add d
                u1.Add used.[j]
        if deltaRps > 0 && useDelta.[n] then
            s1.Add deltaRps
            u1.Add used.[n]
        for j in 0 .. rf.NumPositive - 1 do
            let d = rf.DeltaPocS1.[j] + deltaRps
            if d > 0 && useDelta.[rf.NumNegative + j] then
                s1.Add d
                u1.Add used.[rf.NumNegative + j]
        if s0.Count > 16 || s1.Count > 16 then invalid "hevc: reference picture set too large"
        { NumNegative = s0.Count; NumPositive = s1.Count
          DeltaPocS0 = s0.ToArray(); UsedS0 = u0.ToArray(); DeltaPocS1 = s1.ToArray(); UsedS1 = u1.ToArray() }
    else
        let nNeg = r.ReadUeRange("num_negative_pics", 0, 16)
        let nPos = r.ReadUeRange("num_positive_pics", 0, 16)
        let s0 = Array.zeroCreate<int> nNeg
        let u0 = Array.zeroCreate<bool> nNeg
        let mutable prev = 0
        for i in 0 .. nNeg - 1 do
            prev <- prev - (r.ReadUeRange("delta_poc_s0_minus1", 0, 32767) + 1)
            s0.[i] <- prev
            u0.[i] <- r.ReadFlag()
        let s1 = Array.zeroCreate<int> nPos
        let u1 = Array.zeroCreate<bool> nPos
        prev <- 0
        for i in 0 .. nPos - 1 do
            prev <- prev + (r.ReadUeRange("delta_poc_s1_minus1", 0, 32767) + 1)
            s1.[i] <- prev
            u1.[i] <- r.ReadFlag()
        { NumNegative = nNeg; NumPositive = nPos; DeltaPocS0 = s0; UsedS0 = u0; DeltaPocS1 = s1; UsedS1 = u1 }

// ---------------------------------------------------------------------------------
// VUI (E.2.1).

let private readVui (r: RbspReader) (maxSubLayersMinus1: int) : Vui =
    let mutable aspect = 0
    let mutable sarW = 0
    let mutable sarH = 0
    if r.ReadFlag() then
        aspect <- r.ReadBits 8
        if aspect = 255 then
            sarW <- r.ReadBits 16
            sarH <- r.ReadBits 16
    if r.ReadFlag() then r.ReadBit() |> ignore
    let mutable videoFormat = 5
    let mutable fullRange = false
    let mutable primaries = 2
    let mutable transfer = 2
    let mutable matrix = 2
    if r.ReadFlag() then
        videoFormat <- r.ReadBits 3
        fullRange <- r.ReadFlag()
        if r.ReadFlag() then
            primaries <- r.ReadBits 8
            transfer <- r.ReadBits 8
            matrix <- r.ReadBits 8
    let mutable locTop = 0
    let mutable locBottom = 0
    if r.ReadFlag() then
        locTop <- r.ReadUeRange("chroma_sample_loc_type_top_field", 0, 5)
        locBottom <- r.ReadUeRange("chroma_sample_loc_type_bottom_field", 0, 5)
    r.ReadBit() |> ignore // neutral_chroma_indication_flag
    let fieldSeq = r.ReadFlag()
    r.ReadBit() |> ignore // frame_field_info_present_flag
    let window =
        if r.ReadFlag() then
            let l = r.ReadUe()
            let rt = r.ReadUe()
            let t = r.ReadUe()
            let b = r.ReadUe()
            Some(l, rt, t, b)
        else None
    let mutable timing = None
    let mutable hrd = false
    if r.ReadFlag() then
        let units = r.ReadUInt32()
        let scale = r.ReadUInt32()
        timing <- Some(units, scale)
        if r.ReadFlag() then r.ReadUe() |> ignore
        if r.ReadFlag() then
            hrd <- true
            skipHrd r true maxSubLayersMinus1
    let mutable tilesFixed = false
    let mutable minSpatial = 0
    if r.ReadFlag() then
        tilesFixed <- r.ReadFlag()
        r.Skip 2L // motion_vectors_over_pic_boundaries_flag, restricted_ref_pic_lists_flag
        minSpatial <- r.ReadUeRange("min_spatial_segmentation_idc", 0, 4095)
        r.ReadUe() |> ignore
        r.ReadUe() |> ignore
        r.ReadUe() |> ignore
        r.ReadUe() |> ignore
    { AspectRatioIdc = aspect; SarWidth = sarW; SarHeight = sarH; VideoFormat = videoFormat; VideoFullRange = fullRange
      ColourPrimaries = primaries; TransferCharacteristics = transfer; MatrixCoefficients = matrix
      ChromaSampleLocTopField = locTop; ChromaSampleLocBottomField = locBottom; FieldSeq = fieldSeq
      DefaultDisplayWindow = window; TimingInfo = timing; HrdPresent = hrd
      TilesFixedStructure = tilesFixed; MinSpatialSegmentationIdc = minSpatial }

// ---------------------------------------------------------------------------------
// SPS (7.3.2.2).

let private noRangeExt =
    { TransformSkipRotationEnabled = false; TransformSkipContextEnabled = false; ImplicitRdpcmEnabled = false
      ExplicitRdpcmEnabled = false; ExtendedPrecisionProcessing = false; IntraSmoothingDisabled = false
      HighPrecisionOffsetsEnabled = false; PersistentRiceAdaptationEnabled = false; CabacBypassAlignmentEnabled = false }

let parseSps (rbsp: byte[]) : Sps =
    let r = RbspReader(rbsp)
    let vpsId = r.ReadBits 4
    let maxSub = r.ReadBits 3 + 1
    if maxSub > 7 then invalid "hevc: sps_max_sub_layers_minus1 7"
    let nesting = r.ReadFlag()
    let ptl = readPtl r true (maxSub - 1)
    let id = r.ReadUeRange("sps_seq_parameter_set_id", 0, 15)
    let chroma = r.ReadUeRange("chroma_format_idc", 0, 3)
    let separate = if chroma = 3 then r.ReadFlag() else false
    let width = r.ReadUeRange("pic_width_in_luma_samples", 1, 65535)
    let height = r.ReadUeRange("pic_height_in_luma_samples", 1, 65535)
    let subW = if chroma = 1 || chroma = 2 then 2 else 1
    let subH = if chroma = 1 then 2 else 1
    let conf =
        if r.ReadFlag() then
            let l = r.ReadUe()
            let rt = r.ReadUe()
            let t = r.ReadUe()
            let b = r.ReadUe()
            // Offsets are in units of chroma samples (luma samples for 4:0:0 and 4:4:4).
            let unitW = if chroma = 0 || separate then 1 else subW
            let unitH = if chroma = 0 || separate then 1 else subH
            if int64 (l + rt) * int64 unitW >= int64 width || int64 (t + b) * int64 unitH >= int64 height then
                invalid "hevc: conformance window leaves no picture"
            l, rt, t, b
        else 0, 0, 0, 0
    let bdLuma = r.ReadUeRange("bit_depth_luma_minus8", 0, 8) + 8
    let bdChroma = r.ReadUeRange("bit_depth_chroma_minus8", 0, 8) + 8
    let log2PocLsb = r.ReadUeRange("log2_max_pic_order_cnt_lsb_minus4", 0, 12) + 4
    let ordering = readOrdering r maxSub
    let log2MinCb = r.ReadUeRange("log2_min_luma_coding_block_size_minus3", 0, 3) + 3
    let log2Ctb = log2MinCb + r.ReadUeRange("log2_diff_max_min_luma_coding_block_size", 0, 3)
    let log2MinTb = r.ReadUeRange("log2_min_luma_transform_block_size_minus2", 0, 3) + 2
    let log2MaxTb = log2MinTb + r.ReadUeRange("log2_diff_max_min_luma_transform_block_size", 0, 3)
    if log2Ctb < 4 || log2Ctb > 6 then invalid "hevc: CTB size"
    if log2MinTb >= log2MinCb then invalid "hevc: minimum transform block not below minimum coding block"
    if log2MaxTb > 5 || log2MaxTb > log2Ctb then invalid "hevc: maximum transform block size"
    let csz = 1 <<< log2MinCb
    if width % csz <> 0 || height % csz <> 0 then invalid "hevc: picture size is not a multiple of the minimum coding block"
    let depthInter = r.ReadUeRange("max_transform_hierarchy_depth_inter", 0, log2Ctb - log2MinTb)
    let depthIntra = r.ReadUeRange("max_transform_hierarchy_depth_intra", 0, log2Ctb - log2MinTb)
    let scalingEnabled = r.ReadFlag()
    let scaling =
        if scalingEnabled then
            if r.ReadFlag() then Some(readScalingList r) else Some defaultScalingList
        else None
    let amp = r.ReadFlag()
    let sao = r.ReadFlag()
    let pcm =
        if r.ReadFlag() then
            let bl = r.ReadBits 4 + 1
            let bc = r.ReadBits 4 + 1
            if bl > bdLuma || bc > bdChroma then invalid "hevc: PCM bit depth exceeds the sample bit depth"
            let minCb = r.ReadUeRange("log2_min_pcm_luma_coding_block_size_minus3", 0, 2) + 3
            let maxCb = minCb + r.ReadUeRange("log2_diff_max_min_pcm_luma_coding_block_size", 0, 2)
            if maxCb > min log2Ctb 5 then invalid "hevc: PCM coding block size"
            let lfDisabled = r.ReadFlag()
            Some { BitDepthLuma = bl; BitDepthChroma = bc; Log2MinCbSize = minCb; Log2MaxCbSize = maxCb; LoopFilterDisabled = lfDisabled }
        else None
    let numRps = r.ReadUeRange("num_short_term_ref_pic_sets", 0, 64)
    let rps = Array.zeroCreate<ShortTermRps> numRps
    for i in 0 .. numRps - 1 do
        rps.[i] <- readShortTermRps r i numRps rps
    let ltPresent = r.ReadFlag()
    let mutable ltLsb = [||]
    let mutable ltUsed = [||]
    if ltPresent then
        let n = r.ReadUeRange("num_long_term_ref_pics_sps", 0, 32)
        ltLsb <- Array.zeroCreate n
        ltUsed <- Array.zeroCreate n
        for i in 0 .. n - 1 do
            ltLsb.[i] <- r.ReadBits log2PocLsb
            ltUsed.[i] <- r.ReadFlag()
    let temporalMvp = r.ReadFlag()
    let strongIntra = r.ReadFlag()
    let vui = if r.ReadFlag() then Some(readVui r (maxSub - 1)) else None
    let mutable rangeExt = noRangeExt
    let mutable scc = None
    if r.ReadFlag() then
        let rangeFlag = r.ReadFlag()
        let multilayerFlag = r.ReadFlag()
        let ext3d = r.ReadFlag()
        let sccFlag = r.ReadFlag()
        r.ReadBits 4 |> ignore
        if rangeFlag then
            rangeExt <-
                { TransformSkipRotationEnabled = r.ReadFlag(); TransformSkipContextEnabled = r.ReadFlag()
                  ImplicitRdpcmEnabled = r.ReadFlag(); ExplicitRdpcmEnabled = r.ReadFlag()
                  ExtendedPrecisionProcessing = r.ReadFlag(); IntraSmoothingDisabled = r.ReadFlag()
                  HighPrecisionOffsetsEnabled = r.ReadFlag(); PersistentRiceAdaptationEnabled = r.ReadFlag()
                  CabacBypassAlignmentEnabled = r.ReadFlag() }
        if multilayerFlag then r.ReadBit() |> ignore
        if ext3d then unsupported "hevc: sps_3d_extension"
        if sccFlag then
            let curr = r.ReadFlag()
            let palette = r.ReadFlag()
            let mutable maxSize = 0
            let mutable deltaMax = 0
            let mutable inits = 0
            if palette then
                maxSize <- r.ReadUeRange("palette_max_size", 0, 64)
                deltaMax <- r.ReadUeRange("delta_palette_max_predictor_size", 0, 128)
                if r.ReadFlag() then
                    inits <- r.ReadUeRange("sps_num_palette_predictor_initializers_minus1", 0, 127) + 1
                    let comps = if chroma = 0 then 1 else 3
                    for c in 0 .. comps - 1 do
                        r.Skip(int64 inits * int64 (if c = 0 then bdLuma else bdChroma))
            let mvRes = r.ReadBits 2
            let boundary = r.ReadFlag()
            scc <-
                Some { CurrPicRefEnabled = curr; PaletteModeEnabled = palette; PaletteMaxSize = maxSize
                       DeltaPaletteMaxPredictorSize = deltaMax; NumPalettePredictorInitializers = inits
                       MotionVectorResolutionControlIdc = mvRes; IntraBoundaryFilteringDisabled = boundary }
    { Id = id; VpsId = vpsId; MaxSubLayers = maxSub; TemporalIdNesting = nesting; Ptl = ptl
      ChromaFormatIdc = chroma; SeparateColourPlane = separate
      ChromaArrayType = (if separate then 0 else chroma)
      Width = width; Height = height; ConfWindow = conf
      BitDepthLuma = bdLuma; BitDepthChroma = bdChroma; Log2MaxPocLsb = log2PocLsb; SubLayerOrdering = ordering
      Log2MinCbSize = log2MinCb; Log2CtbSize = log2Ctb; Log2MinTbSize = log2MinTb; Log2MaxTbSize = log2MaxTb
      MaxTransformHierarchyDepthInter = depthInter; MaxTransformHierarchyDepthIntra = depthIntra
      ScalingListEnabled = scalingEnabled; ScalingList = scaling; AmpEnabled = amp; SaoEnabled = sao; Pcm = pcm
      ShortTermRps = rps; LongTermRefPicsPresent = ltPresent; LtRefPicPocLsbSps = ltLsb; UsedByCurrPicLtSps = ltUsed
      TemporalMvpEnabled = temporalMvp; StrongIntraSmoothingEnabled = strongIntra; Vui = vui
      RangeExt = rangeExt; SccExt = scc }

// ---------------------------------------------------------------------------------
// PPS (7.3.2.3).

let parsePps (rbsp: byte[]) : Pps =
    let r = RbspReader(rbsp)
    let id = r.ReadUeRange("pps_pic_parameter_set_id", 0, 63)
    let spsId = r.ReadUeRange("pps_seq_parameter_set_id", 0, 15)
    let dependent = r.ReadFlag()
    let outputFlag = r.ReadFlag()
    let extraBits = r.ReadBits 3
    let signHiding = r.ReadFlag()
    let cabacInit = r.ReadFlag()
    let l0 = r.ReadUeRange("num_ref_idx_l0_default_active_minus1", 0, 14) + 1
    let l1 = r.ReadUeRange("num_ref_idx_l1_default_active_minus1", 0, 14) + 1
    let initQp = r.ReadSeRange("init_qp_minus26", -(26 + 48), 25) + 26
    let constrainedIntra = r.ReadFlag()
    let transformSkip = r.ReadFlag()
    let cuQpDelta = r.ReadFlag()
    let diffCuQpDeltaDepth = if cuQpDelta then r.ReadUeRange("diff_cu_qp_delta_depth", 0, 3) else 0
    let cb = r.ReadSeRange("pps_cb_qp_offset", -12, 12)
    let cr = r.ReadSeRange("pps_cr_qp_offset", -12, 12)
    let sliceChroma = r.ReadFlag()
    let wp = r.ReadFlag()
    let wbp = r.ReadFlag()
    let tqBypass = r.ReadFlag()
    let tiles = r.ReadFlag()
    let sync = r.ReadFlag()
    let mutable cols = 1
    let mutable rows = 1
    let mutable uniform = true
    let mutable colW = [||]
    let mutable rowH = [||]
    let mutable lfTiles = true
    if tiles then
        cols <- r.ReadUeRange("num_tile_columns_minus1", 0, 19) + 1
        rows <- r.ReadUeRange("num_tile_rows_minus1", 0, 21) + 1
        if cols = 1 && rows = 1 then invalid "hevc: tiles enabled with a single tile"
        uniform <- r.ReadFlag()
        if not uniform then
            colW <- Array.init (cols - 1) (fun _ -> r.ReadUeRange("column_width_minus1", 0, 65535) + 1)
            rowH <- Array.init (rows - 1) (fun _ -> r.ReadUeRange("row_height_minus1", 0, 65535) + 1)
        lfTiles <- r.ReadFlag()
    let lfSlices = r.ReadFlag()
    let mutable dbControl = false
    let mutable dbOverride = false
    let mutable dbDisabled = false
    let mutable beta = 0
    let mutable tc = 0
    if r.ReadFlag() then
        dbControl <- true
        dbOverride <- r.ReadFlag()
        dbDisabled <- r.ReadFlag()
        if not dbDisabled then
            beta <- r.ReadSeRange("pps_beta_offset_div2", -6, 6)
            tc <- r.ReadSeRange("pps_tc_offset_div2", -6, 6)
    let scaling = if r.ReadFlag() then Some(readScalingList r) else None
    let listsMod = r.ReadFlag()
    let parMrg = r.ReadUeRange("log2_parallel_merge_level_minus2", 0, 4) + 2
    let sliceExt = r.ReadFlag()
    let mutable rangeExt = None
    let mutable scc = None
    if r.ReadFlag() then
        let rangeFlag = r.ReadFlag()
        let multilayerFlag = r.ReadFlag()
        let ext3d = r.ReadFlag()
        let sccFlag = r.ReadFlag()
        r.ReadBits 4 |> ignore
        if rangeFlag then
            let log2Skip = if transformSkip then r.ReadUeRange("log2_max_transform_skip_block_size_minus2", 0, 3) + 2 else 2
            let ccp = r.ReadFlag()
            let mutable listEnabled = false
            let mutable depth = 0
            let mutable cbList = [||]
            let mutable crList = [||]
            listEnabled <- r.ReadFlag()
            if listEnabled then
                depth <- r.ReadUeRange("diff_cu_chroma_qp_offset_depth", 0, 3)
                let n = r.ReadUeRange("chroma_qp_offset_list_len_minus1", 0, 5) + 1
                cbList <- Array.zeroCreate n
                crList <- Array.zeroCreate n
                for i in 0 .. n - 1 do
                    cbList.[i] <- r.ReadSeRange("cb_qp_offset_list", -12, 12)
                    crList.[i] <- r.ReadSeRange("cr_qp_offset_list", -12, 12)
            let saoLuma = r.ReadUeRange("log2_sao_offset_scale_luma", 0, 6)
            let saoChroma = r.ReadUeRange("log2_sao_offset_scale_chroma", 0, 6)
            rangeExt <-
                Some { Log2MaxTransformSkipSize = log2Skip; CrossComponentPredictionEnabled = ccp
                       ChromaQpOffsetListEnabled = listEnabled; DiffCuChromaQpOffsetDepth = depth
                       CbQpOffsetList = cbList; CrQpOffsetList = crList
                       Log2SaoOffsetScaleLuma = saoLuma; Log2SaoOffsetScaleChroma = saoChroma }
        if multilayerFlag then
            // pps_multilayer_extension (F.7.3.2.3.4): nothing in it affects decoding layer 0.
            r.Skip 1L // poc_reset_info_present_flag
            if r.ReadFlag() then r.Skip 6L // pps_infer_scaling_list_flag: pps_scaling_list_ref_layer_id
            let n = r.ReadUeRange("num_ref_loc_offsets", 0, 63)
            for _ in 1 .. n do
                r.Skip 6L
                if r.ReadFlag() then
                    for _ in 1 .. 4 do r.ReadSe() |> ignore
                if r.ReadFlag() then
                    for _ in 1 .. 4 do r.ReadSe() |> ignore
                if r.ReadFlag() then
                    for _ in 1 .. 4 do r.ReadUe() |> ignore
            if r.ReadFlag() then unsupported "hevc: colour_mapping_table"
        if ext3d then unsupported "hevc: pps_3d_extension"
        if sccFlag then
            let curr = r.ReadFlag()
            let act = r.ReadFlag()
            let mutable slAct = false
            let mutable y = 0
            let mutable cbA = 0
            let mutable crA = 0
            if act then
                slAct <- r.ReadFlag()
                y <- r.ReadSe() - 5
                cbA <- r.ReadSe() - 5
                crA <- r.ReadSe() - 3
            let mutable inits = 0
            let initsPresent = r.ReadFlag()
            if initsPresent then
                inits <- r.ReadUeRange("pps_num_palette_predictor_initializers", 0, 128)
                if inits > 0 then
                    let mono = r.ReadFlag()
                    let bl = r.ReadUeRange("luma_bit_depth_entry_minus8", 0, 8) + 8
                    let bc = if mono then 0 else r.ReadUeRange("chroma_bit_depth_entry_minus8", 0, 8) + 8
                    r.Skip(int64 inits * int64 (bl + 2 * bc))
            scc <-
                Some { CurrPicRefEnabled = curr; ResidualAdaptiveColourTransformEnabled = act
                       SliceActQpOffsetsPresent = slAct; ActYQpOffset = y; ActCbQpOffset = cbA; ActCrQpOffset = crA
                       PalettePredictorInitializersPresent = initsPresent; NumPalettePredictorInitializers = inits }
    { Id = id; SpsId = spsId; DependentSliceSegmentsEnabled = dependent; OutputFlagPresent = outputFlag
      NumExtraSliceHeaderBits = extraBits; SignDataHidingEnabled = signHiding; CabacInitPresent = cabacInit
      NumRefIdxL0DefaultActive = l0; NumRefIdxL1DefaultActive = l1; InitQp = initQp
      ConstrainedIntraPred = constrainedIntra; TransformSkipEnabled = transformSkip
      CuQpDeltaEnabled = cuQpDelta; DiffCuQpDeltaDepth = diffCuQpDeltaDepth; CbQpOffset = cb; CrQpOffset = cr
      SliceChromaQpOffsetsPresent = sliceChroma; WeightedPred = wp; WeightedBipred = wbp
      TransquantBypassEnabled = tqBypass; TilesEnabled = tiles; EntropyCodingSyncEnabled = sync
      NumTileColumns = cols; NumTileRows = rows; UniformSpacing = uniform; ColumnWidths = colW; RowHeights = rowH
      LoopFilterAcrossTilesEnabled = lfTiles; LoopFilterAcrossSlicesEnabled = lfSlices
      DeblockingFilterControlPresent = dbControl; DeblockingFilterOverrideEnabled = dbOverride
      DeblockingFilterDisabled = dbDisabled; BetaOffsetDiv2 = beta; TcOffsetDiv2 = tc
      ScalingList = scaling; ListsModificationPresent = listsMod; Log2ParMrgLevel = parMrg
      SliceSegmentHeaderExtensionPresent = sliceExt; RangeExt = rangeExt; SccExt = scc }

/// The ScalingList in force for a picture: the PPS's when sent, else the SPS's (None: flat 16).
let scalingListFor (sps: Sps) (pps: Pps) : ScalingList option =
    if not sps.ScalingListEnabled then None
    else
        match pps.ScalingList with
        | Some l -> Some l
        | None -> sps.ScalingList

/// Tile column and row boundaries in CTBs: arrays of NumTileColumns + 1 and NumTileRows + 1
/// entries, starting at 0 and ending at the picture size in CTBs (6.5.1).
let tileBoundaries (sps: Sps) (pps: Pps) : int[] * int[] =
    let build (count: int) (total: int) (explicit': int[]) (uniform: bool) =
        let b = Array.zeroCreate<int> (count + 1)
        if uniform then
            for i in 0 .. count - 1 do
                b.[i + 1] <- ((i + 1) * total) / count
        else
            for i in 0 .. count - 2 do
                b.[i + 1] <- b.[i] + explicit'.[i]
            b.[count] <- total
        for i in 0 .. count - 1 do
            if b.[i + 1] <= b.[i] then invalid "hevc: tile columns or rows do not fit the picture"
        b
    build pps.NumTileColumns sps.PicWidthInCtbs pps.ColumnWidths pps.UniformSpacing,
    build pps.NumTileRows sps.PicHeightInCtbs pps.RowHeights pps.UniformSpacing

// ---------------------------------------------------------------------------------
// hvcC.

/// Parse a HEVCDecoderConfigurationRecord at data[start .. fin).
let parseHvcC (data: byte[]) (start: int) (fin: int) : HvcConfig =
    if fin - start < 23 || fin > data.Length then truncated ()
    let version = int data.[start]
    if version <> 1 then unsupported (sprintf "hevc: hvcC configurationVersion %d" version)
    let r = RbspReader(data, start + 1, fin)
    let space = r.ReadBits 2
    let tier = r.ReadFlag()
    let idc = r.ReadBits 5
    let compat = r.ReadUInt32()
    let progressive = r.ReadFlag()
    let interlaced = r.ReadFlag()
    let nonPacked = r.ReadFlag()
    let frameOnly = r.ReadFlag()
    let constraints = r.ReadBits64 44
    let level = r.ReadBits 8
    r.Skip 4L
    let minSpatial = r.ReadBits 12
    r.Skip 6L
    let parallelism = r.ReadBits 2
    r.Skip 6L
    let chroma = r.ReadBits 2
    r.Skip 5L
    let bdLuma = r.ReadBits 3 + 8
    r.Skip 5L
    let bdChroma = r.ReadBits 3 + 8
    let frameRate = r.ReadBits 16
    let constantRate = r.ReadBits 2
    let layers = r.ReadBits 3
    let nested = r.ReadFlag()
    let lengthSize = r.ReadBits 2 + 1
    if lengthSize = 3 then invalid "hevc: hvcC lengthSizeMinusOne 2"
    let numArrays = r.ReadBits 8
    let mutable pos = r.BytePosition
    let arrays = ResizeArray()
    for _ in 1 .. numArrays do
        if fin - pos < 3 then truncated ()
        let b = int data.[pos]
        let nalType = b &&& 0x3F
        let complete = b &&& 0x80 <> 0
        let count = (int data.[pos + 1] <<< 8) ||| int data.[pos + 2]
        pos <- pos + 3
        let units = ResizeArray<NalUnit>()
        for _ in 1 .. count do
            if fin - pos < 2 then truncated ()
            let len = (int data.[pos] <<< 8) ||| int data.[pos + 1]
            pos <- pos + 2
            if len > fin - pos then invalid "hevc: hvcC NAL unit exceeds the record"
            if len < 2 then invalid "hevc: hvcC NAL unit shorter than its header"
            units.Add(Nal.header data pos (pos + len))
            pos <- pos + len
        arrays.Add((nalType, complete, List.ofSeq units))
    { ConfigurationVersion = version
      Ptl =
        { ProfileSpace = space; HighTier = tier; ProfileIdc = idc; CompatibilityFlags = compat
          ProgressiveSource = progressive; InterlacedSource = interlaced; NonPackedConstraint = nonPacked
          FrameOnlyConstraint = frameOnly; ConstraintFlags = constraints; LevelIdc = level }
      MinSpatialSegmentationIdc = minSpatial; ParallelismType = parallelism; ChromaFormatIdc = chroma
      BitDepthLuma = bdLuma; BitDepthChroma = bdChroma; AvgFrameRate = frameRate; ConstantFrameRate = constantRate
      NumTemporalLayers = layers; TemporalIdNested = nested; LengthSize = lengthSize; Arrays = List.ofSeq arrays }

// ---------------------------------------------------------------------------------
// Slice segment header (7.3.6).

/// Parse the slice segment header of a VCL NAL unit. `rbsp` is the unescaped payload after the
/// 2-byte NAL header; `nalType` the unit's type. `previous` is the header of the preceding
/// slice segment of the same picture: a dependent slice segment inherits from it.
/// Only intra (I) slices are supported; P and B slices raise UnsupportedFeature.
let parseSliceHeader (rbsp: byte[]) (nalType: int) (spsOf: Pps -> Sps) (ppsOf: int -> Pps) (previous: SliceHeader option) : SliceHeader =
    let r = RbspReader(rbsp)
    if not (Nal.isSlice nalType) then invalid "hevc: not a slice NAL unit"
    let first = r.ReadFlag()
    let noOutputPrior = if Nal.isIrap nalType then r.ReadFlag() else false
    let ppsId = r.ReadUeRange("slice_pic_parameter_set_id", 0, 63)
    let pps = ppsOf ppsId
    let sps = spsOf pps
    let mutable dependent = false
    let mutable address = 0
    if not first then
        if pps.DependentSliceSegmentsEnabled then dependent <- r.ReadFlag()
        let picSize = sps.PicWidthInCtbs * sps.PicHeightInCtbs
        address <- r.ReadBits(ceilLog2 picSize)
        if address >= picSize then invalid "hevc: slice_segment_address beyond the picture"
    let finish (basis: SliceHeader) =
        // entry points and the header extension, then byte_alignment()
        let mutable entries = [||]
        if pps.TilesEnabled || pps.EntropyCodingSyncEnabled then
            let maxEntries = sps.PicWidthInCtbs * sps.PicHeightInCtbs
            let n = r.ReadUeRange("num_entry_point_offsets", 0, maxEntries)
            if n > 0 then
                let len = r.ReadUeRange("offset_len_minus1", 0, 31) + 1
                if r.BitsLeft < int64 n * int64 len then truncated ()
                entries <- Array.init n (fun _ ->
                    let v = if len = 32 then int (r.ReadUInt32()) else r.ReadBits len
                    if v < 0 || v = System.Int32.MaxValue then invalid "hevc: entry point offset"
                    v + 1)
        if pps.SliceSegmentHeaderExtensionPresent then
            let len = r.ReadUeRange("slice_segment_header_extension_length", 0, 256)
            r.Skip(int64 len * 8L)
        // byte_alignment(): a 1 bit then zero bits up to the byte boundary.
        if not (r.ReadFlag()) then invalid "hevc: byte_alignment() does not start with 1"
        while not r.IsByteAligned do
            if r.ReadBit() <> 0 then invalid "hevc: byte_alignment() padding"
        { basis with
            FirstSliceSegmentInPic = first
            NoOutputOfPriorPics = noOutputPrior
            PpsId = ppsId
            DependentSliceSegment = dependent
            SegmentAddress = address
            EntryPointOffsets = entries
            DataStart = r.BytePosition }
    if dependent then
        match previous with
        | None -> invalid "hevc: dependent slice segment without a preceding slice segment"
        | Some p -> finish p
    else
    r.Skip(int64 pps.NumExtraSliceHeaderBits)
    let sliceType =
        match r.ReadUeRange("slice_type", 0, 2) with
        | 2 -> SliceType.I
        | 1 -> SliceType.P
        | _ -> SliceType.B
    let picOutput = if pps.OutputFlagPresent then r.ReadFlag() else true
    let colourPlane = if sps.SeparateColourPlane then r.ReadBits 2 else 0
    let mutable pocLsb = 0
    let mutable rps = None
    let mutable rpsFromSps = false
    let mutable numLt = 0
    let mutable temporalMvp = false
    if not (Nal.isIdr nalType) then
        pocLsb <- r.ReadBits sps.Log2MaxPocLsb
        rpsFromSps <- r.ReadFlag()
        let numSets = sps.ShortTermRps.Length
        if not rpsFromSps then rps <- Some(readShortTermRps r numSets numSets sps.ShortTermRps)
        else
            if numSets = 0 then invalid "hevc: short_term_ref_pic_set_sps_flag without sets in the SPS"
            let idx = if numSets > 1 then r.ReadBits(ceilLog2 numSets) else 0
            if idx >= numSets then invalid "hevc: short_term_ref_pic_set_idx"
            rps <- Some sps.ShortTermRps.[idx]
        if sps.LongTermRefPicsPresent then
            let numSps = sps.LtRefPicPocLsbSps.Length
            let nSps = if numSps > 0 then r.ReadUeRange("num_long_term_sps", 0, numSps) else 0
            let nPics = r.ReadUeRange("num_long_term_pics", 0, 32)
            numLt <- nSps + nPics
            for i in 0 .. numLt - 1 do
                if i < nSps then
                    if numSps > 1 then r.ReadBits(ceilLog2 numSps) |> ignore
                else
                    r.ReadBits sps.Log2MaxPocLsb |> ignore
                    r.ReadBit() |> ignore
                if r.ReadFlag() then r.ReadUe() |> ignore
        if sps.TemporalMvpEnabled then temporalMvp <- r.ReadFlag()
    let mutable saoLuma = false
    let mutable saoChroma = false
    if sps.SaoEnabled then
        saoLuma <- r.ReadFlag()
        if sps.ChromaArrayType <> 0 then saoChroma <- r.ReadFlag()
    if sliceType <> SliceType.I then unsupported "hevc: P or B slice (only intra slices are supported)"
    let qpDelta = r.ReadSe()
    let mutable cbOff = 0
    let mutable crOff = 0
    if pps.SliceChromaQpOffsetsPresent then
        cbOff <- r.ReadSeRange("slice_cb_qp_offset", -12, 12)
        crOff <- r.ReadSeRange("slice_cr_qp_offset", -12, 12)
    let mutable actY = 0
    let mutable actCb = 0
    let mutable actCr = 0
    match pps.SccExt with
    | Some s when s.SliceActQpOffsetsPresent ->
        actY <- r.ReadSe()
        actCb <- r.ReadSe()
        actCr <- r.ReadSe()
    | _ -> ()
    let cuChromaOffset =
        match pps.RangeExt with
        | Some e when e.ChromaQpOffsetListEnabled -> r.ReadFlag()
        | _ -> false
    let dbOverride = if pps.DeblockingFilterOverrideEnabled then r.ReadFlag() else false
    let mutable dbDisabled = pps.DeblockingFilterDisabled
    let mutable beta = pps.BetaOffsetDiv2
    let mutable tc = pps.TcOffsetDiv2
    if dbOverride then
        dbDisabled <- r.ReadFlag()
        if not dbDisabled then
            beta <- r.ReadSeRange("slice_beta_offset_div2", -6, 6)
            tc <- r.ReadSeRange("slice_tc_offset_div2", -6, 6)
    let mutable lfSlices = pps.LoopFilterAcrossSlicesEnabled
    if pps.LoopFilterAcrossSlicesEnabled && (saoLuma || saoChroma || not dbDisabled) then
        lfSlices <- r.ReadFlag()
    let sliceQp = pps.InitQp + qpDelta
    if sliceQp < -(6 * (sps.BitDepthLuma - 8)) || sliceQp > 51 then invalid "hevc: SliceQpY out of range"
    finish
        { NalType = nalType; FirstSliceSegmentInPic = first; NoOutputOfPriorPics = noOutputPrior; PpsId = ppsId
          DependentSliceSegment = false; SegmentAddress = address; SliceType = sliceType; PicOutputFlag = picOutput
          ColourPlaneId = colourPlane; PocLsb = pocLsb; ShortTermRps = rps; ShortTermRpsFromSps = rpsFromSps
          NumLongTermPics = numLt; TemporalMvpEnabled = temporalMvp; SaoLuma = saoLuma; SaoChroma = saoChroma
          SliceQpY = sliceQp; SliceCbQpOffset = cbOff; SliceCrQpOffset = crOff
          SliceActYQpOffset = actY; SliceActCbQpOffset = actCb; SliceActCrQpOffset = actCr
          CuChromaQpOffsetEnabled = cuChromaOffset; DeblockingFilterDisabled = dbDisabled
          BetaOffsetDiv2 = beta; TcOffsetDiv2 = tc; LoopFilterAcrossSlicesEnabled = lfSlices
          EntryPointOffsets = [||]; DataStart = 0 }
