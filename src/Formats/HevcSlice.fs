/// HEVC slice data decoding for intra (I) slices: CABAC, coding quadtree, intra prediction, residual
/// coding, dequantisation and reconstruction (ITU-T H.265 clauses 7.3.8, 8.4, 8.6, 9.3), and the
/// whole-picture driver that runs the in-loop filters afterwards.
module Rbt.Image.Formats.HevcSlice

open System.Runtime.CompilerServices
open Rbt.Image
open Rbt.Image.Codecs
open Rbt.Image.Formats.Hevc
open Rbt.Image.Formats.HevcCabac
open Rbt.Image.Formats.HevcDsp
open Rbt.Image.Formats.HevcPicture

/// Phase timers for profiling (ticks of System.Diagnostics.Stopwatch; only filled when Profile.Enabled).
module Profile =
    let mutable Enabled = false
    let mutable Slice = 0L
    let mutable Deblock = 0L
    let mutable Sao = 0L
    let mutable Parse = 0L
    let mutable Transform = 0L
    let mutable Predict = 0L
    let inline now () =
#if FABLE_COMPILER
        0L
#else
        System.Diagnostics.Stopwatch.GetTimestamp()
#endif

let private levelScale = [| 40; 45; 51; 57; 64; 72 |]

/// Intra 4:2:2 chroma mode mapping (Table 8-3).
let private mode422 =
    [| 0; 1; 2; 2; 2; 2; 3; 5; 7; 8; 10; 11; 13; 15; 16; 18; 19; 20; 21; 22; 23; 23; 24; 24; 25; 25; 26; 27; 27; 28; 28; 29; 29; 30; 31 |]

let private intraPredAngle =
    [| 0; 0; 32; 26; 21; 17; 13; 9; 5; 2; 0; -2; -5; -9; -13; -17; -21; -26; -32; -26; -21; -17; -13; -9; -5; -2; 0; 2; 5; 9; 13; 17; 21; 26; 32 |]

/// invAngle for modes 11 .. 25, indexed by mode.
let private invAngle =
    Array.init 35 (fun m ->
        match m with
        | 11 -> -4096 | 12 -> -1638 | 13 -> -910 | 14 -> -630 | 15 -> -482 | 16 -> -390 | 17 -> -315
        | 18 -> -256 | 19 -> -315 | 20 -> -390 | 21 -> -482 | 22 -> -630 | 23 -> -910 | 24 -> -1638 | 25 -> -4096
        | _ -> 0)

/// Inverse of the scans: position -> scan index, indexed [scanIdx * 4 + log2Size].[y * size + x].
let private scanInverse : byte[][] =
    Array.init 12 (fun k ->
        let size = 1 <<< (k % 4)
        let inv = Array.zeroCreate<byte> (size * size)
        let xs = scanX.[k]
        let ys = scanY.[k]
        for i in 0 .. size * size - 1 do
            inv.[int ys.[i] * size + int xs.[i]] <- byte i
        inv)

/// sig_coeff_flag context pattern of 8x8 and larger blocks (9.3.4.2.5) by (prevCsbf * 16 + yP * 4 + xP), before the additive terms.
let private sigPattern : byte[] =
    Array.init 64 (fun i ->
        let prevCsbf = i / 16
        let yP = (i % 16) / 4
        let xP = i % 4
        let v =
            if prevCsbf = 0 then (if xP + yP = 0 then 2 elif xP + yP < 3 then 1 else 0)
            elif prevCsbf = 1 then (if yP = 0 then 2 elif yP = 1 then 1 else 0)
            elif prevCsbf = 2 then (if xP = 0 then 2 elif xP = 1 then 1 else 0)
            else 2
        byte v)

/// The decoder state of one picture: contexts, CABAC engine, per CU / TU state.
type SliceDecoder(ctx: DecodeContext, pic: Picture) =
    let sps = pic.Sps
    let pps = pic.Pps
    let lay = pic.Layout
    let log2Ctb = sps.Log2CtbSize
    let ctbSize = 1 <<< log2Ctb
    let log2MinCb = sps.Log2MinCbSize
    let log2MinTb = sps.Log2MinTbSize
    let log2MaxTb = sps.Log2MaxTbSize
    let chromaType = sps.ChromaArrayType
    let bdY = sps.BitDepthLuma
    let bdC = sps.BitDepthChroma
    let qpBdOffY = 6 * (bdY - 8)
    let qpBdOffC = 6 * (bdC - 8)
    let subW = sps.SubWidthC
    let subH = sps.SubHeightC
    let picW = pic.Width
    let picH = pic.Height
    let w4 = pic.W4
    let minCbW = pic.MinCbW
    let ctbW = lay.CtbW
    let planeY = pic.PlaneY
    let planeCb = pic.PlaneCb
    let planeCr = pic.PlaneCr
    let cw = pic.ChromaWidth
    let zAddr = pic.ZAddr
    let rangeExt = sps.RangeExt
    let ppsRange = pps.RangeExt
    let log2MaxTsSize = match ppsRange with Some e -> e.Log2MaxTransformSkipSize | None -> 2
    let ccpEnabled = match ppsRange with Some e -> e.CrossComponentPredictionEnabled | None -> false
    let chromaQpOffsetListEnabled = match ppsRange with Some e -> e.ChromaQpOffsetListEnabled | None -> false
    let log2MinCuQpDeltaSize = log2Ctb - pps.DiffCuQpDeltaDepth
    let log2MinCuChromaQpOffsetSize =
        match ppsRange with
        | Some e -> log2Ctb - e.DiffCuChromaQpOffsetDepth
        | None -> log2Ctb
    let saoShiftY = match ppsRange with Some e -> e.Log2SaoOffsetScaleLuma | None -> 0
    let saoShiftC = match ppsRange with Some e -> e.Log2SaoOffsetScaleChroma | None -> 0
    let pcm = sps.Pcm
    let scalingFactors : int[][][] option =
        match scalingListFor sps pps with
        | Some sl -> Some(buildScalingFactors sl)
        | None -> None
    let implicitRdpcm = rangeExt.ImplicitRdpcmEnabled
    let persistentRice = rangeExt.PersistentRiceAdaptationEnabled
    let tsContext = rangeExt.TransformSkipContextEnabled
    let tsRotation = rangeExt.TransformSkipRotationEnabled
    let intraSmoothingDisabled = rangeExt.IntraSmoothingDisabled

    // Static tables as instance fields (a static access in the hot loops costs an initialisation check).
    let rangeTab = rangeTabLps
    let nextMpsT = nextMps
    let nextLpsT = nextLps
    let renormT = renormTable
    let scanXs = scanX
    let scanYs = scanY
    let scanInv = scanInverse
    let sigMap4 = sigCtxIdxMap4x4
    let sigPat = sigPattern
    let angleT = intraPredAngle
    let invAngleT = invAngle
    let ctbSliceAddrA = pic.CtbSliceAddr
    let tileIdA = lay.TileId
    let intraModeA = pic.IntraMode

    // --- CABAC engine
    let mutable data : byte[] = [||]
    let mutable pos = 0
    let mutable fin = 0
    let mutable range = 510
    let mutable value = 0
    let mutable bitsNeeded = -8
    let mutable overrun = 0
    let models = Array.zeroCreate<byte> Ctx.Count
    let statCoeff = Array.zeroCreate<int> 4
    let wppModels = Array.zeroCreate<byte> Ctx.Count
    let wppStat = Array.zeroCreate<int> 4
    let dsModels = Array.zeroCreate<byte> Ctx.Count
    let dsStat = Array.zeroCreate<int> 4

    // --- slice state
    let mutable hdr : SliceHeader = Unchecked.defaultof<SliceHeader>
    let mutable sliceAddrRs = 0
    let mutable sliceQp = 26
    let mutable curTileId = 0
    let mutable lastCuQpY = 26
    let mutable cuQpDeltaVal = 0
    let mutable isCuQpDeltaCoded = false
    let mutable qpPredValid = false
    let mutable qgX = 0
    let mutable qgY = 0
    let mutable qpYPred = 26
    let mutable curQpY = 26
    let mutable isCuChromaQpOffsetCoded = false
    let mutable cuQpOffsetCb = 0
    let mutable cuQpOffsetCr = 0
    let mutable cuCount = 0

    // --- CU state
    let mutable cuX = 0
    let mutable cuY = 0
    let mutable cuLog2 = 0
    let mutable cuBypass = false
    let mutable cuNxN = false
    let mutable maxTrafoDepth = 0
    let chromaModes = Array.zeroCreate<int> 4
    let chromaSyntax = Array.zeroCreate<int> 4
    let mutable leftEdgeOk = false
    let mutable topEdgeOk = false
    let mutable edgeMarking = false

    // --- TU buffers
    let coeffs = Array.zeroCreate<int> 1024
    let res = Array.zeroCreate<int> 1024
    let resY = Array.zeroCreate<int> 1024
    let scratch = TransformScratch()
    let csbf = Array.zeroCreate<byte> 64
    let sigList = Array.zeroCreate<int> 16
    let absLevel = Array.zeroCreate<int> 16
    let mutable maxX = 0
    let mutable maxY = 0
    let mutable tuTransformSkip = false
    let mutable resScaleVal = 0
    // intra prediction
    let lin = Array.zeroCreate<int> 160
    let linF = Array.zeroCreate<int> 160
    let linAv = Array.zeroCreate<byte> 160
    let refA = Array.zeroCreate<int> 160

    // ------------------------------------------------------------------------------------------
    // CABAC primitives.

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let readByte () : int =
        if pos < fin then
            let b = int data.[pos]
            pos <- pos + 1
            b
        else
            overrun <- overrun + 1
            0

    let initCabac (start: int) =
        pos <- start
        range <- 510
        bitsNeeded <- -8
        let b0 = readByte ()
        let b1 = readByte ()
        value <- (b0 <<< 8) ||| b1
        // The arithmetic decoder invariant is offset < range (the spec forbids 510 and 511 here); everything after
        // this point keeps it, whatever the data, so corrupt data cannot make the state run away.
        if value >= (510 <<< 7) then invalid "hevc: invalid CABAC initial offset"

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let decodeBin (ci: int) : int =
        let m = int models.[ci]
        let lps = int rangeTab.[((m >>> 1) <<< 2) + ((range >>> 6) &&& 3)]
        range <- range - lps
        let scaled = range <<< 7
        if value < scaled then
            models.[ci] <- nextMpsT.[m]
            if scaled < (256 <<< 7) then
                range <- scaled >>> 6
                value <- value <<< 1
                bitsNeeded <- bitsNeeded + 1
                if bitsNeeded = 0 then
                    bitsNeeded <- -8
                    value <- value ||| readByte ()
            m &&& 1
        else
            let nb = int renormT.[lps >>> 3]
            value <- (value - scaled) <<< nb
            range <- lps <<< nb
            models.[ci] <- nextLpsT.[m]
            bitsNeeded <- bitsNeeded + nb
            if bitsNeeded >= 0 then
                value <- value ||| (readByte () <<< bitsNeeded)
                bitsNeeded <- bitsNeeded - 8
            (m &&& 1) ^^^ 1

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let decodeBypass () : int =
        value <- value <<< 1
        bitsNeeded <- bitsNeeded + 1
        if bitsNeeded >= 0 then
            bitsNeeded <- -8
            value <- value ||| readByte ()
        let scaled = range <<< 7
        if value >= scaled then
            value <- value - scaled
            1
        else 0

    /// n bypass bins (n <= 8) decoded together: the same arithmetic as n decodeBypass calls.
    let decodeBypassChunk (n: int) : int =
        value <- value <<< n
        bitsNeeded <- bitsNeeded + n
        if bitsNeeded >= 0 then
            value <- value ||| (readByte () <<< bitsNeeded)
            bitsNeeded <- bitsNeeded - 8
        let scaled = range <<< 7
        let mutable v = value / scaled
        if v >= (1 <<< n) then v <- (1 <<< n) - 1
        value <- value - v * scaled
        v

    let decodeBypassBits (n: int) : int =
        if n <= 0 then 0
        elif n <= 8 then (if n = 1 then decodeBypass () else decodeBypassChunk n)
        else
            let mutable v = 0
            let mutable left = n
            while left > 0 do
                let take = if left > 8 then 8 else left
                v <- (v <<< take) ||| decodeBypassChunk take
                left <- left - take
            v

    let decodeTerminate () : int =
        range <- range - 2
        let scaled = range <<< 7
        if value >= scaled then 1
        else
            if scaled < (256 <<< 7) then
                range <- scaled >>> 6
                value <- value <<< 1
                bitsNeeded <- bitsNeeded + 1
                if bitsNeeded = 0 then
                    bitsNeeded <- -8
                    value <- value ||| readByte ()
            0

    let initContexts () =
        for i in 0 .. Ctx.Count - 1 do
            models.[i] <- initModel (int initValues.[i]) sliceQp
        for i in 0 .. 3 do
            statCoeff.[i] <- 0

    // ------------------------------------------------------------------------------------------
    // Availability (6.4.1) at 4x4 granularity: is the block containing (xN, yN) available to the one at (xC, yC)?

    let available (xC: int) (yC: int) (xN: int) (yN: int) : bool =
        if xN < 0 || yN < 0 || xN >= picW || yN >= picH then false
        elif zAddr.[(yN >>> 2) * w4 + (xN >>> 2)] > zAddr.[(yC >>> 2) * w4 + (xC >>> 2)] then false
        else
            let ctbN = (yN >>> log2Ctb) * ctbW + (xN >>> log2Ctb)
            ctbSliceAddrA.[ctbN] = sliceAddrRs && tileIdA.[ctbN] = curTileId

    let planeOf (cIdx: int) = if cIdx = 0 then planeY elif cIdx = 1 then planeCb else planeCr

    // ------------------------------------------------------------------------------------------
    // Intra prediction (8.4.4.2).

    /// Predict the (1 <<< log2) square block at (xTb, yTb) of component cIdx (component sample units) into the picture.
    let predictIntraImpl (cIdx: int) (xTb: int) (yTb: int) (log2: int) (mode: int) =
        let n = 1 <<< log2
        let plane = planeOf cIdx
        let stride = if cIdx = 0 then picW else cw
        let sw = if cIdx = 0 then 1 else subW
        let sh = if cIdx = 0 then 1 else subH
        let bd = if cIdx = 0 then bdY else bdC
        let xL = xTb * sw
        let yL = yTb * sh
        let unitW = if cIdx = 0 then 4 else 4 / sw
        let unitH = if cIdx = 0 then 4 else 4 / sh
        let c = 2 * n
        let total = 4 * n + 1
        // Gather: lin.[c - 1 - y] = left y, lin.[c] = corner, lin.[c + 1 + x] = top x.
        let mutable anyAvail = false
        // left column, bottom to top (index 0 is the lowest sample)
        let mutable y = 0
        while y < 2 * n do
            let av = available xL yL ((xTb - 1) * sw) ((yTb + y) * sh)
            let cnt = min unitH (2 * n - y)
            for k in 0 .. cnt - 1 do
                let idx = c - 1 - (y + k)
                if av then
                    lin.[idx] <- int plane.[(yTb + y + k) * stride + xTb - 1]
                    linAv.[idx] <- 1uy
                else linAv.[idx] <- 0uy
            if av then anyAvail <- true
            y <- y + cnt
        let avC = available xL yL ((xTb - 1) * sw) ((yTb - 1) * sh)
        if avC then
            lin.[c] <- int plane.[(yTb - 1) * stride + xTb - 1]
            linAv.[c] <- 1uy
            anyAvail <- true
        else linAv.[c] <- 0uy
        let mutable x = 0
        while x < 2 * n do
            let av = available xL yL ((xTb + x) * sw) ((yTb - 1) * sh)
            let cnt = min unitW (2 * n - x)
            for k in 0 .. cnt - 1 do
                let idx = c + 1 + x + k
                if av then
                    lin.[idx] <- int plane.[(yTb - 1) * stride + xTb + x + k]
                    linAv.[idx] <- 1uy
                else linAv.[idx] <- 0uy
            if av then anyAvail <- true
            x <- x + cnt
        // Substitution (8.4.4.2.2).
        if not anyAvail then
            let v = 1 <<< (bd - 1)
            for i in 0 .. total - 1 do
                lin.[i] <- v
        else
            if linAv.[0] = 0uy then
                let mutable i = 1
                while linAv.[i] = 0uy do
                    i <- i + 1
                lin.[0] <- lin.[i]
            for i in 1 .. total - 1 do
                if linAv.[i] = 0uy then lin.[i] <- lin.[i - 1]
        // Filtering (8.4.4.2.3).
        let mutable src = lin
        let filterAllowed = (not intraSmoothingDisabled) && (cIdx = 0 || chromaType = 3)
        if filterAllowed && mode <> 1 && n <> 4 then
            let minDist = min (abs (mode - 26)) (abs (mode - 10))
            let thres = if n = 8 then 7 elif n = 16 then 1 else 0
            if minDist > thres then
                let strong =
                    sps.StrongIntraSmoothingEnabled && cIdx = 0 && n = 32
                    && abs (lin.[c] + lin.[4 * n] - 2 * lin.[c + n]) < (1 <<< (bdY - 5))
                    && abs (lin.[c] + lin.[0] - 2 * lin.[c - n]) < (1 <<< (bdY - 5))
                if strong then
                    let corner = lin.[c]
                    let bl = lin.[0]
                    let tr = lin.[4 * n]
                    linF.[c] <- corner
                    linF.[0] <- bl
                    linF.[4 * n] <- tr
                    for i in 0 .. 62 do
                        linF.[c - 1 - i] <- ((63 - i) * corner + (i + 1) * bl + 32) >>> 6
                        linF.[c + 1 + i] <- ((63 - i) * corner + (i + 1) * tr + 32) >>> 6
                else
                    linF.[0] <- lin.[0]
                    linF.[total - 1] <- lin.[total - 1]
                    for i in 1 .. total - 2 do
                        linF.[i] <- (lin.[i - 1] + 2 * lin.[i] + lin.[i + 1] + 2) >>> 2
                src <- linF
        let maxVal = (1 <<< bd) - 1
        let disableBoundary = implicitRdpcm && cuBypass
        let edgeFilterOk = cIdx = 0 && n < 32
        let o = yTb * stride + xTb
        if mode = 0 then
            // planar
            let tr = src.[c + 1 + n]
            let bl = src.[c - 1 - n]
            let sh2 = log2 + 1
            for yy in 0 .. n - 1 do
                let l = src.[c - 1 - yy]
                for xx in 0 .. n - 1 do
                    let t = src.[c + 1 + xx]
                    plane.[o + yy * stride + xx] <-
                        uint16 (((n - 1 - xx) * l + (xx + 1) * tr + (n - 1 - yy) * t + (yy + 1) * bl + n) >>> sh2)
        elif mode = 1 then
            let mutable sum = n
            for i in 0 .. n - 1 do
                sum <- sum + src.[c + 1 + i] + src.[c - 1 - i]
            let dc = sum >>> (log2 + 1)
            for yy in 0 .. n - 1 do
                for xx in 0 .. n - 1 do
                    plane.[o + yy * stride + xx] <- uint16 dc
            if edgeFilterOk then
                plane.[o] <- uint16 ((src.[c - 1] + 2 * dc + src.[c + 1] + 2) >>> 2)
                for xx in 1 .. n - 1 do
                    plane.[o + xx] <- uint16 ((src.[c + 1 + xx] + 3 * dc + 2) >>> 2)
                for yy in 1 .. n - 1 do
                    plane.[o + yy * stride] <- uint16 ((src.[c - 1 - yy] + 3 * dc + 2) >>> 2)
        else
            let angle = angleT.[mode]
            let rb = 32 // offset of ref index 0 in refA
            if mode >= 18 then
                for k in 0 .. n do
                    refA.[rb + k] <- src.[c + k]
                if angle < 0 then
                    let last = (n * angle) >>> 5
                    if last < -1 then
                        let inv = invAngleT.[mode]
                        for k in last .. -1 do
                            refA.[rb + k] <- src.[c - ((k * inv + 128) >>> 8)]
                else
                    for k in n + 1 .. 2 * n do
                        refA.[rb + k] <- src.[c + k]
                for yy in 0 .. n - 1 do
                    let iIdx = ((yy + 1) * angle) >>> 5
                    let iFact = ((yy + 1) * angle) &&& 31
                    let row = o + yy * stride
                    if iFact <> 0 then
                        for xx in 0 .. n - 1 do
                            plane.[row + xx] <-
                                uint16 (((32 - iFact) * refA.[rb + xx + iIdx + 1] + iFact * refA.[rb + xx + iIdx + 2] + 16) >>> 5)
                    else
                        for xx in 0 .. n - 1 do
                            plane.[row + xx] <- uint16 refA.[rb + xx + iIdx + 1]
                if mode = 26 && edgeFilterOk && not disableBoundary then
                    let t0 = src.[c + 1]
                    let corner = src.[c]
                    for yy in 0 .. n - 1 do
                        let v = t0 + ((src.[c - 1 - yy] - corner) >>> 1)
                        plane.[o + yy * stride] <- uint16 (if v < 0 then 0 elif v > maxVal then maxVal else v)
            else
                for k in 0 .. n do
                    refA.[rb + k] <- src.[c - k]
                if angle < 0 then
                    let last = (n * angle) >>> 5
                    if last < -1 then
                        let inv = invAngleT.[mode]
                        for k in last .. -1 do
                            refA.[rb + k] <- src.[c + ((k * inv + 128) >>> 8)]
                else
                    for k in n + 1 .. 2 * n do
                        refA.[rb + k] <- src.[c - k]
                for xx in 0 .. n - 1 do
                    let iIdx = ((xx + 1) * angle) >>> 5
                    let iFact = ((xx + 1) * angle) &&& 31
                    if iFact <> 0 then
                        for yy in 0 .. n - 1 do
                            plane.[o + yy * stride + xx] <-
                                uint16 (((32 - iFact) * refA.[rb + yy + iIdx + 1] + iFact * refA.[rb + yy + iIdx + 2] + 16) >>> 5)
                    else
                        for yy in 0 .. n - 1 do
                            plane.[o + yy * stride + xx] <- uint16 refA.[rb + yy + iIdx + 1]
                if mode = 10 && edgeFilterOk && not disableBoundary then
                    let l0 = src.[c - 1]
                    let corner = src.[c]
                    for xx in 0 .. n - 1 do
                        let v = l0 + ((src.[c + 1 + xx] - corner) >>> 1)
                        plane.[o + xx] <- uint16 (if v < 0 then 0 elif v > maxVal then maxVal else v)

    let predictIntra (cIdx: int) (xTb: int) (yTb: int) (log2: int) (mode: int) =
        if Profile.Enabled then
            let t0 = Profile.now ()
            predictIntraImpl cIdx xTb yTb log2 mode
            Profile.Predict <- Profile.Predict + (Profile.now () - t0)
        else predictIntraImpl cIdx xTb yTb log2 mode

    // ------------------------------------------------------------------------------------------
    // QP handling.

    let wrapQp (pred: int) (delta: int) : int =
        ((pred + delta + 52 + 2 * qpBdOffY) % (52 + qpBdOffY)) - qpBdOffY

    let computeQpPred () =
        let ctbMask = ctbSize - 1
        let qA =
            if (qgX &&& ctbMask) <> 0 then int pic.QpY.[(qgY >>> log2MinCb) * minCbW + ((qgX - 1) >>> log2MinCb)]
            else lastCuQpY
        let qB =
            if (qgY &&& ctbMask) <> 0 then int pic.QpY.[((qgY - 1) >>> log2MinCb) * minCbW + (qgX >>> log2MinCb)]
            else lastCuQpY
        qpYPred <- (qA + qB + 1) >>> 1
        qpPredValid <- true

    let chromaQp (cIdx: int) : int =
        let off =
            if cIdx = 1 then pps.CbQpOffset + hdr.SliceCbQpOffset + cuQpOffsetCb
            else pps.CrQpOffset + hdr.SliceCrQpOffset + cuQpOffsetCr
        let qPi = max (-qpBdOffC) (min 57 (curQpY + off))
        let qPc = if chromaType = 1 then HevcFilter.chromaQpTable qPi else min qPi 51
        qPc + qpBdOffC

    // ------------------------------------------------------------------------------------------
    // residual_coding (7.3.8.11): parse and dequantise into `coeffs`.

    let decodeRemaining (rice: int) : int =
        let mutable prefix = 0
        while prefix < 32 && decodeBypass () = 1 do
            prefix <- prefix + 1
        if prefix > 28 then invalid "hevc: coeff_abs_level_remaining too long"
        if prefix <= 3 then (prefix <<< rice) + decodeBypassBits rice
        else
            let nb = prefix - 3 + rice
            (((1 <<< (prefix - 3)) + 3 - 1) <<< rice) + decodeBypassBits nb

    /// Parse the coefficients of one transform block (log2, cIdx) into `coeffs` (zeroed by the caller).
    /// qp is Qp' of the component. predMode is the intra prediction mode used for the scan.
    let residualCoding (log2: int) (cIdx: int) (qp: int) (predMode: int) =
        let n = 1 <<< log2
        tuTransformSkip <- false
        if pps.TransformSkipEnabled && not cuBypass && log2 <= log2MaxTsSize then
            tuTransformSkip <- decodeBin (Ctx.TransformSkip + (if cIdx > 0 then 1 else 0)) = 1
        // last significant coefficient
        let cMax = (log2 <<< 1) - 1
        let ctxOffset, ctxShift =
            if cIdx = 0 then 3 * (log2 - 2) + ((log2 - 1) >>> 2), (log2 + 1) >>> 2
            else 15, log2 - 2
        let mutable lastXPrefix = 0
        while lastXPrefix < cMax && decodeBin (Ctx.LastX + ctxOffset + (lastXPrefix >>> ctxShift)) = 1 do
            lastXPrefix <- lastXPrefix + 1
        let mutable lastYPrefix = 0
        while lastYPrefix < cMax && decodeBin (Ctx.LastY + ctxOffset + (lastYPrefix >>> ctxShift)) = 1 do
            lastYPrefix <- lastYPrefix + 1
        let mutable lastX = lastXPrefix
        if lastXPrefix > 3 then
            let nb = (lastXPrefix >>> 1) - 1
            lastX <- (1 <<< nb) * (2 + (lastXPrefix &&& 1)) + decodeBypassBits nb
        let mutable lastY = lastYPrefix
        if lastYPrefix > 3 then
            let nb = (lastYPrefix >>> 1) - 1
            lastY <- (1 <<< nb) * (2 + (lastYPrefix &&& 1)) + decodeBypassBits nb
        // scan index
        let scanIdx =
            if log2 = 2 || (log2 = 3 && cIdx = 0) || (log2 = 3 && chromaType = 3) then
                if predMode >= 6 && predMode <= 14 then 2
                elif predMode >= 22 && predMode <= 30 then 1
                else 0
            else 0
        if scanIdx = 2 then
            let t = lastX
            lastX <- lastY
            lastY <- t
        if lastX < 0 || lastY < 0 || lastX >= n || lastY >= n then invalid "hevc: last significant coefficient outside the block"
        let sbLog2 = log2 - 2
        let sbSize = 1 <<< sbLog2
        let sbScanX = scanXs.[scanIdx * 4 + sbLog2]
        let sbScanY = scanYs.[scanIdx * 4 + sbLog2]
        let posScanX = scanXs.[scanIdx * 4 + 2]
        let posScanY = scanYs.[scanIdx * 4 + 2]
        let lastSubBlock = int scanInv.[scanIdx * 4 + sbLog2].[(lastY >>> 2) * sbSize + (lastX >>> 2)]
        let lastScanPos = int scanInv.[scanIdx * 4 + 2].[(lastY &&& 3) * 4 + (lastX &&& 3)]
        for i in 0 .. 63 do
            csbf.[i] <- 0uy
        // dequantisation parameters
        let bdShift = (if cIdx = 0 then bdY else bdC) + log2 - 5
        let addQ = 1 <<< (bdShift - 1)
        let scaleBase = levelScale.[qp % 6] <<< (qp / 6)
        let factors =
            match scalingFactors with
            | Some f when not (tuTransformSkip && n > 4) -> f.[log2 - 2].[cIdx]
            | _ -> null
        let flatScale = 16 * scaleBase
        let maxSafeFlat = 0x7FFFFFFF / flatScale - 1
        let signHidingEnabled = pps.SignDataHidingEnabled
        let tsOrBypass = tuTransformSkip || cuBypass
        let noSignHide =
            cuBypass
            || (implicitRdpcm && tuTransformSkip && (predMode = 10 || predMode = 26))
        let sbType = (if cIdx = 0 then 2 else 0) + (if tsOrBypass then 1 else 0)
        let mutable prevG1 = 1
        maxX <- 0
        maxY <- 0
        for i in lastSubBlock .. -1 .. 0 do
            let xS = int sbScanX.[i]
            let yS = int sbScanY.[i]
            let mutable inferSbDc = false
            let mutable coded = true
            if i < lastSubBlock && i > 0 then
                let right = if xS < sbSize - 1 then int csbf.[yS * 8 + xS + 1] else 0
                let below = if yS < sbSize - 1 then int csbf.[(yS + 1) * 8 + xS] else 0
                let c = (if (right ||| below) <> 0 then 1 else 0) + (if cIdx > 0 then 2 else 0)
                coded <- decodeBin (Ctx.CodedSubBlock + c) = 1
                inferSbDc <- true
            if coded then
                csbf.[yS * 8 + xS] <- 1uy
                let prevCsbf =
                    (if xS < sbSize - 1 then int csbf.[yS * 8 + xS + 1] else 0)
                    ||| ((if yS < sbSize - 1 then int csbf.[(yS + 1) * 8 + xS] else 0) <<< 1)
                // The terms of the sig_coeff_flag context that are constant within the sub-block.
                let patBase = prevCsbf <<< 4
                let sigAdd =
                    (if cIdx = 0 then
                        (if xS > 0 || yS > 0 then 3 else 0) + (if log2 = 3 then (if scanIdx = 0 then 9 else 15) else 21)
                     else 27 + (if log2 = 3 then 9 else 12))
                let mutable nSig = 0
                let mutable startN = 15
                if i = lastSubBlock then
                    sigList.[0] <- lastScanPos
                    nSig <- 1
                    startN <- lastScanPos - 1
                for nn in startN .. -1 .. 0 do
                    if nn > 0 || not inferSbDc then
                        let xP = int posScanX.[nn]
                        let yP = int posScanY.[nn]
                        let ctxInc =
                            if tsContext && tsOrBypass then (if cIdx = 0 then 42 else 16 + 27)
                            elif log2 = 2 then (if cIdx = 0 then int sigMap4.[(yP <<< 2) + xP] else 27 + int sigMap4.[(yP <<< 2) + xP])
                            elif xS = 0 && yS = 0 && nn = 0 then (if cIdx = 0 then 0 else 27)
                            else int sigPat.[patBase + (yP <<< 2) + xP] + sigAdd
                        if decodeBin (Ctx.SigCoeff + ctxInc) = 1 then
                            sigList.[nSig] <- nn
                            nSig <- nSig + 1
                            inferSbDc <- false
                    else
                        // n = 0 with inferred significance
                        sigList.[nSig] <- 0
                        nSig <- nSig + 1
                if nSig > 0 then
                    // greater1 flags
                    let mutable ctxSet = if i = 0 || cIdx > 0 then 0 else 2
                    if prevG1 = 0 then ctxSet <- ctxSet + 1
                    let mutable g1Ctx = 1
                    let numG1 = if nSig < 8 then nSig else 8
                    let mutable firstG1 = -1
                    let mutable escape = nSig > 8
                    for k in 0 .. numG1 - 1 do
                        let f = decodeBin (Ctx.Greater1 + ctxSet * 4 + g1Ctx + (if cIdx > 0 then 16 else 0))
                        absLevel.[k] <- 1 + f
                        if f = 1 then
                            g1Ctx <- 0
                            if firstG1 < 0 then firstG1 <- k
                        elif g1Ctx > 0 && g1Ctx < 3 then g1Ctx <- g1Ctx + 1
                    for k in numG1 .. nSig - 1 do
                        absLevel.[k] <- 1
                    prevG1 <- g1Ctx
                    if firstG1 >= 0 then
                        let f2 = decodeBin (Ctx.Greater2 + ctxSet + (if cIdx > 0 then 4 else 0))
                        if f2 = 1 then absLevel.[firstG1] <- 3
                    // signs
                    let lastSigScanPos = sigList.[0]
                    let firstSigScanPos = sigList.[nSig - 1]
                    let hidden = signHidingEnabled && not noSignHide && (lastSigScanPos - firstSigScanPos > 3)
                    let nSign = if hidden then nSig - 1 else nSig
                    let signBits = decodeBypassBits nSign <<< (if hidden then 1 else 0)
                    // remaining levels
                    let mutable rice = if persistentRice then statCoeff.[sbType] / 4 else 0
                    let mutable firstRem = true
                    let mutable sumAbs = 0
                    for k in 0 .. nSig - 1 do
                        let b = absLevel.[k]
                        let threshold =
                            if k < 8 then (if k = firstG1 then 3 else 2) else 1
                        let mutable lvl = b
                        if b = threshold then
                            let rem = decodeRemaining rice
                            lvl <- b + rem
                            if persistentRice && firstRem then
                                let st = statCoeff.[sbType]
                                if rem >= (3 <<< (st / 4)) then statCoeff.[sbType] <- st + 1
                                elif 2 * rem < (1 <<< (st / 4)) && st > 0 then statCoeff.[sbType] <- st - 1
                            firstRem <- false
                            if lvl > 3 * (1 <<< rice) then
                                rice <- if persistentRice then rice + 1 else min (rice + 1) 4
                        sumAbs <- sumAbs + lvl
                        let nn = sigList.[k]
                        let neg =
                            if hidden && k = nSig - 1 then (sumAbs &&& 1) = 1
                            else ((signBits >>> (nSig - 1 - k)) &&& 1) = 1
                        let xC = (xS <<< 2) + int posScanX.[nn]
                        let yC = (yS <<< 2) + int posScanY.[nn]
                        let mutable v = if neg then -lvl else lvl
                        if v > 32767 then v <- 32767
                        elif v < -32768 then v <- -32768
                        if not cuBypass then
                            let d =
                                if isNull factors then
                                    if v <= maxSafeFlat && v >= -maxSafeFlat then (v * flatScale + addQ) >>> bdShift
                                    else int ((int64 v * int64 flatScale + int64 addQ) >>> bdShift)
                                else
                                    int ((int64 v * int64 (factors.[yC * n + xC] * scaleBase) + int64 addQ) >>> bdShift)
                            v <- if d < -32768 then -32768 elif d > 32767 then 32767 else d
                        coeffs.[yC * n + xC] <- v
                        if xC > maxX then maxX <- xC
                        if yC > maxY then maxY <- yC

    // ------------------------------------------------------------------------------------------
    // Residual reconstruction.

    /// Turn the coefficients in `coeffs` into residual samples in `res` (8.6.2 .. 8.6.4).
    let computeResidual (log2: int) (cIdx: int) (predMode: int) =
        let n = 1 <<< log2
        let bd = if cIdx = 0 then bdY else bdC
        let total = n * n
        let rotate = tsRotation && n = 4 && (cuBypass || tuTransformSkip)
        if rotate then
            for i in 0 .. 7 do
                let t = coeffs.[i]
                coeffs.[i] <- coeffs.[15 - i]
                coeffs.[15 - i] <- t
        let rdpcmDir =
            if implicitRdpcm && (cuBypass || tuTransformSkip) then
                (if predMode = 10 then 1 elif predMode = 26 then 2 else 0)
            else 0
        if cuBypass then
            for i in 0 .. total - 1 do
                res.[i] <- coeffs.[i]
        elif tuTransformSkip then
            let bdShift = 20 - bd
            let tsShift = 5 + log2
            let add = 1 <<< (bdShift - 1)
            for i in 0 .. total - 1 do
                res.[i] <- ((coeffs.[i] <<< tsShift) + add) >>> bdShift
        elif cIdx = 0 && n = 4 then
            inverseDst coeffs res (20 - bd)
        else
            inverseDct scratch log2 coeffs maxX maxY res (20 - bd)
        if rdpcmDir = 1 then
            for y in 0 .. n - 1 do
                for x in 1 .. n - 1 do
                    res.[y * n + x] <- res.[y * n + x] + res.[y * n + x - 1]
        elif rdpcmDir = 2 then
            for y in 1 .. n - 1 do
                for x in 0 .. n - 1 do
                    res.[y * n + x] <- res.[y * n + x] + res.[(y - 1) * n + x]

    let addResidual (cIdx: int) (xTb: int) (yTb: int) (log2: int) =
        let n = 1 <<< log2
        let plane = planeOf cIdx
        let stride = if cIdx = 0 then picW else cw
        let maxVal = (1 <<< (if cIdx = 0 then bdY else bdC)) - 1
        for y in 0 .. n - 1 do
            let row = (yTb + y) * stride + xTb
            for x in 0 .. n - 1 do
                let v = int plane.[row + x] + res.[y * n + x]
                plane.[row + x] <- uint16 (if v < 0 then 0 elif v > maxVal then maxVal else v)

    /// Decode (when cbf) and reconstruct one transform block of component cIdx at (xTb, yTb) in component samples.
    let reconstructBlock (cIdx: int) (xTb: int) (yTb: int) (log2: int) (cbf: bool) (predMode: int) (keepLuma: bool) =
        let n = 1 <<< log2
        let ccp = cIdx > 0 && resScaleVal <> 0
        if cbf then
            Array.fill coeffs 0 (n * n) 0
            let qp = if cIdx = 0 then curQpY + qpBdOffY else chromaQp cIdx
            let t0 = if Profile.Enabled then Profile.now () else 0L
            residualCoding log2 cIdx qp predMode
            let t1 = if Profile.Enabled then Profile.now () else 0L
            computeResidual log2 cIdx predMode
            if Profile.Enabled then
                Profile.Parse <- Profile.Parse + (t1 - t0)
                Profile.Transform <- Profile.Transform + (Profile.now () - t1)
        elif ccp then
            Array.fill res 0 (n * n) 0
        if cbf || ccp then
            if cIdx = 0 && keepLuma then
                for i in 0 .. n * n - 1 do
                    resY.[i] <- res.[i]
            if ccp then
                for i in 0 .. n * n - 1 do
                    res.[i] <- res.[i] + ((resScaleVal * ((resY.[i] <<< bdC) >>> bdY)) >>> 3)
            addResidual cIdx xTb yTb log2
        elif cIdx = 0 && keepLuma then
            Array.fill resY 0 (n * n) 0

    // ------------------------------------------------------------------------------------------
    // Transform tree.

    let markEdges (x0: int) (y0: int) (size: int) =
        if edgeMarking then
            let doLeft = (x0 &&& 7) = 0 && (x0 > cuX || leftEdgeOk)
            let doTop = (y0 &&& 7) = 0 && (y0 > cuY || topEdgeOk)
            if doLeft then
                let col = x0 >>> 2
                for r in (y0 >>> 2) .. ((y0 + size) >>> 2) - 1 do
                    pic.VEdge.[r * w4 + col] <- 1uy
            if doTop then
                let row = (y0 >>> 2) * w4
                for cc in (x0 >>> 2) .. ((x0 + size) >>> 2) - 1 do
                    pic.HEdge.[row + cc] <- 1uy

    let parseCuQpDelta () =
        let mutable v = 0
        if decodeBin Ctx.CuQpDeltaAbs = 1 then
            v <- 1
            while v < 5 && decodeBin (Ctx.CuQpDeltaAbs + 1) = 1 do
                v <- v + 1
            if v = 5 then
                let mutable k = 0
                while k < 30 && decodeBypass () = 1 do
                    v <- v + (1 <<< k)
                    k <- k + 1
                v <- v + decodeBypassBits k
        if v > 0 && decodeBypass () = 1 then v <- -v
        let lim = qpBdOffY / 2
        if v < -(26 + lim) || v > 25 + lim then invalid "hevc: CuQpDeltaVal out of range"
        cuQpDeltaVal <- v
        isCuQpDeltaCoded <- true
        curQpY <- wrapQp qpYPred cuQpDeltaVal

    let parseCrossComponent (c: int) =
        // log2_res_scale_abs_plus1
        let mutable v = 0
        while v < 4 && decodeBin (Ctx.ResScaleAbs + 4 * c + v) = 1 do
            v <- v + 1
        if v = 0 then resScaleVal <- 0
        else
            let sign = decodeBin (Ctx.ResScaleSign + c)
            resScaleVal <- (1 <<< (v - 1)) * (1 - 2 * sign)

    let chromaPartIndex (x0: int) (y0: int) : int =
        if cuNxN && chromaType = 3 then
            let half = 1 <<< (cuLog2 - 1)
            (if y0 - cuY >= half then 2 else 0) + (if x0 - cuX >= half then 1 else 0)
        else 0

    let transformUnit (x0: int) (y0: int) (xBase: int) (yBase: int) (log2: int) (blkIdx: int)
                      (cbfLuma: bool) (cbfCb: int) (cbfCr: int) =
        let cbfChroma = (cbfCb ||| cbfCr) <> 0
        if cbfLuma || cbfChroma then
            if pps.CuQpDeltaEnabled && not isCuQpDeltaCoded then parseCuQpDelta ()
            if hdr.CuChromaQpOffsetEnabled && cbfChroma && not cuBypass && not isCuChromaQpOffsetCoded then
                let flag = decodeBin Ctx.CuChromaQpOffsetFlag = 1
                isCuChromaQpOffsetCoded <- true
                match ppsRange with
                | Some e when flag ->
                    let listLen = e.CbQpOffsetList.Length
                    let mutable idx = 0
                    if listLen > 1 then
                        while idx < listLen - 1 && decodeBin Ctx.CuChromaQpOffsetIdx = 1 do
                            idx <- idx + 1
                    cuQpOffsetCb <- e.CbQpOffsetList.[idx]
                    cuQpOffsetCr <- e.CrQpOffsetList.[idx]
                | _ ->
                    cuQpOffsetCb <- 0
                    cuQpOffsetCr <- 0
        markEdges x0 y0 (1 <<< log2)
        // luma
        let part = if cuNxN then (if y0 - cuY >= (1 <<< (cuLog2 - 1)) then 2 else 0) + (if x0 - cuX >= (1 <<< (cuLog2 - 1)) then 1 else 0) else 0
        let lumaMode = int pic.IntraMode.[(y0 >>> 2) * w4 + (x0 >>> 2)]
        predictIntra 0 x0 y0 log2 lumaMode
        resScaleVal <- 0
        reconstructBlock 0 x0 y0 log2 cbfLuma lumaMode ccpEnabled
        if chromaType <> 0 then
            if log2 > 2 || chromaType = 3 then
                let log2C = if chromaType = 3 then log2 else log2 - 1
                let cp = chromaPartIndex x0 y0
                let cMode = chromaModes.[cp]
                let xC = x0 / subW
                let yC = y0 / subH
                let nT = if chromaType = 2 then 2 else 1
                for cIdx in 1 .. 2 do
                    let cbf = if cIdx = 1 then cbfCb else cbfCr
                    resScaleVal <- 0
                    if ccpEnabled && cbfLuma && chromaSyntax.[cp] = 4 then parseCrossComponent (cIdx - 1)
                    for t in 0 .. nT - 1 do
                        let ty = yC + (t <<< log2C)
                        predictIntra cIdx xC ty log2C cMode
                        reconstructBlock cIdx xC ty log2C (((cbf >>> t) &&& 1) <> 0) cMode false
                resScaleVal <- 0
            elif blkIdx = 3 then
                let cMode = chromaModes.[0]
                let xC = xBase / subW
                let yC = yBase / subH
                let nT = if chromaType = 2 then 2 else 1
                for cIdx in 1 .. 2 do
                    let cbf = if cIdx = 1 then cbfCb else cbfCr
                    for t in 0 .. nT - 1 do
                        let ty = yC + (t <<< 2)
                        predictIntra cIdx xC ty 2 cMode
                        reconstructBlock cIdx xC ty 2 (((cbf >>> t) &&& 1) <> 0) cMode false

    let rec transformTree (x0: int) (y0: int) (xBase: int) (yBase: int) (log2: int) (depth: int) (blkIdx: int)
                          (parentCb: int) (parentCr: int) =
        let intraSplitNow = cuNxN && depth = 0
        let split =
            if log2 <= log2MaxTb && log2 > log2MinTb && depth < maxTrafoDepth && not intraSplitNow then
                decodeBin (Ctx.SplitTransform + 5 - log2) = 1
            else log2 > log2MaxTb || intraSplitNow
        let mutable cbfCb = 0
        let mutable cbfCr = 0
        if (log2 > 2 && chromaType <> 0) || chromaType = 3 then
            let second = chromaType = 2 && (not split || log2 = 3)
            if depth = 0 || (parentCb &&& 1) <> 0 then
                cbfCb <- decodeBin (Ctx.CbfChroma + depth)
                if second then cbfCb <- cbfCb ||| (decodeBin (Ctx.CbfChroma + depth) <<< 1)
            if depth = 0 || (parentCr &&& 1) <> 0 then
                cbfCr <- decodeBin (Ctx.CbfChroma + depth)
                if second then cbfCr <- cbfCr ||| (decodeBin (Ctx.CbfChroma + depth) <<< 1)
        elif depth > 0 && log2 = 2 then
            cbfCb <- parentCb
            cbfCr <- parentCr
        if split then
            let h = 1 <<< (log2 - 1)
            // A split node's single flag covers all children (bit 0 gates the children's flags).
            transformTree x0 y0 x0 y0 (log2 - 1) (depth + 1) 0 cbfCb cbfCr
            transformTree (x0 + h) y0 x0 y0 (log2 - 1) (depth + 1) 1 cbfCb cbfCr
            transformTree x0 (y0 + h) x0 y0 (log2 - 1) (depth + 1) 2 cbfCb cbfCr
            transformTree (x0 + h) (y0 + h) x0 y0 (log2 - 1) (depth + 1) 3 cbfCb cbfCr
        else
            let cbfLuma = decodeBin (Ctx.CbfLuma + (if depth = 0 then 1 else 0)) = 1
            transformUnit x0 y0 xBase yBase log2 blkIdx cbfLuma cbfCb cbfCr

    // ------------------------------------------------------------------------------------------
    // Coding unit.

    let fillMinCb (arr: byte[]) (x0: int) (y0: int) (size: int) (v: byte) =
        let cx0 = x0 >>> log2MinCb
        let cy0 = y0 >>> log2MinCb
        let cnt = size >>> log2MinCb
        for y in cy0 .. cy0 + cnt - 1 do
            for x in cx0 .. cx0 + cnt - 1 do
                arr.[y * minCbW + x] <- v

    let fillIntraMode (x0: int) (y0: int) (size: int) (mode: int) =
        for y in (y0 >>> 2) .. ((y0 + size) >>> 2) - 1 do
            for x in (x0 >>> 2) .. ((x0 + size) >>> 2) - 1 do
                pic.IntraMode.[y * w4 + x] <- byte mode

    let deriveLumaMode (xPb: int) (yPb: int) (prevFlag: bool) (mpmIdx: int) (rem: int) : int =
        let candA =
            if available xPb yPb (xPb - 1) yPb then int pic.IntraMode.[(yPb >>> 2) * w4 + ((xPb - 1) >>> 2)] else 1
        let candB =
            if yPb - 1 < ((yPb >>> log2Ctb) <<< log2Ctb) then 1
            elif available xPb yPb xPb (yPb - 1) then int pic.IntraMode.[((yPb - 1) >>> 2) * w4 + (xPb >>> 2)]
            else 1
        let mutable c0 = 0
        let mutable c1 = 0
        let mutable c2 = 0
        if candA = candB then
            if candA < 2 then
                c0 <- 0
                c1 <- 1
                c2 <- 26
            else
                c0 <- candA
                c1 <- 2 + ((candA + 29) % 32)
                c2 <- 2 + ((candA - 2 + 1) % 32)
        else
            c0 <- candA
            c1 <- candB
            c2 <- if candA <> 0 && candB <> 0 then 0 elif candA <> 1 && candB <> 1 then 1 else 26
        if prevFlag then (if mpmIdx = 0 then c0 elif mpmIdx = 1 then c1 else c2)
        else
            // sort ascending
            if c0 > c1 then
                let t = c0
                c0 <- c1
                c1 <- t
            if c0 > c2 then
                let t = c0
                c0 <- c2
                c2 <- t
            if c1 > c2 then
                let t = c1
                c1 <- c2
                c2 <- t
            let mutable m = rem
            if m >= c0 then m <- m + 1
            if m >= c1 then m <- m + 1
            if m >= c2 then m <- m + 1
            m

    let readPcmSamples (x0: int) (y0: int) (log2: int) (p: PcmParams) =
        // bit reader over data starting at pos
        let mutable bitPos = pos * 8
        let readBits (nb: int) : int =
            let mutable v = 0
            for _ in 1 .. nb do
                let byteIdx = bitPos >>> 3
                if byteIdx >= fin then truncated ()
                v <- (v <<< 1) ||| ((int data.[byteIdx] >>> (7 - (bitPos &&& 7))) &&& 1)
                bitPos <- bitPos + 1
            v
        let n = 1 <<< log2
        for y in 0 .. n - 1 do
            for x in 0 .. n - 1 do
                let v = readBits p.BitDepthLuma
                planeY.[(y0 + y) * picW + x0 + x] <- uint16 (v <<< (bdY - p.BitDepthLuma))
        if chromaType <> 0 then
            let wC = n / subW
            let hC = n / subH
            let xC = x0 / subW
            let yC = y0 / subH
            for c in 1 .. 2 do
                let plane = planeOf c
                for y in 0 .. hC - 1 do
                    for x in 0 .. wC - 1 do
                        let v = readBits p.BitDepthChroma
                        plane.[(yC + y) * cw + xC + x] <- uint16 (v <<< (bdC - p.BitDepthChroma))
        let endByte = (bitPos + 7) >>> 3
        initCabac endByte

    let codingUnit (x0: int) (y0: int) (log2: int) (depth: int) =
        cuX <- x0
        cuY <- y0
        cuLog2 <- log2
        let size = 1 <<< log2
        if pps.CuQpDeltaEnabled then
            if not qpPredValid then computeQpPred ()
            curQpY <- wrapQp qpYPred cuQpDeltaVal
        cuBypass <- pps.TransquantBypassEnabled && decodeBin Ctx.TransquantBypass = 1
        cuNxN <- false
        if log2 = log2MinCb then cuNxN <- decodeBin Ctx.PartMode = 0
        fillMinCb pic.CtDepth x0 y0 size (byte depth)
        // Deblocking edges of the coding block boundary.
        edgeMarking <- not hdr.DeblockingFilterDisabled
        if edgeMarking then
            pic.AnyDeblock <- true
            leftEdgeOk <-
                x0 > 0
                && (let nb = (y0 >>> log2Ctb) * ctbW + ((x0 - 1) >>> log2Ctb)
                    (pic.CtbSliceAddr.[nb] = sliceAddrRs || hdr.LoopFilterAcrossSlicesEnabled)
                    && (lay.TileId.[nb] = curTileId || pps.LoopFilterAcrossTilesEnabled))
            topEdgeOk <-
                y0 > 0
                && (let nb = ((y0 - 1) >>> log2Ctb) * ctbW + (x0 >>> log2Ctb)
                    (pic.CtbSliceAddr.[nb] = sliceAddrRs || hdr.LoopFilterAcrossSlicesEnabled)
                    && (lay.TileId.[nb] = curTileId || pps.LoopFilterAcrossTilesEnabled))
        let mutable isPcm = false
        match pcm with
        | Some p when not cuNxN && log2 >= p.Log2MinCbSize && log2 <= p.Log2MaxCbSize ->
            isPcm <- decodeTerminate () = 1
        | _ -> ()
        if isPcm then
            let p = pcm.Value
            fillIntraMode x0 y0 size 1
            if edgeMarking then markEdges x0 y0 size
            readPcmSamples x0 y0 log2 p
            if p.LoopFilterDisabled then fillMinCb pic.NoFilter x0 y0 size 1uy
        else
            let nParts = if cuNxN then 4 else 1
            let pbSize = if cuNxN then size >>> 1 else size
            let prevFlags = Array.zeroCreate<bool> 4
            for i in 0 .. nParts - 1 do
                prevFlags.[i] <- decodeBin Ctx.PrevIntraLumaPred = 1
            let lumaModes = Array.zeroCreate<int> 4
            for i in 0 .. nParts - 1 do
                let xPb = x0 + (i &&& 1) * pbSize
                let yPb = y0 + (i >>> 1) * pbSize
                let mutable mpmIdx = 0
                let mutable rem = 0
                if prevFlags.[i] then
                    if decodeBypass () = 1 then
                        mpmIdx <- if decodeBypass () = 1 then 2 else 1
                else rem <- decodeBypassBits 5
                let m = deriveLumaMode xPb yPb prevFlags.[i] mpmIdx rem
                lumaModes.[i] <- m
                fillIntraMode xPb yPb pbSize m
            if chromaType <> 0 then
                let nChroma = if chromaType = 3 && cuNxN then 4 else 1
                for i in 0 .. nChroma - 1 do
                    let mutable s = 4
                    if decodeBin Ctx.IntraChromaPredMode = 1 then s <- decodeBypassBits 2
                    chromaSyntax.[i] <- s
                    let x = lumaModes.[i]
                    let mutable m =
                        match s with
                        | 0 -> if x = 0 then 34 else 0
                        | 1 -> if x = 26 then 34 else 26
                        | 2 -> if x = 10 then 34 else 10
                        | 3 -> if x = 1 then 34 else 1
                        | _ -> x
                    if chromaType = 2 then m <- mode422.[m]
                    chromaModes.[i] <- m
                if nChroma = 1 then
                    for i in 1 .. 3 do
                        chromaModes.[i] <- chromaModes.[0]
                        chromaSyntax.[i] <- chromaSyntax.[0]
            maxTrafoDepth <- sps.MaxTransformHierarchyDepthIntra + (if cuNxN then 1 else 0)
            transformTree x0 y0 x0 y0 log2 0 0 0 0
        if cuBypass then fillMinCb pic.NoFilter x0 y0 size 1uy
        // QpY of the coding unit
        let qpb = sbyte curQpY
        let cx0 = x0 >>> log2MinCb
        let cy0 = y0 >>> log2MinCb
        let cnt = size >>> log2MinCb
        for y in cy0 .. cy0 + cnt - 1 do
            for x in cx0 .. cx0 + cnt - 1 do
                pic.QpY.[y * minCbW + x] <- qpb
        lastCuQpY <- curQpY
        cuCount <- cuCount + 1

    let rec codingQuadtree (x0: int) (y0: int) (log2: int) (depth: int) =
        let size = 1 <<< log2
        let split =
            if x0 + size <= picW && y0 + size <= picH && log2 > log2MinCb then
                let mutable inc = 0
                if available x0 y0 (x0 - 1) y0 && int pic.CtDepth.[(y0 >>> log2MinCb) * minCbW + ((x0 - 1) >>> log2MinCb)] > depth then
                    inc <- inc + 1
                if available x0 y0 x0 (y0 - 1) && int pic.CtDepth.[((y0 - 1) >>> log2MinCb) * minCbW + (x0 >>> log2MinCb)] > depth then
                    inc <- inc + 1
                decodeBin (Ctx.SplitCu + inc) = 1
            else log2 > log2MinCb
        if pps.CuQpDeltaEnabled && log2 >= log2MinCuQpDeltaSize then
            isCuQpDeltaCoded <- false
            cuQpDeltaVal <- 0
            qpPredValid <- false
            qgX <- x0
            qgY <- y0
        if hdr.CuChromaQpOffsetEnabled && log2 >= log2MinCuChromaQpOffsetSize then
            isCuChromaQpOffsetCoded <- false
        if split then
            let h = size >>> 1
            codingQuadtree x0 y0 (log2 - 1) (depth + 1)
            if x0 + h < picW then codingQuadtree (x0 + h) y0 (log2 - 1) (depth + 1)
            if y0 + h < picH then codingQuadtree x0 (y0 + h) (log2 - 1) (depth + 1)
            if x0 + h < picW && y0 + h < picH then codingQuadtree (x0 + h) (y0 + h) (log2 - 1) (depth + 1)
        else codingUnit x0 y0 log2 depth

    // ------------------------------------------------------------------------------------------
    // SAO syntax and the CTU loop.

    let parseSao (rs: int) (rx: int) (ry: int) =
        let lumaOn = hdr.SaoLuma
        let chromaOn = hdr.SaoChroma && chromaType <> 0
        let mutable mergeLeft = false
        let mutable mergeUp = false
        if rx > 0 then
            let leftInSlice = rs > sliceAddrRs && pic.CtbSliceAddr.[rs - 1] = sliceAddrRs
            let leftInTile = lay.TileId.[rs - 1] = curTileId
            if leftInSlice && leftInTile then mergeLeft <- decodeBin Ctx.SaoMerge = 1
        if ry > 0 && not mergeLeft then
            let upInSlice = (rs - ctbW) >= sliceAddrRs && pic.CtbSliceAddr.[rs - ctbW] = sliceAddrRs
            let upInTile = lay.TileId.[rs - ctbW] = curTileId
            if upInSlice && upInTile then mergeUp <- decodeBin Ctx.SaoMerge = 1
        if mergeLeft || mergeUp then
            let src = if mergeLeft then rs - 1 else rs - ctbW
            for c in 0 .. 2 do
                pic.SaoType.[rs * 3 + c] <- pic.SaoType.[src * 3 + c]
                pic.SaoBandOrClass.[rs * 3 + c] <- pic.SaoBandOrClass.[src * 3 + c]
                for k in 0 .. 3 do
                    pic.SaoOffsets.[(rs * 3 + c) * 4 + k] <- pic.SaoOffsets.[(src * 3 + c) * 4 + k]
        else
            let mutable typeChroma = 0
            let mutable classChroma = 0
            for c in 0 .. (if chromaType <> 0 then 2 else 0) do
                if (c = 0 && lumaOn) || (c > 0 && chromaOn) then
                    let mutable typ = 0
                    if c = 2 then typ <- typeChroma
                    else
                        if decodeBin Ctx.SaoType = 1 then typ <- if decodeBypass () = 1 then 2 else 1
                        if c = 1 then typeChroma <- typ
                    pic.SaoType.[rs * 3 + c] <- byte typ
                    if typ <> 0 then
                        pic.AnySao <- true
                        let bd = if c = 0 then bdY else bdC
                        let cMax = (1 <<< ((min bd 10) - 5)) - 1
                        let scale = if c = 0 then saoShiftY else saoShiftC
                        let offs = Array.zeroCreate<int> 4
                        for k in 0 .. 3 do
                            let mutable v = 0
                            while v < cMax && decodeBypass () = 1 do
                                v <- v + 1
                            offs.[k] <- v
                        if typ = 1 then
                            for k in 0 .. 3 do
                                if offs.[k] <> 0 && decodeBypass () = 1 then offs.[k] <- -offs.[k]
                            pic.SaoBandOrClass.[rs * 3 + c] <- byte (decodeBypassBits 5)
                        else
                            offs.[2] <- -offs.[2]
                            offs.[3] <- -offs.[3]
                            if c = 0 then pic.SaoBandOrClass.[rs * 3 + c] <- byte (decodeBypassBits 2)
                            elif c = 1 then
                                classChroma <- decodeBypassBits 2
                                pic.SaoBandOrClass.[rs * 3 + c] <- byte classChroma
                            else pic.SaoBandOrClass.[rs * 3 + c] <- byte classChroma
                        for k in 0 .. 3 do
                            pic.SaoOffsets.[(rs * 3 + c) * 4 + k] <- int16 (offs.[k] <<< scale)
                else pic.SaoType.[rs * 3 + c] <- 0uy

    let decodeCtu (rs: int) (rx: int) (ry: int) =
        pic.CtbSliceAddr.[rs] <- sliceAddrRs
        pic.CtbBetaOffset.[rs] <- sbyte hdr.BetaOffsetDiv2
        pic.CtbTcOffset.[rs] <- sbyte hdr.TcOffsetDiv2
        pic.CtbLfAcrossSlices.[rs] <- if hdr.LoopFilterAcrossSlicesEnabled then 1uy else 0uy
        if hdr.SaoLuma || hdr.SaoChroma then parseSao rs rx ry
        codingQuadtree (rx <<< log2Ctb) (ry <<< log2Ctb) log2Ctb 0
        pic.CtbDecoded.[rs] <- 1uy

    member _.CtuCount = cuCount

    /// Decode one slice segment. `rbsp` is the unescaped NAL payload, `h` its header.
    member _.DecodeSegment(rbsp: byte[], h: SliceHeader) : unit =
        data <- rbsp
        fin <- rbsp.Length
        overrun <- 0
        hdr <- h
        sliceQp <- h.SliceQpY
        curQpY <- sliceQp
        let nCtb = lay.NumCtbs
        let startRs = h.SegmentAddress
        if startRs >= nCtb then invalid "hevc: slice_segment_address beyond the picture"
        let mutable ts = lay.RsToTs.[startRs]
        if not h.DependentSliceSegment then
            sliceAddrRs <- startRs
            lastCuQpY <- sliceQp
            cuQpOffsetCb <- 0
            cuQpOffsetCr <- 0
        let wpp = pps.EntropyCodingSyncEnabled
        let colBd = lay.ColBd
        let rowBd = lay.RowBd
        initCabac h.DataStart
        let mutable first = true
        let mutable finished = false
        while not finished do
            let rs = lay.TsToRs.[ts]
            let rx = rs % ctbW
            let ry = rs / ctbW
            curTileId <- lay.TileId.[rs]
            let tileCol = curTileId % pps.NumTileColumns
            let tileRow = curTileId / pps.NumTileColumns
            let firstInTile = rx = colBd.[tileCol] && ry = rowBd.[tileRow]
            let firstInTileRow = rx = colBd.[tileCol]
            if first || firstInTile || (wpp && firstInTileRow) then
                // Context initialisation (9.3.1).
                pic.CtbSliceAddr.[rs] <- sliceAddrRs
                if firstInTile then
                    initContexts ()
                    lastCuQpY <- sliceQp
                elif wpp && firstInTileRow then
                    let tr = if rx + 1 < ctbW && ry > 0 then (ry - 1) * ctbW + rx + 1 else -1
                    if tr >= 0 && pic.CtbSliceAddr.[tr] = sliceAddrRs && lay.TileId.[tr] = curTileId then
                        Array.blit wppModels 0 models 0 Ctx.Count
                        Array.blit wppStat 0 statCoeff 0 4
                    else initContexts ()
                    lastCuQpY <- sliceQp
                elif h.DependentSliceSegment then
                    Array.blit dsModels 0 models 0 Ctx.Count
                    Array.blit dsStat 0 statCoeff 0 4
                else initContexts ()
                first <- false
            if overrun > 8 then truncated ()
            decodeCtu rs rx ry
            // WPP storage after the second CTB of a row of a tile.
            if wpp && rx = colBd.[tileCol] + 1 then
                Array.blit models 0 wppModels 0 Ctx.Count
                Array.blit statCoeff 0 wppStat 0 4
            let endOfSegment = decodeTerminate () = 1
            ts <- ts + 1
            if endOfSegment then
                if pps.DependentSliceSegmentsEnabled then
                    Array.blit models 0 dsModels 0 Ctx.Count
                    Array.blit statCoeff 0 dsStat 0 4
                finished <- true
            elif ts >= nCtb then invalid "hevc: slice data continues after the last CTB"
            else
                if overrun > 8 then truncated ()
                let nrs = lay.TsToRs.[ts]
                let nx = nrs % ctbW
                let nTile = lay.TileId.[nrs]
                let nTileCol = nTile % pps.NumTileColumns
                let newTile = nTile <> curTileId
                let newRow = wpp && nx = colBd.[nTileCol]
                if newTile || newRow then
                    // end_of_subset_one_bit and byte alignment; the next substream follows.
                    if decodeTerminate () <> 1 then invalid "hevc: end_of_subset_one_bit is not 1"
                    initCabac pos

/// Decode all slice segments of one picture and run the in-loop filters. Returns the picture and whether it is
/// incomplete (truncated or damaged slice data, missing slices).
let decodePicture (ctx: DecodeContext) (sps: Sps) (ppsOf: int -> Pps) (data: byte[])
                  (slices: (NalUnit * SliceHeader) list) : Picture * bool =
    if sps.SeparateColourPlane then unsupported "hevc: separate colour planes"
    if sps.RangeExt.ExtendedPrecisionProcessing then unsupported "hevc: extended_precision_processing"
    if sps.RangeExt.CabacBypassAlignmentEnabled then unsupported "hevc: cabac_bypass_alignment"
    (match sps.SccExt with
     | Some s when s.PaletteModeEnabled || s.CurrPicRefEnabled -> unsupported "hevc: screen content coding tools"
     | _ -> ())
    if sps.BitDepthLuma > 12 || sps.BitDepthChroma > 12 then unsupported "hevc: bit depth above 12"
    if sps.Log2MinTbSize < 2 || sps.Log2MaxTbSize > 5 then invalid "hevc: transform size"
    let first = List.head slices |> snd
    let pps = ppsOf first.PpsId
    let pic = Picture(ctx, sps, pps)
    let dec = SliceDecoder(ctx, pic)
    let t0 = if Profile.Enabled then Profile.now () else 0L
    let mutable partial = false
    let mutable decodedAny = false
    let mutable stop = false
    for (nal, h) in slices do
        if not stop then
            if h.PpsId <> first.PpsId then unsupported "hevc: slices of one picture with different PPS"
            let rbsp = Nal.unescape ctx data nal.PayloadStart nal.End
            try
                try
                    dec.DecodeSegment(rbsp.Data, h)
                with
                | DecodeFailure(LimitExceeded _ as e) -> fail e
                | DecodeFailure e ->
                    if dec.CtuCount = 0 then fail e
                    partial <- true
                    stop <- true
            finally
                ctx.Release(int64 rbsp.Data.Length)
    for ctb in 0 .. pic.Layout.NumCtbs - 1 do
        if pic.CtbDecoded.[ctb] = 0uy then partial <- true
    let t1 = if Profile.Enabled then Profile.now () else 0L
    HevcFilter.deblock pic
    let t2 = if Profile.Enabled then Profile.now () else 0L
    HevcFilter.sao pic
    if Profile.Enabled then
        Profile.Slice <- Profile.Slice + (t1 - t0)
        Profile.Deblock <- Profile.Deblock + (t2 - t1)
        Profile.Sao <- Profile.Sao + (Profile.now () - t2)
    pic, partial
