/// JPEG encoder: baseline sequential, 8 bit, Huffman coded, YCbCr 4:2:0 / 4:4:4 or one grey component.
///
/// Every step follows libjpeg(-turbo)'s defaults (what `cjpeg` writes), so that the output is the same bytes
/// as `cjpeg -quality q` for the same RGB input: the IJG quality scaling of the Annex K tables, jccolor.c's
/// fixed point RGB to YCbCr, jcsample.c's h2v2 box downsampling (bias 1, 2, 1, 2 ...), jcprepct.c's edge
/// replication, jccoefct.c's dummy blocks at the right and bottom edge, the accurate integer forward DCT
/// (jfdctint.c, "islow") and its quantisation, and either the Annex K Huffman tables or (with
/// `OptimizeHuffman`) jchuff.c's optimal tables (`cjpeg -optimize`).
///
/// All arithmetic is int32 (and one exact double reciprocal in the quantiser), so .NET and Fable (JavaScript)
/// write identical bytes. The encoder writes JFIF and, when asked, an ICC profile; never EXIF or other metadata.
module Rbt.Image.Formats.JpegEncode

open Rbt.Image
open Rbt.Image.Codecs

// ---- Tables -------------------------------------------------------------------------------

/// Annex K luminance quantisation table, natural order.
let private baseLuma : int[] =
    [| 16; 11; 10; 16; 24; 40; 51; 61
       12; 12; 14; 19; 26; 58; 60; 55
       14; 13; 16; 24; 40; 57; 69; 56
       14; 17; 22; 29; 51; 87; 80; 62
       18; 22; 37; 56; 68; 109; 103; 77
       24; 35; 55; 64; 81; 104; 113; 92
       49; 64; 78; 87; 103; 121; 120; 101
       72; 92; 95; 98; 112; 100; 103; 99 |]

/// Annex K chrominance quantisation table, natural order.
let private baseChroma : int[] =
    [| 17; 18; 24; 47; 99; 99; 99; 99
       18; 21; 26; 66; 99; 99; 99; 99
       24; 26; 56; 99; 99; 99; 99; 99
       47; 66; 99; 99; 99; 99; 99; 99
       99; 99; 99; 99; 99; 99; 99; 99
       99; 99; 99; 99; 99; 99; 99; 99
       99; 99; 99; 99; 99; 99; 99; 99
       99; 99; 99; 99; 99; 99; 99; 99 |]

/// The IJG quality scaling (jpeg_quality_scaling, jpeg_add_quant_table with force_baseline), natural order.
let scaledTable (baseTable: int[]) (quality: int) : int[] =
    let q = if quality < 1 then 1 elif quality > 100 then 100 else quality
    let scale = if q < 50 then 5000 / q else 200 - q * 2
    baseTable
    |> Array.map (fun b ->
        let t = (b * scale + 50) / 100
        if t < 1 then 1 elif t > 255 then 255 else t)

/// The luminance and chrominance quantisation tables for a quality, natural order.
let quantTables (quality: int) : int[] * int[] = scaledTable baseLuma quality, scaledTable baseChroma quality

[<Literal>]
let private FixBits = 16

let inline private fix (x: float) : int = int (x * 65536.0 + 0.5)

/// jccolor.c's tables, indexed by sample value.
let private rY = Array.init 256 (fun i -> fix 0.29900 * i)
let private gY = Array.init 256 (fun i -> fix 0.58700 * i)
let private bY = Array.init 256 (fun i -> fix 0.11400 * i + (1 <<< (FixBits - 1)))
let private rCb = Array.init 256 (fun i -> -(fix 0.16874) * i)
let private gCb = Array.init 256 (fun i -> -(fix 0.33126) * i)
// B to Cb and R to Cr share the factor 0.5; the offset is 128 with a rounding fudge of 0.5 - epsilon.
let private bCb = Array.init 256 (fun i -> fix 0.50000 * i + (128 <<< FixBits) + (1 <<< (FixBits - 1)) - 1)
let private gCr = Array.init 256 (fun i -> -(fix 0.41869) * i)
let private bCr = Array.init 256 (fun i -> -(fix 0.08131) * i)

/// Number of bits of a magnitude 0 .. 4095 (the Huffman category).
let private nbitsTable : int[] =
    Array.init 4096 (fun a ->
        let mutable n = 0
        let mutable v = a
        while v > 0 do
            n <- n + 1
            v <- v >>> 1
        n)

// ---- Forward DCT and quantisation ----------------------------------------------------------

[<Literal>]
let private ConstBits = 13

[<Literal>]
let private Pass1Bits = 2

/// Accurate integer forward DCT (jfdctint.c) of 64 level-shifted samples in place; the result is scaled up by 8.
let fdct (d: int[]) =
    // Pass 1: rows.
    for r in 0 .. 7 do
        let o = r * 8
        let tmp0 = d.[o] + d.[o + 7]
        let tmp7 = d.[o] - d.[o + 7]
        let tmp1 = d.[o + 1] + d.[o + 6]
        let tmp6 = d.[o + 1] - d.[o + 6]
        let tmp2 = d.[o + 2] + d.[o + 5]
        let tmp5 = d.[o + 2] - d.[o + 5]
        let tmp3 = d.[o + 3] + d.[o + 4]
        let tmp4 = d.[o + 3] - d.[o + 4]
        let tmp10 = tmp0 + tmp3
        let tmp13 = tmp0 - tmp3
        let tmp11 = tmp1 + tmp2
        let tmp12 = tmp1 - tmp2
        d.[o] <- (tmp10 + tmp11) <<< Pass1Bits
        d.[o + 4] <- (tmp10 - tmp11) <<< Pass1Bits
        let z1 = (tmp12 + tmp13) * 4433
        let rnd = 1 <<< (ConstBits - Pass1Bits - 1)
        d.[o + 2] <- (z1 + tmp13 * 6270 + rnd) >>> (ConstBits - Pass1Bits)
        d.[o + 6] <- (z1 + tmp12 * -15137 + rnd) >>> (ConstBits - Pass1Bits)
        let z1 = tmp4 + tmp7
        let z2 = tmp5 + tmp6
        let z3 = tmp4 + tmp6
        let z4 = tmp5 + tmp7
        let z5 = (z3 + z4) * 9633
        let tmp4 = tmp4 * 2446
        let tmp5 = tmp5 * 16819
        let tmp6 = tmp6 * 25172
        let tmp7 = tmp7 * 12299
        let z1 = z1 * -7373
        let z2 = z2 * -20995
        let z3 = z3 * -16069 + z5
        let z4 = z4 * -3196 + z5
        d.[o + 7] <- (tmp4 + z1 + z3 + rnd) >>> (ConstBits - Pass1Bits)
        d.[o + 5] <- (tmp5 + z2 + z4 + rnd) >>> (ConstBits - Pass1Bits)
        d.[o + 3] <- (tmp6 + z2 + z3 + rnd) >>> (ConstBits - Pass1Bits)
        d.[o + 1] <- (tmp7 + z1 + z4 + rnd) >>> (ConstBits - Pass1Bits)
    // Pass 2: columns.
    for c in 0 .. 7 do
        let tmp0 = d.[c] + d.[56 + c]
        let tmp7 = d.[c] - d.[56 + c]
        let tmp1 = d.[8 + c] + d.[48 + c]
        let tmp6 = d.[8 + c] - d.[48 + c]
        let tmp2 = d.[16 + c] + d.[40 + c]
        let tmp5 = d.[16 + c] - d.[40 + c]
        let tmp3 = d.[24 + c] + d.[32 + c]
        let tmp4 = d.[24 + c] - d.[32 + c]
        let tmp10 = tmp0 + tmp3
        let tmp13 = tmp0 - tmp3
        let tmp11 = tmp1 + tmp2
        let tmp12 = tmp1 - tmp2
        let r1 = 1 <<< (Pass1Bits - 1)
        d.[c] <- (tmp10 + tmp11 + r1) >>> Pass1Bits
        d.[32 + c] <- (tmp10 - tmp11 + r1) >>> Pass1Bits
        let z1 = (tmp12 + tmp13) * 4433
        let rnd = 1 <<< (ConstBits + Pass1Bits - 1)
        d.[16 + c] <- (z1 + tmp13 * 6270 + rnd) >>> (ConstBits + Pass1Bits)
        d.[48 + c] <- (z1 + tmp12 * -15137 + rnd) >>> (ConstBits + Pass1Bits)
        let z1 = tmp4 + tmp7
        let z2 = tmp5 + tmp6
        let z3 = tmp4 + tmp6
        let z4 = tmp5 + tmp7
        let z5 = (z3 + z4) * 9633
        let tmp4 = tmp4 * 2446
        let tmp5 = tmp5 * 16819
        let tmp6 = tmp6 * 25172
        let tmp7 = tmp7 * 12299
        let z1 = z1 * -7373
        let z2 = z2 * -20995
        let z3 = z3 * -16069 + z5
        let z4 = z4 * -3196 + z5
        d.[56 + c] <- (tmp4 + z1 + z3 + rnd) >>> (ConstBits + Pass1Bits)
        d.[40 + c] <- (tmp5 + z2 + z4 + rnd) >>> (ConstBits + Pass1Bits)
        d.[24 + c] <- (tmp6 + z2 + z3 + rnd) >>> (ConstBits + Pass1Bits)
        d.[8 + c] <- (tmp7 + z1 + z4 + rnd) >>> (ConstBits + Pass1Bits)

/// A quantisation table prepared for the DCT output (scaled by 8): rounding half and reciprocal per coefficient.
let private quantizer (table: int[]) : int[] * float[] =
    Array.init 64 (fun i -> (table.[i] * 8) >>> 1), Array.init 64 (fun i -> 1.0 / float (table.[i] * 8))

/// Divide with rounding half away from zero, as jcdctmgr.c's quantize(). The quotient of two integers below
/// 2^15 and 2^11 differs from the next integer by at least 2^-11, so the reciprocal product plus 1e-6 truncates
/// exactly like integer division.
let inline private quantizeOne (v: int) (half: int) (recip: float) : int =
    if v < 0 then -(int (float (half - v) * recip + 1e-6))
    else int (float (v + half) * recip + 1e-6)

// ---- Entropy coding ------------------------------------------------------------------------

/// Output bytes with a bit accumulator that stuffs 0x00 after 0xFF.
type private Sink() =
    let mutable buf : byte[] = Array.zeroCreate 65536
    let mutable pos = 0
    let mutable acc = 0
    let mutable n = 0
    member private _.Grow(extra: int) =
        if pos + extra > buf.Length then
            let nb = Array.zeroCreate (max (buf.Length * 2) (pos + extra))
            Array.blit buf 0 nb 0 pos
            buf <- nb
    member this.Byte(b: int) =
        this.Grow 1
        buf.[pos] <- byte b
        pos <- pos + 1
    member this.U16(v: int) =
        this.Byte(v >>> 8)
        this.Byte(v &&& 0xFF)
    member this.Bytes(a: byte[], start: int, count: int) =
        this.Grow count
        Array.blit a start buf pos count
        pos <- pos + count
    /// Append `size` (0 to 16) bits of `code`, most significant first.
    member this.Put(code: int, size: int) =
        acc <- (acc <<< size) ||| code
        n <- n + size
        while n >= 8 do
            n <- n - 8
            let b = (acc >>> n) &&& 0xFF
            this.Grow 2
            buf.[pos] <- byte b
            pos <- pos + 1
            if b = 0xFF then
                buf.[pos] <- 0uy
                pos <- pos + 1
        acc <- acc &&& ((1 <<< n) - 1)
    /// Pad the last byte with one bits.
    member this.FlushBits() =
        if n > 0 then this.Put((1 <<< (8 - n)) - 1, 8 - n)
    member _.ToArray() = Array.sub buf 0 pos

/// Codes and sizes by symbol of a Huffman table given as counts per length (index 1..16) and values.
let private derive (bits: int[]) (vals: int[]) : int[] * int[] =
    let code = Array.zeroCreate<int> 256
    let size = Array.zeroCreate<int> 256
    let mutable k = 0
    let mutable c = 0
    for l in 1 .. 16 do
        for _ in 1 .. bits.[l] do
            code.[vals.[k]] <- c
            size.[vals.[k]] <- l
            c <- c + 1
            k <- k + 1
        c <- c <<< 1
    code, size

/// jchuff.c's jpeg_gen_optimal_table: Huffman code lengths limited to 16 bits from symbol frequencies
/// (freq.[256] is the reserved symbol that keeps the all-ones code unused). Returns bits (1..16) and values.
let private optimalTable (freqIn: int[]) : int[] * int[] =
    let freq = Array.zeroCreate<int64> 257
    for i in 0 .. 255 do
        freq.[i] <- int64 freqIn.[i]
    freq.[256] <- 1L
    let codesize = Array.zeroCreate<int> 257
    let others = Array.create 257 -1
    let mutable go = true
    while go do
        // The least frequent symbol (the highest index among ties), then the next least.
        let mutable c1 = -1
        let mutable v = System.Int64.MaxValue
        for i in 0 .. 256 do
            if freq.[i] > 0L && freq.[i] <= v then
                v <- freq.[i]
                c1 <- i
        let mutable c2 = -1
        v <- System.Int64.MaxValue
        for i in 0 .. 256 do
            if freq.[i] > 0L && freq.[i] <= v && i <> c1 then
                v <- freq.[i]
                c2 <- i
        if c2 < 0 then go <- false
        else
            freq.[c1] <- freq.[c1] + freq.[c2]
            freq.[c2] <- 0L
            codesize.[c1] <- codesize.[c1] + 1
            while others.[c1] >= 0 do
                c1 <- others.[c1]
                codesize.[c1] <- codesize.[c1] + 1
            others.[c1] <- c2
            codesize.[c2] <- codesize.[c2] + 1
            while others.[c2] >= 0 do
                c2 <- others.[c2]
                codesize.[c2] <- codesize.[c2] + 1
    let bits = Array.zeroCreate<int> 34
    for i in 0 .. 256 do
        if codesize.[i] > 0 then bits.[codesize.[i]] <- bits.[codesize.[i]] + 1
    // Limit the code length to 16 (Annex K.2 Figure K.3).
    for i in 32 .. -1 .. 17 do
        while bits.[i] > 0 do
            let mutable j = i - 2
            while bits.[j] = 0 do
                j <- j - 1
            bits.[i] <- bits.[i] - 2
            bits.[i - 1] <- bits.[i - 1] + 1
            bits.[j + 1] <- bits.[j + 1] + 2
            bits.[j] <- bits.[j] - 1
    // Remove the reserved symbol's code (the longest one).
    let mutable i = 16
    while bits.[i] = 0 do
        i <- i - 1
    bits.[i] <- bits.[i] - 1
    let vals = ResizeArray<int>()
    for len in 1 .. 32 do
        for j in 0 .. 255 do
            if codesize.[j] = len then vals.Add j
    Array.sub bits 0 17, vals.ToArray()

// ---- The encoder ---------------------------------------------------------------------------

let private marker (s: Sink) (code: int) =
    s.Byte 0xFF
    s.Byte code

/// ICC profile chunks: "ICC_PROFILE\0", sequence number, chunk count, up to 65519 bytes of profile.
let private writeIcc (s: Sink) (profile: byte[]) =
    let maxChunk = 65519
    let count = (profile.Length + maxChunk - 1) / maxChunk
    let id = "ICC_PROFILE"
    for c in 0 .. count - 1 do
        let start = c * maxChunk
        let len = min maxChunk (profile.Length - start)
        marker s 0xE2
        s.U16(2 + 12 + 2 + len)
        for ch in id do
            s.Byte(int ch)
        s.Byte 0
        s.Byte(c + 1)
        s.Byte count
        s.Bytes(profile, start, len)

/// Encode width x height pixels (0xAARRGGBB, tightly packed) to a JPEG file.
/// Raises DecodeFailure (InvalidData) for unusable sizes.
let encode (width: int) (height: int) (pixels: uint32[]) (o: JpegEncodeOptions) : byte[] =
    if width < 1 || height < 1 || width > 65500 || height > 65500 then
        invalid (sprintf "jpeg encode: image size %dx%d (1..65500)" width height)
    if int64 width * int64 height > int64 pixels.Length then invalid "jpeg encode: fewer pixels than the size says"
    if not (isNull o.IccProfile) && (o.IccProfile.Length = 0 || o.IccProfile.Length > 255 * 65519) then
        invalid "jpeg encode: ICC profile size"
    let gray = o.Grayscale
    let nc = if gray then 1 else 3
    let hmax = if gray || o.Subsampling = Yuv444 then 1 else 2
    let mcuW = 8 * hmax
    let mcuH = 8 * hmax
    let mcusX = (width + mcuW - 1) / mcuW
    let mcusY = (height + mcuH - 1) / mcuH
    let stripW = mcusX * mcuW
    // Component geometry: sampling factors and size in blocks.
    let hs = Array.init nc (fun c -> if c = 0 then hmax else 1)
    let blocksW = Array.init nc (fun c -> (width * hs.[c] + hmax * 8 - 1) / (hmax * 8))
    let blocksH = Array.init nc (fun c -> (height * hs.[c] + hmax * 8 - 1) / (hmax * 8))
    let blocksPerMcu = if gray then 1 else hmax * hmax + 2
    let lumaT, chromaT = quantTables o.Quality
    let quant = [| quantizer lumaT; quantizer chromaT |]
    // ---- the entropy coder state
    let sink = Sink()
    // Tables 0 and 1: DC luma and chroma; 2 and 3: AC luma and chroma.
    let tBits = [| Jpeg.stdDcLumBits; Jpeg.stdDcChrBits; Jpeg.stdAcLumBits; Jpeg.stdAcChrBits |]
    let tVals = [| Jpeg.stdDcVals; Jpeg.stdDcVals; Jpeg.stdAcLumVals; Jpeg.stdAcChrVals |]
    let codes = Array.zeroCreate<int[]> 4
    let sizes = Array.zeroCreate<int[]> 4
    let setTables () =
        for i in 0 .. 3 do
            let c, s = derive tBits.[i] tVals.[i]
            codes.[i] <- c
            sizes.[i] <- s
    let freq = Array.init 4 (fun _ -> Array.zeroCreate<int> 256)
    let lastDc = Array.zeroCreate<int> 3
    let zz = Jpeg.natural
    let encodeBlock (blk: int[]) (off: int) (comp: int) (emit: bool) =
        let t = if comp = 0 then 0 else 1
        let dc = blk.[off]
        let diff = dc - lastDc.[comp]
        lastDc.[comp] <- dc
        let a = if diff < 0 then -diff else diff
        let nb = nbitsTable.[a]
        if emit then
            sink.Put(codes.[t].[nb], sizes.[t].[nb])
            if nb > 0 then sink.Put((if diff < 0 then diff - 1 else diff) &&& ((1 <<< nb) - 1), nb)
        else freq.[t].[nb] <- freq.[t].[nb] + 1
        let ac = t + 2
        let acCode = codes.[ac]
        let acSize = sizes.[ac]
        let acFreq = freq.[ac]
        let mutable r = 0
        for k in 1 .. 63 do
            let v = blk.[off + zz.[k]]
            if v = 0 then r <- r + 1
            else
                while r > 15 do
                    if emit then sink.Put(acCode.[0xF0], acSize.[0xF0]) else acFreq.[0xF0] <- acFreq.[0xF0] + 1
                    r <- r - 16
                let av = if v < 0 then -v else v
                let nb = nbitsTable.[av]
                let sym = (r <<< 4) + nb
                if emit then
                    sink.Put(acCode.[sym], acSize.[sym])
                    sink.Put((if v < 0 then v - 1 else v) &&& ((1 <<< nb) - 1), nb)
                else acFreq.[sym] <- acFreq.[sym] + 1
                r <- 0
        if r > 0 then
            if emit then sink.Put(acCode.[0], acSize.[0]) else acFreq.[0] <- acFreq.[0] + 1
    let encodeMcu (blk: int[]) (emit: bool) =
        for b in 0 .. blocksPerMcu - 1 do
            encodeBlock blk (b * 64) (if gray || b < hmax * hmax then 0 elif b = hmax * hmax then 1 else 2) emit
    // ---- headers
    let writeHeaders () =
        marker sink 0xD8
        // JFIF 1.01, no density unit, 1:1.
        marker sink 0xE0
        sink.U16 16
        for ch in "JFIF" do
            sink.Byte(int ch)
        for b in [ 0; 1; 1; 0; 0; 1; 0; 1; 0; 0 ] do
            sink.Byte b
        if not (isNull o.IccProfile) then writeIcc sink o.IccProfile
        for tq in 0 .. (if gray then 0 else 1) do
            marker sink 0xDB
            sink.U16 67
            sink.Byte tq
            let tbl = if tq = 0 then lumaT else chromaT
            for k in 0 .. 63 do
                sink.Byte tbl.[zz.[k]]
        marker sink 0xC0
        sink.U16(8 + 3 * nc)
        sink.Byte 8
        sink.U16 height
        sink.U16 width
        sink.Byte nc
        for c in 0 .. nc - 1 do
            sink.Byte(c + 1)
            sink.Byte((hs.[c] <<< 4) ||| hs.[c])
            sink.Byte(if c = 0 then 0 else 1)
        // DHT: DC 0, AC 0, then DC 1, AC 1.
        for (cls, id) in (if gray then [ (0, 0); (1, 0) ] else [ (0, 0); (1, 0); (0, 1); (1, 1) ]) do
            let bits = tBits.[if cls = 0 then id else 2 + id]
            let vals = tVals.[if cls = 0 then id else 2 + id]
            marker sink 0xC4
            sink.U16(2 + 1 + 16 + vals.Length)
            sink.Byte((cls <<< 4) ||| id)
            for l in 1 .. 16 do
                sink.Byte bits.[l]
            for v in vals do
                sink.Byte v
        marker sink 0xDA
        sink.U16(6 + 2 * nc)
        sink.Byte nc
        for c in 0 .. nc - 1 do
            sink.Byte(c + 1)
            sink.Byte(if c = 0 then 0x00 else 0x11)
        sink.Byte 0
        sink.Byte 63
        sink.Byte 0
    // ---- strips of one MCU row
    let bgR = int ((o.Background >>> 16) &&& 0xFFu)
    let bgG = int ((o.Background >>> 8) &&& 0xFFu)
    let bgB = int (o.Background &&& 0xFFu)
    let premul = o.Premultiplied
    let ys = Array.zeroCreate<byte> (stripW * mcuH)
    let cbFull = if gray then null else Array.zeroCreate<byte> (stripW * mcuH)
    let crFull = if gray then null else Array.zeroCreate<byte> (stripW * mcuH)
    let cStride = if hmax = 2 then stripW / 2 else stripW
    let cbSub = if gray then null elif hmax = 2 then Array.zeroCreate<byte> (cStride * 8) else cbFull
    let crSub = if gray then null elif hmax = 2 then Array.zeroCreate<byte> (cStride * 8) else crFull
    let planes = if gray then [| ys |] else [| ys; cbSub; crSub |]
    let strides = [| stripW; cStride; cStride |]
    let convertRow (y: int) (dst: int) =
        let src = y * width
        for x in 0 .. width - 1 do
            let p = pixels.[src + x]
            let a = int (p >>> 24)
            let mutable r = int ((p >>> 16) &&& 0xFFu)
            let mutable g = int ((p >>> 8) &&& 0xFFu)
            let mutable b = int (p &&& 0xFFu)
            if a <> 255 then
                let inv = 255 - a
                if premul then
                    r <- min 255 (int (PixelBuffer.div255 (uint32 (bgR * inv))) + r)
                    g <- min 255 (int (PixelBuffer.div255 (uint32 (bgG * inv))) + g)
                    b <- min 255 (int (PixelBuffer.div255 (uint32 (bgB * inv))) + b)
                else
                    r <- int (PixelBuffer.div255 (uint32 (r * a + bgR * inv)))
                    g <- int (PixelBuffer.div255 (uint32 (g * a + bgG * inv)))
                    b <- int (PixelBuffer.div255 (uint32 (b * a + bgB * inv)))
            ys.[dst + x] <- byte ((rY.[r] + gY.[g] + bY.[b]) >>> FixBits)
            if not gray then
                cbFull.[dst + x] <- byte ((rCb.[r] + gCb.[g] + bCb.[b]) >>> FixBits)
                // Cr: R's weight equals B's weight in Cb, with the same offset and fudge.
                crFull.[dst + x] <- byte ((bCb.[r] + gCr.[g] + bCr.[b]) >>> FixBits)
        // Replicate the last pixel to the MCU boundary.
        if width < stripW then
            let l = ys.[dst + width - 1]
            for x in width .. stripW - 1 do
                ys.[dst + x] <- l
            if not gray then
                let l1 = cbFull.[dst + width - 1]
                let l2 = crFull.[dst + width - 1]
                for x in width .. stripW - 1 do
                    cbFull.[dst + x] <- l1
                    crFull.[dst + x] <- l2
    let downsample (src: byte[]) (dst: byte[]) (my: int) =
        for cy in 0 .. 7 do
            let ro = cy * cStride
            if 2 * (my * 8 + cy) <= height - 1 then
                let r0 = 2 * cy * stripW
                let r1 = r0 + stripW
                let mutable bias = 1
                for x in 0 .. cStride - 1 do
                    let i = 2 * x
                    dst.[ro + x] <- byte ((int src.[r0 + i] + int src.[r0 + i + 1] + int src.[r1 + i] + int src.[r1 + i + 1] + bias) >>> 2)
                    bias <- bias ^^^ 3
            else Array.blit dst (ro - cStride) dst ro cStride
    // ---- one MCU row of quantised blocks, in MCU order, into `mcu` (blocksPerMcu * 64 per MCU)
    let work = Array.zeroCreate<int> 64
    let mcuRow = Array.zeroCreate<int> (mcusX * blocksPerMcu * 64)
    let fillMcuRow (my: int) =
        for r in 0 .. mcuH - 1 do
            let y = my * mcuH + r
            if y < height then convertRow y (r * stripW)
            else
                Array.blit ys ((r - 1) * stripW) ys (r * stripW) stripW
                if not gray then
                    Array.blit cbFull ((r - 1) * stripW) cbFull (r * stripW) stripW
                    Array.blit crFull ((r - 1) * stripW) crFull (r * stripW) stripW
        if hmax = 2 then
            downsample cbFull cbSub my
            downsample crFull crSub my
        for mx in 0 .. mcusX - 1 do
            let mBase = mx * blocksPerMcu * 64
            let mutable blkn = 0
            for c in 0 .. nc - 1 do
                let h = hs.[c]
                let qHalf, qRecip = quant.[if c = 0 then 0 else 1]
                let plane = planes.[c]
                let stride = strides.[c]
                for yi in 0 .. h - 1 do
                    let by = my * h + yi
                    let realRow = by < blocksH.[c]
                    for xi in 0 .. h - 1 do
                        let bx = mx * h + xi
                        let off = mBase + blkn * 64
                        if realRow && bx < blocksW.[c] then
                            let x0 = (if c = 0 then bx else mx) * 8
                            let y0 = (if c = 0 then yi else 0) * 8
                            for row in 0 .. 7 do
                                let po = (y0 + row) * stride + x0
                                for col in 0 .. 7 do
                                    work.[row * 8 + col] <- int plane.[po + col] - 128
                            fdct work
                            for i in 0 .. 63 do
                                mcuRow.[off + i] <- quantizeOne work.[i] qHalf.[i] qRecip.[i]
                        else
                            // A dummy block (jccoefct.c): zeros with the DC of the block before it.
                            for i in 0 .. 63 do
                                mcuRow.[off + i] <- 0
                            if realRow then mcuRow.[off] <- mcuRow.[off - 64]           // right edge: the block to the left
                            else mcuRow.[off] <- mcuRow.[mBase + (blkn - xi - 1) * 64]  // bottom: last block of the row above
                        blkn <- blkn + 1
    // ---- run
    let mcuTmp = Array.zeroCreate<int> (blocksPerMcu * 64)
    if not o.OptimizeHuffman then
        setTables ()
        writeHeaders ()
        for my in 0 .. mcusY - 1 do
            fillMcuRow my
            for mx in 0 .. mcusX - 1 do
                Array.blit mcuRow (mx * blocksPerMcu * 64) mcuTmp 0 (blocksPerMcu * 64)
                encodeMcu mcuTmp true
    else
        let store = Array.zeroCreate<int16> (mcusX * mcusY * blocksPerMcu * 64)
        for my in 0 .. mcusY - 1 do
            fillMcuRow my
            for mx in 0 .. mcusX - 1 do
                Array.blit mcuRow (mx * blocksPerMcu * 64) mcuTmp 0 (blocksPerMcu * 64)
                encodeMcu mcuTmp false
                let so = (my * mcusX + mx) * blocksPerMcu * 64
                for i in 0 .. blocksPerMcu * 64 - 1 do
                    store.[so + i] <- int16 mcuTmp.[i]
        for t in 0 .. (if gray then 0 else 1) do
            let b, v = optimalTable freq.[t]
            tBits.[t] <- b
            tVals.[t] <- v
            let b, v = optimalTable freq.[t + 2]
            tBits.[t + 2] <- b
            tVals.[t + 2] <- v
        setTables ()
        writeHeaders ()
        lastDc.[0] <- 0
        lastDc.[1] <- 0
        lastDc.[2] <- 0
        for m in 0 .. mcusX * mcusY - 1 do
            let so = m * blocksPerMcu * 64
            for i in 0 .. blocksPerMcu * 64 - 1 do
                mcuTmp.[i] <- int store.[so + i]
            encodeMcu mcuTmp true
    sink.FlushBits()
    marker sink 0xD9
    sink.ToArray()
