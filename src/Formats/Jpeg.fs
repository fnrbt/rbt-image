/// JPEG decoder: baseline and progressive Huffman-coded JPEG (SOF0, SOF1, SOF2), 8-bit,
/// 1, 3 or 4 components with any integral sampling factors 1..4, restart intervals with
/// libjpeg's resynchronisation, Adobe APP14 colour transforms (RGB, YCbCr, CMYK, YCCK),
/// EXIF orientation and DCT-scaled decoding (1/2, 1/4, 1/8) for downscale-on-decode.
///
/// The arithmetic follows libjpeg-turbo (the decoder browsers use): the accurate integer
/// IDCT (jidctint.c) and the reduced IDCTs (jidctred.c), "fancy" triangle upsampling for
/// 2:1 ratios (jdsample.c), box replication for other ratios, and jdcolor.c's YCbCr tables.
/// Arithmetic coding, 12-bit, lossless and hierarchical JPEG are reported as unsupported.
///
/// Truncated or corrupt entropy data gives a partial image (missing coefficients are zero,
/// as in libjpeg: a truncated baseline image ends in grey, a truncated progressive image
/// shows the scans received so far).
module Rbt.Image.Formats.Jpeg

open Rbt.Image
open Rbt.Image.Codecs

/// Decoded components of a JPEG stream, for PDF's DCTDecode filter (see `decodeStream`).
type JpegComponents =
    { /// Output size (after DCT scaling, if the context's MaxWidth/MaxHeight asked for it).
      Width: int
      Height: int
      /// Samples per pixel in Data: 1, 3 or 4.
      Components: int
      /// The Adobe APP14 transform flag in the stream (0, 1 or 2), or -1 without an Adobe marker.
      AdobeTransform: int
      /// The colour transform applied to Data: 0 = none (samples as coded: grey, RGB or
      /// CMYK), 1 = YCbCr to RGB (3 components) or YCCK to CMYK (4 components).
      ColorTransform: int
      /// Width * Height * Components bytes, interleaved, rows top to bottom. 4-component
      /// data is CMYK exactly as stored (Adobe files store it inverted: 255 = no ink).
      Data: byte[]
      /// The stream was truncated or corrupt part-way; Data holds what was decoded.
      Partial: bool
      /// EXIF orientation (1..8) found in APP1, 1 if none. Not applied to Data.
      Orientation: int }

/// Stored JPEG dimensions and colour metadata, without decoding image samples.
type JpegHeader =
    { Width: int
      Height: int
      Components: int
      Orientation: int
      HasExif: bool
      HasIccProfile: bool
      AdobeTransform: int
      ColorTransform: int }

// ---- Tables -------------------------------------------------------------------------------

/// Zigzag index to natural (row-major) index, padded with 63 so that a corrupt run past
/// the end of a block lands on coefficient 63 (as libjpeg's jpeg_natural_order).
let internal natural : int[] =
    Array.append
        [| 0; 1; 8; 16; 9; 2; 3; 10; 17; 24; 32; 25; 18; 11; 4; 5; 12; 19; 26; 33; 40; 48; 41; 34; 27; 20; 13; 6; 7; 14; 21
           28; 35; 42; 49; 56; 57; 50; 43; 36; 29; 22; 15; 23; 30; 37; 44; 51; 58; 59; 52; 45; 38; 31; 39; 46; 53; 60; 61
           54; 47; 55; 62; 63 |]
        (Array.create 17 63)

// Annex K default tables, used when a scan references slot 0 or 1 without a DHT (MJPEG).
let internal stdDcLumBits = [| 0; 0; 1; 5; 1; 1; 1; 1; 1; 1; 0; 0; 0; 0; 0; 0; 0 |]
let internal stdDcChrBits = [| 0; 0; 3; 1; 1; 1; 1; 1; 1; 1; 1; 1; 0; 0; 0; 0; 0 |]
let internal stdDcVals = Array.init 12 id
let internal stdAcLumBits = [| 0; 0; 2; 1; 3; 3; 2; 4; 3; 5; 5; 4; 4; 0; 0; 1; 0x7d |]
let internal stdAcLumVals =
    [| 0x01; 0x02; 0x03; 0x00; 0x04; 0x11; 0x05; 0x12; 0x21; 0x31; 0x41; 0x06; 0x13; 0x51; 0x61; 0x07
       0x22; 0x71; 0x14; 0x32; 0x81; 0x91; 0xa1; 0x08; 0x23; 0x42; 0xb1; 0xc1; 0x15; 0x52; 0xd1; 0xf0
       0x24; 0x33; 0x62; 0x72; 0x82; 0x09; 0x0a; 0x16; 0x17; 0x18; 0x19; 0x1a; 0x25; 0x26; 0x27; 0x28
       0x29; 0x2a; 0x34; 0x35; 0x36; 0x37; 0x38; 0x39; 0x3a; 0x43; 0x44; 0x45; 0x46; 0x47; 0x48; 0x49
       0x4a; 0x53; 0x54; 0x55; 0x56; 0x57; 0x58; 0x59; 0x5a; 0x63; 0x64; 0x65; 0x66; 0x67; 0x68; 0x69
       0x6a; 0x73; 0x74; 0x75; 0x76; 0x77; 0x78; 0x79; 0x7a; 0x83; 0x84; 0x85; 0x86; 0x87; 0x88; 0x89
       0x8a; 0x92; 0x93; 0x94; 0x95; 0x96; 0x97; 0x98; 0x99; 0x9a; 0xa2; 0xa3; 0xa4; 0xa5; 0xa6; 0xa7
       0xa8; 0xa9; 0xaa; 0xb2; 0xb3; 0xb4; 0xb5; 0xb6; 0xb7; 0xb8; 0xb9; 0xba; 0xc2; 0xc3; 0xc4; 0xc5
       0xc6; 0xc7; 0xc8; 0xc9; 0xca; 0xd2; 0xd3; 0xd4; 0xd5; 0xd6; 0xd7; 0xd8; 0xd9; 0xda; 0xe1; 0xe2
       0xe3; 0xe4; 0xe5; 0xe6; 0xe7; 0xe8; 0xe9; 0xea; 0xf1; 0xf2; 0xf3; 0xf4; 0xf5; 0xf6; 0xf7; 0xf8
       0xf9; 0xfa |]
let internal stdAcChrBits = [| 0; 0; 2; 1; 2; 4; 4; 3; 4; 7; 5; 4; 4; 0; 1; 2; 0x77 |]
let internal stdAcChrVals =
    [| 0x00; 0x01; 0x02; 0x03; 0x11; 0x04; 0x05; 0x21; 0x31; 0x06; 0x12; 0x41; 0x51; 0x07; 0x61; 0x71
       0x13; 0x22; 0x32; 0x81; 0x08; 0x14; 0x42; 0x91; 0xa1; 0xb1; 0xc1; 0x09; 0x23; 0x33; 0x52; 0xf0
       0x15; 0x62; 0x72; 0xd1; 0x0a; 0x16; 0x24; 0x34; 0xe1; 0x25; 0xf1; 0x17; 0x18; 0x19; 0x1a; 0x26
       0x27; 0x28; 0x29; 0x2a; 0x35; 0x36; 0x37; 0x38; 0x39; 0x3a; 0x43; 0x44; 0x45; 0x46; 0x47; 0x48
       0x49; 0x4a; 0x53; 0x54; 0x55; 0x56; 0x57; 0x58; 0x59; 0x5a; 0x63; 0x64; 0x65; 0x66; 0x67; 0x68
       0x69; 0x6a; 0x73; 0x74; 0x75; 0x76; 0x77; 0x78; 0x79; 0x7a; 0x82; 0x83; 0x84; 0x85; 0x86; 0x87
       0x88; 0x89; 0x8a; 0x92; 0x93; 0x94; 0x95; 0x96; 0x97; 0x98; 0x99; 0x9a; 0xa2; 0xa3; 0xa4; 0xa5
       0xa6; 0xa7; 0xa8; 0xa9; 0xaa; 0xb2; 0xb3; 0xb4; 0xb5; 0xb6; 0xb7; 0xb8; 0xb9; 0xba; 0xc2; 0xc3
       0xc4; 0xc5; 0xc6; 0xc7; 0xc8; 0xc9; 0xca; 0xd2; 0xd3; 0xd4; 0xd5; 0xd6; 0xd7; 0xd8; 0xd9; 0xda
       0xe2; 0xe3; 0xe4; 0xe5; 0xe6; 0xe7; 0xe8; 0xe9; 0xea; 0xf2; 0xf3; 0xf4; 0xf5; 0xf6; 0xf7; 0xf8
       0xf9; 0xfa |]

/// Wrap to the int16 range, as libjpeg stores coefficients (JCOEF), without relying on
/// conversion semantics.
let inline private wrap16 (x: int) = ((x &&& 0xFFFF) ^^^ 0x8000) - 0x8000

// ---- Huffman tables -----------------------------------------------------------------------

[<Literal>]
let private LookBits = 9

/// A JPEG Huffman table: a 9-bit lookahead table, libjpeg's maxcode/valoffset arrays for
/// longer codes, and (for AC use) a table that decodes run, size and value in one step.
[<AllowNullLiteral>]
type private HuffTable(look: int[], fast: int[], maxCode: int[], valOff: int[], values: int[], maxSymbol: int) =
    /// (symbol <<< 8) ||| length for codes of up to LookBits bits; 0 for a longer code.
    member _.Look = look
    /// value <<< 16 ||| run <<< 8 ||| (code length + size) when both fit in LookBits; else 0.
    member _.Fast = fast
    member _.MaxCode = maxCode
    member _.ValOff = valOff
    member _.Values = values
    member _.MaxSymbol = maxSymbol

let private buildHuff (counts: int[]) (symbols: int[]) : HuffTable =
    // counts.[1..16]; libjpeg's jpeg_make_d_derived_tbl checks.
    let total = Array.sum counts
    if total > 256 || total > symbols.Length then invalid "jpeg: bad Huffman table"
    let maxCode = Array.create 18 -1
    let valOff = Array.zeroCreate 18
    let look = Array.zeroCreate (1 <<< LookBits)
    let fast = Array.zeroCreate (1 <<< LookBits)
    let mutable code = 0
    let mutable k = 0
    for l in 1 .. 16 do
        let n = counts.[l]
        if n > 0 then
            valOff.[l] <- k - code
            for _ in 1 .. n do
                // Oversubscribed: checked before the code is used as a table index
                // (the after-length check below rejects the same tables, but too late).
                if code >= (1 <<< l) then invalid "jpeg: bad Huffman table"
                if l <= LookBits then
                    let sym = symbols.[k]
                    let shift = LookBits - l
                    let b = code <<< shift
                    for j in 0 .. (1 <<< shift) - 1 do
                        look.[b + j] <- (sym <<< 8) ||| l
                        let s = sym &&& 15
                        if s > 0 && l + s <= LookBits then
                            let extra = ((b + j) >>> (shift - s)) &&& ((1 <<< s) - 1)
                            let v = if extra < (1 <<< (s - 1)) then extra - (1 <<< s) + 1 else extra
                            fast.[b + j] <- (v <<< 16) ||| ((sym >>> 4) <<< 8) ||| (l + s)
                code <- code + 1
                k <- k + 1
            maxCode.[l] <- code - 1
        // No code may be all ones (libjpeg rejects a full length).
        if code >= (1 <<< l) then invalid "jpeg: bad Huffman table"
        code <- code <<< 1
    maxCode.[17] <- 0x7FFFFFFF
    let mutable maxSym = 0
    for i in 0 .. total - 1 do
        if symbols.[i] > maxSym then maxSym <- symbols.[i]
    HuffTable(look, fast, maxCode, valOff, Array.sub symbols 0 total, maxSym)

// ---- Entropy-coded data reader -----------------------------------------------------------

/// MSB-first bit reader over entropy-coded data with JPEG byte stuffing. A marker (or the
/// end of the data) stops it: zero bytes are fed and counted in Fed, the position stays at
/// the marker's 0xFF.
[<AllowNullLiteral>]
type private Reader(data: byte[], fin: int) =
    member val Pos = 0 with get, set
    /// Bit buffer, next bit is bit 31.
    member val Buf = 0u with get, set
    member val Count = 0 with get, set
    /// Zero bytes fed after a marker or the end.
    member val Fed = 0 with get, set
    /// The marker code that stopped the reader, 0x100 for the end of the data, -1 none.
    member val Marker = -1 with get, set
    /// An undefined Huffman code was read.
    member val Bad = false with get, set
    /// Progressive AC end-of-band run.
    member val EobRun = 0 with get, set
    member _.Data = data
    member _.Fin = fin

/// Make at least 25 bits available.
let private fill (e: Reader) =
    let data = e.Data
    let fin = e.Fin
    while e.Count <= 24 do
        let mutable b = 0
        if e.Marker < 0 && e.Pos < fin then
            let v = int data.[e.Pos]
            if v <> 0xFF then
                b <- v
                e.Pos <- e.Pos + 1
            else
                let mutable p = e.Pos + 1
                while p < fin && data.[p] = 0xFFuy do
                    p <- p + 1
                if p >= fin then
                    e.Marker <- 0x100
                    e.Pos <- fin
                    e.Fed <- e.Fed + 1
                elif data.[p] = 0uy then
                    b <- 0xFF
                    e.Pos <- p + 1
                else
                    e.Marker <- int data.[p]
                    e.Pos <- p - 1
                    e.Fed <- e.Fed + 1
        else
            if e.Marker < 0 then e.Marker <- 0x100
            e.Fed <- e.Fed + 1
        e.Buf <- e.Buf ||| (uint32 b <<< (24 - e.Count))
        e.Count <- e.Count + 8

/// True when bits fed after a marker or the end have been consumed.
let inline private exhausted (e: Reader) = e.Fed * 8 > e.Count

let private decodeSlow (e: Reader) (t: HuffTable) : int =
    let mutable l = LookBits + 1
    let mutable code = int (e.Buf >>> (32 - l))
    while l <= 16 && code > t.MaxCode.[l] do
        l <- l + 1
        code <- int (e.Buf >>> (32 - l))
    if l > 16 then
        e.Bad <- true
        0
    else
        e.Buf <- e.Buf <<< l
        e.Count <- e.Count - l
        t.Values.[t.ValOff.[l] + code]

let inline private huff (e: Reader) (t: HuffTable) : int =
    if e.Count < 16 then fill e
    let v = t.Look.[int (e.Buf >>> (32 - LookBits))]
    if v <> 0 then
        let l = v &&& 0xFF
        e.Buf <- e.Buf <<< l
        e.Count <- e.Count - l
        v >>> 8
    else decodeSlow e t

/// n (1..16) raw bits.
let inline private bits (e: Reader) (n: int) : int =
    if e.Count < n then fill e
    let v = int (e.Buf >>> (32 - n))
    e.Buf <- e.Buf <<< n
    e.Count <- e.Count - n
    v

let inline private extend (v: int) (s: int) = if v < (1 <<< (s - 1)) then v - (1 <<< s) + 1 else v

/// Drop buffered bits and find the next marker at or after the reader position. Returns
/// its code (0x100 at the end); the position is left at its 0xFF.
let private nextMarker (e: Reader) : int =
    e.Buf <- 0u
    e.Count <- 0
    e.Fed <- 0
    if e.Marker < 0 then
        let data = e.Data
        let fin = e.Fin
        let mutable p = e.Pos
        while e.Marker < 0 do
            if p >= fin then
                e.Marker <- 0x100
                e.Pos <- fin
            elif data.[p] <> 0xFFuy then p <- p + 1
            else
                let mutable q = p + 1
                while q < fin && data.[q] = 0xFFuy do
                    q <- q + 1
                if q >= fin then p <- fin
                elif data.[q] = 0uy then p <- q + 1
                else
                    e.Marker <- int data.[q]
                    e.Pos <- q - 1
    e.Marker

let private consumeMarker (e: Reader) =
    if e.Marker >= 0 && e.Marker < 0x100 then e.Pos <- e.Pos + 2
    if e.Marker <> 0x100 then e.Marker <- -1

// ---- Frame -------------------------------------------------------------------------------

[<AllowNullLiteral>]
type private Comp(id: int, h: int, v: int, tq: int) =
    member _.Id = id
    member _.H = h
    member _.V = v
    member _.Tq = tq
    /// Blocks per row / column, padded to whole MCUs.
    member val BlocksW = 0 with get, set
    member val BlocksH = 0 with get, set
    /// Blocks covering the component (non-interleaved scans).
    member val CompW = 0 with get, set
    member val CompH = 0 with get, set
    /// Quantisation table latched at the component's first scan (natural order).
    member val Quant : int[] = null with get, set
    /// Progressive: raw coefficients, 64 per block, natural order.
    member val Coefs : int16[] = null with get, set
    /// Samples after the IDCT: BlocksW * Bs by BlocksH * Bs.
    member val Plane : byte[] = null with get, set
    member val Stride = 0 with get, set
    /// IDCT output size (8, 4, 2 or 1).
    member val Bs = 0 with get, set
    /// Size of the component at the output scale (libjpeg's downsampled_width/height).
    member val OutW = 0 with get, set
    member val OutH = 0 with get, set
    /// Upsampling ratios to the output.
    member val Hr = 0 with get, set
    member val Vr = 0 with get, set
    member val Pred = 0 with get, set
    member val DcT : HuffTable = null with get, set
    member val AcT : HuffTable = null with get, set
    /// Sequential: a scan covered the component without losing data.
    member val Covered = false with get, set
    /// Progressive: libjpeg's coef_bits (last Al per coefficient, -1 = no data yet) and, for
    /// coefficients 0..9, their values before the component's latest scan.
    member val CoefBits : int[] = null with get, set
    member val PrevBits : int[] = null with get, set

type private ColorSpace =
    | Gray
    | YCbCr
    | Rgb
    | Cmyk
    | Ycck

/// Everything read from the headers, and the decoding state.
type private State(data: byte[], start: int, fin: int) =
    member _.Data = data
    member _.Start = start
    member _.Fin = fin
    member val Quant : int[][] = Array.create 4 null
    member val DcTables : HuffTable[] = Array.create 4 null
    member val AcTables : HuffTable[] = Array.create 4 null
    member val RestartInterval = 0 with get, set
    member val Jfif = false with get, set
    member val Adobe = -1 with get, set
    member val Orientation = 1 with get, set
    member val SofSeen = false with get, set
    member val Progressive = false with get, set
    member val Width = 0 with get, set
    member val Height = 0 with get, set
    member val Comps : Comp[] = [||] with get, set
    member val Hmax = 1 with get, set
    member val Vmax = 1 with get, set
    member val McuX = 0 with get, set
    member val McuY = 0 with get, set
    member val Scans = 0 with get, set
    member val Ready = false with get, set
    member val Partial = false with get, set
    /// Last iMCU row at which an MCU started with data available (libjpeg's
    /// last_good_iMCU_row), for block smoothing.
    member val LastGood = 0 with get, set
    member val EoiSeen = false with get, set
    /// Output scale: 8 (full), 4, 2 or 1 eighths.
    member val Scale = 8 with get, set
    member val OutW = 0 with get, set
    member val OutH = 0 with get, set

let private u16 (st: State) (p: int) =
    if p < st.Start || p + 2 > st.Fin then truncated ()
    (int st.Data.[p] <<< 8) ||| int st.Data.[p + 1]

let private u8 (st: State) (p: int) =
    if p < st.Start || p >= st.Fin then truncated ()
    int st.Data.[p]

let private startsWith (st: State) (p: int) (fin: int) (s: string) =
    p + s.Length <= fin
    && (let mutable ok = true
        for i in 0 .. s.Length - 1 do
            if st.Data.[p + i] <> byte s.[i] then ok <- false
        ok)

let private colorSpace (st: State) : ColorSpace =
    match st.Comps.Length with
    | 1 -> Gray
    | 3 ->
        if st.Jfif then YCbCr
        elif st.Adobe >= 0 then (if st.Adobe = 0 then Rgb else YCbCr)
        else
            let c = st.Comps
            if c.[0].Id = 82 && c.[1].Id = 71 && c.[2].Id = 66 then Rgb else YCbCr
    | _ -> if st.Adobe >= 0 then (if st.Adobe = 0 then Cmyk else Ycck) else Cmyk

let private parseSof (st: State) (p: int) (len: int) (code: int) =
    if st.SofSeen then invalid "jpeg: two SOF markers"
    match code with
    | 0xC0 | 0xC1 | 0xC2 -> ()
    | 0xC3 | 0xC7 | 0xCB | 0xCF -> unsupported "jpeg: lossless JPEG"
    | 0xC5 | 0xC6 | 0xCD | 0xCE -> unsupported "jpeg: hierarchical JPEG"
    | 0xC9 | 0xCA -> unsupported "jpeg: arithmetic coding"
    | _ -> unsupported (sprintf "jpeg: SOF marker 0x%02X" code)
    if len < 8 then invalid "jpeg: bad SOF length"
    let precision = u8 st p
    let height = u16 st (p + 1)
    let width = u16 st (p + 3)
    let nc = u8 st (p + 5)
    if precision = 12 || precision = 16 then unsupported (sprintf "jpeg: %d-bit samples" precision)
    if precision <> 8 then invalid (sprintf "jpeg: %d-bit samples" precision)
    if nc = 0 then invalid "jpeg: no components"
    if len <> 6 + 3 * nc then invalid "jpeg: bad SOF length"
    if height = 0 then unsupported "jpeg: height defined by DNL"
    if width = 0 then invalid "jpeg: zero width"
    if nc = 2 || nc > 4 then unsupported (sprintf "jpeg: %d components" nc)
    let comps =
        Array.init nc (fun i ->
            let q = p + 6 + 3 * i
            let hv = u8 st (q + 1)
            let h = hv >>> 4
            let v = hv &&& 15
            let tq = u8 st (q + 2)
            if h < 1 || h > 4 || v < 1 || v > 4 then invalid "jpeg: bad sampling factor"
            if tq > 3 then invalid "jpeg: bad quantization table index"
            Comp(u8 st q, h, v, tq))
    let hmax = comps |> Array.map (fun c -> c.H) |> Array.max
    let vmax = comps |> Array.map (fun c -> c.V) |> Array.max
    for c in comps do
        if hmax % c.H <> 0 || vmax % c.V <> 0 then unsupported "jpeg: fractional sampling ratio"
    st.SofSeen <- true
    st.Progressive <- (code = 0xC2)
    st.Width <- width
    st.Height <- height
    st.Comps <- comps
    st.Hmax <- hmax
    st.Vmax <- vmax
    st.McuX <- (width + 8 * hmax - 1) / (8 * hmax)
    st.McuY <- (height + 8 * vmax - 1) / (8 * vmax)
    for c in comps do
        c.BlocksW <- st.McuX * c.H
        c.BlocksH <- st.McuY * c.V
        let cw = (width * c.H + hmax - 1) / hmax
        let ch = (height * c.V + vmax - 1) / vmax
        c.CompW <- (cw + 7) / 8
        c.CompH <- (ch + 7) / 8

let private parseDqt (st: State) (p: int) (fin: int) =
    let mutable q = p
    while q < fin do
        let pq = u8 st q
        let tq = pq &&& 15
        let prec = pq >>> 4
        if tq > 3 || prec > 1 then invalid "jpeg: bad DQT"
        let table = Array.zeroCreate 64
        for i in 0 .. 63 do
            let v = if prec = 0 then u8 st (q + 1 + i) else u16 st (q + 1 + 2 * i)
            table.[natural.[i]] <- v
        q <- q + 1 + (if prec = 0 then 64 else 128)
        if q > fin then invalid "jpeg: bad DQT length"
        st.Quant.[tq] <- table

let private parseDht (st: State) (p: int) (fin: int) =
    let mutable q = p
    while q < fin do
        let tc = u8 st q
        let cls = tc >>> 4
        let slot = tc &&& 15
        if cls > 1 || slot > 3 then invalid "jpeg: bad DHT index"
        let counts = Array.zeroCreate 17
        let mutable total = 0
        for l in 1 .. 16 do
            counts.[l] <- u8 st (q + l)
            total <- total + counts.[l]
        if total > 256 || q + 17 + total > fin then invalid "jpeg: bad DHT"
        let symbols = Array.init total (fun i -> u8 st (q + 17 + i))
        let t = buildHuff counts symbols
        if cls = 0 then st.DcTables.[slot] <- t else st.AcTables.[slot] <- t
        q <- q + 17 + total

let private parseApp (st: State) (code: int) (p: int) (fin: int) =
    if code = 0xE0 && startsWith st p fin "JFIF\000" then st.Jfif <- true
    elif code = 0xE1 && not st.SofSeen && st.Orientation = 1 && startsWith st p fin "Exif\000\000" then
        st.Orientation <- Exif.orientation st.Data (p + 6) (fin - p - 6)
    elif code = 0xEE && fin - p >= 12 && startsWith st p fin "Adobe" then
        st.Adobe <- int st.Data.[p + 11]

/// Read the next marker at p: skips garbage and 0xFF fill bytes. Returns (code, position
/// after the code), or (-1, fin) at the end.
let private readMarker (st: State) (p: int) : int * int =
    let data = st.Data
    let fin = st.Fin
    let mutable q = p
    let mutable result = -1
    while result < 0 && q < fin do
        if data.[q] <> 0xFFuy then q <- q + 1
        else
            let mutable r = q + 1
            while r < fin && data.[r] = 0xFFuy do
                r <- r + 1
            if r >= fin then q <- fin
            elif data.[r] = 0uy then q <- r + 1
            else
                result <- int data.[r]
                q <- r + 1
    result, q

/// Inspect the marker stream through EOI without allocating planes or decoding entropy.
/// Unrecognized or post-scan application metadata is rejected as browser-ambiguous.
let inspect (data: byte[]) : JpegHeader =
    let st = State(data, 0, data.Length)
    if data.Length < 2 || data.[0] <> 0xFFuy || data.[1] <> 0xD8uy then
        invalid "jpeg: missing SOI"
    let mutable p = 2
    let mutable scanSeen = false
    let mutable ended = false
    let entropy = Reader(data, data.Length)
    let mutable hasExif = false
    let mutable hasIcc = false
    while not ended do
        if p >= st.Fin || data.[p] <> 0xFFuy then invalid "jpeg: expected marker"
        let mutable marker = p + 1
        while marker < st.Fin && data.[marker] = 0xFFuy do
            marker <- marker + 1
        if marker >= st.Fin then truncated ()
        if data.[marker] = 0uy then invalid "jpeg: stuffed byte outside scan"
        let code, q = readMarker st p
        if code < 0 || q < 2 || data.[q - 2] <> 0xFFuy then truncated ()
        if code = 0xD9 then
            if not scanSeen then invalid "jpeg: EOI before scan"
            ended <- true
        else
            if code = 0xD8 || code = 0x01 || (code >= 0xD0 && code <= 0xD7) then
                invalid "jpeg: unexpected marker outside scan"
            let len = u16 st q
            if len < 2 then invalid "jpeg: bad marker length"
            if len > st.Fin - q then truncated ()
            let fin = q + len
            let b = q + 2
            p <- fin
            match code with
            | c when c >= 0xC0 && c <= 0xCF && c <> 0xC4 && c <> 0xC8 && c <> 0xCC ->
                parseSof st b (len - 2) c
            | 0xDA ->
                if not st.SofSeen || fin - b < 4 then invalid "jpeg: bad SOS"
                let ns = u8 st b
                if ns < 1 || ns > st.Comps.Length || fin - b <> 4 + 2 * ns then invalid "jpeg: bad SOS"
                scanSeen <- true
                entropy.Pos <- fin
                entropy.Marker <- -1
                let mutable next = nextMarker entropy
                while next >= 0xD0 && next <= 0xD7 do
                    consumeMarker entropy
                    next <- nextMarker entropy
                if next = 0x100 then truncated ()
                p <- entropy.Pos
            | c when scanSeen && c >= 0xE0 && c <= 0xEF ->
                unsupported "jpeg: application metadata after scan"
            | 0xE0 when startsWith st b fin "JFIF\000" -> parseApp st code b fin
            | 0xE1 when startsWith st b fin "Exif\000\000" ->
                hasExif <- true
                st.Orientation <- Exif.orientation data (b + 6) (fin - b - 6)
            | 0xE2 when startsWith st b fin "ICC_PROFILE\000" -> hasIcc <- true
            | 0xEE when fin - b >= 12 && startsWith st b fin "Adobe" ->
                if st.Adobe >= 0 then invalid "jpeg: duplicate Adobe marker"
                parseApp st code b fin
                if st.Adobe > 2 then unsupported "jpeg: Adobe transform"
            | c when c >= 0xE0 && c <= 0xEF -> unsupported "jpeg: unrecognized application metadata"
            | 0xC4 | 0xDB | 0xDD | 0xFE -> ()
            | _ -> unsupported "jpeg: unsupported marker"
    for i in 0 .. st.Comps.Length - 1 do
        for j in 0 .. i - 1 do
            if st.Comps.[i].Id = st.Comps.[j].Id then invalid "jpeg: duplicate component identifier"
    if st.Comps.Length = 3 && (st.Adobe = 2 || (st.Jfif && st.Adobe = 0)) then
        unsupported "jpeg: ambiguous colour metadata"
    { Width = st.Width
      Height = st.Height
      Components = st.Comps.Length
      Orientation = st.Orientation
      HasExif = hasExif
      HasIccProfile = hasIcc
      AdobeTransform = st.Adobe
      ColorTransform = (match colorSpace st with YCbCr | Ycck -> 1 | _ -> 0) }

// ---- Setup -------------------------------------------------------------------------------

/// The largest DCT reduction (8 = none, 4, 2, 1 eighths) whose output is still at least the
/// size the façade will fit the image to.
let private chooseScale (ctx: DecodeContext) (w: int) (h: int) (orientation: int) =
    let o = ctx.Options
    if o.MaxWidth <= 0 && o.MaxHeight <= 0 then 8
    else
        let swap = o.ApplyOrientation && orientation >= 5
        let dw, dh = if swap then h, w else w, h
        let fw, fh = Resample.fitSize dw dh o.MaxWidth o.MaxHeight
        let tw, th = if swap then fh, fw else fw, fh
        let fits s = (w * s + 7) / 8 >= tw && (h * s + 7) / 8 >= th
        if not (fits 4) then 8
        elif not (fits 2) then 4
        elif not (fits 1) then 2
        else 1

let private setup (st: State) (ctx: DecodeContext) (scale: int) =
    ctx.CheckDimensions(st.Width, st.Height)
    st.Scale <- scale
    st.OutW <- (st.Width * scale + 7) / 8
    st.OutH <- (st.Height * scale + 7) / 8
    ctx.CheckDimensions(st.OutW, st.OutH)
    for c in st.Comps do
        // libjpeg (jdmaster.c): a subsampled component gets a larger IDCT when the scale
        // allows, so that it needs less upsampling.
        let mutable s = scale
        while s < 8 && (st.Hmax * scale) % (c.H * s * 2) = 0 && (st.Vmax * scale) % (c.V * s * 2) = 0 do
            s <- s * 2
        c.Bs <- s
        c.OutW <- (st.Width * c.H * s + st.Hmax * 8 - 1) / (st.Hmax * 8)
        c.OutH <- (st.Height * c.V * s + st.Vmax * 8 - 1) / (st.Vmax * 8)
        c.Hr <- st.Hmax * scale / (c.H * s)
        c.Vr <- st.Vmax * scale / (c.V * s)
        c.Stride <- c.BlocksW * s
        let blocks = int64 c.BlocksW * int64 c.BlocksH
        if st.Progressive then
            c.Coefs <- ctx.AllocInt16(blocks * 64L)
            c.CoefBits <- Array.create 64 -1
            c.PrevBits <- Array.create 10 -1
        else
            c.Plane <- ctx.AllocBytes(blocks * int64 (s * s))
            Array.fill c.Plane 0 c.Plane.Length 128uy
    st.Ready <- true

// ---- Block decoding ----------------------------------------------------------------------

/// Scratch for one decode: a dequantized block, the IDCT workspace, written positions.
type private Scratch() =
    member val Block : int[] = Array.zeroCreate 64
    member val Ws : int[] = Array.zeroCreate 64
    member val Nz : int[] = Array.zeroCreate 80

/// IDCT of the dequantized block in s.Block into the component's plane at block (bx, by);
/// acNonZero = false when only the DC term can be non-zero.
let private idctToPlane (s: Scratch) (c: Comp) (bx: int) (by: int) (acNonZero: bool) =
    let bs = c.Bs
    let off = by * bs * c.Stride + bx * bs
    let plane = c.Plane
    let blk = s.Block
    if bs = 8 then
        if acNonZero then
#if !FABLE_COMPILER && !NETSTANDARD2_0
            if IdctFast.supported && Simd.enabled () then IdctFast.islow blk plane off c.Stride else
#endif
                Idct.islow blk s.Ws plane off c.Stride
        else
            let v = Idct.dcValue blk.[0]
            let stride = c.Stride
            let mutable o = off
            for _ in 0 .. 7 do
                plane.[o] <- v
                plane.[o + 1] <- v
                plane.[o + 2] <- v
                plane.[o + 3] <- v
                plane.[o + 4] <- v
                plane.[o + 5] <- v
                plane.[o + 6] <- v
                plane.[o + 7] <- v
                o <- o + stride
    elif bs = 1 then plane.[off] <- Idct.idct1Value blk.[0]
    elif acNonZero then
        if bs = 4 then Idct.idct4 blk s.Ws plane off c.Stride else Idct.idct2 blk s.Ws plane off c.Stride
    else
        let v = Idct.dcValue blk.[0]
        for r in 0 .. bs - 1 do
            let o = off + r * c.Stride
            for j in 0 .. bs - 1 do
                plane.[o + j] <- v

/// Baseline block: decode, dequantize, IDCT into the plane.
let private decodeBaseline (e: Reader) (s: Scratch) (c: Comp) (bx: int) (by: int) =
    let blk = s.Block
    let q = c.Quant
    let nz = s.Nz
    let t = huff e c.DcT
    let diff = if t = 0 then 0 else extend (bits e t) t
    c.Pred <- c.Pred + diff
    blk.[0] <- wrap16 c.Pred * q.[0]
    let ac = c.AcT
    let fast = ac.Fast
    let mutable n = 0
    let mutable k = 1
    while k < 64 do
        if e.Count < 16 then fill e
        let f = fast.[int (e.Buf >>> (32 - LookBits))]
        if f <> 0 then
            k <- k + ((f >>> 8) &&& 15)
            let l = f &&& 0xFF
            e.Buf <- e.Buf <<< l
            e.Count <- e.Count - l
            let pos = natural.[k]
            blk.[pos] <- (f >>> 16) * q.[pos]
            nz.[n] <- pos
            n <- n + 1
            k <- k + 1
        else
            let rs = huff e ac
            let r = rs >>> 4
            let sz = rs &&& 15
            if sz <> 0 then
                k <- k + r
                let v = extend (bits e sz) sz
                let pos = natural.[k]
                blk.[pos] <- v * q.[pos]
                nz.[n] <- pos
                n <- n + 1
                k <- k + 1
            elif r = 15 then k <- k + 16
            else k <- 64
    idctToPlane s c bx by (n > 0)
    blk.[0] <- 0
    for i in 0 .. n - 1 do
        blk.[nz.[i]] <- 0

let private decodeDcFirst (e: Reader) (c: Comp) (off: int) (al: int) =
    let t = huff e c.DcT
    let diff = if t = 0 then 0 else extend (bits e t) t
    c.Pred <- c.Pred + diff
    c.Coefs.[off] <- int16 (wrap16 (c.Pred <<< al))

let private decodeDcRefine (e: Reader) (c: Comp) (off: int) (al: int) =
    if bits e 1 <> 0 then
        c.Coefs.[off] <- int16 (wrap16 (int c.Coefs.[off] ||| (1 <<< al)))

let private decodeAcFirst (e: Reader) (c: Comp) (off: int) (ss: int) (se: int) (al: int) =
    if e.EobRun > 0 then e.EobRun <- e.EobRun - 1
    else
        let coefs = c.Coefs
        let ac = c.AcT
        let mutable k = ss
        while k <= se do
            let rs = huff e ac
            let r = rs >>> 4
            let s = rs &&& 15
            if s <> 0 then
                k <- k + r
                let v = extend (bits e s) s
                coefs.[off + natural.[k]] <- int16 (wrap16 (v <<< al))
                k <- k + 1
            elif r = 15 then k <- k + 16
            else
                let mutable run = 1 <<< r
                if r > 0 then run <- run + bits e r
                e.EobRun <- run - 1
                k <- se + 1

let private decodeAcRefine (e: Reader) (c: Comp) (off: int) (ss: int) (se: int) (al: int) =
    let coefs = c.Coefs
    let p1 = 1 <<< al
    let m1 = -1 <<< al
    let mutable k = ss
    let inline refine (pos: int) =
        let v = int coefs.[off + pos]
        if bits e 1 <> 0 && (v &&& p1) = 0 then
            coefs.[off + pos] <- int16 (wrap16 (if v >= 0 then v + p1 else v + m1))
    if e.EobRun = 0 then
        let ac = c.AcT
        let mutable eob = false
        while not eob && k <= se do
            let rs = huff e ac
            let mutable r = rs >>> 4
            let s = rs &&& 15
            let mutable value = 0
            if s <> 0 then
                value <- (if bits e 1 <> 0 then p1 else m1)
            elif r <> 15 then
                let mutable run = 1 <<< r
                if r > 0 then run <- run + bits e r
                e.EobRun <- run
                eob <- true
            if not eob then
                let mutable go = true
                while go && k <= se do
                    let pos = natural.[k]
                    if coefs.[off + pos] <> 0s then
                        refine pos
                        k <- k + 1
                    elif r = 0 then go <- false
                    else
                        r <- r - 1
                        k <- k + 1
                if value <> 0 then
                    coefs.[off + natural.[k]] <- int16 value
                k <- k + 1
    if e.EobRun > 0 then
        while k <= se do
            let pos = natural.[k]
            if coefs.[off + pos] <> 0s then refine pos
            k <- k + 1
        e.EobRun <- e.EobRun - 1

// ---- Scans -------------------------------------------------------------------------------

/// Hostile files can repeat scans over a large image; legitimate encoders use a few dozen.
[<Literal>]
let private MaxScans = 1000

type private Scan =
    { Comps: Comp[]
      Ss: int
      Se: int
      Ah: int
      Al: int }

let private tableFor (tables: HuffTable[]) (slot: int) (isDc: bool) : HuffTable =
    let t = tables.[slot]
    if not (isNull t) then t
    elif slot = 0 then
        if isDc then buildHuff stdDcLumBits stdDcVals else buildHuff stdAcLumBits stdAcLumVals
    elif slot = 1 then
        if isDc then buildHuff stdDcChrBits stdDcVals else buildHuff stdAcChrBits stdAcChrVals
    else invalid (sprintf "jpeg: Huffman table %d not defined" slot)

let private parseSos (st: State) (p: int) (fin: int) : Scan =
    let ns = u8 st p
    if ns < 1 || ns > 4 || fin - p <> 4 + 2 * ns then invalid "jpeg: bad SOS"
    let chosen = Array.zeroCreate<Comp> ns
    let slots = Array.zeroCreate ns
    for i in 0 .. ns - 1 do
        let id = u8 st (p + 1 + 2 * i)
        slots.[i] <- u8 st (p + 2 + 2 * i)
        let mutable found : Comp = null
        for c in st.Comps do
            if isNull found && c.Id = id && not (Array.exists (fun (x: Comp) -> obj.ReferenceEquals(x, c)) chosen) then
                found <- c
        if isNull found then invalid "jpeg: SOS references an unknown component"
        chosen.[i] <- found
    let q = p + 1 + 2 * ns
    let ss = u8 st q
    let se = u8 st (q + 1)
    let ahal = u8 st (q + 2)
    let ah = ahal >>> 4
    let al = ahal &&& 15
    let scan =
        if st.Progressive then
            let bad =
                (if ss = 0 then se <> 0 else ss > se || se > 63 || ns <> 1)
                || (ah <> 0 && al <> ah - 1)
                || al > 13
            if bad then invalid "jpeg: bad progression parameters"
            { Comps = chosen; Ss = ss; Se = se; Ah = ah; Al = al }
        else { Comps = chosen; Ss = 0; Se = 63; Ah = 0; Al = 0 }
    if ns > 1 then
        let blocks = chosen |> Array.sumBy (fun c -> c.H * c.V)
        if blocks > 10 then invalid "jpeg: too many blocks in an MCU"
    let needDc = not st.Progressive || (scan.Ss = 0 && scan.Ah = 0)
    let needAc = not st.Progressive || scan.Ss > 0
    for i in 0 .. ns - 1 do
        let c = chosen.[i]
        let td = slots.[i] >>> 4
        let ta = slots.[i] &&& 15
        if td > 3 || ta > 3 then invalid "jpeg: bad Huffman table index"
        if needDc then
            let t = tableFor st.DcTables td true
            if t.MaxSymbol > 15 then invalid "jpeg: bad DC Huffman table"
            c.DcT <- t
        if needAc then c.AcT <- tableFor st.AcTables ta false
        if isNull c.Quant then
            let qt = st.Quant.[c.Tq]
            if isNull qt then invalid (sprintf "jpeg: quantization table %d not defined" c.Tq)
            c.Quant <- Array.copy qt
    scan

/// Decode the entropy-coded data of one scan starting at pos. Returns the position of the
/// marker that ends it (its 0xFF), or the end of the data.
let private runScan (st: State) (s: Scratch) (scan: Scan) (pos: int) : int =
    let e = Reader(st.Data, st.Fin)
    e.Pos <- pos
    e.Marker <- -1
    let comps = scan.Comps
    let single = comps.Length = 1
    let c0 = comps.[0]
    let mcusX = if single then c0.CompW else st.McuX
    let total = if single then c0.CompW * c0.CompH else st.McuX * st.McuY
    let mode =
        if not st.Progressive then 0
        elif scan.Ss = 0 then (if scan.Ah = 0 then 1 else 2)
        else (if scan.Ah = 0 then 3 else 4)
    for c in comps do
        c.Pred <- 0
        if st.Progressive then
            // jdphuff.c start_pass_phuff_decoder: coefficient-bit bookkeeping.
            for k in min scan.Ss 1 .. min 9 (max scan.Se 9) do
                c.PrevBits.[k] <- if st.Scans > 1 then c.CoefBits.[k] else 0
            for k in scan.Ss .. scan.Se do
                c.CoefBits.[k] <- scan.Al
    let ri = st.RestartInterval
    let mutable expected = 0
    let mutable insufficient = false
    let mutable lost = false
    let inline block (c: Comp) (bx: int) (by: int) =
        match mode with
        | 0 -> decodeBaseline e s c bx by
        | 1 -> decodeDcFirst e c ((by * c.BlocksW + bx) * 64) scan.Al
        | 2 -> decodeDcRefine e c ((by * c.BlocksW + bx) * 64) scan.Al
        | 3 -> decodeAcFirst e c ((by * c.BlocksW + bx) * 64) scan.Ss scan.Se scan.Al
        | _ -> decodeAcRefine e c ((by * c.BlocksW + bx) * 64) scan.Ss scan.Se scan.Al
    let mutable restartsLeft = ri
    let rowDiv = if single then mcusX * c0.V else mcusX
    let mutable m = 0
    let mutable stopScan = false
    while m < total && not stopScan do
        if not insufficient && exhausted e then
            insufficient <- true
            lost <- true
        if insufficient && (ri = 0 || (e.Marker >= 0xC0 && (e.Marker < 0xD0 || e.Marker > 0xD7))) then
            stopScan <- true
        else
            if not insufficient then st.LastGood <- m / rowDiv
            if ri > 0 then
                if restartsLeft = 0 then
                    // End of a restart interval: find RSTn, resynchronising as libjpeg does
                    // (jdmarker.c jpeg_resync_to_restart).
                    let mutable mk = nextMarker e
                    let mutable decided = false
                    while not decided do
                        if mk = 0xD0 + expected then
                            consumeMarker e
                            insufficient <- false
                            decided <- true
                        else
                            lost <- true
                            let action =
                                if mk < 0xC0 then 2
                                elif mk < 0xD0 || mk > 0xD7 then 3
                                elif mk = 0xD0 + ((expected + 1) &&& 7) || mk = 0xD0 + ((expected + 2) &&& 7) then 3
                                elif mk = 0xD0 + ((expected - 1) &&& 7) || mk = 0xD0 + ((expected - 2) &&& 7) then 2
                                else 1
                            if action = 1 then
                                consumeMarker e
                                insufficient <- false
                                decided <- true
                            elif action = 2 then
                                consumeMarker e
                                mk <- nextMarker e
                            else
                                // Leave the marker: the interval reads as empty (libjpeg keeps its
                                // out-of-data flag as it was, so the first MCU decodes from the
                                // zero bits fed at the marker).
                                decided <- true
                    expected <- (expected + 1) &&& 7
                    for c in comps do
                        c.Pred <- 0
                    e.EobRun <- 0
                    restartsLeft <- ri
                restartsLeft <- restartsLeft - 1
            if not insufficient then
                if single then
                    block c0 (m % mcusX) (m / mcusX)
                else
                    let mx = m % mcusX
                    let my = m / mcusX
                    for c in comps do
                        for v in 0 .. c.V - 1 do
                            for h in 0 .. c.H - 1 do
                                block c (mx * c.H + h) (my * c.V + v)
                if e.Bad then
                    e.Bad <- false
                    insufficient <- true
                    lost <- true
            if insufficient && (ri = 0 || (e.Marker >= 0xC0 && (e.Marker < 0xD0 || e.Marker > 0xD7))) then
                stopScan <- true
            elif insufficient && ri > 0 && restartsLeft > 0 then
                m <- m + 1 + restartsLeft
                restartsLeft <- 0
            else
                m <- m + 1
    if not insufficient && exhausted e then lost <- true
    if lost then st.Partial <- true
    elif not st.Progressive then
        for c in comps do
            c.Covered <- true
    nextMarker e |> ignore
    e.Pos

// ---- Marker loop -------------------------------------------------------------------------

/// Parse markers and decode scans. With stopAtSof, return right after the frame header.
let private parse (st: State) (ctx: DecodeContext) (stopAtSof: bool) (scaleOrientation: bool) =
    if st.Fin - st.Start < 3 || st.Data.[st.Start] <> 0xFFuy || st.Data.[st.Start + 1] <> 0xD8uy then
        invalid "jpeg: missing SOI"
    let s = Scratch()
    let mutable p = st.Start + 2
    let mutable stop = false
    while not stop do
        let code, q = readMarker st p
        if code < 0 then stop <- true
        else
        try
            match code with
            | 0xD9 ->
                st.EoiSeen <- true
                stop <- true
            | 0xD8 | 0x01 -> p <- q
            | c when c >= 0xD0 && c <= 0xD7 -> p <- q
            | _ ->
                let len = u16 st q
                if len < 2 then invalid "jpeg: bad marker length"
                let segEnd = q + len
                if segEnd > st.Fin then truncated ()
                let b = q + 2
                p <- segEnd
                match code with
                | 0xC4 -> parseDht st b segEnd
                | 0xC8 -> unsupported "jpeg: JPG extension"
                | 0xCC -> ()
                | c when c >= 0xC0 && c <= 0xCF ->
                    parseSof st b (len - 2) code
                    if stopAtSof then stop <- true
                | 0xDB -> parseDqt st b segEnd
                | 0xDD ->
                    if len < 4 then invalid "jpeg: bad DRI"
                    st.RestartInterval <- u16 st b
                | 0xDE | 0xDF -> unsupported "jpeg: hierarchical JPEG"
                | 0xDA ->
                    if not st.SofSeen then invalid "jpeg: SOS before SOF"
                    // mutable: Fable may move a single-use binding to its use.
                    let mutable scan = parseSos st b segEnd
                    if not st.Ready then
                        let o = if scaleOrientation then st.Orientation else 1
                        setup st ctx (chooseScale ctx st.Width st.Height o)
                    st.Scans <- st.Scans + 1
                    if st.Scans > MaxScans then
                        st.Partial <- true
                        stop <- true
                    else p <- runScan st s scan segEnd
                | c when c >= 0xE0 && c <= 0xEF -> parseApp st c b segEnd
                | _ -> ()
        with
        | DecodeFailure err when st.Ready && (match err with LimitExceeded _ -> false | _ -> true) ->
            // Damage after the first scan: keep what was decoded.
            st.Partial <- true
            stop <- true
    if not st.SofSeen then
        if stopAtSof then truncated () else invalid "jpeg: no frame header"

// ---- Output ------------------------------------------------------------------------------

/// Progressive: IDCT every block of the stored coefficients into the planes.
/// jdcoefct.c smoothing_ok: libjpeg smooths blocks of a progressive image whose low AC
/// coefficients are not all complete (a truncated file, or scans that stop early).
let private smoothingOk (st: State) =
    st.Comps |> Array.forall (fun c ->
        let q = c.Quant
        not (isNull q) && q.[0] <> 0 && q.[1] <> 0 && q.[8] <> 0 && q.[16] <> 0 && q.[9] <> 0
        && q.[2] <> 0 && q.[3] <> 0 && q.[10] <> 0 && q.[17] <> 0 && q.[24] <> 0
        && c.CoefBits.[0] >= 0)
    && st.Comps |> Array.exists (fun c ->
        let mutable any = false
        for k in 1 .. 9 do
            if c.CoefBits.[k] <> 0 then any <- true
        any)

/// One estimate of jdcoefct.c decompress_smooth_data. 64-bit: DC sums times a 16-bit
/// quantizer exceed 32 bits (not a hot path: only images that need smoothing).
let private smoothPredict (q00: int) (sum: int) (q: int) (al: int) : int =
    let num = int64 q00 * int64 sum
    let mag = (int64 (q <<< 7) + (if num >= 0L then num else -num)) / int64 (q <<< 8)
    let mutable pred = int mag
    if al > 0 && pred >= (1 <<< al) then pred <- (1 <<< al) - 1
    if num >= 0L then pred else -pred

/// Smoothed IDCT input for every block of a component (jdcoefct.c decompress_smooth_data).
let private smoothComponent (st: State) (c: Comp) (s: Scratch) =
    let coefs = c.Coefs
    let q = c.Quant
    let cur = Array.sub c.CoefBits 0 10
    let prev = if st.Scans > 1 then Array.copy c.PrevBits else Array.create 10 -1
    let ws = Array.zeroCreate<int> 64
    let dc = Array.zeroCreate<int> 25 // 5 x 5 DC neighbourhood: DC01..DC25 = dc.[0..24]
    let total = st.McuY
    let lastRow = total - 1
    let lastCol = c.CompW - 1
    let blk = s.Block
    for by in 0 .. c.CompH - 1 do
        let imcu = by / c.V
        let b = by - imcu * c.V
        let blockRows =
            if imcu < lastRow then c.V
            else (let r = c.CompH % c.V in if r = 0 then c.V else r)
        let ibr = imcu * blockRows + b
        let ibrs = blockRows * total
        let clampRow r = max 0 (min (c.BlocksH - 1) r)
        let pRow = if ibr > 0 then by - 1 else by
        let ppRow = if ibr > 1 then by - 2 else pRow
        let nRow = if ibr < ibrs - 1 then by + 1 else by
        let nnRow = if ibr < ibrs - 2 then by + 2 else nRow
        let rows = [| clampRow ppRow; clampRow pRow; by; clampRow nRow; clampRow nnRow |]
        let dcAt (r: int) (col: int) = int coefs.[(rows.[r] * c.BlocksW + col) * 64]
        let bitsArr = if imcu > st.LastGood then prev else cur
        let changeDc =
            let mutable all = true
            for k in 1 .. 9 do
                if bitsArr.[k] <> -1 then all <- false
            all
        for r in 0 .. 4 do
            let v = dcAt r 0
            for col in 0 .. 4 do
                dc.[r * 5 + col] <- v
        for col in 0 .. lastCol do
            let off = (by * c.BlocksW + col) * 64
            for i in 0 .. 63 do
                ws.[i] <- int coefs.[off + i]
            if col = 0 && col < lastCol then
                for r in 0 .. 4 do
                    let v = dcAt r 1
                    dc.[r * 5 + 3] <- v
                    dc.[r * 5 + 4] <- v
            if col + 1 < lastCol then
                for r in 0 .. 4 do
                    dc.[r * 5 + 4] <- dcAt r (col + 2)
            let inline d (n: int) = dc.[n - 1]
            let q00 = q.[0]
            let inline est (k: int) (pos: int) (sum: int) =
                let al = bitsArr.[k]
                if al <> 0 && ws.[pos] = 0 then ws.[pos] <- wrap16 (smoothPredict q00 sum q.[pos] al)
            est 1 1
                (if changeDc then
                    -(d 1) - d 2 + d 4 + d 5 - 3 * d 6 + 13 * d 7 - 13 * d 9 + 3 * d 10 - 3 * d 11 + 38 * d 12
                    - 38 * d 14 + 3 * d 15 - 3 * d 16 + 13 * d 17 - 13 * d 19 + 3 * d 20 - d 21 - d 22 + d 24 + d 25
                 else -7 * d 11 + 50 * d 12 - 50 * d 14 + 7 * d 15)
            est 2 8
                (if changeDc then
                    -(d 1) - 3 * d 2 - 3 * d 3 - 3 * d 4 - d 5 - d 6 + 13 * d 7 + 38 * d 8 + 13 * d 9 - d 10 + d 16
                    - 13 * d 17 - 38 * d 18 - 13 * d 19 + d 20 + d 21 + 3 * d 22 + 3 * d 23 + 3 * d 24 + d 25
                 else -7 * d 3 + 50 * d 8 - 50 * d 18 + 7 * d 23)
            est 3 16
                (if changeDc then
                    d 3 + 2 * d 7 + 7 * d 8 + 2 * d 9 - 5 * d 12 - 14 * d 13 - 5 * d 14 + 2 * d 17 + 7 * d 18 + 2 * d 19 + d 23
                 else -(d 3) + 13 * d 8 - 24 * d 13 + 13 * d 18 - d 23)
            est 4 9
                (if changeDc then -(d 1) + d 5 + 9 * d 7 - 9 * d 9 - 9 * d 17 + 9 * d 19 + d 21 - d 25
                 else d 10 + d 16 - 10 * d 17 + 10 * d 19 - d 2 - d 20 + d 22 - d 24 + d 4 - d 6 + 10 * d 7 - 10 * d 9)
            est 5 2
                (if changeDc then
                    2 * d 7 - 5 * d 8 + 2 * d 9 + d 11 + 7 * d 12 - 14 * d 13 + 7 * d 14 + d 15 + 2 * d 17 - 5 * d 18 + 2 * d 19
                 else -(d 11) + 13 * d 12 - 24 * d 13 + 13 * d 14 - d 15)
            if changeDc then
                est 6 3 (d 7 - d 9 + 2 * d 12 - 2 * d 14 + d 17 - d 19)
                est 7 10 (d 7 - 3 * d 8 + d 9 - d 17 + 3 * d 18 - d 19)
                est 8 17 (d 7 - d 9 - 3 * d 12 + 3 * d 14 + d 17 - d 19)
                est 9 24 (d 7 + 2 * d 8 + d 9 - d 17 - 2 * d 18 - d 19)
                let sum =
                    -2 * d 1 - 6 * d 2 - 8 * d 3 - 6 * d 4 - 2 * d 5 - 6 * d 6 + 6 * d 7 + 42 * d 8 + 6 * d 9 - 6 * d 10
                    - 8 * d 11 + 42 * d 12 + 152 * d 13 + 42 * d 14 - 8 * d 15 - 6 * d 16 + 6 * d 17 + 42 * d 18
                    + 6 * d 19 - 6 * d 20 - 2 * d 21 - 6 * d 22 - 8 * d 23 - 6 * d 24 - 2 * d 25
                ws.[0] <- wrap16 (smoothPredict q00 sum q00 0)
            blk.[0] <- ws.[0] * q.[0]
            let mutable ac = false
            for i in 1 .. 63 do
                let v = ws.[i]
                if v <> 0 then
                    ac <- true
                    blk.[i] <- v * q.[i]
                else blk.[i] <- 0
            idctToPlane s c col by ac
            for r in 0 .. 4 do
                for k in 0 .. 3 do
                    dc.[r * 5 + k] <- dc.[r * 5 + k + 1]

/// Progressive: IDCT every block of the stored coefficients into the planes.
let private finishProgressive (st: State) (ctx: DecodeContext) (s: Scratch) =
    let blk = s.Block
    let smooth = smoothingOk st
    for c in st.Comps do
        let bs = c.Bs
        c.Plane <- ctx.AllocBytes(int64 c.BlocksW * int64 c.BlocksH * int64 (bs * bs))
        let q = if isNull c.Quant then Array.zeroCreate 64 else c.Quant
        let coefs = c.Coefs
        if smooth then smoothComponent st c s
        else
            for by in 0 .. c.CompH - 1 do
                for bx in 0 .. c.CompW - 1 do
                    let off = (by * c.BlocksW + bx) * 64
                    blk.[0] <- int coefs.[off] * q.[0]
                    let mutable ac = false
                    for i in 1 .. 63 do
                        let v = int coefs.[off + i]
                        if v <> 0 then
                            ac <- true
                            blk.[i] <- v * q.[i]
                        else blk.[i] <- 0
                    idctToPlane s c bx by ac
        ctx.Release(int64 coefs.Length * 2L)
        c.Coefs <- null

/// Rows of upsampled components: calls emit y for each output row after pointing
/// rows.[ci] / offs.[ci] at component ci's samples for that row (OutW of them).
let private emitRows (st: State) (emit: int -> byte[][] -> int[] -> unit) =
    let comps = st.Comps
    let n = comps.Length
    let w = st.OutW
    let rows = Array.zeroCreate<byte[]> n
    let offs = Array.zeroCreate n
    let fancy = st.Scale > 1
    let tmps = comps |> Array.map (fun c -> Array.zeroCreate<byte> (max (w + c.Hr) (2 * c.OutW) + 8))
    for y in 0 .. st.OutH - 1 do
        for ci in 0 .. n - 1 do
            let c = comps.[ci]
            let plane = c.Plane
            let stride = c.Stride
            let tmp = tmps.[ci]
            let cw = c.OutW
            if c.Hr = 1 && c.Vr = 1 then
                rows.[ci] <- plane
                offs.[ci] <- y * stride
            elif c.Hr = 2 && c.Vr = 1 && fancy && cw > 2 then
                // jdsample.c h2v1_fancy_upsample
                let i0 = y * stride
                let mutable inv = int plane.[i0]
                tmp.[0] <- byte inv
                tmp.[1] <- byte ((inv * 3 + int plane.[i0 + 1] + 2) >>> 2)
                let x0 =
#if !FABLE_COMPILER && !NETSTANDARD2_0
                    if UpsampleFast.supported && Simd.enabled () then UpsampleFast.h2v1 plane i0 cw tmp else
#endif
                        1
                for x in x0 .. cw - 2 do
                    let v = int plane.[i0 + x] * 3
                    tmp.[2 * x] <- byte ((v + int plane.[i0 + x - 1] + 1) >>> 2)
                    tmp.[2 * x + 1] <- byte ((v + int plane.[i0 + x + 1] + 2) >>> 2)
                inv <- int plane.[i0 + cw - 1]
                tmp.[2 * cw - 2] <- byte ((inv * 3 + int plane.[i0 + cw - 2] + 1) >>> 2)
                tmp.[2 * cw - 1] <- byte inv
                rows.[ci] <- tmp
                offs.[ci] <- 0
            elif c.Hr = 1 && c.Vr = 2 && fancy then
                // jdsample.c h1v2_fancy_upsample
                let sy = y >>> 1
                let above = (y &&& 1) = 0
                let fy = if above then max 0 (sy - 1) else min (c.OutH - 1) (sy + 1)
                let bias = if above then 1 else 2
                let i0 = sy * stride
                let i1 = fy * stride
                for x in 0 .. cw - 1 do
                    tmp.[x] <- byte ((int plane.[i0 + x] * 3 + int plane.[i1 + x] + bias) >>> 2)
                rows.[ci] <- tmp
                offs.[ci] <- 0
            elif c.Hr = 2 && c.Vr = 2 && fancy && cw > 2 then
                // jdsample.c h2v2_fancy_upsample
                let sy = y >>> 1
                let fy = if (y &&& 1) = 0 then max 0 (sy - 1) else min (c.OutH - 1) (sy + 1)
                let i0 = sy * stride
                let i1 = fy * stride
                let mutable this = int plane.[i0] * 3 + int plane.[i1]
                let mutable next = int plane.[i0 + 1] * 3 + int plane.[i1 + 1]
                tmp.[0] <- byte ((this * 4 + 8) >>> 4)
                tmp.[1] <- byte ((this * 3 + next + 7) >>> 4)
                let mutable last = this
                this <- next
                let x0 =
#if !FABLE_COMPILER && !NETSTANDARD2_0
                    if UpsampleFast.supported && Simd.enabled () then UpsampleFast.h2v2 plane i0 i1 cw tmp else
#endif
                        1
                if x0 > 1 then
                    last <- int plane.[i0 + x0 - 1] * 3 + int plane.[i1 + x0 - 1]
                    this <- int plane.[i0 + x0] * 3 + int plane.[i1 + x0]
                for x in x0 .. cw - 2 do
                    next <- int plane.[i0 + x + 1] * 3 + int plane.[i1 + x + 1]
                    tmp.[2 * x] <- byte ((this * 3 + last + 8) >>> 4)
                    tmp.[2 * x + 1] <- byte ((this * 3 + next + 7) >>> 4)
                    last <- this
                    this <- next
                tmp.[2 * cw - 2] <- byte ((this * 3 + last + 8) >>> 4)
                tmp.[2 * cw - 1] <- byte ((this * 4 + 7) >>> 4)
                rows.[ci] <- tmp
                offs.[ci] <- 0
            else
                // Box replication (jdsample.c int_upsample, h2v1_upsample, h2v2_upsample).
                let sy = min (c.OutH - 1) (y / c.Vr)
                let i0 = sy * stride
                let hr = c.Hr
                if hr = 1 then
                    rows.[ci] <- plane
                    offs.[ci] <- i0
                else
                    let cols = (w + hr - 1) / hr
                    for x in 0 .. cols - 1 do
                        let v = plane.[i0 + x]
                        let o = x * hr
                        for j in 0 .. hr - 1 do
                            tmp.[o + j] <- v
                    rows.[ci] <- tmp
                    offs.[ci] <- 0
        emit y rows offs

/// Decode a whole stream to planes. Fails when no scan was reached.
let private decodeState (data: byte[]) (start: int) (fin: int) (ctx: DecodeContext) (scaleOrientation: bool) : State =
    let st = State(data, start, fin)
    parse st ctx false scaleOrientation
    if not st.Ready then fail Truncated
    if st.Progressive then
        finishProgressive st ctx (Scratch())
        if not st.EoiSeen then st.Partial <- true
    elif st.Comps |> Array.exists (fun c -> not c.Covered) then st.Partial <- true
    st

// ---- .NET fast paths (System.Numerics.Vector), bit-exact twins of the portable code ----------

#if !FABLE_COMPILER && !NETSTANDARD2_0
module private Fast =
    open System.Numerics

    /// YCbCr to opaque 0xAARRGGBB for x in [0, n): the arithmetic of Color.ycbcr (jdcolor.c's
    /// tables are these products, rounded the same way). Returns how many pixels it did;
    /// the caller finishes the row with the scalar code.
    let ycbcrRow (y: byte[]) (yo: int) (cb: byte[]) (cbo: int) (cr: byte[]) (cro: int) (dst: uint32[]) (o: int) (n: int) : int =
        let step = Vector<byte>.Count
        let lanes = Vector<int>.Count
        let c128 = Vector<int>(128)
        let half = Vector<int>(32768)
        let kr = Vector<int>(91881)
        let kb = Vector<int>(116130)
        let kgb = Vector<int>(-22554)
        let kgr = Vector<int>(-46802)
        let zero = Vector<int>.Zero
        let c255 = Vector<int>(255)
        let alpha = Vector<int>(0xFF000000 |> int)
        let wy = Array.zeroCreate<Vector<int>> 4
        let wb = Array.zeroCreate<Vector<int>> 4
        let wr = Array.zeroCreate<Vector<int>> 4
        let widen (v: Vector<byte>) (out: Vector<int>[]) =
            let mutable lo = Vector<uint16>.Zero
            let mutable hi = Vector<uint16>.Zero
            Vector.Widen(v, &lo, &hi)
            let mutable a = Vector<uint32>.Zero
            let mutable b = Vector<uint32>.Zero
            Vector.Widen(lo, &a, &b)
            out.[0] <- Vector.AsVectorInt32 a
            out.[1] <- Vector.AsVectorInt32 b
            Vector.Widen(hi, &a, &b)
            out.[2] <- Vector.AsVectorInt32 a
            out.[3] <- Vector.AsVectorInt32 b
        let mutable x = 0
        if Vector.IsHardwareAccelerated then
            while x + step <= n && yo + x + step <= y.Length && cbo + x + step <= cb.Length && cro + x + step <= cr.Length do
                widen (Vector<byte>(y, yo + x)) wy
                widen (Vector<byte>(cb, cbo + x)) wb
                widen (Vector<byte>(cr, cro + x)) wr
                for j in 0 .. 3 do
                    let yv = wy.[j]
                    let cbm = wb.[j] - c128
                    let crm = wr.[j] - c128
                    let r = Vector.Min(Vector.Max(yv + Vector.ShiftRightArithmetic(crm * kr + half, 16), zero), c255)
                    let g = Vector.Min(Vector.Max(yv + Vector.ShiftRightArithmetic(cbm * kgb + crm * kgr + half, 16), zero), c255)
                    let b = Vector.Min(Vector.Max(yv + Vector.ShiftRightArithmetic(cbm * kb + half, 16), zero), c255)
                    let p = alpha ||| Vector.ShiftLeft(r, 16) ||| Vector.ShiftLeft(g, 8) ||| b
                    (Vector.AsVectorUInt32 p).CopyTo(dst, o + x + j * lanes)
                x <- x + step
        x
#endif

// ---- Public API ----------------------------------------------------------------------------

/// Header information: display size (axes swapped for EXIF orientations 5..8), orientation.
/// Reads the markers up to the frame header only.
let probe (data: byte[]) : ImageInfo =
    let st = State(data, 0, data.Length)
    parse st (DecodeContext()) true false
    let swap = st.Orientation >= 5
    { Format = ImageFormat.Jpeg
      Width = (if swap then st.Height else st.Width)
      Height = (if swap then st.Width else st.Height)
      FrameCount = 1
      HasAlpha = false
      Orientation = st.Orientation }

/// Decode the JPEG stream in data[offset .. offset + length) to its components, for PDF's
/// DCTDecode. `colorTransform` is the /ColorTransform entry of the filter's parameters
/// when present: 0 = samples as coded, 1 = YCbCr (3 components) or YCCK (4 components) to
/// be converted; None = the stream decides (Adobe APP14 flag, JFIF, component ids, as
/// libjpeg). No conversion to RGB is done for CMYK. The context's MaxWidth/MaxHeight
/// select DCT scaling (EXIF orientation is not applied and does not affect the bound).
let decodeStream (data: byte[]) (offset: int) (length: int) (ctx: DecodeContext) (colorTransform: int option) : JpegComponents =
    if offset < 0 || length < 0 || offset > data.Length - length then invalid "jpeg: bad stream range"
    let st = decodeState data offset (offset + length) ctx false
    let n = st.Comps.Length
    let cs =
        match colorTransform, n with
        | _, 1 -> Gray
        | Some 0, 3 -> Rgb
        | Some _, 3 -> YCbCr
        | Some 0, _ -> Cmyk
        | Some _, _ -> Ycck
        | None, _ -> colorSpace st
    let w = st.OutW
    let out = ctx.AllocBytes(int64 w * int64 st.OutH * int64 n)
    emitRows st (fun y rows offs ->
        let o = y * w * n
        match cs with
        | Gray ->
            Array.blit rows.[0] offs.[0] out o w
        | Rgb | Cmyk ->
            for x in 0 .. w - 1 do
                for ci in 0 .. n - 1 do
                    out.[o + x * n + ci] <- rows.[ci].[offs.[ci] + x]
        | YCbCr | Ycck ->
            let yr, yo = rows.[0], offs.[0]
            let cbr, cbo = rows.[1], offs.[1]
            let crr, cro = rows.[2], offs.[2]
            for x in 0 .. w - 1 do
                let p = Color.ycbcr (int yr.[yo + x]) (int cbr.[cbo + x]) (int crr.[cro + x])
                let d = o + x * n
                if n = 3 then
                    out.[d] <- byte (Argb.r p)
                    out.[d + 1] <- byte (Argb.g p)
                    out.[d + 2] <- byte (Argb.b p)
                else
                    // libjpeg ycck_cmyk_convert: C = 255 - R ..., K as stored.
                    out.[d] <- byte (255 - Argb.r p)
                    out.[d + 1] <- byte (255 - Argb.g p)
                    out.[d + 2] <- byte (255 - Argb.b p)
                    out.[d + 3] <- rows.[3].[offs.[3] + x])
    { Width = w
      Height = st.OutH
      Components = n
      AdobeTransform = st.Adobe
      ColorTransform = (match cs with YCbCr | Ycck -> 1 | _ -> 0)
      Data = out
      Partial = st.Partial
      Orientation = st.Orientation }

/// Decode to straight, opaque 0xAARRGGBB at the stored orientation (the façade applies
/// EXIF orientation). With MaxWidth/MaxHeight, DCT scaling reduces the size by up to 8 while
/// staying at least the fitted size; Width/Height are then the scaled size.
let decode (data: byte[]) (ctx: DecodeContext) : RawImage =
    let st = decodeState data 0 data.Length ctx true
    let w = st.OutW
    let px = ctx.AllocPixels(int64 w * int64 st.OutH)
    let cs = colorSpace st
    emitRows st (fun y rows offs ->
        let o = y * w
        let r0, o0 = rows.[0], offs.[0]
        match cs with
        | Gray ->
            for x in 0 .. w - 1 do
                px.[o + x] <- Color.gray (int r0.[o0 + x])
        | YCbCr ->
            let r1, o1 = rows.[1], offs.[1]
            let r2, o2 = rows.[2], offs.[2]
            let start =
#if !FABLE_COMPILER && !NETSTANDARD2_0
                if Simd.enabled () then Fast.ycbcrRow r0 o0 r1 o1 r2 o2 px o w else
#endif
                    0
            for x in start .. w - 1 do
                px.[o + x] <- Color.ycbcr (int r0.[o0 + x]) (int r1.[o1 + x]) (int r2.[o2 + x])
        | Rgb ->
            let r1, o1 = rows.[1], offs.[1]
            let r2, o2 = rows.[2], offs.[2]
            for x in 0 .. w - 1 do
                px.[o + x] <- Argb.opaque (int r0.[o0 + x]) (int r1.[o1 + x]) (int r2.[o2 + x])
        | Cmyk ->
            let r1, o1 = rows.[1], offs.[1]
            let r2, o2 = rows.[2], offs.[2]
            let r3, o3 = rows.[3], offs.[3]
            for x in 0 .. w - 1 do
                px.[o + x] <- Color.cmykInverted (int r0.[o0 + x]) (int r1.[o1 + x]) (int r2.[o2 + x]) (int r3.[o3 + x])
        | Ycck ->
            let r1, o1 = rows.[1], offs.[1]
            let r2, o2 = rows.[2], offs.[2]
            let r3, o3 = rows.[3], offs.[3]
            for x in 0 .. w - 1 do
                px.[o + x] <- Color.ycck (int r0.[o0 + x]) (int r1.[o1 + x]) (int r2.[o2 + x]) (int r3.[o3 + x]))
    { Width = w
      Height = st.OutH
      Frames = [ { Pixels = px; DelayMs = 0 } ]
      LoopCount = 1
      Orientation = st.Orientation
      Partial = st.Partial
      HasAlpha = false }
