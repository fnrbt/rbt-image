/// WebP lossless (VP8L) decoder: a port of libwebp 1.5.0 (src/dec/vp8l_dec.c,
/// src/utils/huffman_utils.c, src/dsp/lossless.c) with the same validation rules, the
/// same end-of-stream rule and bit-exact inverse transforms.
///
/// Used for VP8L image chunks and for VP8L-compressed ALPH chunks (alpha in green).
module Rbt.Image.Formats.Vp8l

open Rbt.Image
open Rbt.Image.Codecs
open System.Runtime.CompilerServices

// ---------------------------------------------------------------------------------
// Bit reader.

/// LSB-first reader over data[start .. fin). Bytes past the end read as zero. libwebp's
/// end-of-stream rule: more bits consumed than the data holds, where data shorter than 8
/// bytes counts as 8 bytes (its 64-bit window is preloaded).
[<AllowNullLiteral>]
type internal BitReader(data: byte[], start: int, fin: int) =
    let fin = max start (min fin data.Length)
    let limitBits = 8 * max (fin - start) 8
    let mutable pos = start
    let mutable buf = 0u
    let mutable count = 0

    /// Make at least 25 bits available.
    member _.Fill() =
        while count <= 24 do
            if pos < fin then buf <- buf ||| (uint32 data.[pos] <<< count)
            pos <- pos + 1
            count <- count + 8

    /// Make at least 15 bits available (one Huffman code).
    member inline this.Fill15() = if count < 15 then this.Fill()

    member _.Bits = buf
    member _.Consume(n: int) =
        buf <- buf >>> n
        count <- count - n

    /// Read n <= 24 bits.
    member this.Read(n: int) : int =
        if n = 0 then 0
        else
            if count < n then this.Fill()
            let mutable v = int (buf &&& ((1u <<< n) - 1u))
            buf <- buf >>> n
            count <- count - n
            v

    /// True when more bits were consumed than the data holds.
    member _.Eos = (pos - start) * 8 - count > limitBits
    /// Bits consumed so far.
    member _.Consumed = (pos - start) * 8 - count

// ---------------------------------------------------------------------------------
// Huffman tables (huffman_utils.c). Entry = (bits <<< 16) ||| value; a root entry with
// bits > 8 links to a second-level table at (its index + value) of size 2^(bits - 8).

[<Literal>]
let private TableBits = 8
[<Literal>]
let private MaxCodeLength = 15
[<Literal>]
let private NumLiteralCodes = 256
[<Literal>]
let private NumLengthCodes = 24
[<Literal>]
let private NumDistanceCodes = 40
[<Literal>]
let private CodeLengthCodes = 19
[<Literal>]
let private MaxCacheBits = 11

let inline private nextKey (key: int) (len: int) =
    let mutable step = 1 <<< (len - 1)
    while key &&& step <> 0 do
        step <- step >>> 1
    if step <> 0 then (key &&& (step - 1)) + step else key

let inline private replicate (table: int[]) (baseIx: int) (step: int) (fin: int) (code: int) =
    let mutable e = fin
    e <- e - step
    table.[baseIx + e] <- code
    while e > 0 do
        e <- e - step
        table.[baseIx + e] <- code

let private nextTableBitSize (count: int[]) (len0: int) (rootBits: int) =
    let mutable len = len0
    let mutable left = 1 <<< (len - rootBits)
    let mutable fin = false
    while not fin && len < MaxCodeLength do
        left <- left - count.[len]
        if left <= 0 then fin <- true
        else
            len <- len + 1
            left <- left <<< 1
    len - rootBits

/// libwebp's BuildHuffmanTable: returns the table size, or 0 for an invalid code
/// (over-subscribed, incomplete with more than one symbol, or empty). With root = null
/// only the size is computed.
let private buildTable (root: int[]) (rootBits: int) (codeLengths: int[]) (n: int) : int =
    let count = Array.zeroCreate (MaxCodeLength + 1)
    let offset = Array.zeroCreate (MaxCodeLength + 1)
    let mutable bad = false
    for s in 0 .. n - 1 do
        let l = codeLengths.[s]
        if l > MaxCodeLength || l < 0 then bad <- true
        else count.[l] <- count.[l] + 1
    if bad || count.[0] = n then 0
    else
    offset.[1] <- 0
    for len in 1 .. MaxCodeLength - 1 do
        if count.[len] > (1 <<< len) then bad <- true
        offset.[len + 1] <- offset.[len] + count.[len]
    if bad then 0
    else
    let sorted = if isNull root then null else Array.zeroCreate n
    for s in 0 .. n - 1 do
        let l = codeLengths.[s]
        if l > 0 then
            if not (isNull sorted) then sorted.[offset.[l]] <- s
            offset.[l] <- offset.[l] + 1
    let mutable totalSize = 1 <<< rootBits
    if offset.[MaxCodeLength] = 1 then
        // A single symbol: zero bits.
        if not (isNull root) then
            replicate root 0 1 totalSize sorted.[0]
        totalSize
    else
    let mutable tableIx = 0              // start of the current table in root
    let mutable low = -1
    let mask = totalSize - 1
    let mutable key = 0
    let mutable numNodes = 1
    let mutable numOpen = 1
    let mutable tableBits = rootBits
    let mutable tableSize = 1 <<< tableBits
    let mutable symbol = 0
    let mutable step = 2
    let mutable len = 1
    while not bad && len <= rootBits do
        numOpen <- numOpen <<< 1
        numNodes <- numNodes + numOpen
        numOpen <- numOpen - count.[len]
        if numOpen < 0 then bad <- true
        elif not (isNull root) then
            while count.[len] > 0 do
                replicate root key step tableSize ((len <<< 16) ||| sorted.[symbol])
                symbol <- symbol + 1
                key <- nextKey key len
                count.[len] <- count.[len] - 1
        len <- len + 1
        step <- step <<< 1
    len <- rootBits + 1
    step <- 2
    while not bad && len <= MaxCodeLength do
        numOpen <- numOpen <<< 1
        numNodes <- numNodes + numOpen
        numOpen <- numOpen - count.[len]
        if numOpen < 0 then bad <- true
        else
            while count.[len] > 0 do
                if (key &&& mask) <> low then
                    if not (isNull root) then tableIx <- tableIx + tableSize
                    tableBits <- nextTableBitSize count len rootBits
                    tableSize <- 1 <<< tableBits
                    totalSize <- totalSize + tableSize
                    low <- key &&& mask
                    if not (isNull root) then
                        root.[low] <- ((tableBits + rootBits) <<< 16) ||| (tableIx - low)
                if not (isNull root) then
                    replicate root (tableIx + (key >>> rootBits)) step tableSize (((len - rootBits) <<< 16) ||| sorted.[symbol])
                    symbol <- symbol + 1
                key <- nextKey key len
                count.[len] <- count.[len] - 1
        len <- len + 1
        step <- step <<< 1
    if bad then 0
    elif numNodes <> 2 * offset.[MaxCodeLength] - 1 then 0
    else totalSize

let private buildTableChecked (ctx: DecodeContext) (rootBits: int) (codeLengths: int[]) (n: int) : int[] =
    let size = buildTable null rootBits codeLengths n
    if size = 0 then invalid "webp lossless: invalid Huffman code"
    let t = ctx.AllocInt32(int64 size)
    buildTable t rootBits codeLengths n |> ignore
    t

/// Decode one symbol (libwebp ReadSymbol).
let inline private readSymbol (t: int[]) (br: BitReader) : int =
    br.Fill15()
    let mutable v = br.Bits
    let ix = int (v &&& 0xFFu)
    let e = t.[ix]
    let bits = e >>> 16
    if bits > TableBits then
        br.Consume TableBits
        let nbits = bits - TableBits
        let e2 = t.[ix + (e &&& 0xFFFF) + int ((v >>> TableBits) &&& ((1u <<< nbits) - 1u))]
        br.Consume(e2 >>> 16)
        e2 &&& 0xFFFF
    else
        br.Consume bits
        e &&& 0xFFFF

// ---------------------------------------------------------------------------------
// Huffman code groups.

[<AllowNullLiteral>]
type internal HGroup() =
    member val Green: int[] = null with get, set
    member val Red: int[] = null with get, set
    member val Blue: int[] = null with get, set
    member val Alpha: int[] = null with get, set
    member val Dist: int[] = null with get, set
    member val TrivialLiteral = false with get, set
    member val TrivialCode = false with get, set
    member val LiteralArb = 0u with get, set
    member val UsePacked = false with get, set
    /// Packed table (6 bits): bits (>= 0x100: not a literal, value is the code).
    member val PackedBits: int[] = null with get, set
    member val PackedValue: uint32[] = null with get, set

/// Entropy-coding state of one image level.
type internal Meta =
    { Groups: HGroup[]
      HuffImage: int[]
      HuffXSize: int
      HuffBits: int
      CacheBits: int }

let private kCodeLengthCodeOrder = [| 17; 18; 0; 1; 2; 3; 4; 5; 16; 6; 7; 8; 9; 10; 11; 12; 13; 14; 15 |]
let private kCodeToPlane =
    [| 0x18; 0x07; 0x17; 0x19; 0x28; 0x06; 0x27; 0x29; 0x16; 0x1a
       0x26; 0x2a; 0x38; 0x05; 0x37; 0x39; 0x15; 0x1b; 0x36; 0x3a
       0x25; 0x2b; 0x48; 0x04; 0x47; 0x49; 0x14; 0x1c; 0x35; 0x3b
       0x46; 0x4a; 0x24; 0x2c; 0x58; 0x45; 0x4b; 0x34; 0x3c; 0x03
       0x57; 0x59; 0x13; 0x1d; 0x56; 0x5a; 0x23; 0x2d; 0x44; 0x4c
       0x55; 0x5b; 0x33; 0x3d; 0x68; 0x02; 0x67; 0x69; 0x12; 0x1e
       0x66; 0x6a; 0x22; 0x2e; 0x54; 0x5c; 0x43; 0x4d; 0x65; 0x6b
       0x32; 0x3e; 0x78; 0x01; 0x77; 0x79; 0x53; 0x5d; 0x11; 0x1f
       0x64; 0x6c; 0x42; 0x4e; 0x76; 0x7a; 0x21; 0x2f; 0x75; 0x7b
       0x31; 0x3f; 0x63; 0x6d; 0x52; 0x5e; 0x00; 0x74; 0x7c; 0x41
       0x4f; 0x10; 0x20; 0x62; 0x6e; 0x30; 0x73; 0x7d; 0x51; 0x5f
       0x40; 0x72; 0x7e; 0x61; 0x6f; 0x50; 0x71; 0x7f; 0x60; 0x70 |]

let private alphabetSize (j: int) (cacheBits: int) =
    match j with
    | 0 -> NumLiteralCodes + NumLengthCodes + (if cacheBits > 0 then 1 <<< cacheBits else 0)
    | 4 -> NumDistanceCodes
    | _ -> NumLiteralCodes

let private readCodeLengths (ctx: DecodeContext) (br: BitReader) (clcl: int[]) (numSymbols: int) (codeLengths: int[]) =
    let size = buildTable null 7 clcl CodeLengthCodes
    if size = 0 then invalid "webp lossless: invalid code-length code"
    let table = Array.zeroCreate size
    buildTable table 7 clcl CodeLengthCodes |> ignore
    let mutable maxSymbol =
        if br.Read 1 <> 0 then
            let mutable lengthNBits = 2 + 2 * br.Read 3
            let mutable m = 2 + br.Read lengthNBits
            if m > numSymbols then invalid "webp lossless: code-length count"
            m
        else numSymbols
    let mutable symbol = 0
    let mutable prevLen = 8
    let mutable fin = false
    while not fin && symbol < numSymbols do
        if maxSymbol = 0 then fin <- true
        else
            maxSymbol <- maxSymbol - 1
            br.Fill15()
            let mutable e = table.[int (br.Bits &&& 0x7Fu)]
            br.Consume(e >>> 16)
            let codeLen = e &&& 0xFFFF
            if codeLen < 16 then
                codeLengths.[symbol] <- codeLen
                symbol <- symbol + 1
                if codeLen <> 0 then prevLen <- codeLen
            else
                let slot = codeLen - 16
                let extraBits = match slot with 0 -> 2 | 1 -> 3 | _ -> 7
                let repeatOffset = if slot = 2 then 11 else 3
                let mutable repeat = br.Read extraBits + repeatOffset
                if symbol + repeat > numSymbols then invalid "webp lossless: code-length repeat"
                let length = if codeLen = 16 then prevLen else 0
                for _ in 1 .. repeat do
                    codeLengths.[symbol] <- length
                    symbol <- symbol + 1
    ignore ctx

/// ReadHuffmanCode: fills codeLengths[0 .. alphabet) and returns them validated.
let private readCode (ctx: DecodeContext) (br: BitReader) (alphabet: int) (codeLengths: int[]) =
    for i in 0 .. alphabet - 1 do
        codeLengths.[i] <- 0
    if br.Read 1 <> 0 then
        // Simple code: one or two symbols of length 1.
        let mutable numSymbols = br.Read 1 + 1
        let mutable firstBits = if br.Read 1 = 0 then 1 else 8
        codeLengths.[br.Read firstBits] <- 1
        if numSymbols = 2 then codeLengths.[br.Read 8] <- 1
    else
        let clcl = Array.zeroCreate CodeLengthCodes
        let mutable numCodes = br.Read 4 + 4
        for i in 0 .. numCodes - 1 do
            clcl.[kCodeLengthCodeOrder.[i]] <- br.Read 3
        readCodeLengths ctx br clcl alphabet codeLengths
    if br.Eos then truncated ()

let private buildPacked (g: HGroup) =
    let bits = Array.zeroCreate 64
    let values = Array.zeroCreate 64
    for code in 0 .. 63 do
        let h = g.Green.[code]
        if (h &&& 0xFFFF) >= NumLiteralCodes then
            bits.[code] <- (h >>> 16) + 0x100
            values.[code] <- uint32 (h &&& 0xFFFF)
        else
            let mutable b = code
            let mutable nb = 0
            let mutable v = 0u
            let acc (t: int[]) (shift: int) =
                let e = t.[b]
                let l = e >>> 16
                nb <- nb + l
                v <- v ||| (uint32 (e &&& 0xFFFF) <<< shift)
                b <- b >>> l
            acc g.Green 8
            acc g.Red 16
            acc g.Blue 0
            acc g.Alpha 24
            bits.[code] <- nb
            values.[code] <- v
    g.PackedBits <- bits
    g.PackedValue <- values

let private readGroups (ctx: DecodeContext) (br: BitReader) (cacheBits: int) (numGroups: int) (numGroupsMax: int) (mapping: int[]) : HGroup[] =
    let maxAlphabet = alphabetSize 0 cacheBits
    let codeLengths = ctx.AllocInt32(int64 (max maxAlphabet NumLiteralCodes))
    let groups = Array.init numGroups (fun _ -> HGroup())
    for i in 0 .. numGroupsMax - 1 do
        if not (isNull mapping) && mapping.[i] = -1 then
            // Unused group: the codes must be valid but are not stored.
            for j in 0 .. 4 do
                let a = alphabetSize j cacheBits
                readCode ctx br a codeLengths
                if buildTable null TableBits codeLengths a = 0 then invalid "webp lossless: invalid Huffman code"
        else
            let g = groups.[if isNull mapping then i else mapping.[i]]
            let mutable maxBits = 0
            let mutable totalSize = 0
            let mutable trivialLiteral = true
            for j in 0 .. 4 do
                let a = alphabetSize j cacheBits
                readCode ctx br a codeLengths
                let t = buildTableChecked ctx TableBits codeLengths a
                match j with
                | 0 -> g.Green <- t
                | 1 -> g.Red <- t
                | 2 -> g.Blue <- t
                | 3 -> g.Alpha <- t
                | _ -> g.Dist <- t
                if trivialLiteral && j >= 1 && j <= 3 then trivialLiteral <- (t.[0] >>> 16) = 0
                totalSize <- totalSize + (t.[0] >>> 16)
                if j <= 3 then
                    let mutable m = codeLengths.[0]
                    for k in 1 .. a - 1 do
                        if codeLengths.[k] > m then m <- codeLengths.[k]
                    maxBits <- maxBits + m
            g.TrivialLiteral <- trivialLiteral
            g.TrivialCode <- false
            if trivialLiteral then
                let red = g.Red.[0] &&& 0xFFFF
                let blue = g.Blue.[0] &&& 0xFFFF
                let alpha = g.Alpha.[0] &&& 0xFFFF
                let mutable arb = (uint32 alpha <<< 24) ||| (uint32 red <<< 16) ||| uint32 blue
                if totalSize = 0 && (g.Green.[0] &&& 0xFFFF) < NumLiteralCodes then
                    g.TrivialCode <- true
                    arb <- arb ||| (uint32 (g.Green.[0] &&& 0xFFFF) <<< 8)
                g.LiteralArb <- arb
            g.UsePacked <- not g.TrivialCode && maxBits < 6
            if g.UsePacked then buildPacked g
    groups

// ---------------------------------------------------------------------------------
// Pixel data (DecodeImageData).

let inline private subSample (size: int) (bits: int) = (size + (1 <<< bits) - 1) >>> bits

let inline private copyDistance (sym: int) (br: BitReader) =
    if sym < 4 then sym + 1
    else
        let extra = (sym - 2) >>> 1
        let offset = (2 + (sym &&& 1)) <<< extra
        offset + br.Read extra + 1

let inline private planeCodeToDistance (xsize: int) (planeCode: int) =
    if planeCode > 120 then planeCode - 120
    else
        let distCode = kCodeToPlane.[planeCode - 1]
        let yoffset = distCode >>> 4
        let xoffset = 8 - (distCode &&& 0xf)
        let dist = yoffset * xsize + xoffset
        if dist >= 1 then dist else 1

/// Hash of the colour cache: (argb * 0x1e35a7bd) >> (32 - bits), computed in 16-bit
/// halves so no intermediate leaves the 32-bit range.
let inline private cacheHash (argb: uint32) (bits: int) =
    let aL = argb &&& 0xFFFFu
    let aH = argb >>> 16
    let lo = aL * 0xa7bdu
    let mid = ((aH * 0xa7bdu) &&& 0xFFFFu) + ((aL * 0x1e35u) &&& 0xFFFFu)
    let hi16 = ((lo >>> 16) + mid) &&& 0xFFFFu
    int (hi16 >>> (16 - bits))

/// Status of a data decode.
[<Literal>]
let internal StatusOk = 0
[<Literal>]
let internal StatusEos = 1
[<Literal>]
let internal StatusError = 2

/// Decode width*height entropy-coded pixels into data. Returns (pixels decoded, status).
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let internal decodeData (br: BitReader) (meta: Meta) (data: uint32[]) (width: int) (height: int) : struct (int * int) =
    let total = width * height
    let groups = meta.Groups
    let huffImage = meta.HuffImage
    let huffBits = meta.HuffBits
    let huffXSize = meta.HuffXSize
    let mask = if huffBits = 0 then -1 else (1 <<< huffBits) - 1
    let cacheBits = meta.CacheBits
    let cache : uint32[] = if cacheBits > 0 then Array.zeroCreate (1 <<< cacheBits) else null
    let cacheLimit = NumLiteralCodes + NumLengthCodes + (if cacheBits > 0 then 1 <<< cacheBits else 0)
    let groupAt (x: int) (y: int) =
        if huffBits = 0 then groups.[0]
        else groups.[huffImage.[huffXSize * (y >>> huffBits) + (x >>> huffBits)]]
    let mutable pos = 0
    let mutable col = 0
    let mutable row = 0
    let mutable status = StatusOk
    let mutable group = if total > 0 then groupAt 0 0 else null
    while status = StatusOk && pos < total do
        if (col &&& mask) = 0 then group <- groupAt col row
        let mutable literal = false
        let mutable code = 0
        if group.TrivialCode then
            data.[pos] <- group.LiteralArb
            literal <- true
        else
            br.Fill15()
            if group.UsePacked then
                let mutable v = int (br.Bits &&& 63u)
                let b = group.PackedBits.[v]
                if b < 0x100 then
                    br.Consume b
                    data.[pos] <- group.PackedValue.[v]
                    literal <- true
                else
                    br.Consume(b - 0x100)
                    code <- int group.PackedValue.[v]
            else
                code <- readSymbol group.Green br
            if br.Eos then status <- StatusEos
            elif not literal then
                if code < NumLiteralCodes then
                    if group.TrivialLiteral then
                        data.[pos] <- group.LiteralArb ||| (uint32 code <<< 8)
                        literal <- true
                    else
                        let mutable red = readSymbol group.Red br
                        let mutable blue = readSymbol group.Blue br
                        let mutable alpha = readSymbol group.Alpha br
                        if br.Eos then status <- StatusEos
                        else
                            data.[pos] <- (uint32 alpha <<< 24) ||| (uint32 red <<< 16) ||| (uint32 code <<< 8) ||| uint32 blue
                            literal <- true
                elif code < NumLiteralCodes + NumLengthCodes then
                    let mutable length = copyDistance (code - NumLiteralCodes) br
                    let mutable distSymbol = readSymbol group.Dist br
                    let mutable distCode = copyDistance distSymbol br
                    let dist = planeCodeToDistance width distCode
                    if br.Eos then status <- StatusEos
                    elif pos < dist || total - pos < length then status <- StatusError
                    else
                        let mutable s = pos - dist
                        let fin = pos + length
                        if isNull cache then
                            while pos < fin do
                                data.[pos] <- data.[s]
                                pos <- pos + 1
                                s <- s + 1
                        else
                            while pos < fin do
                                let p = data.[s]
                                data.[pos] <- p
                                cache.[cacheHash p cacheBits] <- p
                                pos <- pos + 1
                                s <- s + 1
                        col <- col + length
                        while col >= width do
                            col <- col - width
                            row <- row + 1
                        if (col &&& mask) <> 0 && pos < total then group <- groupAt col row
                elif code < cacheLimit then
                    data.[pos] <- cache.[code - (NumLiteralCodes + NumLengthCodes)]
                    literal <- true
                else status <- StatusError
        if literal then
            if not (isNull cache) then
                let p = data.[pos]
                cache.[cacheHash p cacheBits] <- p
            pos <- pos + 1
            col <- col + 1
            if col >= width then
                col <- 0
                row <- row + 1
    if status = StatusOk && br.Eos then status <- StatusEos
    struct (pos, status)

// ---------------------------------------------------------------------------------
// Image streams.

type internal Transform =
    { Kind: int
      Bits: int
      XSize: int
      Data: uint32[] }

/// Read the entropy-coding header of one level (colour cache bits, Huffman codes).
let rec private readMeta (ctx: DecodeContext) (br: BitReader) (xsize: int) (ysize: int) (isLevel0: bool) : Meta =
    let cacheBits =
        if br.Read 1 <> 0 then
            let mutable b = br.Read 4
            if b < 1 || b > MaxCacheBits then invalid "webp lossless: colour cache bits"
            b
        else 0
    let mutable huffImage : int[] = null
    let mutable huffBits = 0
    let mutable huffXSize = 0
    let mutable numGroups = 1
    let mutable numGroupsMax = 1
    let mutable mapping : int[] = null
    if isLevel0 && br.Read 1 <> 0 then
        let mutable precision = 2 + br.Read 3
        let hx = subSample xsize precision
        let hy = subSample ysize precision
        let mutable img = decodeSubImage ctx br hx hy
        let n = hx * hy
        huffImage <- ctx.AllocInt32(int64 n)
        for i in 0 .. n - 1 do
            let g = int ((img.[i] >>> 8) &&& 0xFFFFu)
            huffImage.[i] <- g
            if g >= numGroupsMax then numGroupsMax <- g + 1
        huffBits <- precision
        huffXSize <- hx
        if numGroupsMax > 1000 || numGroupsMax > xsize * ysize then
            mapping <- ctx.AllocInt32(int64 numGroupsMax)
            for i in 0 .. numGroupsMax - 1 do
                mapping.[i] <- -1
            numGroups <- 0
            for i in 0 .. n - 1 do
                let g = huffImage.[i]
                if mapping.[g] = -1 then
                    mapping.[g] <- numGroups
                    numGroups <- numGroups + 1
                huffImage.[i] <- mapping.[g]
        else numGroups <- numGroupsMax
    if br.Eos then truncated ()
    let mutable groups = readGroups ctx br cacheBits numGroups numGroupsMax mapping
    { Groups = groups; HuffImage = huffImage; HuffXSize = huffXSize; HuffBits = huffBits; CacheBits = cacheBits }

/// A sub-image (transform data, meta Huffman image): no transforms, no meta codes.
and private decodeSubImage (ctx: DecodeContext) (br: BitReader) (xsize: int) (ysize: int) : uint32[] =
    let mutable meta = readMeta ctx br xsize ysize false
    let data = ctx.AllocPixels(int64 xsize * int64 ysize)
    let struct (_, status) = decodeData br meta data xsize ysize
    match status with
    | StatusOk -> data
    | StatusEos -> truncated ()
    | _ -> invalid "webp lossless: bad backward reference"

let private readTransform (ctx: DecodeContext) (br: BitReader) (xsize: int) (ysize: int) (seen: int) : Transform * int =
    let mutable kind = br.Read 2
    if seen &&& (1 <<< kind) <> 0 then invalid "webp lossless: repeated transform"
    match kind with
    | 0 | 1 ->
        let mutable bits = 2 + br.Read 3
        let mutable d = decodeSubImage ctx br (subSample xsize bits) (subSample ysize bits)
        { Kind = kind; Bits = bits; XSize = xsize; Data = d }, xsize
    | 3 ->
        let mutable numColors = br.Read 8 + 1
        let bits = if numColors > 16 then 0 elif numColors > 4 then 1 elif numColors > 2 then 2 else 3
        let mutable pal = decodeSubImage ctx br numColors 1
        // ExpandColorMap: delta-coded palette, padded with zeros to the full index range.
        let finalNum = 1 <<< (8 >>> bits)
        let map = ctx.AllocPixels(int64 finalNum)
        map.[0] <- pal.[0]
        for i in 1 .. numColors - 1 do
            let a = pal.[i]
            let b = map.[i - 1]
            let ag = ((a &&& 0xFF00FF00u) + (b &&& 0xFF00FF00u)) &&& 0xFF00FF00u
            let rb = ((a &&& 0x00FF00FFu) + (b &&& 0x00FF00FFu)) &&& 0x00FF00FFu
            map.[i] <- ag ||| rb
        { Kind = 3; Bits = bits; XSize = xsize; Data = map }, subSample xsize bits
    | _ -> { Kind = 2; Bits = 0; XSize = xsize; Data = null }, xsize

// ---------------------------------------------------------------------------------
// Inverse transforms (lossless.c), on whole rows [0, rows) in place.

let inline private addPixels (a: uint32) (b: uint32) =
    let ag = (a &&& 0xFF00FF00u) + (b &&& 0xFF00FF00u)
    let rb = (a &&& 0x00FF00FFu) + (b &&& 0x00FF00FFu)
    (ag &&& 0xFF00FF00u) ||| (rb &&& 0x00FF00FFu)

let inline private average2 (a0: uint32) (a1: uint32) = (((a0 ^^^ a1) &&& 0xFEFEFEFEu) >>> 1) + (a0 &&& a1)

let inline private clip255 (a: int) = if a < 0 then 0 elif a > 255 then 255 else a

let inline private clampedAddSubtractFull (c0: uint32) (c1: uint32) (c2: uint32) =
    let ch s = clip255 (int ((c0 >>> s) &&& 0xFFu) + int ((c1 >>> s) &&& 0xFFu) - int ((c2 >>> s) &&& 0xFFu))
    (uint32 (ch 24) <<< 24) ||| (uint32 (ch 16) <<< 16) ||| (uint32 (ch 8) <<< 8) ||| uint32 (ch 0)

let inline private clampedAddSubtractHalf (c0: uint32) (c1: uint32) (c2: uint32) =
    let ave = average2 c0 c1
    let ch s =
        let a = int ((ave >>> s) &&& 0xFFu)
        let b = int ((c2 >>> s) &&& 0xFFu)
        clip255 (a + (a - b) / 2)
    (uint32 (ch 24) <<< 24) ||| (uint32 (ch 16) <<< 16) ||| (uint32 (ch 8) <<< 8) ||| uint32 (ch 0)

let inline private select (a: uint32) (b: uint32) (c: uint32) =
    let sub3 s =
        let ac = int ((a >>> s) &&& 0xFFu)
        let bc = int ((b >>> s) &&& 0xFFu)
        let cc = int ((c >>> s) &&& 0xFFu)
        abs (bc - cc) - abs (ac - cc)
    let paMinusPb = sub3 24 + sub3 16 + sub3 8 + sub3 0
    if paMinusPb <= 0 then a else b

#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private predictorInverse (t: Transform) (px: uint32[]) (rows: int) =
    let width = t.XSize
    if rows > 0 then
        // First row: black then left.
        px.[0] <- addPixels px.[0] 0xFF000000u
        for x in 1 .. width - 1 do
            px.[x] <- addPixels px.[x] px.[x - 1]
        let bits = t.Bits
        let tileWidth = 1 <<< bits
        let tilesPerRow = subSample width bits
        for y in 1 .. rows - 1 do
            let rowStart = y * width
            let modes = (y >>> bits) * tilesPerRow
            px.[rowStart] <- addPixels px.[rowStart] px.[rowStart - width]
            let mutable x = 1
            while x < width do
                let mode = int ((t.Data.[modes + (x >>> bits)] >>> 8) &&& 0xFu)
                let xEnd = min width ((x &&& ~~~(tileWidth - 1)) + tileWidth)
                let mutable i = rowStart + x
                let fin = rowStart + xEnd
                match mode with
                | 1 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] px.[i - 1]
                        i <- i + 1
                | 2 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] px.[i - width]
                        i <- i + 1
                | 3 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] px.[i - width + 1]
                        i <- i + 1
                | 4 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] px.[i - width - 1]
                        i <- i + 1
                | 5 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (average2 (average2 px.[i - 1] px.[i - width + 1]) px.[i - width])
                        i <- i + 1
                | 6 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (average2 px.[i - 1] px.[i - width - 1])
                        i <- i + 1
                | 7 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (average2 px.[i - 1] px.[i - width])
                        i <- i + 1
                | 8 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (average2 px.[i - width - 1] px.[i - width])
                        i <- i + 1
                | 9 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (average2 px.[i - width] px.[i - width + 1])
                        i <- i + 1
                | 10 ->
                    while i < fin do
                        let p = average2 (average2 px.[i - 1] px.[i - width - 1]) (average2 px.[i - width] px.[i - width + 1])
                        px.[i] <- addPixels px.[i] p
                        i <- i + 1
                | 11 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (select px.[i - width] px.[i - 1] px.[i - width - 1])
                        i <- i + 1
                | 12 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (clampedAddSubtractFull px.[i - 1] px.[i - width] px.[i - width - 1])
                        i <- i + 1
                | 13 ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] (clampedAddSubtractHalf px.[i - 1] px.[i - width] px.[i - width - 1])
                        i <- i + 1
                | _ ->
                    while i < fin do
                        px.[i] <- addPixels px.[i] 0xFF000000u
                        i <- i + 1
                x <- xEnd

let inline private colorDelta (pred: int) (color: int) = (pred * color) >>> 5
let inline private sbyte8 (v: uint32) = let b = int (v &&& 0xFFu) in if b >= 128 then b - 256 else b

#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private crossColorInverse (t: Transform) (px: uint32[]) (rows: int) =
    let width = t.XSize
    let bits = t.Bits
    let tilesPerRow = subSample width bits
    for y in 0 .. rows - 1 do
        let rowStart = y * width
        let codes = (y >>> bits) * tilesPerRow
        let mutable x = 0
        while x < width do
            let code = t.Data.[codes + (x >>> bits)]
            let g2r = sbyte8 code
            let g2b = sbyte8 (code >>> 8)
            let r2b = sbyte8 (code >>> 16)
            let xEnd = min width (x + (1 <<< bits))
            for i in rowStart + x .. rowStart + xEnd - 1 do
                let argb = px.[i]
                let green = sbyte8 (argb >>> 8)
                let red = int ((argb >>> 16) &&& 0xFFu)
                let newRed = (red + colorDelta g2r green) &&& 0xFF
                let blue = int (argb &&& 0xFFu)
                let newBlue = (blue + colorDelta g2b green + colorDelta r2b (if newRed >= 128 then newRed - 256 else newRed)) &&& 0xFF
                px.[i] <- (argb &&& 0xFF00FF00u) ||| (uint32 newRed <<< 16) ||| uint32 newBlue
            x <- xEnd

#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private addGreen (px: uint32[]) (count: int) =
    for i in 0 .. count - 1 do
        let argb = px.[i]
        let green = (argb >>> 8) &&& 0xFFu
        let rb = ((argb &&& 0x00FF00FFu) + ((green <<< 16) ||| green)) &&& 0x00FF00FFu
        px.[i] <- (argb &&& 0xFF00FF00u) ||| rb

/// Colour indexing: px holds rows of subSample(width, bits) packed indices; expands in
/// place to rows of `width` colours (px must hold width * rows).
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private colorIndexInverse (t: Transform) (px: uint32[]) (rows: int) =
    let width = t.XSize
    let map = t.Data
    if t.Bits = 0 then
        for i in 0 .. width * rows - 1 do
            px.[i] <- map.[int ((px.[i] >>> 8) &&& 0xFFu)]
    else
        let inWidth = subSample width t.Bits
        let outCount = width * rows
        let inCount = inWidth * rows
        let src = outCount - inCount
        // Move the packed rows to the end, then unpack forward (never overtakes the reads).
        System.Array.Copy(px, 0, px, src, inCount)
        let bpp = 8 >>> t.Bits
        let countMask = (1 <<< t.Bits) - 1
        let bitMask = (1u <<< bpp) - 1u
        let mutable s = src
        let mutable d = 0
        for _ in 0 .. rows - 1 do
            let mutable packed = 0u
            for x in 0 .. width - 1 do
                if (x &&& countMask) = 0 then
                    packed <- (px.[s] >>> 8) &&& 0xFFu
                    s <- s + 1
                px.[d] <- map.[int (packed &&& bitMask)]
                d <- d + 1
                packed <- packed >>> bpp

let private applyTransforms (transforms: Transform list) (px: uint32[]) (rows: int) =
    // Transforms were read in order; apply them in reverse.
    for t in transforms do
        match t.Kind with
        | 0 -> predictorInverse t px rows
        | 1 -> crossColorInverse t px rows
        | 2 -> addGreen px (t.XSize * rows)
        | _ -> colorIndexInverse t px rows

/// Decode a level-0 image stream (transforms + entropy-coded pixels) of width x height into
/// a new width*height buffer. Returns the pixels and the number of complete rows (less
/// than height when the data ends early).
let internal decodeLevel0 (ctx: DecodeContext) (br: BitReader) (width: int) (height: int) : uint32[] * int =
    ctx.CheckDimensions(width, height)
    let mutable xsize = width
    let mutable seen = 0
    let mutable transforms = []
    while br.Read 1 <> 0 do
        if br.Eos then truncated ()
        let t, xs = readTransform ctx br xsize height seen
        seen <- seen ||| (1 <<< t.Kind)
        transforms <- t :: transforms
        xsize <- xs
    if br.Eos then truncated ()
    let mutable meta = readMeta ctx br xsize height true
    let px = ctx.AllocPixels(int64 width * int64 height)
    let struct (decoded, status) = decodeData br meta px xsize height
    let rows =
        match status with
        | StatusOk -> height
        | StatusEos -> decoded / xsize
        | _ -> invalid "webp lossless: bad backward reference"
    if rows = 0 then truncated ()
    applyTransforms transforms px rows
    px, rows

/// Header of a VP8L bitstream at data[start..]: width, height, alpha hint. None when
/// the signature or version is wrong.
let readHeader (data: byte[]) (start: int) (fin: int) : (int * int * bool) option =
    if fin - start < 5 || start < 0 || fin > data.Length then None
    elif data.[start] <> 0x2Fuy || (data.[start + 4] >>> 5) <> 0uy then None
    else
        let br = BitReader(data, start, fin)
        br.Read 8 |> ignore
        let mutable w = br.Read 14 + 1
        let mutable h = br.Read 14 + 1
        let mutable a = br.Read 1 <> 0
        let mutable v = br.Read 3
        if v <> 0 || br.Eos then None else Some(w, h, a)

/// True when every pixel is opaque.
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let isOpaque (px: uint32[]) =
    let mutable acc = 0xFFFFFFFFu
    for i in 0 .. px.Length - 1 do
        acc <- acc &&& px.[i]
    acc >= 0xFF000000u

/// The result of decoding a VP8L image.
type LosslessImage =
    { Width: int
      Height: int
      /// Straight 0xAARRGGBB, Width*Height.
      Pixels: uint32[]
      /// Rows fully decoded (Height unless the data was truncated).
      Rows: int
      HasAlphaHint: bool }

/// Decode a VP8L bitstream (starting with the 0x2f signature) in data[start .. fin).
let decode (data: byte[]) (start: int) (fin: int) (ctx: DecodeContext) : LosslessImage =
    match readHeader data start fin with
    | None -> invalid "webp lossless: bad header"
    | Some(w, h, alpha) ->
        let br = BitReader(data, start + 5, fin)
        let px, rows = decodeLevel0 ctx br w h
        { Width = w; Height = h; Pixels = px; Rows = rows; HasAlphaHint = alpha }

/// Decode a VP8L-compressed alpha plane (ALPH method 1: a headerless level-0 stream whose
/// green channel is the alpha). Writes width*rows bytes into output and returns rows.
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let decodeAlpha (data: byte[]) (start: int) (fin: int) (width: int) (height: int) (ctx: DecodeContext) (output: byte[]) : int =
    let br = BitReader(data, start, fin)
    let px, rows = decodeLevel0 ctx br width height
    for i in 0 .. width * rows - 1 do
        output.[i] <- byte ((px.[i] >>> 8) &&& 0xFFu)
    rows
