/// Unit tests of the shared codec modules (Inflate, Lzw, Predictors) against independent
/// implementations: .NET's zlib for inflate, a straightforward LZW encoder written here for
/// the three dialects, reference filters for the predictors. `codec-test` runs them.
module Rbt.Image.Tests.CodecTests

open System
open System.IO
open System.IO.Compression
open Rbt.Image
open Rbt.Image.Codecs

let mutable private failures = 0
let mutable private checks = 0

let private check (name: string) (ok: bool) =
    checks <- checks + 1
    if not ok then
        failures <- failures + 1
        printfn "FAIL  %s" name

let runResample () =
    let data = [| 0xDEADBEEFu; 0xFF000000u; 0xFFFFFFFFu; 0xDEADBEEFu |]
    let pixels = ReadOnlyMemory<uint32>(data, 1, 2)
    let region x width =
        Resample.downscaleRegion (DecodeContext()) pixels 2 1 x 0.0 width 1.0 1 1
    check "resample fractional area" (region 0.5 1.0 = [| 0xFF808080u |])
    check "resample left clamp" (region -1.0 2.0 = [| 0xFF000000u |])
    check "resample right clamp" (region 1.0 2.0 = [| 0xFFFFFFFFu |])
    check "resample premultiplied alpha"
        (Resample.downscaleRegion (DecodeContext()) (ReadOnlyMemory<uint32>([|0xFFFF0000u; 0u|]))
            2 1 0.0 0.0 2.0 1.0 1 1 = [|0x80800000u|])
    let original = [| 0xFF000000u; 0xFFFFFFFFu |]
    check "downscale uses same kernel"
        (Resample.downscale (DecodeContext()) original 2 1 1 1 = [|0xFF808080u|])
    check "downscale unchanged identity"
        (obj.ReferenceEquals(original, Resample.downscale (DecodeContext()) original 2 1 2 1))
    printfn "resample tests: %d checks, %d failures" checks failures
    if failures = 0 then 0 else 1

let private datasets () =
    let rnd = Random(1234)
    let random n = Array.init n (fun _ -> byte (rnd.Next 256))
    let text =
        let words = [| "inflate"; "huffman"; "lzw"; "png "; "gif\n"; "aaaaaaaa"; "the quick brown fox " |]
        let sb = Text.StringBuilder()
        while sb.Length < 300000 do
            sb.Append(words.[rnd.Next words.Length]) |> ignore
        Text.Encoding.ASCII.GetBytes(sb.ToString())
    let runs = Array.init 200000 (fun i -> byte ((i / 1000) % 3))
    [ "empty", [||]
      "one", [| 42uy |]
      "random-100k", random 100000
      "text-300k", text
      "zeros-1m", Array.zeroCreate 1000000
      "runs-200k", runs
      "small-alphabet", Array.init 70000 (fun _ -> byte (rnd.Next 4)) ]

let private zlibCompress (level: CompressionLevel) (raw: bool) (data: byte[]) =
    use ms = new MemoryStream()
    (if raw then (new DeflateStream(ms, level, true) :> Stream) else (new ZLibStream(ms, level, true) :> Stream))
    |> fun s ->
        s.Write(data, 0, data.Length)
        s.Dispose()
    ms.ToArray()

let private inflateTests () =
    for (name, data) in datasets () do
        for level in [ CompressionLevel.NoCompression; CompressionLevel.Fastest; CompressionLevel.Optimal; CompressionLevel.SmallestSize ] do
            for raw in [ false; true ] do
                let tag = sprintf "inflate %s %A raw=%b" name level raw
                let z = zlibCompress level raw data
                // .NET writes no bytes at all for an empty input with some settings.
                if z.Length > 0 then
                    // into, exact size, at an offset in both buffers
                    let src = Array.append [| 1uy; 2uy; 3uy |] z
                    let dst = Array.zeroCreate (data.Length + 5)
                    let r = Inflate.into (not raw) src 3 z.Length dst 2 data.Length
                    check (tag + " into length") (r.Length = data.Length && r.Complete)
                    check (tag + " into bytes") (dst.[2 .. 1 + data.Length] = data)
                    // toArray, growing from a small buffer
                    let ctx = DecodeContext()
                    let t = Inflate.toArray ctx (not raw) z 0 z.Length (data.Length + 1)
                    check (tag + " toArray") (t.Complete && t.Length = data.Length && t.Output.[0 .. t.Length - 1] = data)
                    // a buffer smaller than the output: filled, Complete
                    if data.Length > 10 then
                        let small = Array.zeroCreate (data.Length / 2)
                        let s = Inflate.into (not raw) z 0 z.Length small 0 small.Length
                        check (tag + " short buffer") (s.Complete && s.Length = small.Length && small = data.[0 .. small.Length - 1])
                    // truncated input: a correct prefix, Complete = false
                    if data.Length > 1000 && z.Length > 100 then
                        let cut = z.Length / 2
                        let d2 = Array.zeroCreate data.Length
                        let p = Inflate.into (not raw) z 0 cut d2 0 data.Length
                        check (tag + " truncated incomplete") (not p.Complete && p.Length > 0 && p.Length < data.Length)
                        check (tag + " truncated prefix") (d2.[0 .. p.Length - 1] = data.[0 .. p.Length - 1])
                    // toArray over the limit
                    if data.Length > 100 then
                        let lim =
                            try
                                Inflate.toArray (DecodeContext()) (not raw) z 0 z.Length (data.Length / 2) |> ignore
                                false
                            with DecodeFailure (LimitExceeded _) -> true
                        check (tag + " limit") lim
    // Corrupt data: InvalidData before any output, never another exception.
    let rnd = Random(7)
    for i in 0 .. 2000 do
        let z = zlibCompress CompressionLevel.Optimal false (Array.init 5000 (fun k -> byte ((k * 7 + i) % 251)))
        z.[2 + rnd.Next(z.Length - 2)] <- byte (rnd.Next 256)
        let ok =
            try
                Inflate.into true z 0 z.Length (Array.zeroCreate 5000) 0 5000 |> ignore
                true
            with
            | DecodeFailure (InvalidData _) | DecodeFailure Truncated | DecodeFailure (UnsupportedFeature _) -> true
            | _ -> false
        check (sprintf "inflate corrupt %d" i) ok

/// LZW encoder for a dialect: codes of width growing when the next free code + early
/// exceeds 2^width (the decoder adds its entry one code later); when the table is full,
/// either a clear code or (deferred clear) codes of 12 bits without new entries.
let private lzwEncode (v: LzwVariant) (clearWhenFull: bool) (data: byte[]) : byte[] =
    let minSize = if v.MsbFirst then v.MinCodeSize else max 2 v.MinCodeSize
    let clear = 1 <<< minSize
    let eoi = clear + 1
    let early = if v.EarlyChange then 1 else 0
    let out = ResizeArray<byte>()
    let mutable acc = 0L
    let mutable nbits = 0
    let put (code: int) (width: int) =
        if v.MsbFirst then
            acc <- (acc <<< width) ||| int64 code
            nbits <- nbits + width
            while nbits >= 8 do
                out.Add(byte ((acc >>> (nbits - 8)) &&& 0xFFL))
                nbits <- nbits - 8
        else
            acc <- acc ||| (int64 code <<< nbits)
            nbits <- nbits + width
            while nbits >= 8 do
                out.Add(byte (acc &&& 0xFFL))
                acc <- acc >>> 8
                nbits <- nbits - 8
    let table = Collections.Generic.Dictionary<struct (int * byte), int>()
    let mutable width = minSize + 1
    let mutable next = eoi + 1
    put clear width
    let mutable cur = -1
    for b in data do
        if cur < 0 then cur <- int b
        else
            match table.TryGetValue(struct (cur, b)) with
            | true, c -> cur <- c
            | _ ->
                put cur width
                if next < 4096 then
                    table.[struct (cur, b)] <- next
                    next <- next + 1
                    if next + early > (1 <<< width) && width < 12 then width <- width + 1
                elif clearWhenFull then
                    put clear width
                    table.Clear()
                    next <- eoi + 1
                    width <- minSize + 1
                cur <- int b
    if cur >= 0 then put cur width
    put eoi width
    if nbits > 0 then
        if v.MsbFirst then out.Add(byte ((acc <<< (8 - nbits)) &&& 0xFFL)) else out.Add(byte (acc &&& 0xFFL))
    out.ToArray()

let private lzwTests () =
    for (name, data) in datasets () do
        for (vname, v, mask) in [ "gif8", LzwVariant.Gif 8, 0xFF; "gif2", LzwVariant.Gif 2, 3; "gif4", LzwVariant.Gif 4, 15
                                  "tiff", LzwVariant.Tiff, 0xFF; "pdf-early0", LzwVariant.Pdf false, 0xFF ] do
            let input = data |> Array.map (fun b -> b &&& byte mask)
            for clearWhenFull in [ true; false ] do
                let tag = sprintf "lzw %s %s clear=%b" name vname clearWhenFull
                let enc = lzwEncode v clearWhenFull input
                let dst = Array.zeroCreate (input.Length + 10)
                let r = Lzw.into v enc 0 enc.Length dst 0 dst.Length
                check (tag + " length") (r.Length = input.Length && r.Complete)
                check (tag + " bytes") (dst.[0 .. input.Length - 1] = input)
                if input.Length > 1000 then
                    let cut = enc.Length / 3
                    let d2 = Array.zeroCreate input.Length
                    let p = Lzw.into v enc 0 cut d2 0 d2.Length
                    check (tag + " truncated prefix") (not p.Complete && p.Length > 0 && d2.[0 .. p.Length - 1] = input.[0 .. p.Length - 1])
    // KwKwK: "aaaa..." uses the code being defined on every step.
    let a = Array.create 5000 97uy
    for v in [ LzwVariant.Gif 8; LzwVariant.Tiff ] do
        let enc = lzwEncode v true a
        let dst = Array.zeroCreate 5000
        let r = Lzw.into v enc 0 enc.Length dst 0 5000
        check (sprintf "lzw KwKwK %A" v) (r.Length = 5000 && dst = a)

let private predictorTests () =
    let rnd = Random(99)
    let paeth a b c =
        let p = a + b - c
        let pa, pb, pc = abs (p - a), abs (p - b), abs (p - c)
        if pa <= pb && pa <= pc then a elif pb <= pc then b else c
    for bpp in [ 1; 2; 3; 4; 6; 8 ] do
        for len in [ 1; 3; 7; 64; 333 ] do
            let len = max len bpp
            let rows = 6
            let raw = Array.init (rows * len) (fun _ -> byte (rnd.Next 256))
            // Filter with the reference, then unfilter with the codec (all five types).
            let src = Array.zeroCreate (rows * (len + 1))
            for y in 0 .. rows - 1 do
                let ft = (y + bpp) % 5
                src.[y * (len + 1)] <- byte ft
                for i in 0 .. len - 1 do
                    let x = int raw.[y * len + i]
                    let a = if i >= bpp then int raw.[y * len + i - bpp] else 0
                    let b = if y > 0 then int raw.[(y - 1) * len + i] else 0
                    let c = if y > 0 && i >= bpp then int raw.[(y - 1) * len + i - bpp] else 0
                    let pred = match ft with 0 -> 0 | 1 -> a | 2 -> b | 3 -> (a + b) / 2 | _ -> paeth a b c
                    src.[y * (len + 1) + 1 + i] <- byte ((x - pred) &&& 255)
            for simd in [ true; false ] do
                Simd.setEnabled simd
                let dst = Array.zeroCreate (rows * len)
                let n = Predictors.unfilterPng src 0 src.Length len bpp rows dst 0
                check (sprintf "unfilterPng bpp=%d len=%d simd=%b" bpp len simd) (n = rows && dst = raw)
    Simd.setEnabled true
    // TIFF predictor 2, 8 and 16 bits.
    for bits in [ 8; 16 ] do
        let colors = 3
        let rowBytes = 30 * colors * bits / 8
        let raw = Array.init (rowBytes * 4) (fun _ -> byte (rnd.Next 256))
        let diff = Array.copy raw
        for y in 0 .. 3 do
            let r = y * rowBytes
            if bits = 8 then
                for i in rowBytes - 1 .. -1 .. colors do
                    diff.[r + i] <- raw.[r + i] - raw.[r + i - colors]
            else
                let step = 2 * colors
                let mutable i = rowBytes - 2
                while i >= step do
                    let cur = (int raw.[r + i] <<< 8) ||| int raw.[r + i + 1]
                    let left = (int raw.[r + i - step] <<< 8) ||| int raw.[r + i - step + 1]
                    let d = (cur - left) &&& 0xFFFF
                    diff.[r + i] <- byte (d >>> 8)
                    diff.[r + i + 1] <- byte d
                    i <- i - 2
        Predictors.tiffHorizontal diff 0 rowBytes 4 colors bits
        check (sprintf "tiffHorizontal %d" bits) (diff = raw)

// ICC.1: lut8 XYZ uses u1.7 and lut16 XYZ uses u1.15. Construct a
// two-point identity LUT whose X endpoint is 1.5, outside display sRGB.
let private xyzLut bits channels =
    let sampleBytes = bits / 8
    let entries = if bits = 8 then 256 else 2
    let gridSize = 1 <<< channels
    let offset = 144
    let header = if bits = 8 then 48 else 52
    let size = offset + header + sampleBytes * (channels*entries + gridSize*3 + 3*entries)
    let bytes = Array.zeroCreate<byte> size
    let u16 p n = bytes.[p] <- byte (n >>> 8); bytes.[p+1] <- byte n
    let u32 p n =
        bytes.[p] <- byte (n >>> 24); bytes.[p+1] <- byte (n >>> 16)
        bytes.[p+2] <- byte (n >>> 8); bytes.[p+3] <- byte n
    let sigAt p (s: string) = for i in 0..3 do bytes.[p+i] <- byte s.[i]
    u32 0 size
    sigAt 12 "scnr"; sigAt 16 (if channels = 4 then "CMYK" else "RGB ")
    sigAt 20 "XYZ "; sigAt 36 "acsp"; u32 128 1
    sigAt 132 "A2B0"; u32 136 offset; u32 140 (size-offset)
    sigAt offset (if bits = 8 then "mft1" else "mft2")
    bytes.[offset+8] <- byte channels; bytes.[offset+9] <- 3uy; bytes.[offset+10] <- 2uy
    for i in 0..2 do u32 (offset+12+16*i) 65536
    if bits = 16 then
        u16 (offset+48) entries
        u16 (offset+50) entries
    let mutable pos = offset+header
    let sample n =
        if bits = 8 then bytes.[pos] <- byte n else u16 pos n
        pos <- pos+sampleBytes
    let maxSample = if bits = 8 then 255 else 65535
    for _ in 1..channels do
        for i in 0..entries-1 do sample (i*maxSample/(entries-1))
    let unitCode = if bits = 8 then 128 else 32768
    for corner in 0..gridSize-1 do
        let first = (corner &&& (1 <<< (channels-1))) <> 0
        let last = (corner &&& 1) <> 0
        sample (if (if channels = 4 then last else first) then 3*unitCode/2 else 0)
        sample (unitCode/4)
        sample (unitCode/8)
    for _ in 1..3 do
        for i in 0..entries-1 do sample (i*maxSample/(entries-1))
    bytes

let private xyzLutTests () =
    for bits in [8;16] do
        for channels in [3;4] do
            let profile = Icc.tryParse (xyzLut bits channels) |> Option.get
            let forward = Icc.tryToPcs profile |> Option.get
            let struct(x,y,z) = forward 1.0 0.0 0.0 1.0
            let struct(x0,_,_) = forward 0.0 0.0 0.0 0.0
            let label = sprintf "mft%d XYZ %d-channel" bits channels
            check (label + " u1 fixed-point PCS") (abs (x-1.5) < 1e-10 && abs (y-0.25) < 1e-10 && abs (z-0.125) < 1e-10)
            check (label + " input changes X") (abs x0 < 1e-10)
            check (label + " remains outside display gamut") (x > 1.0)
            check (label + " no inverse") (Icc.tryFromPcs profile |> Option.isNone)
            let struct(r,_,_) = Icc.toRgbComponents profile 1.0 0.0 0.0 1.0
            check (label + " display clips") (abs (r-1.0) < 1e-12)

// The inverse fixture is an identity CLUT and output table; the first input
// table can be nonlinear. Its expected values are calculated from ICC.1
// encodings and the table entries, independently of the forward transform.
let private withInverse bits pcs nonlinear =
    let forward = xyzLut bits 3
    let width = bits/8
    let entries = if bits = 8 then 256 else 3
    let header = if bits = 8 then 48 else 52
    let invSize = header + width * (3*entries + 8*3 + 3*entries)
    let invOffset = forward.Length + 12
    let bytes = Array.zeroCreate<byte> (invOffset + invSize)
    Array.blit forward 0 bytes 0 144
    Array.blit forward 144 bytes 156 (forward.Length-144)
    let u16 p n = bytes.[p] <- byte (n >>> 8); bytes.[p+1] <- byte n
    let u32 p n =
        bytes.[p] <- byte (n >>> 24); bytes.[p+1] <- byte (n >>> 16)
        bytes.[p+2] <- byte (n >>> 8); bytes.[p+3] <- byte n
    let sigAt p (s: string) = for i in 0..3 do bytes.[p+i] <- byte s.[i]
    u32 0 bytes.Length; sigAt 20 pcs; u32 128 2; u32 136 156
    sigAt 144 "B2A0"; u32 148 invOffset; u32 152 invSize
    sigAt invOffset (if bits = 8 then "mft1" else "mft2")
    bytes.[invOffset+8] <- 3uy; bytes.[invOffset+9] <- 3uy; bytes.[invOffset+10] <- 2uy
    for i in 0..2 do u32 (invOffset+12+16*i) (if nonlinear && i = 0 then 32768 else 65536)
    if bits = 16 then
        u16 (invOffset+48) entries
        u16 (invOffset+50) entries
    let maximum = if bits = 8 then 255 else 65535
    let mutable p = invOffset+header
    let sample n =
        if bits = 8 then bytes.[p] <- byte n else u16 p n
        p <- p+width
    for channel in 0..2 do
        for i in 0..entries-1 do
            let value =
                if nonlinear && channel = 0 then
                    if bits = 8 then (i*i+127)/255
                    else if i = 1 then 16384 else i*maximum/2
                else (i*maximum + (entries-1)/2)/(entries-1)
            sample value
    for corner in 0..7 do
        for bit in [4;2;1] do sample (if corner &&& bit <> 0 then maximum else 0)
    for _ in 0..2 do
        for i in 0..entries-1 do sample ((i*maximum + (entries-1)/2)/(entries-1))
    bytes, invOffset

let private inverseLutTests () =
    for bits in [8;16] do
        let maximum = if bits = 8 then 255.0 else 65535.0
        let unit = if bits = 8 then 128.0 else 32768.0
        let bytes, offset = withInverse bits "XYZ " false
        let profile = Icc.tryParse bytes |> Option.get
        let inverse = Icc.tryFromPcs profile |> Option.get
        let struct(r,g,b) = inverse 1.0 0.5 1.5
        let tolerance = if bits = 8 then 1e-10 else 0.00002
        check (sprintf "mft%d XYZ inverse fixed-point" bits)
            (abs (r-unit/maximum) < tolerance && abs (g-unit/(2.0*maximum)) < tolerance &&
             abs (b-1.5*unit/maximum) < tolerance)
        let struct(lo,hi,_) = inverse -1.0 3.0 0.0
        check (sprintf "mft%d XYZ inverse clips boundaries" bits) (lo = 0.0 && hi = 1.0)
        let ordered, _ = withInverse bits "XYZ " true
        let orderedInverse = Icc.tryParse ordered |> Option.get |> Icc.tryFromPcs |> Option.get
        // X encodes as 0.5; matrix halves it before the nonlinear input table.
        let struct(actual,_,_) = orderedInverse (0.5*maximum/unit) 0.0 0.0
        let expected =
            if bits = 8 then (16.0*0.25 + 16.0*0.75)/255.0
            else 0.5*16384.0/65535.0
        check (sprintf "mft%d matrix before input table" bits) (abs (actual-expected) < 0.00002)
        let lab, _ = withInverse bits "Lab " false
        let labInverse = Icc.tryParse lab |> Option.get |> Icc.tryFromPcs |> Option.get
        let struct(l,a,b) = labInverse 0.9642 1.0 0.8249
        let labMax = if bits = 8 then 1.0 else 65280.0/65535.0
        let neutral = if bits = 8 then 128.0/255.0 else 32768.0/65535.0
        check (sprintf "mft%d Lab white encoding" bits)
            (abs (l-labMax) < tolerance && abs (a-neutral) < tolerance && abs (b-neutral) < tolerance)
        // L*=100, a*=127, b*=-128, evaluated directly from the CIE
        // inverse formula; this exercises both extrema and the Lab offset.
        let xx = 0.9642 * pown (1.0+127.0/500.0) 3
        let zz = 0.8249 * pown (1.0+128.0/200.0) 3
        let struct(ll,aa,bb) = labInverse xx 1.0 zz
        let topA = if bits = 8 then 1.0 else 65280.0/65535.0
        check (sprintf "mft%d Lab chroma extrema" bits)
            (abs (ll-labMax) < tolerance && abs (aa-topA) < tolerance && abs bb < tolerance)
        let struct(black,_,_) = labInverse 0.0 0.0 0.0
        let invalidLab, labOffset = withInverse bits "Lab " false
        invalidLab.[labOffset+12] <- 0uy; invalidLab.[labOffset+13] <- 0uy
        let labProfile = Icc.tryParse invalidLab |> Option.get
        check (sprintf "mft%d Lab rejects nonidentity matrix" bits)
            (Option.isSome (Icc.tryToPcs labProfile) && Option.isNone (Icc.tryFromPcs labProfile))
        check (sprintf "mft%d Lab black encoding" bits) (abs black < tolerance)
        for kind in 0..3 do
            let bad = Array.copy bytes
            match kind with
            | 0 -> bad.[offset] <- byte 'X' // unsupported tag type
            | 1 -> bad.[offset+8] <- 4uy // incompatible input channels
            | 2 -> bad.[offset+9] <- 4uy // incompatible output channels
            | _ -> bad.[152] <- 0uy; bad.[153] <- 0uy; bad.[154] <- 0uy; bad.[155] <- 52uy
            match Icc.tryParse bad with
            | Some p ->
                check (sprintf "mft%d bad inverse %d preserves forward" bits kind) (Icc.tryToPcs p |> Option.isSome)
                check (sprintf "mft%d bad inverse %d unavailable" bits kind) (Icc.tryFromPcs p |> Option.isNone)
            | None -> check (sprintf "mft%d bad inverse %d preserves profile" bits kind) false
        let forwardMatrix = xyzLut bits 3
        // Non-PCS input means this matrix is not applied.
        forwardMatrix.[144+12] <- 0uy; forwardMatrix.[144+13] <- 0uy
        let forward = Icc.tryParse forwardMatrix |> Option.get |> Icc.tryToPcs |> Option.get
        let struct(x,_,_) = forward 1.0 0.0 0.0 0.0
        check (sprintf "mft%d forward ignores non-PCS matrix" bits) (abs (x-1.5) < 1e-10)

// A genuine CMYK B2A0 fixture: three PCS inputs, four separate device outputs.
// K comes from the reversed first CLUT axis and a nonlinear fourth output
// table, so collapsing the output to RGB or misordering the tables fails.
let private withCmykInverse bits pcs nonlinear =
    let forward = xyzLut bits 4
    let width = bits/8
    let entries = if bits = 8 then 256 else 3
    let header = if bits = 8 then 48 else 52
    let invSize = header + width * (3*entries + 8*4 + 4*entries)
    let invOffset = forward.Length + 12
    let bytes = Array.zeroCreate<byte> (invOffset + invSize)
    Array.blit forward 0 bytes 0 144
    Array.blit forward 144 bytes 156 (forward.Length-144)
    let u16 p n = bytes.[p] <- byte (n >>> 8); bytes.[p+1] <- byte n
    let u32 p n =
        bytes.[p] <- byte (n >>> 24); bytes.[p+1] <- byte (n >>> 16)
        bytes.[p+2] <- byte (n >>> 8); bytes.[p+3] <- byte n
    let sigAt p (s: string) = for i in 0..3 do bytes.[p+i] <- byte s.[i]
    u32 0 bytes.Length; sigAt 20 pcs; u32 128 2; u32 136 156
    sigAt 144 "B2A0"; u32 148 invOffset; u32 152 invSize
    sigAt invOffset (if bits = 8 then "mft1" else "mft2")
    bytes.[invOffset+8] <- 3uy; bytes.[invOffset+9] <- 4uy; bytes.[invOffset+10] <- 2uy
    for i in 0..2 do u32 (invOffset+12+16*i) (if nonlinear && i = 0 then 32768 else 65536)
    if bits = 16 then
        u16 (invOffset+48) entries
        u16 (invOffset+50) entries
    let maximum = if bits = 8 then 255 else 65535
    let mutable p = invOffset+header
    let sample n =
        if bits = 8 then bytes.[p] <- byte n else u16 p n
        p <- p+width
    for channel in 0..2 do
        for i in 0..entries-1 do
            let value =
                if nonlinear && channel = 0 then
                    if bits = 8 then (i*i+127)/255
                    else if i = 1 then 16384 else i*maximum/2
                else (i*maximum + (entries-1)/2)/(entries-1)
            sample value
    for corner in 0..7 do
        for bit in [4;2;1] do
            sample (if corner &&& bit <> 0 then maximum else 0)
        sample (if corner &&& 4 = 0 then maximum else 0)
    for channel in 0..3 do
        for i in 0..entries-1 do
            sample (if channel = 3 then
                        if bits = 8 then (i*i+127)/255
                        else if i = 1 then 16384 else i*maximum/2
                    else (i*maximum + (entries-1)/2)/(entries-1))
    bytes, invOffset

let private cmykInverseLutTests () =
    for bits in [8;16] do
        let maximum = if bits = 8 then 255.0 else 65535.0
        let unit = if bits = 8 then 128.0 else 32768.0
        let bytes, offset = withCmykInverse bits "XYZ " false
        let profile = Icc.tryParse bytes |> Option.get
        let inverse = Icc.tryFromPcs4 profile |> Option.get
        check (sprintf "mft%d CMYK has four-output inverse only" bits)
            (Icc.components profile = 4 && Option.isSome (Icc.tryToPcs profile) &&
             Option.isNone (Icc.tryFromPcs profile))
        let struct(c,m,y,k) = inverse (0.75*maximum/unit) (0.25*maximum/unit) (0.5*maximum/unit)
        let kExpected = if bits = 8 then 0.0625 else 0.125
        let tolerance = if bits = 8 then 0.006 else 0.00004
        check (sprintf "mft%d CMYK CLUT channels and fourth output table" bits)
            (abs (c-0.75) < tolerance && abs (m-0.25) < tolerance &&
             abs (y-0.5) < tolerance && abs (k-kExpected) < tolerance)
        let ordered, _ = withCmykInverse bits "XYZ " true
        let orderedInverse = Icc.tryParse ordered |> Option.get |> Icc.tryFromPcs4 |> Option.get
        let struct(orderedC,_,_,orderedK) = orderedInverse (0.5*maximum/unit) 0.0 0.0
        let orderedExpectedC, orderedExpectedK =
            if bits = 8 then 0.0625, 0.87890625 else 0.125, 0.8125
        check (sprintf "mft%d CMYK matrix then input curve then CLUT then output curve" bits)
            (abs (orderedC-orderedExpectedC) < tolerance &&
             abs (orderedK-orderedExpectedK) < tolerance)
        let lab, labOffset = withCmykInverse bits "Lab " false
        let labInverse = Icc.tryParse lab |> Option.get |> Icc.tryFromPcs4 |> Option.get
        let struct(l,aa,bb,whiteK) = labInverse 0.9642 1.0 0.8249
        let labMax = if bits = 8 then 1.0 else 65280.0/65535.0
        let neutral = if bits = 8 then 128.0/255.0 else 32768.0/65535.0
        let struct(blackL,_,_,blackK) = labInverse 0.0 0.0 0.0
        let expectedWhiteK = if bits = 8 then 0.0 else (1.0-labMax)*0.5
        check (sprintf "mft%d CMYK legacy Lab encoding and independent K" bits)
            (abs (l-labMax) < tolerance && abs (aa-neutral) < tolerance &&
             abs (bb-neutral) < tolerance && abs (whiteK-expectedWhiteK) < tolerance &&
             abs blackL < tolerance && blackK = 1.0)
        lab.[labOffset+13] <- 0uy
        let badLab = Icc.tryParse lab |> Option.get
        check (sprintf "mft%d CMYK Lab rejects nonidentity matrix without losing forward" bits)
            (Option.isSome (Icc.tryToPcs badLab) && Option.isNone (Icc.tryFromPcs4 badLab))
        for kind in 0..5 do
            let bad = Array.copy bytes
            match kind with
            | 0 -> bad.[offset] <- byte 'X'
            | 1 -> bad.[offset+8] <- 4uy
            | 2 -> bad.[offset+9] <- 3uy
            | 3 -> bad.[152] <- 0uy; bad.[153] <- 0uy; bad.[154] <- 0uy; bad.[155] <- 52uy
            | 4 -> bad.[offset+10] <- 0uy
            | _ -> if bits = 16 then
                       bad.[offset+48] <- 0uy; bad.[offset+49] <- 1uy
                   else bad.[offset+10] <- 34uy
            let parsed = Icc.tryParse bad |> Option.get
            check (sprintf "mft%d malformed CMYK inverse %d preserves forward" bits kind)
                (Option.isSome (Icc.tryToPcs parsed) && Option.isNone (Icc.tryFromPcs4 parsed))
        let forwardOnly = Icc.tryParse (xyzLut bits 4) |> Option.get
        check (sprintf "mft%d missing CMYK B2A0 is not approximated" bits)
            (Option.isSome (Icc.tryToPcs forwardOnly) && Option.isNone (Icc.tryFromPcs4 forwardOnly))

let private iccTests () =
    // Deterministic ICC profiles; expected sRGB bytes come from LittleCMS 2,
    // relative colorimetric without black-point compensation.
    use stream = Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream("icc-profiles.json")
    use data = System.Text.Json.JsonDocument.Parse stream
    for item in data.RootElement.EnumerateArray() do
        let name = item.GetProperty("name").GetString()
        let bytes = Convert.FromBase64String(item.GetProperty("profile").GetString())
        match Icc.tryParse bytes with
        | None -> check (name + " ICC profile parsed") false
        | Some profile ->
            let samples = item.GetProperty("samples")
            let expected = item.GetProperty("expected")
            for i in 0 .. samples.GetArrayLength()-1 do
                let input = samples.[i].EnumerateArray() |> Seq.map (fun n -> float (n.GetInt32()) / 255.0) |> Seq.toArray
                let struct(r,g,b) = Icc.toRgb profile input
                let actual = [|r;g;b|]
                for channel in 0 .. 2 do
                    let value = int (floor (actual.[channel]*255.0+0.5))
                    check (sprintf "%s sample %d channel %d matches LittleCMS" name i channel)
                        (abs(value - expected.[i].[channel].GetInt32()) <= 1)
            match Icc.tryToPcs profile, Icc.tryFromPcs profile with
            | Some toPcs, Some fromPcs when name = "rgb-swapped" ->
                let r, g, b = 0.2, 0.7, 0.9
                let struct(x,y,z) = toPcs r g b 0.0
                let struct(rr,gg,bb) = fromPcs x y z
                check "RGB matrix PCS inverse round trip"
                    (abs (rr-r) < 1e-8 && abs (gg-g) < 1e-8 && abs (bb-b) < 1e-8)
                let struct(px,py,pz) = toPcs 1.0 0.0 0.0 0.0
                // The fixture's red column is the fixed-point green primary.
                check "RGB matrix forward PCS primary"
                    (abs (px - 0.3851) < 0.00001 && abs (py - 0.7169) < 0.00001 && abs (pz - 0.0971) < 0.00001)
            | Some toPcs, None when name = "gray-linear" ->
                let struct(x,y,z) = toPcs 0.5 0.0 0.0 0.0
                check "gray PCS D50 midpoint" (abs (x-0.4821) < 0.0001 && abs (y-0.5) < 0.0001 && abs (z-0.41245) < 0.0001)
            | Some toPcs, None when name = "cmyk-mft1" || name = "cmyk-mft2" ->
                let struct(x0,y0,z0) = toPcs 0.0 0.0 0.0 0.0
                let struct(x,y,z) = toPcs 0.0 0.0 0.0 1.0
                // ICC v2 Lab encoding: lut8 neutral is 128; lut16
                // 0xff00 is L*=100 and 0x8080 is a*=b*=0.5.
                let tint = if name = "cmyk-mft2" then 0.5 else 0.0
                let expectedX = 0.9642 * pown (1.0 + tint/500.0) 3
                let expectedZ = 0.8249 * pown (1.0 - tint/200.0) 3
                check (name + " Lab white PCS") (abs (x-expectedX) < 1e-9 && abs (y-1.0) < 1e-9 && abs (z-expectedZ) < 1e-9)
                check (name + " fourth input affects PCS") (y0 < 0.000001 && y-y0 > 0.99 && x0 < x && z0 < z)
            | _ -> check (name + " PCS capability") false
        check (name + " truncated ICC rejected") (Icc.tryParse bytes.[0..bytes.Length-5] |> Option.isNone)
        let invalid = Array.copy bytes
        invalid.[36] <- byte '!'
        check (name + " invalid ICC signature rejected") (Icc.tryParse invalid |> Option.isNone)
    xyzLutTests ()
    inverseLutTests ()
    cmykInverseLutTests ()

let private jpegHeaderTests () =
    let sof = [| 0xFFuy; 0xC0uy; 0uy; 17uy; 8uy; 0uy; 2uy; 0uy; 3uy; 3uy
                 1uy; 0x11uy; 0uy; 2uy; 0x11uy; 0uy; 3uy; 0x11uy; 0uy |]
    let sos = [| 0xFFuy; 0xDAuy; 0uy; 12uy; 3uy; 1uy; 0uy; 2uy; 0uy; 3uy; 0uy; 0uy; 63uy; 0uy |]
    let segment marker (payload: byte[]) =
        Array.concat [ [| 0xFFuy; marker; byte ((payload.Length + 2) >>> 8); byte (payload.Length + 2) |]; payload ]
    let eoi = [| 0xFFuy; 0xD9uy |]
    let jpeg extra = Array.concat [ [| 0xFFuy; 0xD8uy |]; sof; extra; sos; eoi ]
    let inspect = Rbt.Image.Formats.Jpeg.inspect
    let basic = inspect (jpeg [||])
    check "jpeg header dimensions and transform" (basic.Width = 3 && basic.Height = 2 && basic.Components = 3 && basic.ColorTransform = 1 && not basic.HasExif && not basic.HasIccProfile)
    let exif = segment 0xE1uy (Text.Encoding.ASCII.GetBytes("Exif\000\000"))
    let icc = segment 0xE2uy (Text.Encoding.ASCII.GetBytes("ICC_PROFILE\000"))
    let metadata = inspect (jpeg (Array.append exif icc))
    check "jpeg metadata after SOF" (metadata.HasExif && metadata.HasIccProfile)
    let rejected bytes =
        try inspect bytes |> ignore; false with _ -> true
    check "jpeg truncated segment rejected" (rejected (jpeg [| 0xFFuy; 0xE1uy; 0xFFuy; 0xFFuy |]))
    check "jpeg unknown application metadata rejected" (rejected (jpeg (segment 0xE1uy [| 1uy |])))
    let prefix = Array.concat [ [| 0xFFuy; 0xD8uy |]; sof; sos; [| 42uy; 0xFFuy; 0uy; 0xE1uy; 0xFFuy; 0xD0uy; 7uy |] ]
    check "jpeg late EXIF rejected" (rejected (Array.concat [ prefix; exif; eoi ]))
    check "jpeg late ICC rejected" (rejected (Array.concat [ prefix; icc; eoi ]))
    check "jpeg missing EOI rejected" (rejected prefix)
    let progressive = Array.copy sof
    progressive.[1] <- 0xC2uy
    let dc = [| 0xFFuy; 0xDAuy; 0uy; 12uy; 3uy; 1uy; 0uy; 2uy; 0uy; 3uy; 0uy; 0uy; 0uy; 0uy |]
    let ac = [| 0xFFuy; 0xDAuy; 0uy; 8uy; 1uy; 1uy; 0uy; 1uy; 63uy; 0uy |]
    let multiscan = Array.concat [ [| 0xFFuy; 0xD8uy |]; progressive; dc
                                   [| 1uy; 0xFFuy; 0uy; 0xE1uy; 0xFFuy; 0xD0uy; 2uy |]
                                   ac; [| 3uy; 0xFFuy; 0xFFuy; 0xD1uy; 4uy |]; eoi ]
    check "jpeg progressive multiple scans and entropy boundaries" ((inspect multiscan).Width = 3)
    let badSof = Array.copy sof
    badSof.[4] <- 12uy
    check "jpeg unsupported precision rejected" (rejected (Array.concat [ [| 0xFFuy; 0xD8uy |]; badSof; sos ]))

let runIcc () : int =
    iccTests ()
    printfn "ICC tests: %d checks, %d failures" checks failures
    if failures = 0 then 0 else 1

let run () : int =
    inflateTests ()
    lzwTests ()
    predictorTests ()
    jpegHeaderTests ()
    iccTests ()
    printfn "codec tests: %d checks, %d failures" checks failures
    if failures = 0 then 0 else 1
