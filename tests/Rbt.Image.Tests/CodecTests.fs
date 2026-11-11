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
                let struct(x,y,z) = toPcs r g b
                let struct(rr,gg,bb) = fromPcs x y z
                check "RGB matrix PCS inverse round trip"
                    (abs (rr-r) < 1e-8 && abs (gg-g) < 1e-8 && abs (bb-b) < 1e-8)
            | Some _, None when name = "gray-linear" -> ()
            | None, None when name = "cmyk-mft1" || name = "cmyk-mft2" -> ()
            | _ -> check (name + " PCS capability") false
        check (name + " truncated ICC rejected") (Icc.tryParse bytes.[0..bytes.Length-5] |> Option.isNone)
        let invalid = Array.copy bytes
        invalid.[36] <- byte '!'
        check (name + " invalid ICC signature rejected") (Icc.tryParse invalid |> Option.isNone)

let runIcc () : int =
    iccTests ()
    printfn "ICC tests: %d checks, %d failures" checks failures
    if failures = 0 then 0 else 1

let run () : int =
    inflateTests ()
    lzwTests ()
    predictorTests ()
    iccTests ()
    printfn "codec tests: %d checks, %d failures" checks failures
    if failures = 0 then 0 else 1
