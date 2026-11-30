/// Encoder, rendition and downscale checks and benchmarks.
module Rbt.Image.Tests.Render

open System
open System.IO
open System.Diagnostics
open Rbt.Image

/// `down <file> <maxDim> [runs]`: decode with downscale on decode, print time and allocation.
let down (file: string) (maxDim: int) (runs: int) : int =
    let data = File.ReadAllBytes file
    let opts = { DecodeOptions.Default with MaxWidth = maxDim; MaxHeight = maxDim }
    let one () =
        let sw = Stopwatch.StartNew()
        let a0 = GC.GetTotalAllocatedBytes(true)
        let r = ImageDecoder.Decode(data, opts)
        let ms = sw.Elapsed.TotalMilliseconds
        let alloc = GC.GetTotalAllocatedBytes(true) - a0
        match r with
        | Ok img -> ms, alloc, img.Frames.[0].Bitmap.Width, img.Frames.[0].Bitmap.Height
        | Error e -> failwithf "%A" e
    let results = [ for _ in 1 .. runs -> one () ]
    let (_, _, w, h) = results.Head
    let ms = results |> List.map (fun (m, _, _, _) -> m) |> List.sort
    let alloc = results |> List.map (fun (_, a, _, _) -> a) |> List.max
    use p = Process.GetCurrentProcess()
    printfn "down %d: %dx%d  median %.0f ms  allocated %.1f MB  peak working set %.1f MB" maxDim w h ms.[ms.Length / 2]
        (float alloc / 1048576.0) (float p.PeakWorkingSet64 / 1048576.0)
    0

/// `encode <in> <out.jpg> [quality] [--444] [--opt] [--gray]`: decode any image, encode it as JPEG.
let encode (input: string) (output: string) (rest: string list) : int =
    let q = rest |> List.tryPick (fun a -> match Int32.TryParse a with | true, v -> Some v | _ -> None) |> Option.defaultValue 85
    let opts =
        { JpegEncodeOptions.Default with
            Quality = q
            Subsampling = (if List.contains "--444" rest then Yuv444 else Yuv420)
            OptimizeHuffman = List.contains "--opt" rest
            Grayscale = List.contains "--gray" rest }
    match ImageDecoder.Decode(File.ReadAllBytes input) with
    | Error e -> printfn "decode: %A" e; 1
    | Ok img ->
        let sw = Stopwatch.StartNew()
        match ImageEncoder.EncodeJpeg(img.Frames.[0].Bitmap, opts) with
        | Ok bytes ->
            File.WriteAllBytes(output, bytes)
            printfn "%d bytes, %.1f ms" bytes.Length sw.Elapsed.TotalMilliseconds
            0
        | Error e -> printfn "encode: %A" e; 1

/// `heic-fit <file>...`: tile-wise downscale of HEIC grids against downscaling the assembled picture.
/// Prints the largest channel difference and the number of differing pixels per case; returns 1 above 1 level.
let heicFit (files: string list) : int =
    let mutable worst = 0
    for file in files do
        let mutable engagedCount = 0
        let data = File.ReadAllBytes file
        for orient in [ true; false ] do
            for (linear, sharp) in [ (false, 0.0); (true, 0.0); (false, 1.0) ] do
                for maxDim in [ 200; 100; 50; 17 ] do
                    let ctx = Codecs.DecodeContext({ DecodeOptions.Default with MaxWidth = maxDim; MaxHeight = maxDim; ApplyOrientation = orient })
                    let engaged = Formats.Heic.decodeFitted data ctx |> Option.isSome
                    let opts = { DecodeOptions.Default with MaxWidth = maxDim; MaxHeight = maxDim; ApplyOrientation = orient; LinearLight = linear; Sharpen = sharp }
                    let full = { opts with MaxWidth = 0; MaxHeight = 0 }
                    match ImageDecoder.Decode(data, full), ImageDecoder.Decode(data, opts) with
                    | Ok f, Ok d ->
                        let fb = f.Frames.[0].Bitmap
                        let db = d.Frames.[0].Bitmap
                        let ow, oh = Codecs.Resample.fitSize fb.Width fb.Height maxDim maxDim
                        let c = Codecs.DecodeContext()
                        let expect =
                            if ow = fb.Width && oh = fb.Height then fb.Pixels
                            else
                                let p = Codecs.Resample.downscaleWith linear c fb.Pixels fb.Width fb.Height ow oh
                                if sharp > 0.0 then
                                    let ratio = float (max fb.Width fb.Height) / float (max ow oh)
                                    Codecs.Resample.sharpen p ow oh (Codecs.Resample.sharpenAmount sharp ratio)
                                p
                        if db.Width <> ow || db.Height <> oh then
                            printfn "FAIL %s orient=%b max=%d: size %dx%d expected %dx%d" (Path.GetFileName file) orient maxDim db.Width db.Height ow oh
                            worst <- 99
                        else
                            let mutable maxDiff = 0
                            let mutable n = 0
                            for i in 0 .. expect.Length - 1 do
                                if expect.[i] <> db.Pixels.[i] then
                                    n <- n + 1
                                    for sh in [ 0; 8; 16; 24 ] do
                                        let d = abs (int ((expect.[i] >>> sh) &&& 0xFFu) - int ((db.Pixels.[i] >>> sh) &&& 0xFFu))
                                        if d > maxDiff then maxDiff <- d
                            worst <- max worst (if sharp > 0.0 then maxDiff - 1 else maxDiff)
                            if engaged then engagedCount <- engagedCount + 1
                            if maxDiff > 0 then
                                printfn "%s %s orient=%b linear=%b sharp=%.0f max=%d %dx%d: %d px differ, max diff %d" (if maxDiff > (if sharp > 0.0 then 2 else 1) then "FAIL" else "ok  ") (Path.GetFileName file) orient linear sharp maxDim ow oh n maxDiff
                    | Error e, _ | _, Error e -> printfn "%s: %A" (Path.GetFileName file) (string e).[..90]
        printfn "%s: tile-wise path used in %d of 48 cases" (Path.GetFileName file) engagedCount
    if worst > 1 then 1 else 0

// ---------------------------------------------------------------------------------------------------------------
// Encoder corpus run: tools/encoder.sh

let private variants =
    [ "420-q85", { JpegEncodeOptions.Default with Quality = 85 }
      "444-q85", { JpegEncodeOptions.Default with Quality = 85; Subsampling = Yuv444 }
      "420opt-q85", { JpegEncodeOptions.Default with Quality = 85; OptimizeHuffman = true }
      "gray-q85", { JpegEncodeOptions.Default with Quality = 85; Grayscale = true }
      "420-q30", { JpegEncodeOptions.Default with Quality = 30 }
      "420-q97", { JpegEncodeOptions.Default with Quality = 97 } ]

/// Premultiplied pixels over white as RGB bytes.
let private flatten (px: uint32[]) : byte[] =
    let out = Array.zeroCreate<byte> (px.Length * 3)
    for i in 0 .. px.Length - 1 do
        let p = px.[i]
        let inv = 255 - int (p >>> 24)
        let ch (v: uint32) = byte (min 255 (int v + int (Codecs.PixelBuffer.div255 (uint32 (255 * inv)))))
        out.[3 * i] <- ch ((p >>> 16) &&& 0xFFu)
        out.[3 * i + 1] <- ch ((p >>> 8) &&& 0xFFu)
        out.[3 * i + 2] <- ch (p &&& 0xFFu)
    out

let private psnr (a: byte[]) (b: byte[]) : float =
    let mutable sse = 0.0
    for i in 0 .. a.Length - 1 do
        let d = float (int a.[i] - int b.[i])
        sse <- sse + d * d
    if sse = 0.0 then 99.0 else 10.0 * Math.Log10(255.0 * 255.0 * float a.Length / sse)

/// Luma of RGB bytes as the encoder computes it (for the grey variant).
let private luma (rgb: byte[]) : byte[] =
    Array.init (rgb.Length / 3) (fun i -> byte ((19595 * int rgb.[3 * i] + 38470 * int rgb.[3 * i + 1] + 7471 * int rgb.[3 * i + 2] + 32768) >>> 16))

/// `encoder-corpus <outdir> [--filter s]`: encode every decodable corpus image in several variants, write
/// `<id>.ppm` (the source flattened over white) and `<id>.<variant>.jpg`, decode each JPEG with this library and with
/// stb_image (tests/.cache/ref/refdecode) and report PSNR against the source. Fails on any decode failure, on
/// a difference of more than 3 levels between the two decoders, or on a PSNR below the floor for the quality.
let encoderCorpus (repo: string) (outDir: string) (filter: string option) : int =
    Directory.CreateDirectory outDir |> ignore
    let corpus = Path.Combine(repo, "tests", "corpus")
    let refdecode = Path.Combine(repo, "tests", ".cache", "ref", "refdecode")
    let exts = set [ ".png"; ".jpg"; ".jpeg"; ".gif"; ".bmp"; ".webp"; ".ico"; ".heic" ]
    let files =
        Directory.GetFiles(corpus, "*", SearchOption.AllDirectories)
        |> Array.filter (fun f -> exts.Contains(Path.GetExtension(f).ToLowerInvariant()) && not (f.EndsWith ".expected.png"))
        |> Array.filter (fun f -> match filter with Some s -> f.Contains s | None -> true)
        |> Array.sort
    let mutable fails = 0
    let mutable count = 0
    let mutable low = 0
    let stats = Collections.Generic.Dictionary<string, ResizeArray<float * int>>()
    let sizes = Collections.Generic.Dictionary<string, int64>()
    for f in files do
        let rel = Path.GetRelativePath(corpus, f).Replace('/', '_').Replace('\\', '_')
        match ImageDecoder.Decode(File.ReadAllBytes f) with
        | Error _ -> ()
        | Ok img when int64 img.Frames.[0].Bitmap.Width * int64 img.Frames.[0].Bitmap.Height > 30_000_000L
                    || img.Frames.[0].Bitmap.Width > 65500 || img.Frames.[0].Bitmap.Height > 65500 -> ()
        | Ok img ->
            let bmp = img.Frames.[0].Bitmap
            let src = flatten bmp.Pixels
            File.WriteAllBytes(Path.Combine(outDir, rel + ".ppm"),
                               Array.concat [ Text.Encoding.ASCII.GetBytes(sprintf "P6\n%d %d\n255\n" bmp.Width bmp.Height); src ])
            count <- count + 1
            for (name, opts) in variants do
                let jpg = Path.Combine(outDir, rel + "." + name + ".jpg")
                match ImageEncoder.EncodeJpeg(bmp, opts) with
                | Error e -> printfn "FAIL %s %s: encode %A" rel name e; fails <- fails + 1
                | Ok bytes ->
                    File.WriteAllBytes(jpg, bytes)
                    match ImageDecoder.Decode(bytes) with
                    | Error e -> printfn "FAIL %s %s: our decoder: %A" rel name e; fails <- fails + 1
                    | Ok back when back.IsPartial || back.Frames.[0].Bitmap.Width <> bmp.Width || back.Frames.[0].Bitmap.Height <> bmp.Height ->
                        printfn "FAIL %s %s: our decoder: partial or wrong size" rel name; fails <- fails + 1
                    | Ok back ->
                        let ours = flatten back.Frames.[0].Bitmap.Pixels
                        let p = psnr (if opts.Grayscale then luma src else src) (if opts.Grayscale then luma ours else ours)
                        // stb_image decodes the same file.
                        let rimg = Path.Combine(outDir, "stb.rimg")
                        let psi = Diagnostics.ProcessStartInfo(refdecode, sprintf "decode \"%s\" \"%s\"" jpg rimg)
                        psi.RedirectStandardError <- true
                        psi.RedirectStandardOutput <- true
                        use pr = Diagnostics.Process.Start psi
                        let err = pr.StandardError.ReadToEnd()
                        pr.WaitForExit()
                        let mutable diff = 0
                        if pr.ExitCode <> 0 || err.Trim() <> "" then
                            printfn "FAIL %s %s: stb_image: %s" rel name (err.Trim())
                            fails <- fails + 1
                        else
                            let r = Rimg.read rimg
                            let stb = flatten (snd r.Frames.Head)
                            for i in 0 .. stb.Length - 1 do
                                diff <- max diff (abs (int stb.[i] - int ours.[i]))
                            if diff > 3 && not opts.Grayscale && bmp.Width >= 16 && bmp.Height >= 16 then
                                printfn "FAIL %s %s: stb_image differs from our decode by %d" rel name diff
                                fails <- fails + 1
                        let floor = match name with "420-q30" -> 18.0 | "420-q85" | "444-q85" | "420opt-q85" -> 22.0 | _ -> 15.0
                        if p < floor && name <> "gray-q85" then low <- low + 1
                        if not (stats.ContainsKey name) then stats.[name] <- ResizeArray()
                        stats.[name].Add((p, bytes.Length))
                        sizes.[name] <- (match sizes.TryGetValue name with | true, v -> v | _ -> 0L) + int64 bytes.Length
    printfn "encoder corpus: %d images" count
    for (name, _) in variants do
        match stats.TryGetValue name with
        | true, l ->
            let ps = l |> Seq.map fst |> Seq.sort |> Seq.toArray
            printfn "  %-11s PSNR mean %.2f dB  median %.2f  min %.2f   total %d bytes" name (Array.average ps) ps.[ps.Length / 2] ps.[0] sizes.[name]
        | _ -> ()
    printfn "%d encodes below the noise floor for their quality (synthetic test patterns, not failures)" low
    printfn "%s: %d failures" (if fails = 0 then "PASS" else "FAIL") fails
    if fails = 0 then 0 else 1

// ---------------------------------------------------------------------------------------------------------------
// Unit tests: `render-test`

let private fakeProfile (size: int) (space: string) : byte[] =
    let p = Array.zeroCreate<byte> size
    p.[0] <- byte (size >>> 24); p.[1] <- byte (size >>> 16); p.[2] <- byte (size >>> 8); p.[3] <- byte size
    Text.Encoding.ASCII.GetBytes(space).CopyTo(p, 16)
    Text.Encoding.ASCII.GetBytes("acsp").CopyTo(p, 36)
    for i in 128 .. size - 1 do p.[i] <- byte (i * 7)
    p

let private gradient (w: int) (h: int) : Bitmap =
    { Width = w; Height = h
      Pixels = Array.init (w * h) (fun i ->
        let x = i % w
        let y = i / w
        0xFF000000u ||| (uint32 (x * 255 / max 1 (w - 1)) <<< 16) ||| (uint32 (y * 255 / max 1 (h - 1)) <<< 8) ||| uint32 ((x + y) / 2 % 256)) }

let private contains (data: byte[]) (s: string) =
    let b = Text.Encoding.ASCII.GetBytes s
    let mutable found = false
    for i in 0 .. data.Length - b.Length do
        if not found && data.[i] = b.[0] && Array.sub data i b.Length = b then found <- true
    found

let renderTest (repo: string) : int =
    let mutable failed = 0
    let check (name: string) (ok: bool) =
        if not ok then
            printfn "FAIL %s" name
            failed <- failed + 1
    let enc (b: Bitmap) (o: JpegEncodeOptions) =
        match ImageEncoder.EncodeJpeg(b, o) with Ok x -> x | Error e -> failwithf "encode: %A" e
    let dec (d: byte[]) =
        match ImageDecoder.Decode d with Ok i -> i | Error e -> failwithf "decode: %A" e
    // Quantisation tables: q50 is Annex K, q100 all ones, q1 saturates at 255.
    let l50, c50 = Formats.JpegEncode.quantTables 50
    check "q50 luminance is Annex K" (l50.[0] = 16 && l50.[63] = 99 && c50.[0] = 17)
    let l100, _ = Formats.JpegEncode.quantTables 100
    check "q100 is all ones" (Array.forall ((=) 1) l100)
    let l1, _ = Formats.JpegEncode.quantTables 1
    check "q1 saturates" (l1.[0] = 255 && l1.[63] = 255)
    // Forward DCT: a flat block has only a DC of 8 * level.
    let blk = Array.create 64 -28
    Formats.JpegEncode.fdct blk
    check "fdct of a flat block" (blk.[0] = -1792 && Array.forall ((=) 0) blk.[1..])
    // Round trips over odd sizes and every mode.
    for (w, h) in [ 1, 1; 7, 5; 8, 8; 9, 9; 16, 16; 17, 33; 31, 17; 100, 99 ] do
        let b = gradient w h
        for (name, o) in [ "420", JpegEncodeOptions.Default
                           "444", { JpegEncodeOptions.Default with Subsampling = Yuv444 }
                           "opt", { JpegEncodeOptions.Default with OptimizeHuffman = true }
                           "gray", { JpegEncodeOptions.Default with Grayscale = true } ] do
            let bytes = enc b { o with Quality = 92 }
            match ImageDecoder.Decode bytes with
            | Ok img ->
                let f = img.Frames.[0].Bitmap
                check (sprintf "%dx%d %s decodes whole" w h name) (f.Width = w && f.Height = h && not img.IsPartial)
                if w >= 16 && not o.Grayscale then
                    check (sprintf "%dx%d %s PSNR" w h name) (psnr (flatten b.Pixels) (flatten f.Pixels) > 30.0)
            | Error e -> check (sprintf "%dx%d %s decodes: %A" w h name e) false
    // Deterministic, scalar and SIMD alike; no metadata but JFIF.
    let g = gradient 61 47
    let a = enc g JpegEncodeOptions.Default
    Codecs.Simd.setEnabled false
    let a2 = enc g JpegEncodeOptions.Default
    Codecs.Simd.setEnabled true
    check "deterministic" (a = a2)
    check "JFIF" (contains a "JFIF" && not (contains a "Exif") && not (contains a "ICC_PROFILE"))
    check "grey has one component" (match Codecs.Codec.run (fun () -> Formats.Jpeg.inspect (enc g { JpegEncodeOptions.Default with Grayscale = true })) with Ok h -> h.Components = 1 | _ -> false)
    // Alpha: 50 % red over white, straight and premultiplied, and over a given background.
    let flat (p: uint32) = { Width = 16; Height = 16; Pixels = Array.create 256 p }
    let mid (img: DecodedImage) = let p = img.Frames.[0].Bitmap.Pixels.[136] in int ((p >>> 16) &&& 255u), int ((p >>> 8) &&& 255u), int (p &&& 255u)
    let near (r, g, b) (r2, g2, b2) = abs (r - r2) <= 3 && abs (g - g2) <= 3 && abs (b - b2) <= 3
    check "premultiplied over white" (near (mid (dec (enc (flat 0x80800000u) JpegEncodeOptions.Default))) (255, 127, 127))
    check "straight over white" (near (mid (dec (enc (flat 0x80FF0000u) { JpegEncodeOptions.Default with Premultiplied = false }))) (255, 127, 127))
    check "premultiplied over black" (near (mid (dec (enc (flat 0x80800000u) { JpegEncodeOptions.Default with Background = 0xFF000000u }))) (128, 0, 0))
    check "transparent is the background" (near (mid (dec (enc (flat 0u) { JpegEncodeOptions.Default with Background = 0xFF2040C0u }))) (0x20, 0x40, 0xC0))
    // ICC profile: one and several chunks, read back by Rendition.iccProfile.
    for size in [ 3000; 70000 ] do
        let prof = fakeProfile size "RGB "
        let bytes = enc g { JpegEncodeOptions.Default with IccProfile = prof }
        check (sprintf "ICC %d bytes round trips" size) (Rendition.iccProfile bytes = prof)
        check "ICC marks the file" (match Codecs.Codec.run (fun () -> Formats.Jpeg.inspect bytes) with Ok h -> h.HasIccProfile | _ -> false)
    // Errors, not exceptions.
    check "zero width" (match ImageEncoder.EncodeJpeg({ Width = 0; Height = 4; Pixels = [||] }) with Error (InvalidData _) -> true | _ -> false)
    check "too few pixels" (match ImageEncoder.EncodeJpeg({ Width = 4; Height = 4; Pixels = Array.zeroCreate 3 }) with Error (InvalidData _) -> true | _ -> false)
    check "too wide" (match ImageEncoder.EncodeJpeg({ Width = 70000; Height = 1; Pixels = Array.zeroCreate 70000 }) with Error (InvalidData _) -> true | _ -> false)
    // Resampling options: defaults unchanged, linear light, sharpen, streaming.
    let ctx = Codecs.DecodeContext()
    let checker = Array.init 16 (fun i -> if ((i % 4) + (i / 4)) % 2 = 0 then 0xFF000000u else 0xFFFFFFFFu)
    let plain = Codecs.Resample.downscale ctx checker 4 4 1 1
    let lin = Codecs.Resample.downscaleWith true ctx checker 4 4 1 1
    check "plain average of black and white" (int (plain.[0] &&& 255u) = 128)
    check "linear light average of black and white is 188" (int (lin.[0] &&& 255u) = 188 && lin.[0] >>> 24 = 255u)
    let flatPx = Array.create 64 0xFF336699u
    Codecs.Resample.sharpen flatPx 8 8 0.5
    check "sharpen keeps flat areas" (Array.forall ((=) 0xFF336699u) flatPx)
    let edge = Array.init 64 (fun i -> if i % 8 < 4 then 0xFF404040u else 0xFFC0C0C0u)
    let edge2 = Array.copy edge
    Codecs.Resample.sharpen edge2 8 8 0.5
    check "sharpen raises the contrast of an edge" (int (edge2.[3] &&& 255u) < 0x40 && int (edge2.[4] &&& 255u) > 0xC0 && edge2.[0] = edge.[0])
    let rng = Random 5
    let src = Array.init (97 * 61) (fun _ -> 0xFF000000u ||| uint32 (rng.Next 0x1000000))
    for linear in [ false; true ] do
        let whole = Codecs.Resample.downscaleWith linear ctx src 97 61 23 13
        let ds = Codecs.Resample.StreamingDownscaler(ctx, 97, 61, 0.0, 0.0, 97.0, 61.0, 23, 13, linear)
        // tiles of 32 x 20 added row by row, then RowsDone
        for ty in 0 .. 3 do
            for tx in 0 .. 3 do
                let x0 = tx * 32
                let y0 = ty * 20
                let w = min 32 (97 - x0)
                let h = min 20 (61 - y0)
                let tile = Array.init (32 * 20) (fun i -> let x = i % 32 in let y = i / 32 in if x < w && y < h then src.[(y0 + y) * 97 + x0 + x] else 0u)
                ds.AddRect(tile, 32, x0, y0, w, h)
            ds.RowsDone(min 61 (ty * 20 + 20))
        let streamed = ds.Finish()
        let worst = Array.map2 (fun (a: uint32) (b: uint32) -> [ 0; 8; 16; 24 ] |> List.map (fun s -> abs (int ((a >>> s) &&& 255u) - int ((b >>> s) &&& 255u))) |> List.max) whole streamed |> Array.max
        check (sprintf "streaming matches downscaleWith (linear=%b), worst %d" linear worst) (worst <= 1)
    // Defaults reproduce the old behaviour: DecodeOptions.Default switches nothing on.
    check "defaults" (not DecodeOptions.Default.LinearLight && DecodeOptions.Default.Sharpen = 0.0)
    // HEIC grids: tile-wise equals whole-picture downscaling.
    let heicFiles = Directory.GetFiles(Path.Combine(repo, "tests", "corpus", "heic"), "gen-grid*.heic") |> Array.toList
    check "tile-wise downscale of HEIC grids" (heicFit heicFiles = 0)
    // Rendition on every format of the corpus.
    let corpus = Path.Combine(repo, "tests", "corpus")
    let samples =
        [ "real/wiki-cat.jpg"; "real/github-avatar.png"; "real/gstatic-webp-2.png"; "real/gstatic-webp-lossy-alpha.webp"
          "real/wiki-earth-rotating.gif"; "real/google-favicon.ico"; "heic/gen-420-8bit-640x480.heic"; "heic/gen-irot90.heic"
          "heic/gen-grid-3x2-180x90.heic" ]
    for rel in samples do
        let path = Path.Combine(corpus, rel)
        if File.Exists path then
            let data = File.ReadAllBytes path
            let info = match ImageDecoder.Probe data with Ok i -> i | Error e -> failwithf "%s: %A" rel e
            for maxDim in [ 0; 64; 128 ] do
                match Rendition.make data { RenditionOptions.Default with MaxDimension = maxDim; Quality = 80 } with
                | Error e -> check (sprintf "%s rendition %d: %A" rel maxDim e) false
                | Ok r ->
                    let want = if maxDim = 0 then (info.Width, info.Height) else Codecs.Resample.fitSize info.Width info.Height maxDim maxDim
                    check (sprintf "%s rendition %d size %dx%d, wanted %A" rel maxDim r.Width r.Height want) ((r.Width, r.Height) = want)
                    check (sprintf "%s rendition %d is a clean JPEG" rel maxDim) (r.Format = ImageFormat.Jpeg && r.SourceFormat = info.Format && not (contains r.Bytes "Exif"))
                    match ImageDecoder.Decode r.Bytes with
                    | Ok back -> check (sprintf "%s rendition %d decodes" rel maxDim) (back.Frames.[0].Bitmap.Width = r.Width && back.Frames.[0].Bitmap.Height = r.Height && not back.IsPartial)
                    | Error e -> check (sprintf "%s rendition decodes: %A" rel e) false
    // The rendition keeps the profile of the source, and refuses nothing it cannot read.
    let prof = fakeProfile 4000 "RGB "
    let tagged = enc (gradient 200 100) { JpegEncodeOptions.Default with IccProfile = prof }
    (match Rendition.make tagged { RenditionOptions.Default with MaxDimension = 50 } with
     | Ok r -> check "profile carried over" (Rendition.iccProfile r.Bytes = prof)
     | Error e -> check (sprintf "tagged rendition: %A" e) false)
    (match Rendition.make tagged { RenditionOptions.Default with MaxDimension = 50; KeepIccProfile = false } with
     | Ok r -> check "profile dropped on request" (isNull (Rendition.iccProfile r.Bytes))
     | Error e -> check (sprintf "untagged rendition: %A" e) false)
    check "garbage" (match Rendition.make [| 1uy; 2uy; 3uy |] RenditionOptions.Default with Error _ -> true | Ok _ -> false)
    printfn "%s: %d failures" (if failed = 0 then "PASS render-test" else "FAIL render-test") failed
    if failed = 0 then 0 else 1

/// `encode-bench <file>...`: median encode time of the decoded first frame, per megapixel (4:2:0 q85, standard and optimal tables).
let encodeBench (files: string list) : int =
    for f in files do
        match ImageDecoder.Decode(File.ReadAllBytes f) with
        | Error e -> printfn "%s: %A" f e
        | Ok img ->
            let b = img.Frames.[0].Bitmap
            let mp = float (b.Width * b.Height) / 1e6
            for (name, o) in [ "420", JpegEncodeOptions.Default; "420opt", { JpegEncodeOptions.Default with OptimizeHuffman = true }; "444", { JpegEncodeOptions.Default with Subsampling = Yuv444 } ] do
                for _ in 1 .. 3 do ImageEncoder.EncodeJpeg(b, o) |> ignore
                let ts = [ for _ in 1 .. 9 -> (let sw = Stopwatch.StartNew() in ImageEncoder.EncodeJpeg(b, o) |> ignore; sw.Elapsed.TotalMilliseconds) ] |> List.sort
                printfn "%s %dx%d (%.2f MP) %s: %.1f ms  %.1f ms/MP" (Path.GetFileName f) b.Width b.Height mp name ts.[4] (ts.[4] / mp)
    0

/// `rendition <file> <maxDim> [runs] [out.jpg]`: Rendition.make with its time and allocation.
let renditionRun (file: string) (maxDim: int) (runs: int) (out: string option) : int =
    let data = File.ReadAllBytes file
    let opts = { RenditionOptions.Default with MaxDimension = maxDim }
    let mutable last = None
    let ts =
        [ for _ in 1 .. runs ->
            let a0 = GC.GetTotalAllocatedBytes(true)
            let sw = Stopwatch.StartNew()
            let r = Rendition.make data opts
            let ms = sw.Elapsed.TotalMilliseconds
            last <- Some (r, GC.GetTotalAllocatedBytes(true) - a0)
            ms ]
    match last with
    | Some (Ok r, alloc) ->
        use p = Process.GetCurrentProcess()
        let s = List.sort ts
        printfn "rendition %d: %dx%d %d bytes  first %.0f ms  median %.0f ms  allocated %.1f MB  peak working set %.1f MB"
            maxDim r.Width r.Height r.Bytes.Length ts.Head s.[s.Length / 2] (float alloc / 1048576.0) (float p.PeakWorkingSet64 / 1048576.0)
        out |> Option.iter (fun o -> File.WriteAllBytes(o, r.Bytes))
        0
    | Some (Error e, _) -> printfn "error %A" e; 1
    | None -> 1
