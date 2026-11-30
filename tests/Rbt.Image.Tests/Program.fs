module Rbt.Image.Tests.Program

open System
open System.IO
open Rbt.Image
open Rbt.Image.Codecs

let private repoRoot () =
    let mutable d = DirectoryInfo(AppContext.BaseDirectory)
    while d <> null && not (File.Exists(Path.Combine(d.FullName, "src", "Rbt.Image.fsproj"))) do
        d <- d.Parent
    if d = null then Directory.GetCurrentDirectory() else d.FullName

let private usage () =
    eprintfn "usage: Rbt.Image.Tests <command> [options]"
    eprintfn "  conformance [--filter s] [--scalar] [-v]   compare tests/corpus with the reference output"
    eprintfn "  decode <file> [--scalar]                    decode one file and print a summary"
    eprintfn "  fuzz <format> --seed n --from i --to j [--timeout-ms t] [--out dir]"
    eprintfn "  regress [--timeout-ms t]                    decode tests/regressions/**/*.bin"
    eprintfn "  (any command) --threads n                   threads for decoding the tiles of a HEIC grid (default: processors, at most 8)"
    eprintfn "  bench [--scalar-too] <dir>...               decode time per MP vs the native reference"
    eprintfn "  codec-test                                  unit tests of Inflate, Lzw and Predictors"
    eprintfn "  icc-test                                    ICC transforms against LittleCMS reference samples"
    eprintfn "  heic-info <file>... [--summary]             dump HEIC container, HEVC parameter sets and slice headers"
    eprintfn "  heic-test                                   HEIC container and parameter set tests; Probe against libheif"
    eprintfn "  heic-planes [--filter s | <file>]           decode HEIC files to native planes and compare bit for bit with libheif's HEVC decoder"
    eprintfn "  heic-rgb <file>                             decode one HEIC with the library, compare with libheif's RGBA, time it"
    eprintfn "  render-test                                 JPEG encoder, rendition, resampling options and tile-wise HEIC downscale tests"
    eprintfn "  encoder-corpus <dir> [--filter s]           encode the corpus in several variants (see tools/encoder.sh)"
    eprintfn "  down <file> <maxDim> [runs] [--no-tiles]    time and allocation of a decode bounded to maxDim"
    eprintfn "  resample-test                               focused area-filter tests"
    2

[<EntryPoint>]
let main argv =
    let args = List.ofArray argv
    let flag f = List.contains f args
    let value name = args |> List.tryFindIndex ((=) name) |> Option.map (fun i -> args.[i + 1])
    if flag "--scalar" then Simd.setEnabled false
    if flag "--no-tiles" then Formats.Heic.tileWise <- false
    (match value "--threads" with
     | Some n -> Formats.Heic.maxThreads <- int n
     | None -> ())
    match args with
    | "conformance" :: _ -> Conformance.run (repoRoot ()) (value "--filter") (flag "-v")
    | "fuzz" :: format :: _ ->
        let repo = repoRoot ()
        let out = value "--out" |> Option.defaultValue (Path.Combine(repo, "tests", ".cache", "fuzz"))
        Fuzz.run repo format (int (defaultArg (value "--seed") "1")) (int (defaultArg (value "--from") "0"))
            (int (defaultArg (value "--to") "1000")) (int (defaultArg (value "--timeout-ms") "5000")) out
    | "regress" :: _ -> Fuzz.regress (repoRoot ()) (int (defaultArg (value "--timeout-ms") "10000"))
    | "codec-test" :: _ -> CodecTests.run ()
    | "icc-test" :: _ -> CodecTests.runIcc ()
    | "resample-test" :: _ -> CodecTests.runResample ()
    | "heic-info" :: files ->
        let files = files |> List.filter (fun a -> not (a.StartsWith "--"))
        if flag "--summary" then
            for f in files do printfn "%s" (Heic.summary f)
            0
        else files |> List.map Heic.info |> List.fold max 0
    | "down" :: file :: size :: rest -> Render.down file (int size) (match rest with r :: _ when not (r.StartsWith "--") -> int r | _ -> 5)
    | "encode" :: i :: o :: rest -> Render.encode i o rest
    | "heic-fit" :: files -> Render.heicFit files
    | "encoder-corpus" :: outDir :: _ -> Render.encoderCorpus (repoRoot ()) outDir (value "--filter")
    | "render-test" :: _ -> Render.renderTest (repoRoot ())
    | "encode-bench" :: files -> Render.encodeBench files
    | "rendition" :: file :: size :: rest ->
        let nums = rest |> List.filter (fun a -> not (a.StartsWith "--") && fst (Int32.TryParse a))
        let outFile = rest |> List.tryFind (fun a -> a.EndsWith ".jpg")
        Render.renditionRun file (int size) (match nums with n :: _ -> int n | [] -> 5) outFile
    | "heic-test" :: _ -> Heic.test (repoRoot ())
    | "heic-profile" :: files -> files |> List.filter (fun a -> not (a.StartsWith "--")) |> List.map Heic.profile |> List.fold max 0
    | "heic-rgb" :: file :: _ -> Heic.rgbTest (repoRoot ()) file
    | "heic-planes" :: rest ->
        let file = rest |> List.tryFind (fun a -> not (a.StartsWith "--") && File.Exists a)
        Heic.planesTest (repoRoot ()) (value "--filter") file
    | "bench" :: rest ->
        let dirs = rest |> List.filter (fun a -> not (a.StartsWith "--") && Directory.Exists a)
        Bench.run (repoRoot ()) dirs (flag "--scalar-too")
    | "jpeg-orientation" :: _ -> JpegChecks.orientation (repoRoot ())
    | "jpeg-scaled" :: files -> JpegChecks.scaled files
    | "jpeg-stream" :: outDir :: rest ->
        // JPEG components as decodeStream returns them (for comparison with libjpeg-turbo).
        // --scale n: DCT scaling to n/8 (bound = ceil(size * n / 8)).
        let scale = value "--scale" |> Option.map int
        let files = rest |> List.filter (fun a -> a.EndsWith ".jpg" || a.EndsWith ".jpeg")
        for f in files do
            let data = File.ReadAllBytes f
            let ctx =
                match scale, Codec.run (fun () -> Formats.Jpeg.probe data) with
                | Some n, Ok info ->
                    DecodeContext({ DecodeOptions.Default with
                                        MaxWidth = (info.Width * n + 7) / 8; MaxHeight = (info.Height * n + 7) / 8
                                        ApplyOrientation = false })
                | _ -> DecodeContext()
            match Codec.run (fun () -> Formats.Jpeg.decodeStream data 0 data.Length ctx None) with
            | Ok c ->
                File.WriteAllBytes(Path.Combine(outDir, Path.GetFileName f + ".raw"), c.Data)
                printfn "%s %d %d %d %b" (Path.GetFileName f) c.Width c.Height c.Components c.Partial
            | Error e -> printfn "%s error %A" (Path.GetFileName f) e
        0
    | "decode" :: file :: _ ->
        let data = File.ReadAllBytes file
        printfn "probe: %A" (ImageDecoder.Probe data)
        let sw = Diagnostics.Stopwatch.StartNew()
        match ImageDecoder.Decode(data, { DecodeOptions.Default with Animate = true }) with
        | Ok img ->
            printfn "decoded in %.2f ms: %d frames, %dx%d, partial=%b loop=%d" sw.Elapsed.TotalMilliseconds img.Frames.Length
                img.Frames.[0].Bitmap.Width img.Frames.[0].Bitmap.Height img.IsPartial img.LoopCount
            0
        | Error e ->
            printfn "error: %A" e
            1
    | _ -> usage ()
