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
    eprintfn "  bench [--scalar-too] <dir>...               decode time per MP vs the native reference"
    eprintfn "  codec-test                                  unit tests of Inflate, Lzw and Predictors"
    2

[<EntryPoint>]
let main argv =
    let args = List.ofArray argv
    let flag f = List.contains f args
    let value name = args |> List.tryFindIndex ((=) name) |> Option.map (fun i -> args.[i + 1])
    if flag "--scalar" then Simd.setEnabled false
    match args with
    | "conformance" :: _ -> Conformance.run (repoRoot ()) (value "--filter") (flag "-v")
    | "fuzz" :: format :: _ ->
        let repo = repoRoot ()
        let out = value "--out" |> Option.defaultValue (Path.Combine(repo, "tests", ".cache", "fuzz"))
        Fuzz.run repo format (int (defaultArg (value "--seed") "1")) (int (defaultArg (value "--from") "0"))
            (int (defaultArg (value "--to") "1000")) (int (defaultArg (value "--timeout-ms") "5000")) out
    | "regress" :: _ -> Fuzz.regress (repoRoot ()) (int (defaultArg (value "--timeout-ms") "10000"))
    | "codec-test" :: _ -> CodecTests.run ()
    | "bench" :: rest ->
        let dirs = rest |> List.filter (fun a -> not (a.StartsWith "--"))
        Bench.run (repoRoot ()) dirs (flag "--scalar-too")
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
