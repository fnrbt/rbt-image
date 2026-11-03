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
    2

[<EntryPoint>]
let main argv =
    let args = List.ofArray argv
    let flag f = List.contains f args
    let value name = args |> List.tryFindIndex ((=) name) |> Option.map (fun i -> args.[i + 1])
    if flag "--scalar" then Simd.setEnabled false
    match args with
    | "conformance" :: _ -> Conformance.run (repoRoot ()) (value "--filter") (flag "-v")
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
