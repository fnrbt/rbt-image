/// Decode the files listed in a text file and print one line per file:
///   <path> <format> ok <w> <h> <frames> <partial> <hash>   or   <path> <format> error <kind>
/// The hash covers every pixel of every frame (straight alpha, no orientation), so the
/// .NET and the Fable/Node output can be compared line by line.
module Rbt.Image.FableTests.Main

open Rbt.Image

#if FABLE_COMPILER
open Fable.Core

[<Import("readFileSync", "node:fs")>]
let private readFileSync (path: string, options: obj) : obj = jsNative

[<Emit("new Uint8Array($0)")>]
let private toBytes (buffer: obj) : byte[] = jsNative

[<Emit("process.argv.slice(2)")>]
let private argv () : string[] = jsNative

let readBytes (path: string) : byte[] = toBytes (readFileSync (path, null))
let readLines (path: string) : string[] =
    let text: string = unbox (readFileSync (path, box "utf8"))
    text.Split('\n')
[<Emit("performance.now()")>]
let now () : float = jsNative
#else
let readBytes (path: string) = System.IO.File.ReadAllBytes path
let readLines (path: string) = System.IO.File.ReadAllLines path
let private argv () = System.Environment.GetCommandLineArgs() |> Array.skip 1
let now () = float (System.Diagnostics.Stopwatch.GetTimestamp()) * 1000.0 / float System.Diagnostics.Stopwatch.Frequency
#endif

/// Fletcher-style checksum. The modulus keeps every sum below 2^31 (a, b < 2^20, v < 2^19),
/// so .NET int32 arithmetic never wraps and JS doubles give the same values.
let hashPixels (frames: Frame[]) =
    let mutable a = 1
    let mutable b = 0
    for f in frames do
        for p in f.Bitmap.Pixels do
            let v = int (p &&& 0xFFFFu) + int (p >>> 16) * 3
            a <- (a + v) % 1000003
            b <- (b + a) % 1000003
    sprintf "%08x%08x" a b

let errorKind (e: DecodeError) =
    match e with
    | UnsupportedFormat _ -> "UnsupportedFormat"
    | UnsupportedFeature _ -> "UnsupportedFeature"
    | InvalidData _ -> "InvalidData"
    | Truncated -> "Truncated"
    | LimitExceeded _ -> "LimitExceeded"
    | InternalError m -> "InternalError:" + m

let options = { DecodeOptions.Default with Animate = true; ApplyOrientation = false; Premultiply = false }

let run (listFile: string) =
    let mutable total = 0.0
    for line in readLines listFile do
        let path = line.Trim()
        if path <> "" then
            let data = readBytes path
            let fmt = ImageDecoder.DetectFormat data
            let t0 = now ()
            let r = ImageDecoder.Decode(data, options)
            total <- total + (now () - t0)
            match r with
            | Ok img ->
                let b = img.Frames.[0].Bitmap
                printfn "%s %A ok %d %d %d %b %s" path fmt b.Width b.Height img.Frames.Length img.IsPartial (hashPixels img.Frames)
            | Error e ->
                printfn "%s %A error %s" path fmt (errorKind e)
            // HEIC has no pixel decoder yet: its probe (container and parameter sets) is what is compared.
            if fmt = ImageFormat.Heic then
                match ImageDecoder.Probe data with
                | Ok i -> printfn "%s Heic probe %d %d %b %d" path i.Width i.Height i.HasAlpha i.Orientation
                | Error e -> printfn "%s Heic probe error %s" path (errorKind e)
    eprintfn "decode time %.0f ms" total

#if FABLE_COMPILER
run (argv ()).[0]
#else
[<EntryPoint>]
let main args =
    Rbt.Image.Codecs.Simd.setEnabled false
    run args.[0]
    0
#endif
