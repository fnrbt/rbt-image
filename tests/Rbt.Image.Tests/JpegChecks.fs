/// JPEG-specific checks beyond the conformance gate:
///   orientation: Landscape_N / Portrait_N decoded WITH orientation against _1 (they are
///                re-encoded rotations, so the mean absolute difference is reported).
///   scaled:      DCT-scaled decode (1/2, 1/4, 1/8) + area resampling vs full decode + area
///                resampling to the same size.
module Rbt.Image.Tests.JpegChecks

open System
open System.IO
open Rbt.Image
open Rbt.Image.Codecs

let private decodeWith (opts: DecodeOptions) (path: string) =
    match ImageDecoder.Decode(File.ReadAllBytes path, opts) with
    | Ok img -> img.Frames.[0].Bitmap
    | Error e -> failwithf "%s: %A" path e

/// Max channel difference and mean absolute channel difference (RGB).
let private compare (a: uint32[]) (b: uint32[]) =
    let mutable maxd = 0
    let mutable sum = 0L
    for i in 0 .. a.Length - 1 do
        for s in [ 0; 8; 16 ] do
            let d = abs (int ((a.[i] >>> s) &&& 0xFFu) - int ((b.[i] >>> s) &&& 0xFFu))
            sum <- sum + int64 d
            if d > maxd then maxd <- d
    maxd, float sum / float (a.Length * 3)

let orientation (repo: string) : int =
    let dir = Path.Combine(repo, "tests", "corpus", "jpeg", "exif")
    let opts = { DecodeOptions.Default with Premultiply = false }
    let mutable status = 0
    for kind in [ "Landscape"; "Portrait" ] do
        let refBm = decodeWith opts (Path.Combine(dir, kind + "_1.jpg"))
        for n in 0 .. 8 do
            let bm = decodeWith opts (Path.Combine(dir, sprintf "%s_%d.jpg" kind n))
            if bm.Width <> refBm.Width || bm.Height <> refBm.Height then
                printfn "FAIL %s_%d: %dx%d, expected %dx%d" kind n bm.Width bm.Height refBm.Width refBm.Height
                status <- 1
            else
                let m, mean = compare bm.Pixels refBm.Pixels
                // Re-encoded rotations: a few units of mean difference is encoding noise
                // (_0, without an orientation tag, shows the level); a wrong orientation
                // gives tens. For same-size orientations the unrotated decode is shown too.
                let ok = mean < 8.0
                if not ok then status <- 1
                let raw = decodeWith { opts with ApplyOrientation = false } (Path.Combine(dir, sprintf "%s_%d.jpg" kind n))
                let rawText =
                    if raw.Width = refBm.Width && raw.Height = refBm.Height then
                        sprintf " (unrotated: meandiff=%.3f)" (snd (compare raw.Pixels refBm.Pixels))
                    else ""
                printfn "%s %s_%d vs %s_1: %dx%d maxdiff=%d meandiff=%.3f%s" (if ok then "PASS" else "FAIL") kind n kind bm.Width bm.Height m mean rawText
    status

let scaled (files: string list) : int =
    for f in files do
        let full = decodeWith DecodeOptions.Default f
        for div in [ 2; 3; 4; 8; 11 ] do
            let mw = max 1 (full.Width / div)
            let mh = max 1 (full.Height / div)
            let opts = { DecodeOptions.Default with MaxWidth = mw; MaxHeight = mh }
            let sw = Diagnostics.Stopwatch.StartNew()
            let s = decodeWith opts f
            let ms = sw.Elapsed.TotalMilliseconds
            let viaFull = Resample.downscale (DecodeContext()) (Array.copy full.Pixels) full.Width full.Height s.Width s.Height
            let m, mean = compare s.Pixels viaFull
            printfn "%s bound 1/%d -> %dx%d: maxdiff=%d meandiff=%.3f (%.1f ms)" (Path.GetFileName f) div s.Width s.Height m mean ms
    0
