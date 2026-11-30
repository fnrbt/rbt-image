/// Benchmark: decode time per megapixel, Rbt.Image vs the native reference
/// (tests/.cache/ref/refdecode: stb_image 2.30 and libwebp 1.5.0, built -O2, the code the
/// browser's former native helper ran; HEIC: tests/.cache/ref/heic/refheic, libheif 1.20.2 with libde265, whose
/// grid tiles are decoded on several threads). Both decode the first frame at full size; ours
/// includes premultiplication (what the browser receives), the native one the decode only.
module Rbt.Image.Tests.Bench

open System
open System.IO
open System.Diagnostics
open Rbt.Image

let private nativeNs (refTool: string) (file: string) (iterations: int) : float option =
    try
        let psi = ProcessStartInfo(refTool, sprintf "bench \"%s\" %d" file iterations)
        psi.RedirectStandardOutput <- true
        psi.RedirectStandardError <- true
        use p = Process.Start psi
        let out = p.StandardOutput.ReadToEnd()
        p.WaitForExit()
        if p.ExitCode <> 0 then None else Some (float (out.Split(' ').[0]))
    with _ -> None

/// Median of `runs` timed decodes after warm-up (at least `minMs` of work in total).
let private oursMs (data: byte[]) (opts: DecodeOptions) : float option =
    match ImageDecoder.Decode(data, opts) with
    | Error _ -> None
    | Ok _ ->
        for _ in 1 .. 3 do ImageDecoder.Decode(data, opts) |> ignore
        let times = ResizeArray<float>()
        let total = Stopwatch.StartNew()
        while times.Count < 5 || (total.ElapsedMilliseconds < 1500L && times.Count < 200) do
            let sw = Stopwatch.StartNew()
            ImageDecoder.Decode(data, opts) |> ignore
            times.Add sw.Elapsed.TotalMilliseconds
        times.Sort()
        Some times.[times.Count / 2]

let run (repo: string) (dirs: string list) (scalarToo: bool) : int =
    let refTool = Path.Combine(repo, "tests", ".cache", "ref", "refdecode")
    let heicTool = Path.Combine(repo, "tests", ".cache", "ref", "heic", "refheic")
    let files =
        dirs
        |> List.collect (fun d -> Directory.GetFiles d |> Array.toList)
        |> List.filter (fun f -> [ ".png"; ".jpg"; ".jpeg"; ".gif"; ".bmp"; ".webp"; ".heic" ] |> List.contains (Path.GetExtension(f).ToLowerInvariant()))
        |> List.sort
    let opts = DecodeOptions.Default
    printfn "| file | format | size | MP | native ms | ours ms | ratio | native ms/MP | ours ms/MP |%s" (if scalarToo then " scalar ms | scalar ratio |" else "")
    printfn "|---|---|---|---|---|---|---|---|---|%s" (if scalarToo then "---|---|" else "")
    let rows = ResizeArray<string * float * float * float>()
    for f in files do
        let data = File.ReadAllBytes f
        match ImageDecoder.Probe data with
        | Error _ -> ()
        | Ok info ->
            let mp = float info.Width * float info.Height / 1e6
            Codecs.Simd.setEnabled true
            let ours = oursMs data opts
            let scalar =
                if scalarToo then
                    Codecs.Simd.setEnabled false
                    let s = oursMs data opts
                    Codecs.Simd.setEnabled true
                    s
                else None
            // Native iterations: enough for about a second.
            let iters = max 3 (min 500 (int (1000.0 / max 0.5 (defaultArg ours 10.0))))
            let native = nativeNs (if Path.GetExtension(f).ToLowerInvariant() = ".heic" then heicTool else refTool) f iters |> Option.map (fun ns -> ns / 1e6)
            let fmt = sprintf "%A" info.Format
            match ours, native with
            | Some o, Some n ->
                rows.Add(fmt, mp, n, o)
                let sc =
                    match scalar with
                    | Some s -> sprintf " %.2f | %.2f |" s (s / n)
                    | None -> if scalarToo then " - | - |" else ""
                printfn "| %s | %s | %dx%d | %.2f | %.2f | %.2f | %.2fx | %.2f | %.2f |%s"
                    (Path.GetFileName f) fmt info.Width info.Height mp n o (o / n) (n / mp) (o / mp) sc
            | Some o, None -> printfn "| %s | %s | %dx%d | %.2f | (native fails) | %.2f | - | - | %.2f |" (Path.GetFileName f) fmt info.Width info.Height mp o (o / mp)
            | None, _ -> printfn "| %s | %s | %dx%d | %.2f | - | (fails) | - | - | - |" (Path.GetFileName f) fmt info.Width info.Height mp
    printfn ""
    printfn "| format | files | MP | native ms/MP | ours ms/MP | ratio (total time) |"
    printfn "|---|---|---|---|---|---|"
    for (fmt, rs) in rows |> Seq.groupBy (fun (f, _, _, _) -> f) do
        let rs = Seq.toArray rs
        let mp = rs |> Array.sumBy (fun (_, m, _, _) -> m)
        let n = rs |> Array.sumBy (fun (_, _, n, _) -> n)
        let o = rs |> Array.sumBy (fun (_, _, _, o) -> o)
        printfn "| %s | %d | %.1f | %.2f | %.2f | %.2fx |" fmt rs.Length mp (n / mp) (o / mp) (o / n)
    0
