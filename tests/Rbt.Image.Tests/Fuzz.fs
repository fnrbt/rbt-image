/// Mutation fuzzer. Seeds are the corpus files of one format; each case mutates a seed
/// (bit flips, interesting values, truncation, insertion/deletion, splicing, PNG chunks
/// with fixed CRCs), decodes it with random options on a worker thread and checks:
///   - no InternalError (an exception other than a clean DecodeFailure: a crash),
///   - the decode finishes within the time limit (else: hang; the input is saved and the
///     process exits with code 3 since the stuck thread cannot be stopped; the driver
///     script resumes from the checkpoint),
///   - the bytes allocated stay within the decode's allocation limit plus a fixed slack.
/// Failing inputs are written to <out>/<format>/ for turning into regression tests.
module Rbt.Image.Tests.Fuzz

open System
open System.IO
open System.Threading
open Rbt.Image

type Stats =
    { mutable Runs: int
      mutable Ok: int
      mutable Partial: int
      mutable Errors: Map<string, int>
      mutable Internal: int
      mutable Hangs: int
      mutable OverAlloc: int
      mutable MaxMs: float
      mutable MaxAlloc: int64 }

let private extensionsOf (format: string) =
    match format with
    | "png" -> [ ".png"; ".apng" ]
    | "jpeg" -> [ ".jpg"; ".jpeg" ]
    | "gif" -> [ ".gif" ]
    | "bmp" -> [ ".bmp"; ".dib" ]
    | "ico" -> [ ".ico"; ".cur" ]
    | "webp" -> [ ".webp" ]
    | "heic" -> [ ".heic"; ".heif"; ".hif" ]
    // Rendition.make on every format.
    | "rendition" -> [ ".png"; ".apng"; ".jpg"; ".jpeg"; ".gif"; ".bmp"; ".dib"; ".ico"; ".cur"; ".webp"; ".heic"; ".heif"; ".hif" ]
    | f -> failwithf "unknown format %s" f

let seeds (repo: string) (format: string) (maxSize: int) =
    let exts = extensionsOf format
    Directory.EnumerateFiles(Path.Combine(repo, "tests", "corpus"), "*", SearchOption.AllDirectories)
    |> Seq.filter (fun p -> List.contains (Path.GetExtension(p).ToLowerInvariant()) exts)
    |> Seq.filter (fun p -> not (p.EndsWith ".expected.png"))
    |> Seq.sort
    |> Seq.map File.ReadAllBytes
    |> Seq.filter (fun d -> d.Length > 0 && d.Length <= maxSize)
    |> Seq.toArray

// ---- CRC32 for re-sealing PNG chunks -----------------------------------------------
let private crcTable =
    Array.init 256 (fun n ->
        let mutable c = uint32 n
        for _ in 0 .. 7 do
            c <- if c &&& 1u <> 0u then 0xEDB88320u ^^^ (c >>> 1) else c >>> 1
        c)

let private crc32 (d: byte[]) (off: int) (len: int) =
    let mutable c = 0xFFFFFFFFu
    for i in off .. off + len - 1 do
        c <- crcTable.[int ((c ^^^ uint32 d.[i]) &&& 0xFFu)] ^^^ (c >>> 8)
    c ^^^ 0xFFFFFFFFu

/// Recompute every PNG chunk CRC so mutations reach the chunk decoders.
let private fixPngCrcs (d: byte[]) =
    let mutable p = 8
    while p + 12 <= d.Length do
        let len = (int d.[p] <<< 24) ||| (int d.[p + 1] <<< 16) ||| (int d.[p + 2] <<< 8) ||| int d.[p + 3]
        if len < 0 || int64 p + 12L + int64 len > int64 d.Length then p <- d.Length
        else
            let c = crc32 d (p + 4) (len + 4)
            let q = p + 8 + len
            d.[q] <- byte (c >>> 24)
            d.[q + 1] <- byte (c >>> 16)
            d.[q + 2] <- byte (c >>> 8)
            d.[q + 3] <- byte c
            p <- q + 4

let private interesting = [| 0uy; 1uy; 0x7Fuy; 0x80uy; 0xFFuy; 0xFEuy; 0x10uy; 0x40uy |]
let private interesting32 = [| 0u; 1u; 0x7Fu; 0x80u; 0xFFu; 0x100u; 0xFFFFu; 0x10000u; 0x7FFFFFFFu; 0x80000000u; 0xFFFFFFFFu; 0x4000u; 16385u |]

let mutate (rng: Random) (format: string) (seed: byte[]) (other: byte[]) : byte[] =
    let mutable d = Array.copy seed
    let rounds = 1 + rng.Next 4
    for _ in 1 .. rounds do
        if d.Length > 0 then
            match rng.Next 10 with
            | 0 | 1 | 2 ->
                for _ in 1 .. 1 + rng.Next 8 do
                    let i = rng.Next d.Length
                    d.[i] <- d.[i] ^^^ (1uy <<< rng.Next 8)
            | 3 ->
                for _ in 1 .. 1 + rng.Next 4 do
                    d.[rng.Next d.Length] <- if rng.Next 2 = 0 then interesting.[rng.Next interesting.Length] else byte (rng.Next 256)
            | 4 ->
                // Header-heavy: hit the first 64 bytes.
                let i = rng.Next(min 64 d.Length)
                d.[i] <- byte (rng.Next 256)
            | 5 ->
                d <- Array.sub d 0 (rng.Next d.Length)
            | 6 ->
                let i = rng.Next(d.Length + 1)
                let n = 1 + rng.Next 64
                let ins = Array.init n (fun _ -> byte (rng.Next 256))
                d <- Array.concat [ Array.sub d 0 i; ins; Array.sub d i (d.Length - i) ]
            | 7 ->
                let i = rng.Next d.Length
                let n = min (d.Length - i) (1 + rng.Next 256)
                d <- Array.append (Array.sub d 0 i) (Array.sub d (i + n) (d.Length - i - n))
            | 8 ->
                if d.Length >= 4 then
                    let i = rng.Next(d.Length - 3)
                    let v = interesting32.[rng.Next interesting32.Length]
                    if rng.Next 2 = 0 then
                        d.[i] <- byte (v >>> 24); d.[i + 1] <- byte (v >>> 16); d.[i + 2] <- byte (v >>> 8); d.[i + 3] <- byte v
                    else
                        d.[i] <- byte v; d.[i + 1] <- byte (v >>> 8); d.[i + 2] <- byte (v >>> 16); d.[i + 3] <- byte (v >>> 24)
            | _ ->
                // Splice: head of this file, tail of another of the same format.
                if other.Length > 0 then
                    let a = rng.Next d.Length
                    let b = rng.Next other.Length
                    d <- Array.append (Array.sub d 0 a) (Array.sub other b (other.Length - b))
    if format = "png" && rng.Next 4 <> 0 then fixPngCrcs d
    d

let randomOptions (rng: Random) =
    let bound () = match rng.Next 4 with 0 -> 1 + rng.Next 64 | 1 -> 1 + rng.Next 512 | _ -> 0
    { DecodeOptions.Default with
        Animate = rng.Next 2 = 0
        MaxWidth = bound ()
        MaxHeight = bound ()
        ApplyOrientation = rng.Next 4 <> 0
        Premultiply = rng.Next 2 = 0
        Limits =
            { MaxPixels = 64L * 1024L * 1024L
              MaxAllocationBytes = 256L * 1024L * 1024L
              MaxFrames = 64 } }

/// Bytes a decode may allocate beyond its allocation limit (decoder bookkeeping that is
/// independent of the input size: tables, row buffers, the frame list...).
let allocSlack = 64L * 1024L * 1024L

type private Job = { Data: byte[]; Options: DecodeOptions }
type private Outcome = { Result: Result<DecodedImage, DecodeError>; Ms: float; Alloc: int64 }

/// Rendition.make as a decode: its JPEG must decode again at the size it reports, whole.
let private rendition (data: byte[]) (o: DecodeOptions) : Result<DecodedImage, DecodeError> =
    let options =
        { RenditionOptions.Default with
            MaxDimension = max o.MaxWidth o.MaxHeight
            Quality = 1 + (o.MaxWidth + o.MaxHeight) % 100
            Subsampling = (if o.Premultiply then Yuv420 else Yuv444)
            OptimizeHuffman = o.Animate
            Limits = o.Limits }
    match Rendition.make data options with
    | Error e -> Error e
    | Ok r ->
        match ImageDecoder.Decode r.Bytes with
        | Ok img when not img.IsPartial && img.Frames.[0].Bitmap.Width = r.Width && img.Frames.[0].Bitmap.Height = r.Height
                      && (options.MaxDimension = 0 || max r.Width r.Height <= options.MaxDimension) -> Ok img
        | Ok _ -> Error(InternalError "the rendition does not decode to the size it reports")
        | Error e -> Error(InternalError(sprintf "the rendition does not decode: %A" e))

let private describe (e: DecodeError) =
    match e with
    | UnsupportedFormat _ -> "UnsupportedFormat"
    | UnsupportedFeature _ -> "UnsupportedFeature"
    | InvalidData _ -> "InvalidData"
    | Truncated -> "Truncated"
    | LimitExceeded _ -> "LimitExceeded"
    | InternalError _ -> "InternalError"

let private save (dir: string) (kind: string) (data: byte[]) (note: string) =
    Directory.CreateDirectory dir |> ignore
    let hash = Convert.ToHexString(Security.Cryptography.SHA1.HashData data).Substring(0, 16).ToLowerInvariant()
    File.WriteAllBytes(Path.Combine(dir, sprintf "%s-%s.bin" kind hash), data)
    File.WriteAllText(Path.Combine(dir, sprintf "%s-%s.txt" kind hash), note)
    hash

/// Run iterations [start, stop) of one format. Writes a checkpoint every 500 runs.
let run (repo: string) (format: string) (seedValue: int) (start: int) (stop: int) (timeoutMs: int) (outDir: string) : int =
    let seedFiles = seeds repo format (1024 * 1024)
    if seedFiles.Length = 0 then failwithf "no seeds for %s" format
    let failDir = Path.Combine(outDir, format)
    Directory.CreateDirectory outDir |> ignore
    let statePath = Path.Combine(outDir, format + ".state")
    let stats =
        { Runs = 0; Ok = 0; Partial = 0; Errors = Map.empty; Internal = 0; Hangs = 0; OverAlloc = 0; MaxMs = 0.0; MaxAlloc = 0L }
    // Resume the counters of earlier chunks.
    if start > 0 && File.Exists statePath then
        for line in File.ReadAllLines statePath do
            let kv = line.Split('=')
            if kv.Length = 2 then
                let v = kv.[1]
                match kv.[0] with
                | "runs" -> stats.Runs <- int v
                | "ok" -> stats.Ok <- int v
                | "partial" -> stats.Partial <- int v
                | "internal" -> stats.Internal <- int v
                | "hangs" -> stats.Hangs <- int v
                | "overalloc" -> stats.OverAlloc <- int v
                | "maxms" -> stats.MaxMs <- float v
                | "maxalloc" -> stats.MaxAlloc <- int64 v
                | k when k.StartsWith "error." -> stats.Errors <- stats.Errors.Add(k.Substring 6, int v)
                | _ -> ()
    let writeState (next: int) =
        let lines =
            [ yield sprintf "next=%d" next
              yield sprintf "runs=%d" stats.Runs
              yield sprintf "ok=%d" stats.Ok
              yield sprintf "partial=%d" stats.Partial
              for KeyValue(k, v) in stats.Errors do yield sprintf "error.%s=%d" k v
              yield sprintf "internal=%d" stats.Internal
              yield sprintf "hangs=%d" stats.Hangs
              yield sprintf "overalloc=%d" stats.OverAlloc
              yield sprintf "maxms=%.1f" stats.MaxMs
              yield sprintf "maxalloc=%d" stats.MaxAlloc ]
        File.WriteAllLines(statePath, lines)
    let jobs = new Collections.Concurrent.BlockingCollection<Job>(1)
    let results = new Collections.Concurrent.BlockingCollection<Outcome>(1)
    let worker =
        Thread((fun () ->
            for job in jobs.GetConsumingEnumerable() do
                let a0 = GC.GetAllocatedBytesForCurrentThread()
                let sw = Diagnostics.Stopwatch.StartNew()
                let r = if format = "rendition" then rendition job.Data job.Options else ImageDecoder.Decode(job.Data, job.Options)
                let ms = sw.Elapsed.TotalMilliseconds
                results.Add { Result = r; Ms = ms; Alloc = GC.GetAllocatedBytesForCurrentThread() - a0 }),
               256 * 1024 * 1024)
    worker.IsBackground <- true
    worker.Start()
    let mutable exitCode = 0
    let mutable i = start
    while i < stop && exitCode = 0 do
        // Each iteration has its own RNG so a run can be reproduced from (seed, i).
        let rng = Random(seedValue * 1_000_003 + i)
        let seed = seedFiles.[rng.Next seedFiles.Length]
        let other = seedFiles.[rng.Next seedFiles.Length]
        let data = mutate rng (if format = "rendition" && seed.Length > 3 && seed.[1] = byte 'P' then "png" else format) seed other
        let opts = randomOptions rng
        jobs.Add { Data = data; Options = opts }
        let mutable outcome = Unchecked.defaultof<Outcome>
        if not (results.TryTake(&outcome, timeoutMs)) then
            stats.Runs <- stats.Runs + 1
            stats.Hangs <- stats.Hangs + 1
            let h = save failDir "hang" data (sprintf "seed=%d iteration=%d options=%A" seedValue i opts)
            eprintfn "HANG %s iteration %d -> %s" format i h
            writeState (i + 1)
            exitCode <- 3
        else
            stats.Runs <- stats.Runs + 1
            stats.MaxMs <- max stats.MaxMs outcome.Ms
            stats.MaxAlloc <- max stats.MaxAlloc outcome.Alloc
            if outcome.Alloc > opts.Limits.MaxAllocationBytes + allocSlack then
                stats.OverAlloc <- stats.OverAlloc + 1
                let h = save failDir "alloc" data (sprintf "seed=%d iteration=%d allocated=%d options=%A" seedValue i outcome.Alloc opts)
                eprintfn "OVERALLOC %s iteration %d: %d bytes -> %s" format i outcome.Alloc h
            match outcome.Result with
            | Ok img -> if img.IsPartial then stats.Partial <- stats.Partial + 1 else stats.Ok <- stats.Ok + 1
            | Error (InternalError msg) ->
                stats.Internal <- stats.Internal + 1
                let h = save failDir "crash" data (sprintf "seed=%d iteration=%d options=%A\n%s" seedValue i opts msg)
                eprintfn "CRASH %s iteration %d: %s -> %s" format i msg h
            | Error e ->
                let k = describe e
                stats.Errors <- stats.Errors.Add(k, 1 + defaultArg (stats.Errors.TryFind k) 0)
            i <- i + 1
            if i % 500 = 0 then writeState i
    if exitCode = 0 then writeState i
    let errs = stats.Errors |> Seq.map (fun (KeyValue(k, v)) -> sprintf "%s=%d" k v) |> String.concat " "
    printfn "fuzz %s: runs=%d ok=%d partial=%d %s internal=%d hangs=%d overalloc=%d maxms=%.1f maxalloc=%dMB"
        format stats.Runs stats.Ok stats.Partial errs stats.Internal stats.Hangs stats.OverAlloc stats.MaxMs (stats.MaxAlloc / 1048576L)
    if exitCode <> 0 then exitCode
    elif stats.Internal > 0 || stats.OverAlloc > 0 then 1
    else 0

/// Decode every file under tests/regressions: each must finish within the time limit,
/// without InternalError and within the allocation bound. Exit 0 when all do.
let regress (repo: string) (timeoutMs: int) : int =
    let dir = Path.Combine(repo, "tests", "regressions")
    if not (Directory.Exists dir) then (printfn "regressions: none"; 0)
    else
    let files = Directory.GetFiles(dir, "*.bin", SearchOption.AllDirectories) |> Array.sort
    let mutable bad = 0
    for f in files do
        let data = File.ReadAllBytes f
        // Run with every option combination the fuzzer uses that matters for coverage.
        for animate in [ false; true ] do
            for bound in [ 0; 37 ] do
                let opts =
                    { DecodeOptions.Default with
                        Animate = animate; MaxWidth = bound; MaxHeight = bound
                        Limits = { MaxPixels = 64L * 1024L * 1024L; MaxAllocationBytes = 256L * 1024L * 1024L; MaxFrames = 64 } }
                let mutable res = None
                let mutable alloc = 0L
                let t = Thread((fun () ->
                                    let a0 = GC.GetAllocatedBytesForCurrentThread()
                                    res <- Some (ImageDecoder.Decode(data, opts))
                                    alloc <- GC.GetAllocatedBytesForCurrentThread() - a0), 256 * 1024 * 1024)
                t.IsBackground <- true
                t.Start()
                let rel = Path.GetRelativePath(dir, f)
                if not (t.Join timeoutMs) then
                    printfn "FAIL  %s  hang (animate=%b bound=%d)" rel animate bound
                    bad <- bad + 1
                else
                    match res with
                    | Some (Error (InternalError m)) ->
                        printfn "FAIL  %s  internal error: %s" rel m
                        bad <- bad + 1
                    | _ when alloc > opts.Limits.MaxAllocationBytes + allocSlack ->
                        printfn "FAIL  %s  allocated %d bytes" rel alloc
                        bad <- bad + 1
                    | _ -> ()
    printfn "regressions: files=%d failures=%d" files.Length bad
    if bad = 0 then 0 else 1
