/// Conformance gate: decode every file under tests/corpus and compare with the reference
/// decoders' output (tools/conformance.sh writes it to tests/.cache/refout).
///
/// Pixels are compared premultiplied (what the renderer receives), so colour hidden under
/// alpha = 0 does not count. Rules per directory are in `defaultRule`; per-file
/// exceptions with their explanation in tests/conformance-overrides.tsv.
module Rbt.Image.Tests.Conformance

open System
open System.IO
open Rbt.Image
open Rbt.Image.Codecs

type Rule =
    /// Premultiplied pixels identical to the reference, all frames.
    | Exact
    /// Every channel within N of the reference.
    | Tolerance of int
    /// The file is corrupt: decoding must return an Error (any but InternalError).
    | MustFail
    /// Compare with another reference image (path relative to tests/corpus).
    | AltRef of string
    /// Another reference image, every channel within N.
    | AltRefTol of int * string
    /// GIF test suite: frames, delays and loop count from the .conf file.
    | GifSuite
    /// JPEG: identical to libjpeg-turbo (tests/.cache/refout-ljt, the decoder browsers use),
    /// and within 3 of stb_image (refout), whose IDCT, upsampling and colour rounding differ.
    /// Without a libjpeg-turbo reference: within 3 of stb_image.
    | JpegRef
    /// JPEG, damaged files: identical to libjpeg-turbo; stb_image (whose recovery differs) is
    /// only reported.
    | JpegLjt
    /// HEIC against libheif (refheic): decoded with the HEIF transformations applied, every channel identical to
    /// libheif's 8-bit RGBA (the colour conversion reproduces libheif's float32 and fixed-point arithmetic), or a
    /// failure where libheif fails too.
    | HeicRef
    /// Only robustness: no InternalError; the outcome is reported.
    | NoCrash
    | Skip

type Outcome = Pass | Fail | Info

type FileResult = { Rel: string; Outcome: Outcome; Detail: string }

let private imageExtensions = set [ ".png"; ".jpg"; ".jpeg"; ".gif"; ".bmp"; ".ico"; ".cur"; ".webp"; ".apng"; ".dib"; ".heic"; ".heif"; ".hif" ]

let defaultRule (rel: string) : Rule =
    let r = rel.Replace('\\', '/')
    let name = Path.GetFileName r
    let ext = Path.GetExtension(r).ToLowerInvariant()
    if r.StartsWith "png/pngsuite/" then (if name.StartsWith "x" then MustFail else Exact)
    elif r.StartsWith "gif/suite/" then GifSuite
    elif r.StartsWith "bmp/bmpsuite/ref/" then Skip
    elif r.StartsWith "bmp/bmpsuite/g/" then Exact
    elif r.StartsWith "bmp/bmpsuite/" then NoCrash
    elif r.EndsWith ".expected.png" then Skip
    elif r.StartsWith "ico/" then
        let expected = Path.ChangeExtension(r, null) + ".expected.png"
        AltRef expected
    elif ext = ".heic" || ext = ".heif" || ext = ".hif" then HeicRef
    elif ext = ".jpg" || ext = ".jpeg" then JpegRef
    elif ext = ".ico" || ext = ".cur" then NoCrash
    else Exact

let private parseRule (s: string) =
    match s.Trim() with
    | "exact" -> Exact
    | "fail" -> MustFail
    | "nocrash" -> NoCrash
    | "jpeg" -> JpegRef
    | "ljt" -> JpegLjt
    | "skip" -> Skip
    | "heic" -> HeicRef
    | "gifsuite" -> GifSuite
    | t when t.StartsWith "tol:" -> Tolerance(int (t.Substring 4))
    | t when t.StartsWith "ref:" -> AltRef(t.Substring 4)
    | t when t.StartsWith "reftol:" ->
        // reftol:N:<path>
        let rest = t.Substring 7
        let i = rest.IndexOf ':'
        AltRefTol(int (rest.Substring(0, i)), rest.Substring(i + 1))
    | t -> failwithf "unknown rule %s" t

/// tests/conformance-overrides.tsv: rel<TAB>rule<TAB>explanation
let loadOverrides (path: string) : Map<string, Rule * string> =
    if not (File.Exists path) then Map.empty
    else
        File.ReadAllLines path
        |> Array.filter (fun l -> l.Trim() <> "" && not (l.StartsWith "#"))
        |> Array.map (fun l ->
            let parts = l.Split('\t')
            parts.[0].Trim(), (parseRule parts.[1], (if parts.Length > 2 then parts.[2] else "")))
        |> Map.ofArray

let premul (p: uint32) = PixelBuffer.premultiplyPixel p

/// Max channel difference, pixels differing, and pixels differing by more than 1.
let diff (a: uint32[]) (b: uint32[]) =
    let mutable maxd = 0
    let mutable n = 0
    let mutable n1 = 0
    for i in 0 .. a.Length - 1 do
        let x = premul a.[i]
        let y = premul b.[i]
        if x <> y then
            n <- n + 1
            let mutable m = 0
            for s in [ 0; 8; 16; 24 ] do
                let d = abs (int ((x >>> s) &&& 0xFFu) - int ((y >>> s) &&& 0xFFu))
                if d > m then m <- d
            if m > 1 then n1 <- n1 + 1
            if m > maxd then maxd <- m
    maxd, n, n1

let options = { DecodeOptions.Default with Animate = true; ApplyOrientation = false; Premultiply = false }

let private decodeFile (path: string) = ImageDecoder.Decode(File.ReadAllBytes path, options)

/// HEIC: irot and imir are display transformations, libheif's output has them applied.
let private decodeOriented (path: string) =
    ImageDecoder.Decode(File.ReadAllBytes path, { options with ApplyOrientation = true })

let private compareFrames (tol: int) (img: DecodedImage) (refImg: Rimg.RefImage) (checkFrames: bool) : Outcome * string =
    let f0 = img.Frames.[0].Bitmap
    if f0.Width <> refImg.Width || f0.Height <> refImg.Height then
        Fail, sprintf "size %dx%d, reference %dx%d" f0.Width f0.Height refImg.Width refImg.Height
    else
    let refFrames = refImg.Frames |> List.toArray
    let n = if checkFrames then max img.Frames.Length refFrames.Length else 1
    if checkFrames && img.Frames.Length <> refFrames.Length then
        Fail, sprintf "%d frames, reference %d" img.Frames.Length refFrames.Length
    else
    let mutable worst = 0
    let mutable diffPx = 0
    let mutable diff1 = 0
    let mutable badFrame = -1
    for k in 0 .. n - 1 do
        let m, c, c1 = diff img.Frames.[k].Bitmap.Pixels (snd refFrames.[k])
        if m > tol && badFrame < 0 then badFrame <- k
        worst <- max worst m
        diffPx <- diffPx + c
        diff1 <- diff1 + c1
    let detail = sprintf "%dx%d frames=%d maxdiff=%d differing=%d over1=%d%s" f0.Width f0.Height n worst diffPx diff1 (if img.IsPartial then " partial" else "")
    if worst > tol then Fail, detail + sprintf " (first bad frame %d)" badFrame else Pass, detail

/// GIF test suite expectations from <name>.conf.
let private gifSuite (corpus: string) (cache: string) (rel: string) (img: Result<DecodedImage, DecodeError>) : Outcome * string =
    let conf = Path.Combine(corpus, Path.ChangeExtension(rel, ".conf"))
    if not (File.Exists conf) then Info, "no .conf"
    else
    let sections = Collections.Generic.Dictionary<string, Collections.Generic.Dictionary<string, string>>()
    let mutable cur = ""
    for line in File.ReadAllLines conf do
        let l = line.Trim()
        if l.StartsWith "[" then
            cur <- l.Trim('[', ']')
            sections.[cur] <- Collections.Generic.Dictionary()
        elif l.Contains "=" && cur <> "" then
            let i = l.IndexOf '='
            sections.[cur].[l.Substring(0, i).Trim()] <- l.Substring(i + 1).Trim()
    let cfg = sections.["config"]
    let get (d: Collections.Generic.Dictionary<string, string>) k = match d.TryGetValue k with | true, v -> Some v | _ -> None
    let frames = (get cfg "frames" |> Option.defaultValue "").Split(',', StringSplitOptions.RemoveEmptyEntries)
    match img with
    | Error e ->
        if frames.Length = 0 then Pass, sprintf "no frames expected; %A" e
        else Fail, sprintf "decode failed: %A" e
    | Ok img ->
    if frames.Length = 0 then Info, sprintf "decoded %d frames, suite expects none" img.Frames.Length
    else
    let w = int cfg.["width"]
    let h = int cfg.["height"]
    let dir = Path.GetDirectoryName rel
    let problems = ResizeArray<string>()
    if img.Frames.Length <> frames.Length then problems.Add(sprintf "%d frames, expected %d" img.Frames.Length frames.Length)
    for k in 0 .. min frames.Length img.Frames.Length - 1 do
        let sec = sections.[frames.[k]]
        let expected =
            match get sec "pixels", get sec "image" with
            | Some px, _ ->
                let b = File.ReadAllBytes(Path.Combine(corpus, dir, px))
                Some (Rimg.ofRgba b 0 (b.Length / 4))
            | None, Some png ->
                let rp = Rimg.refPath cache (Path.Combine(dir, png))
                if File.Exists rp then Some (snd (Rimg.read rp).Frames.Head) else None
            | _ -> None
        let bm = img.Frames.[k].Bitmap
        if bm.Width <> w || bm.Height <> h then problems.Add(sprintf "frame %d is %dx%d, expected %dx%d" k bm.Width bm.Height w h)
        else
            match expected with
            | Some e when e.Length = bm.Pixels.Length ->
                let m, c, _ = diff bm.Pixels e
                if m > 0 then problems.Add(sprintf "frame %d: %d pixels differ (max %d)" k c m)
            | _ -> problems.Add(sprintf "frame %d: no expected pixels" k)
        match get sec "delay" with
        | Some d when frames.Length > 1 && int d * 10 <> img.Frames.[k].DelayMs ->
            problems.Add(sprintf "frame %d delay %d ms, expected %d" k img.Frames.[k].DelayMs (int d * 10))
        | _ -> ()
    if problems.Count = 0 then Pass, sprintf "%dx%d frames=%d" w h frames.Length
    else Fail, String.Join("; ", problems)

let checkFile (corpus: string) (cache: string) (overrides: Map<string, Rule * string>) (rel: string) : FileResult =
    let rule, note =
        match overrides.TryFind rel with
        | Some (r, why) -> r, why
        | None -> defaultRule rel, ""
    let path = Path.Combine(corpus, rel)
    let result outcome detail =
        { Rel = rel; Outcome = outcome; Detail = (if note <> "" then detail + "  [" + note + "]" else detail) }
    if rule = Skip then { Rel = rel; Outcome = Info; Detail = "skip" }
    else
    let sw = Diagnostics.Stopwatch.StartNew()
    let decoded = if rule = HeicRef then decodeOriented path else decodeFile path
    let ms = sw.Elapsed.TotalMilliseconds
    match decoded with
    | Error (InternalError msg) -> result Fail ("INTERNAL ERROR: " + msg)
    | _ ->
    match rule with
    | Skip -> result Info "skip"
    | NoCrash ->
        match decoded with
        | Ok img -> result Info (sprintf "decoded %dx%d frames=%d%s" img.Frames.[0].Bitmap.Width img.Frames.[0].Bitmap.Height img.Frames.Length (if img.IsPartial then " partial" else ""))
        | Error e -> result Info (sprintf "error %A" e)
    | MustFail ->
        match decoded with
        | Ok _ -> result Fail "decoded a file that must fail"
        | Error e -> result Pass (sprintf "%A" e)
    | HeicRef ->
        let rp = Rimg.refPath cache rel
        let ep = Rimg.errPath cache rel
        match decoded with
        | Error e when File.Exists ep -> result Pass (sprintf "both fail: %A / reference: %s" e ((File.ReadAllText ep).Trim()))
        | Error e when File.Exists rp -> result Fail (sprintf "decode failed (%A); libheif decodes it" e)
        | Error e -> result Fail (sprintf "%A; no reference output (run tools/conformance.sh; HEIC needs tools/ref/build-heic.sh)" e)
        | Ok img ->
            if File.Exists rp then
                let o, d = compareFrames 0 img (Rimg.read rp) false
                result o (d + sprintf " %.1fms" ms)
            else result Info (sprintf "decoded %dx%d where libheif fails" img.Frames.[0].Bitmap.Width img.Frames.[0].Bitmap.Height)
    | GifSuite -> let o, d = gifSuite corpus cache rel decoded in result o d
    | JpegRef | JpegLjt ->
        let ljtCache = Path.Combine(Path.GetDirectoryName(cache: string), "refout-ljt")
        let lp, le = Rimg.refPath ljtCache rel, Rimg.errPath ljtCache rel
        let sp = Rimg.refPath cache rel
        match decoded with
        | Error (UnsupportedFeature _ as e) when File.Exists(Rimg.errPath cache rel) ->
            result Pass (sprintf "unsupported, as stb_image: %A" e)
        | Error e ->
            if File.Exists lp then result Fail (sprintf "decode failed (%A); libjpeg-turbo decodes it" e)
            elif File.Exists sp then result Fail (sprintf "decode failed (%A); stb_image decodes it" e)
            elif File.Exists le || File.Exists(Rimg.errPath cache rel) then result Pass (sprintf "all fail: %A" e)
            else result Fail "no reference output (run tools/conformance.sh)"
        | Ok img ->
            let stb =
                if File.Exists sp then Some (compareFrames 3 img (Rimg.read sp) true) else None
            let stbText =
                match stb with
                | Some (o, d) -> sprintf "stb %s" (d.Replace("frames=1 ", "")) + (if o = Fail then " (over 3)" else "")
                | None -> "stb fails"
            let stbOk = rule = JpegLjt || (match stb with Some (Fail, _) -> false | _ -> true)
            if File.Exists lp then
                let o, d = compareFrames 0 img (Rimg.read lp) true
                let ok = o = Pass && stbOk
                result (if ok then Pass else Fail) (sprintf "ljt %s; %s %.1fms" (if o = Pass then "exact" else d) stbText ms)
            else
                let why = if File.Exists le then "libjpeg-turbo fails" else "no libjpeg-turbo reference"
                match stb with
                | Some (o, _) -> result o (sprintf "%s; %s %.1fms" why stbText ms)
                | None -> result Info (sprintf "decoded %dx%d where the references fail (%s)" img.Frames.[0].Bitmap.Width img.Frames.[0].Bitmap.Height why)
    | Exact | Tolerance _ | AltRef _ | AltRefTol _ ->
        let tol = match rule with Tolerance t | AltRefTol(t, _) -> t | _ -> 0
        let refRel = match rule with AltRef r | AltRefTol(_, r) -> r | _ -> rel
        let rp = Rimg.refPath cache refRel
        let ep = Rimg.errPath cache refRel
        // <name>.frames.rimg next to the file: every expected frame, delay and the loop
        // count (generated with the file; used where stb_image shows only part of it).
        let framesFile = Path.Combine(corpus, Path.ChangeExtension(rel, ".frames.rimg"))
        if (match rule with AltRef _ | AltRefTol _ -> false | _ -> true) && File.Exists framesFile then
            match decoded with
            | Error e -> result Fail (sprintf "decode failed (%A); expected frames in %s" e (Path.GetFileName framesFile))
            | Ok img ->
                let expected = Rimg.read framesFile
                let o, d = compareFrames tol img expected true
                let delays = img.Frames |> Array.map (fun f -> f.DelayMs) |> List.ofArray
                let refDelays = expected.Frames |> List.map fst
                if o = Pass && delays <> refDelays then result Fail (sprintf "%s delays %A, expected %A" d delays refDelays)
                elif o = Pass && img.LoopCount <> expected.Loop then result Fail (sprintf "%s loop %d, expected %d" d img.LoopCount expected.Loop)
                else result o (d + " (frames file)" + sprintf " %.1fms" ms)
        elif File.Exists rp then
            match decoded with
            | Error e -> result Fail (sprintf "decode failed (%A); the reference decodes it" e)
            | Ok img ->
                // stb_image returns only the default image of an APNG: compare frame 0.
                let allFrames = (match rule with AltRef _ | AltRefTol _ -> false | _ -> true) && not (rel.EndsWith ".png" || rel.EndsWith ".apng")
                let o, d = compareFrames tol img (Rimg.read rp) allFrames
                result o (d + sprintf " %.1fms" ms)
        elif File.Exists ep then
            let why = File.ReadAllText(ep).Trim()
            match decoded with
            | Error e -> result Pass (sprintf "both fail: %A / reference: %s" e why)
            | Ok img -> result Info (sprintf "decoded %dx%d frames=%d where the reference fails (%s)" img.Frames.[0].Bitmap.Width img.Frames.[0].Bitmap.Height img.Frames.Length why)
        else result Fail (sprintf "no reference output for %s (run tools/conformance.sh)" refRel)

let run (repo: string) (filter: string option) (verbose: bool) : int =
    let corpus = Path.Combine(repo, "tests", "corpus")
    let cache = Path.Combine(repo, "tests", ".cache", "refout")
    let overrides = loadOverrides (Path.Combine(repo, "tests", "conformance-overrides.tsv"))
    let files =
        Directory.EnumerateFiles(corpus, "*", SearchOption.AllDirectories)
        |> Seq.filter (fun p -> imageExtensions.Contains(Path.GetExtension(p).ToLowerInvariant()))
        |> Seq.map (fun p -> Path.GetRelativePath(corpus, p).Replace('\\', '/'))
        |> Seq.filter (fun r -> match filter with Some f -> r.Contains f | None -> true)
        |> Seq.sort
        |> Seq.toArray
    let results = files |> Array.map (checkFile corpus cache overrides)
    for r in results do
        if verbose || r.Outcome <> Info || r.Detail <> "skip" then
            let tag = match r.Outcome with Pass -> "PASS" | Fail -> "FAIL" | Info -> "INFO"
            if r.Detail <> "skip" then printfn "%s  %s  %s" tag r.Rel r.Detail
    printfn ""
    printfn "%-28s %6s %6s %6s" "directory" "pass" "fail" "info"
    let groups =
        results
        |> Array.filter (fun r -> r.Detail <> "skip")
        |> Array.groupBy (fun r -> let parts = r.Rel.Split('/') in if parts.Length > 2 then parts.[0] + "/" + parts.[1] else parts.[0])
    for (g, rs) in groups do
        let c o = rs |> Array.filter (fun r -> r.Outcome = o) |> Array.length
        printfn "%-28s %6d %6d %6d" g (c Pass) (c Fail) (c Info)
    let fails = results |> Array.filter (fun r -> r.Outcome = Fail) |> Array.length
    let passes = results |> Array.filter (fun r -> r.Outcome = Pass) |> Array.length
    let infos = results |> Array.filter (fun r -> r.Outcome = Info && r.Detail <> "skip") |> Array.length
    printfn "conformance: total=%d pass=%d fail=%d info=%d simd=%b" (passes + fails + infos) passes fails infos (Simd.enabled ())
    if fails = 0 then 0 else 1
