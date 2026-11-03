/// PNG and APNG decoder.
///
/// All colour types and bit depths; 16-bit samples keep the high byte (as stb_image and
/// libpng's strip_16). Adam7 interlace. tRNS (key colour for grey / RGB, alpha for palette
/// entries). gAMA, iCCP, sRGB, cHRM and sBIT are ignored, as stb_image ignores them (and
/// as browsers do for the common sRGB case), so colour is the stored values.
///
/// CRCs are checked for the header and control chunks (IHDR, PLTE, IEND and the APNG
/// chunks acTL, fcTL): a mismatch fails the decode. Image data (IDAT, fdAT) CRCs are not
/// checked, as in Chromium and stb_image: the zlib stream guards those bytes, and real
/// pages carry PNGs whose IDAT CRC was mangled in transit. Ancillary chunks are not
/// checked. The zlib Adler-32 is not checked.
///
/// A truncated or corrupt image stream gives the rows decoded so far (interlaced: the
/// pixels of the passes decoded so far) with Partial = true; the rest is transparent.
///
/// APNG: acTL / fcTL / fdAT with every dispose and blend operation. The default image
/// (IDAT) is frame 0 only when an fcTL precedes it; otherwise it is not part of the
/// animation and the animation's frames are returned (with Animate = false: the first
/// one). Sequence numbers must run 0, 1, 2, ...: the animation stops at a gap.
module Rbt.Image.Formats.Png

open Rbt.Image
open Rbt.Image.Codecs

/// CRC-32 (ISO 3309 / ITU-T V.42, as PNG uses), table-driven, four bytes per step.
module Crc32 =
    let private tables =
        let t = Array.zeroCreate<uint32> 1024
        for n in 0 .. 255 do
            let mutable c = uint32 n
            for _ in 0 .. 7 do
                c <- if c &&& 1u <> 0u then 0xEDB88320u ^^^ (c >>> 1) else c >>> 1
            t.[n] <- c
        for k in 1 .. 3 do
            for n in 0 .. 255 do
                let prev = t.[(k - 1) * 256 + n]
                t.[k * 256 + n] <- (prev >>> 8) ^^^ t.[int (prev &&& 0xFFu)]
        t

    /// Continue a CRC over data[offset .. offset + length).
    let update (crc: uint32) (data: byte[]) (offset: int) (length: int) : uint32 =
        let t = tables
        let mutable c = ~~~crc
        let mutable i = offset
        let fin = offset + length
        while i + 4 <= fin do
            c <- c ^^^ (uint32 data.[i] ||| (uint32 data.[i + 1] <<< 8) ||| (uint32 data.[i + 2] <<< 16) ||| (uint32 data.[i + 3] <<< 24))
            c <- t.[768 + int (c &&& 0xFFu)] ^^^ t.[512 + int ((c >>> 8) &&& 0xFFu)]
                 ^^^ t.[256 + int ((c >>> 16) &&& 0xFFu)] ^^^ t.[int (c >>> 24)]
            i <- i + 4
        while i < fin do
            c <- t.[int ((c ^^^ uint32 data.[i]) &&& 0xFFu)] ^^^ (c >>> 8)
            i <- i + 1
        ~~~c

    let compute (data: byte[]) (offset: int) (length: int) : uint32 = update 0u data offset length

let inline private tag (s: string) =
    (uint32 s.[0] <<< 24) ||| (uint32 s.[1] <<< 16) ||| (uint32 s.[2] <<< 8) ||| uint32 s.[3]

let private tIHDR = tag "IHDR"
let private tPLTE = tag "PLTE"
let private tIDAT = tag "IDAT"
let private tIEND = tag "IEND"
let private tTRNS = tag "tRNS"
let private tACTL = tag "acTL"
let private tFCTL = tag "fcTL"
let private tFDAT = tag "fdAT"

let private signature = [| 137uy; 80uy; 78uy; 71uy; 13uy; 10uy; 26uy; 10uy |]

let private checkSignature (data: byte[]) =
    if data.Length < 8 then truncated ()
    for i in 0 .. 7 do
        if data.[i] <> signature.[i] then invalid "png: bad signature"

type private Header =
    { Width: int
      Height: int
      Depth: int
      Color: int
      Interlace: bool
      /// Samples per pixel as stored.
      Channels: int }

let private parseHeader (data: byte[]) (pos: int) : Header =
    let w = Bytes.u32be data pos
    let h = Bytes.u32be data (pos + 4)
    let depth = Bytes.u8 data (pos + 8)
    let color = Bytes.u8 data (pos + 9)
    let comp = Bytes.u8 data (pos + 10)
    let filter = Bytes.u8 data (pos + 11)
    let interlace = Bytes.u8 data (pos + 12)
    if w = 0u || h = 0u then invalid "png: zero-size image"
    if w > 0x7FFFFFFFu || h > 0x7FFFFFFFu then invalid "png: dimensions out of range"
    let channels =
        match color with
        | 0 -> 1
        | 2 -> 3
        | 3 -> 1
        | 4 -> 2
        | 6 -> 4
        | _ -> invalid (sprintf "png: bad colour type %d" color)
    let depthOk =
        match color with
        | 0 -> depth = 1 || depth = 2 || depth = 4 || depth = 8 || depth = 16
        | 3 -> depth = 1 || depth = 2 || depth = 4 || depth = 8
        | _ -> depth = 8 || depth = 16
    if not depthOk then invalid (sprintf "png: bad bit depth %d for colour type %d" depth color)
    if comp <> 0 then invalid "png: bad compression method"
    if filter <> 0 then invalid "png: bad filter method"
    if interlace > 1 then invalid "png: bad interlace method"
    { Width = int w; Height = int h; Depth = depth; Color = color; Interlace = (interlace = 1); Channels = channels }

/// One frame's control data (fcTL), or the whole image for a still PNG.
type private FrameControl =
    { W: int
      H: int
      X: int
      Y: int
      DelayNum: int
      DelayDen: int
      Dispose: int
      Blend: int }

type private FrameData =
    { Control: FrameControl
      /// (offset, length) pieces of the zlib stream.
      Pieces: ResizeArray<int * int>
      IsDefault: bool }

/// Everything the chunk walk found.
type private Parsed =
    { Header: Header
      Palette: uint32[]
      /// tRNS key: grey (or R, G, B) raw values; -1 when none.
      Key: int[]
      HasTrns: bool
      Idat: ResizeArray<int * int>
      /// acTL (num_frames, num_plays) seen before IDAT.
      Actl: (int * int) option
      Frames: ResizeArray<FrameData>
      /// The animation broke (sequence gap, bad fcTL): Frames holds the frames before.
      AnimationBroken: bool
      /// The file ended before IEND.
      TruncatedFile: bool }

let private parseFctl (data: byte[]) (p: int) =
    let rd o = Bytes.u32be data (p + o)
    let w = rd 4
    let h = rd 8
    let x = rd 12
    let y = rd 16
    if w > 0x7FFFFFFFu || h > 0x7FFFFFFFu || x > 0x7FFFFFFFu || y > 0x7FFFFFFFu then None
    else
        Some
            { W = int w; H = int h; X = int x; Y = int y
              DelayNum = Bytes.u16be data (p + 20)
              DelayDen = Bytes.u16be data (p + 22)
              Dispose = Bytes.u8 data (p + 24)
              Blend = Bytes.u8 data (p + 25) }

/// Walk the chunks. `full` = false stops at the first IDAT (probe).
let private parse (data: byte[]) (full: bool) : Parsed =
    checkSignature data
    let n = data.Length
    let mutable header = None
    let mutable palette = [||]
    let mutable key = [||]
    let mutable hasTrns = false
    let mutable trnsAlpha = [||]
    let idat = ResizeArray<int * int>()
    let mutable actl = None
    let frames = ResizeArray<FrameData>()
    let mutable broken = false
    let mutable expectSeq = 0
    let mutable truncatedFile = false
    let mutable pos = 8
    let mutable stop = false
    let mutable first = true
    let mutable seenIdat = false
    let hdr () = match header with Some h -> h | None -> invalid "png: first chunk is not IHDR"
    while not stop do
        if pos + 8 > n then
            truncatedFile <- true
            stop <- true
        else
        let len = Bytes.u32be data pos
        if len > 0x7FFFFFFFu then invalid "png: bad chunk length"
        let len = int len
        let typ = Bytes.u32be data (pos + 4)
        let start = pos + 8
        let avail = min len (n - start)
        let complete = n - start >= len && n - start - len >= 4
        let critical = typ &&& 0x20000000u = 0u
        pos <- start + len + 4
        if complete && typ <> tIDAT && (critical || typ = tACTL || typ = tFCTL) then
            let crc = Crc32.compute data (start - 4) (len + 4)
            if crc <> Bytes.u32be data (start + len) then
                let name = sprintf "%c%c%c%c" (char (typ >>> 24)) (char ((typ >>> 16) &&& 0xFFu)) (char ((typ >>> 8) &&& 0xFFu)) (char (typ &&& 0xFFu))
                invalid (sprintf "png: CRC error in %s" name)
        if first then
            if typ <> tIHDR then invalid "png: first chunk is not IHDR"
            if not complete then truncated ()
            if len <> 13 then invalid "png: bad IHDR length"
            header <- Some (parseHeader data start)
            first <- false
        elif not complete && typ <> tIDAT && typ <> tFDAT then
            truncatedFile <- true
            stop <- true
        else
        let h = hdr ()
        if typ = tIDAT then
            if h.Color = 3 && palette.Length = 0 then invalid "png: missing PLTE"
            if not full then stop <- true
            else
            if not seenIdat && frames.Count = 1 && not broken then
                // fcTL before IDAT: the default image is frame 0.
                let f = frames.[0]
                frames.[0] <- { f with IsDefault = true }
            seenIdat <- true
            if avail > 0 then idat.Add((start, avail))
        elif typ = tPLTE then
            if len % 3 <> 0 || len > 768 then invalid "png: bad PLTE length"
            let count = len / 3
            palette <- Array.init count (fun i -> Argb.opaque (int data.[start + 3 * i]) (int data.[start + 3 * i + 1]) (int data.[start + 3 * i + 2]))
            if trnsAlpha.Length > 0 then
                for i in 0 .. min count trnsAlpha.Length - 1 do
                    palette.[i] <- (palette.[i] &&& 0xFFFFFFu) ||| (uint32 trnsAlpha.[i] <<< 24)
        elif typ = tTRNS then
            // Lenient as libpng: a misplaced or malformed tRNS is ignored.
            if not seenIdat then
                match h.Color with
                | 3 ->
                    trnsAlpha <- Array.sub data start len
                    hasTrns <- true
                    for i in 0 .. min palette.Length len - 1 do
                        palette.[i] <- (palette.[i] &&& 0xFFFFFFu) ||| (uint32 data.[start + i] <<< 24)
                | 0 when len = 2 ->
                    key <- [| Bytes.u16be data start |]
                    hasTrns <- true
                | 2 when len = 6 ->
                    key <- [| Bytes.u16be data start; Bytes.u16be data (start + 2); Bytes.u16be data (start + 4) |]
                    hasTrns <- true
                | _ -> ()
        elif typ = tACTL then
            if not seenIdat && actl.IsNone && len = 8 then
                let nf = Bytes.u32be data start
                let np = Bytes.u32be data (start + 4)
                if nf > 0u && nf <= 0x7FFFFFFFu && np <= 0x7FFFFFFFu then actl <- Some (int nf, int np)
        elif typ = tFCTL then
            if actl.IsSome && not broken then
                let seq = if len >= 4 then Bytes.u32be data start else 0xFFFFFFFFu
                let fc = if len = 26 then parseFctl data start else None
                match fc with
                | Some fc when seq = uint32 expectSeq ->
                    expectSeq <- expectSeq + 1
                    frames.Add { Control = fc; Pieces = ResizeArray(); IsDefault = false }
                | _ -> broken <- true
        elif typ = tFDAT then
            if actl.IsSome && not broken && frames.Count > 0 && not frames.[frames.Count - 1].IsDefault then
                if avail < 4 then broken <- true
                else
                    let seq = Bytes.u32be data start
                    if seq <> uint32 expectSeq then broken <- true
                    else
                        expectSeq <- expectSeq + 1
                        if avail > 4 then frames.[frames.Count - 1].Pieces.Add((start + 4, avail - 4))
            if not complete then
                truncatedFile <- true
                stop <- true
        elif typ = tIEND then stop <- true
        elif critical then unsupported "png: unknown critical chunk"
        if not complete && typ = tIDAT then
            truncatedFile <- true
            stop <- true
    let h = hdr ()
    { Header = h
      Palette = palette
      Key = key
      HasTrns = hasTrns
      Idat = idat
      Actl = actl
      Frames = frames
      AnimationBroken = broken
      TruncatedFile = truncatedFile }

// ---- pixel conversion -------------------------------------------------------------------

/// Convert one unfiltered row of `count` pixels at raw[o..] to dst[d], dst[d + step], ...
let private convertRow (p: Parsed) (lut: uint32[]) (raw: byte[]) (o: int) (count: int) (dst: uint32[]) (d: int) (step: int) =
    let h = p.Header
    let keyed = p.Key.Length > 0
    match h.Color, h.Depth with
    | 6, 8 ->
        for i in 0 .. count - 1 do
            let s = o + 4 * i
            dst.[d + i * step] <- (uint32 raw.[s + 3] <<< 24) ||| (uint32 raw.[s] <<< 16) ||| (uint32 raw.[s + 1] <<< 8) ||| uint32 raw.[s + 2]
    | 2, 8 ->
        if keyed then
            let kr = (p.Key.[0] &&& 255)
            let kg = (p.Key.[1] &&& 255)
            let kb = (p.Key.[2] &&& 255)
            for i in 0 .. count - 1 do
                let s = o + 3 * i
                let r = int raw.[s]
                let g = int raw.[s + 1]
                let b = int raw.[s + 2]
                dst.[d + i * step] <- if r = kr && g = kg && b = kb then Argb.pack r g b 0 else Argb.opaque r g b
        else
            for i in 0 .. count - 1 do
                let s = o + 3 * i
                dst.[d + i * step] <- 0xFF000000u ||| (uint32 raw.[s] <<< 16) ||| (uint32 raw.[s + 1] <<< 8) ||| uint32 raw.[s + 2]
    | 3, 8 ->
        for i in 0 .. count - 1 do
            dst.[d + i * step] <- lut.[int raw.[o + i]]
    | 0, 8 ->
        // lut holds the grey levels (with the key's alpha).
        for i in 0 .. count - 1 do
            dst.[d + i * step] <- lut.[int raw.[o + i]]
    | 4, 8 ->
        for i in 0 .. count - 1 do
            let s = o + 2 * i
            let y = int raw.[s]
            dst.[d + i * step] <- Argb.pack y y y (int raw.[s + 1])
    | (0 | 3), depth when depth < 8 ->
        // 1, 2, 4 bits: the lut maps the raw sample.
        let perByte = 8 / depth
        let mask = (1 <<< depth) - 1
        for i in 0 .. count - 1 do
            let b = int raw.[o + i / perByte]
            let shift = 8 - depth * (i % perByte + 1)
            dst.[d + i * step] <- lut.[(b >>> shift) &&& mask]
    | 6, _ ->
        for i in 0 .. count - 1 do
            let s = o + 8 * i
            dst.[d + i * step] <- Argb.pack (int raw.[s]) (int raw.[s + 2]) (int raw.[s + 4]) (int raw.[s + 6])
    | 4, _ ->
        for i in 0 .. count - 1 do
            let s = o + 4 * i
            let y = int raw.[s]
            dst.[d + i * step] <- Argb.pack y y y (int raw.[s + 2])
    | 2, _ ->
        for i in 0 .. count - 1 do
            let s = o + 6 * i
            let r = (int raw.[s] <<< 8) ||| int raw.[s + 1]
            let g = (int raw.[s + 2] <<< 8) ||| int raw.[s + 3]
            let b = (int raw.[s + 4] <<< 8) ||| int raw.[s + 5]
            let a = if keyed && r = p.Key.[0] && g = p.Key.[1] && b = p.Key.[2] then 0 else 255
            dst.[d + i * step] <- Argb.pack (r >>> 8) (g >>> 8) (b >>> 8) a
    | _ ->
        // grey 16
        for i in 0 .. count - 1 do
            let s = o + 2 * i
            let y = (int raw.[s] <<< 8) ||| int raw.[s + 1]
            let a = if keyed && y = p.Key.[0] then 0 else 255
            let y8 = y >>> 8
            dst.[d + i * step] <- Argb.pack y8 y8 y8 a

/// Lookup table for palette and grey images of depth <= 8.
let private makeLut (p: Parsed) : uint32[] =
    let h = p.Header
    if h.Depth > 8 then [||]
    elif h.Color = 3 then
        // Indices outside the palette are opaque black (libpng's padding).
        Array.init 256 (fun i -> if i < p.Palette.Length then p.Palette.[i] else 0xFF000000u)
    elif h.Color = 0 then
        let levels = 1 <<< h.Depth
        // stb_image: the key, masked to 8 bits, scaled like the samples, compared with them.
        let key = if p.Key.Length > 0 then ((p.Key.[0] &&& 255) * Unpack.scaleTo8 h.Depth 1) &&& 255 else -1
        Array.init levels (fun v ->
            let y = Unpack.scaleTo8 h.Depth v
            if y = key then Argb.pack y y y 0 else Argb.opaque y y y)
    else [||]

let private adam7 = [| (0, 0, 8, 8); (4, 0, 8, 8); (0, 4, 4, 8); (2, 0, 4, 4); (0, 2, 2, 4); (1, 0, 2, 2); (0, 1, 1, 2) |]

/// Decode one image (the default image or an APNG frame) of w x h pixels from the zlib
/// stream in `pieces`. Returns the pixels and the number of rows decoded (complete for
/// a full image: h; interlaced: h when complete, else the rows of the passes done).
let private decodeImage (ctx: DecodeContext) (data: byte[]) (p: Parsed) (lut: uint32[]) (pieces: ResizeArray<int * int>) (w: int) (h: int) : uint32[] * bool =
    let hd = p.Header
    let bitsPerPixel = hd.Channels * hd.Depth
    let bpp = max 1 (bitsPerPixel / 8)
    // Layout of the raw (filtered) data: (pass width, pass height, offset) per pass.
    let passes =
        if hd.Interlace then
            adam7 |> Array.map (fun (xs, ys, dx, dy) -> (w - xs + dx - 1) / dx, (h - ys + dy - 1) / dy)
        else [| w, h |]
    let mutable total = 0L
    let offsets = Array.zeroCreate passes.Length
    for k in 0 .. passes.Length - 1 do
        let pw, ph = passes.[k]
        offsets.[k] <- total
        if pw > 0 && ph > 0 then
            total <- total + int64 ph * (int64 (Unpack.rowBytes pw hd.Channels hd.Depth) + 1L)
    if total > 0x7FFFFFC7L then fail (LimitExceeded "png: image data too large")
    let mutable inLen = 0L
    for (_, l) in pieces do
        inLen <- inLen + int64 l
    // Deflate expands at most 1032:1, so a short stream cannot fill a huge image: the raw
    // buffer is no larger than the stream can produce (the rest stays undecoded).
    let cap = min total (inLen * 1032L + 65536L)
    let raw = ctx.AllocBytes cap
    // The zlib stream: one piece in place, several concatenated.
    if inLen > 0x7FFFFFC7L then fail (LimitExceeded "png: too much image data")
    let src, srcOff, srcLen =
        if pieces.Count = 1 then data, fst pieces.[0], snd pieces.[0]
        else
            let buf = ctx.AllocBytes inLen
            let mutable q = 0
            for (o, l) in pieces do
                System.Array.Copy(data, o, buf, q, l)
                q <- q + l
            buf, 0, int inLen
    let res = Inflate.into true src srcOff srcLen raw 0 (int cap)
    if pieces.Count > 1 then ctx.Release inLen
    let got = res.Length
    let px = ctx.AllocPixels(int64 w * int64 h)
    let mutable ok = true
    let mutable allRows = true
    let mutable rowsDone = 0
    for k in 0 .. passes.Length - 1 do
        let pw, ph = passes.[k]
        if pw > 0 && ph > 0 && ok then
            let xs, ys, dx, dy = if hd.Interlace then adam7.[k] else (0, 0, 1, 1)
            let rb = Unpack.rowBytes pw hd.Channels hd.Depth
            let stride = rb + 1
            let baseOff = int offsets.[k]
            let mutable y = 0
            while y < ph && ok do
                let r = baseOff + y * stride
                if r + stride > got then
                    ok <- false
                else
                    let filter = int raw.[r]
                    if filter > 4 then ok <- false
                    else
                        Predictors.unfilterRow filter raw (r + 1) raw (if y = 0 then -1 else r + 1 - stride) rb bpp
                        convertRow p lut raw (r + 1) pw px ((ys + y * dy) * w + xs) dx
                        y <- y + 1
            rowsDone <- rowsDone + y
            if y < ph then allRows <- false
    if not ok then allRows <- false
    // Partial when rows are missing; nothing at all decoded is a failure.
    if rowsDone = 0 then
        if p.TruncatedFile || not res.Complete then truncated () else invalid "png: no image data"
    ctx.Release cap
    px, not allRows

let private hasAlphaOf (p: Parsed) = p.Header.Color = 4 || p.Header.Color = 6 || p.HasTrns

let probe (data: byte[]) : ImageInfo =
    let p = parse data false
    let frames = match p.Actl with Some (nf, _) -> nf | None -> 1
    { Format = ImageFormat.Png
      Width = p.Header.Width
      Height = p.Header.Height
      FrameCount = frames
      HasAlpha = hasAlphaOf p || frames > 1
      Orientation = 1 }

let private delayMs (fc: FrameControl) =
    let den = if fc.DelayDen = 0 then 100 else fc.DelayDen
    int ((int64 fc.DelayNum * 1000L + int64 (den / 2)) / int64 den)

/// Is the fcTL a valid frame of a w x h canvas?
let private validFrame (w: int) (h: int) (f: FrameData) =
    let c = f.Control
    c.W > 0 && c.H > 0 && c.X <= w - c.W && c.Y <= h - c.H && c.Dispose <= 2 && c.Blend <= 1
    && (not f.IsDefault || (c.X = 0 && c.Y = 0 && c.W = w && c.H = h))

let decode (data: byte[]) (ctx: DecodeContext) : RawImage =
    let p = parse data true
    let hd = p.Header
    let w, h = hd.Width, hd.Height
    ctx.CheckDimensions(w, h)
    if p.Idat.Count = 0 then
        if p.TruncatedFile then truncated () else invalid "png: no IDAT"
    let lut = makeLut p
    // The animation: valid frames with data, up to num_frames.
    let anim =
        match p.Actl with
        | None -> [||]
        | Some (nf, _) ->
            let fs = ResizeArray<FrameData>()
            let mutable go = true
            for f in p.Frames do
                if go && fs.Count < nf && validFrame w h f then
                    if f.IsDefault || f.Pieces.Count > 0 then fs.Add f else go <- false
                else go <- false
            fs.ToArray()
    let animated = anim.Length > 0 && not (anim.Length = 1 && anim.[0].IsDefault)
    if not animated then
        let px, partial = decodeImage ctx data p lut p.Idat w h
        { Width = w; Height = h
          Frames = [ { Pixels = px; DelayMs = 0 } ]
          LoopCount = 1
          Orientation = 1
          Partial = partial
          HasAlpha = hasAlphaOf p || partial }
    else
        let budget = ctx.FrameBudget
        let canvas = ctx.AllocPixels(int64 w * int64 h)
        let out = ResizeArray<RawFrame>()
        let mutable partial = false
        let mutable k = 0
        while k < anim.Length && out.Count < budget && not partial do
            let f = anim.[k]
            let c = f.Control
            let decoded =
                try Some (decodeImage ctx data p lut (if f.IsDefault then p.Idat else f.Pieces) c.W c.H)
                with DecodeFailure (Truncated | InvalidData _) when out.Count > 0 -> None
            match decoded with
            | None -> partial <- true
            | Some (sub, subPartial) ->
                if subPartial then partial <- true
                let dispose = if k = 0 && c.Dispose = 2 then 1 else c.Dispose
                let saved =
                    if dispose = 2 then
                        let s = ctx.AllocPixels(int64 c.W * int64 c.H)
                        for yy in 0 .. c.H - 1 do
                            System.Array.Copy(canvas, (c.Y + yy) * w + c.X, s, yy * c.W, c.W)
                        s
                    else [||]
                for yy in 0 .. c.H - 1 do
                    let row = (c.Y + yy) * w + c.X
                    let srow = yy * c.W
                    if c.Blend = 0 then System.Array.Copy(sub, srow, canvas, row, c.W)
                    else
                        for xx in 0 .. c.W - 1 do
                            let s = sub.[srow + xx]
                            let d = canvas.[row + xx]
                            canvas.[row + xx] <- if d >>> 24 = 0u then s else PixelBuffer.blendOverStraight s d
                ctx.Release(int64 sub.Length * 4L)
                let frame = ctx.AllocPixels(int64 w * int64 h)
                System.Array.Copy(canvas, frame, canvas.Length)
                out.Add { Pixels = frame; DelayMs = delayMs c }
                match dispose with
                | 1 -> PixelBuffer.fillRect canvas w h c.X c.Y c.W c.H 0u
                | 2 ->
                    for yy in 0 .. c.H - 1 do
                        System.Array.Copy(saved, yy * c.W, canvas, (c.Y + yy) * w + c.X, c.W)
                | _ -> ()
            k <- k + 1
        if out.Count < budget && (p.TruncatedFile || p.AnimationBroken) && out.Count < (match p.Actl with Some (nf, _) -> nf | None -> 0) then
            partial <- partial || p.TruncatedFile
        { Width = w; Height = h
          Frames = List.ofSeq out
          LoopCount = (match p.Actl with Some (_, np) -> np | None -> 0)
          Orientation = 1
          Partial = partial
          HasAlpha = true }
