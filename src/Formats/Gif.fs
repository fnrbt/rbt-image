/// GIF decoder (87a / 89a), with animation composited as browsers do it.
///
/// - The canvas starts transparent; the background colour index is ignored (as browsers).
/// - Disposal: 0 / 1 keep the frame, 2 restores the frame's rectangle to transparent,
///   3 restores the canvas as it was before the frame.
/// - The transparent index of a graphic control extension applies to the next image only.
/// - Frames are clipped to the canvas; an index outside the colour table, or a frame with
///   no colour table at all, draws nothing.
/// - Delays are the stored centiseconds * 10, without the browsers' clamping of small
///   values. LoopCount is the NETSCAPE2.0 / ANIMEXTS1.0 count (0 = forever), 1 without one.
/// - Truncated data: the frames decoded so far, the last one with the pixels that were
///   decoded (Partial = true). Corrupt LZW data ends the frame where it breaks.
module Rbt.Image.Formats.Gif

open Rbt.Image
open Rbt.Image.Codecs

type private Screen =
    { Width: int
      Height: int
      GlobalPalette: uint32[] }

let private readHeader (data: byte[]) : Screen * int =
    if data.Length < 13 then truncated ()
    if not (Bytes.startsWith data 0 "GIF87a" || Bytes.startsWith data 0 "GIF89a") then invalid "gif: bad signature"
    let w = Bytes.u16le data 6
    let h = Bytes.u16le data 8
    let flags = int data.[10]
    let mutable pos = 13
    let pal =
        if flags &&& 0x80 <> 0 then
            let n = 2 <<< (flags &&& 7)
            Bytes.ensure data pos (3 * n)
            let p = Array.init n (fun i -> Argb.opaque (int data.[pos + 3 * i]) (int data.[pos + 3 * i + 1]) (int data.[pos + 3 * i + 2]))
            pos <- pos + 3 * n
            p
        else [||]
    { Width = w; Height = h; GlobalPalette = pal }, pos

/// Skip a sequence of data sub-blocks starting at pos. Returns the position after the
/// terminator, or -1 when the data ends first.
let private skipSubBlocks (data: byte[]) (start: int) =
    let n = data.Length
    let mutable pos = start
    let mutable result = -2
    while result = -2 do
        if pos >= n then result <- -1
        else
            let len = int data.[pos]
            pos <- pos + 1 + len
            if len = 0 then result <- pos
            elif pos > n then result <- -1
    result

type private Gce = { Dispose: int; DelayMs: int; Transparent: int }

let private noGce = { Dispose = 0; DelayMs = 0; Transparent = -1 }

/// What a walk of the blocks (without decoding) finds.
type private ScanResult =
    { /// GIF87a: no graphic control extensions, every image is a frame.
      Gif87: bool
      /// Delay of each image, in ms (0 without a graphic control extension).
      Delays: ResizeArray<int>
      /// A NETSCAPE2.0 / ANIMEXTS1.0 loop extension is present.
      HasLoop: bool
      /// Some image may leave transparent pixels.
      Alpha: bool }

/// Walk the blocks without decoding.
let private scan (data: byte[]) (s: Screen) (start: int) : ScanResult =
    let n = data.Length
    let mutable pos = start
    let delays = ResizeArray<int>()
    let mutable hasLoop = false
    let mutable stop = false
    let mutable alpha = false
    let mutable gceTransparent = false
    let mutable delay = 0
    while not stop do
        if pos >= n then stop <- true
        else
        match data.[pos] with
        | 0x2Cuy ->
            delays.Add delay
            if pos + 10 > n then
                alpha <- true
                stop <- true
            else
                let x = Bytes.u16le data (pos + 1)
                let y = Bytes.u16le data (pos + 3)
                let w = Bytes.u16le data (pos + 5)
                let h = Bytes.u16le data (pos + 7)
                let flags = int data.[pos + 9]
                if gceTransparent || x > 0 || y > 0 || x + w < s.Width || y + h < s.Height then alpha <- true
                if flags &&& 0x80 = 0 && s.GlobalPalette.Length = 0 then alpha <- true
                gceTransparent <- false
                delay <- 0
                pos <- pos + 10
                if flags &&& 0x80 <> 0 then pos <- pos + 3 * (2 <<< (flags &&& 7))
                // LZW minimum code size, then the data.
                if pos + 1 > n then
                    alpha <- true
                    stop <- true
                else
                    let e = skipSubBlocks data (pos + 1)
                    if e < 0 then
                        alpha <- true
                        stop <- true
                    else pos <- e
        | 0x21uy ->
            if pos + 2 > n then stop <- true
            else
                let label = data.[pos + 1]
                if label = 0xF9uy && pos + 7 <= n && data.[pos + 2] >= 4uy then
                    if int data.[pos + 3] &&& 1 <> 0 then gceTransparent <- true
                    delay <- Bytes.u16le data (pos + 4) * 10
                elif label = 0xFFuy && pos + 14 <= n && data.[pos + 2] = 11uy
                     && (Bytes.startsWith data (pos + 3) "NETSCAPE2.0" || Bytes.startsWith data (pos + 3) "ANIMEXTS1.0") then
                    hasLoop <- true
                let e = skipSubBlocks data (pos + 2)
                if e < 0 then stop <- true else pos <- e
        | 0x3Buy -> stop <- true
        | _ -> stop <- true
    { Gif87 = Bytes.startsWith data 0 "GIF87a"; Delays = delays; HasLoop = hasLoop; Alpha = alpha }

/// Frame grouping (the GIF test suite's model): an image with a zero delay is shown
/// together with the images after it, up to the next image with a delay (images-combine,
/// animation-multi-image). When no image has a delay but a loop extension asks for an
/// animation, and in a GIF87a file (which cannot have delays), every image is a frame
/// (force-animation).
let private everyImageIsAFrame (r: ScanResult) =
    r.Gif87 || (r.HasLoop && Seq.forall (fun d -> d = 0) r.Delays)

let private frameCount (r: ScanResult) =
    if r.Delays.Count = 0 then 1
    elif everyImageIsAFrame r then r.Delays.Count
    else
        let mutable count = 0
        for d in r.Delays do
            if d > 0 then count <- count + 1
        if r.Delays.[r.Delays.Count - 1] = 0 then count <- count + 1
        count

let probe (data: byte[]) : ImageInfo =
    let s, pos = readHeader data
    if s.Width = 0 || s.Height = 0 then invalid "gif: zero-size canvas"
    let r = scan data s pos
    let frames = frameCount r
    { Format = ImageFormat.Gif
      Width = s.Width
      Height = s.Height
      FrameCount = frames
      HasAlpha = r.Alpha || frames > 1 || r.Delays.Count = 0
      Orientation = 1 }

/// Row order of an interlaced image of h rows: decoded row k is image row rows.[k].
let private interlaceRows (h: int) =
    let rows = Array.zeroCreate h
    let mutable k = 0
    for (start, step) in [ (0, 8); (4, 8); (2, 4); (1, 2) ] do
        let mutable y = start
        while y < h do
            rows.[k] <- y
            k <- k + 1
            y <- y + step
    rows

let decode (data: byte[]) (ctx: DecodeContext) : RawImage =
    let s, start = readHeader data
    let cw, ch = s.Width, s.Height
    if cw = 0 || ch = 0 then invalid "gif: zero-size canvas"
    ctx.CheckDimensions(cw, ch)
    let n = data.Length
    let canvas = ctx.AllocPixels(int64 cw * int64 ch)
    let frames = ResizeArray<RawFrame>()
    let budget = ctx.FrameBudget
    let mutable loop = 1
    let mutable gce = noGce
    let mutable partial = false
    let mutable alpha = false
    let mutable pos = start
    let mutable stop = false
    let eachImage = everyImageIsAFrame (scan data s start)
    // Images drawn since the last frame was emitted.
    let mutable pending = false
    let mutable pendingDelay = 0
    let emit (delay: int) =
        let frame = ctx.AllocPixels(int64 canvas.Length)
        System.Array.Copy(canvas, frame, canvas.Length)
        frames.Add { Pixels = frame; DelayMs = delay }
        pending <- false
    while not stop && frames.Count < budget do
        if pos >= n then
            // No trailer: as browsers, what was decoded stands.
            stop <- true
        else
        match data.[pos] with
        | 0x3Buy -> stop <- true
        | 0x21uy ->
            if pos + 2 > n then stop <- true
            else
                let label = data.[pos + 1]
                if label = 0xF9uy && pos + 3 <= n && data.[pos + 2] >= 4uy && pos + 7 <= n then
                    let flags = int data.[pos + 3]
                    gce <- { Dispose = (flags >>> 2) &&& 7
                             DelayMs = Bytes.u16le data (pos + 4) * 10
                             Transparent = if flags &&& 1 <> 0 then int data.[pos + 6] else -1 }
                elif label = 0xFFuy && pos + 3 <= n && data.[pos + 2] = 11uy && pos + 14 <= n
                     && (Bytes.startsWith data (pos + 3) "NETSCAPE2.0" || Bytes.startsWith data (pos + 3) "ANIMEXTS1.0") then
                    let q = pos + 14
                    if q + 4 <= n && data.[q] >= 3uy && data.[q + 1] = 1uy then loop <- Bytes.u16le data (q + 2)
                let e = skipSubBlocks data (pos + 2)
                if e < 0 then stop <- true else pos <- e
        | 0x2Cuy ->
            pending <- true
            pendingDelay <- gce.DelayMs
            if pos + 10 > n then
                partial <- true
                stop <- true
            else
            let fx = Bytes.u16le data (pos + 1)
            let fy = Bytes.u16le data (pos + 3)
            let fw = Bytes.u16le data (pos + 5)
            let fh = Bytes.u16le data (pos + 7)
            let flags = int data.[pos + 9]
            pos <- pos + 10
            let palette =
                if flags &&& 0x80 <> 0 then
                    let count = 2 <<< (flags &&& 7)
                    if pos + 3 * count > n then
                        partial <- true
                        stop <- true
                        [||]
                    else
                        let p = Array.init count (fun i -> Argb.opaque (int data.[pos + 3 * i]) (int data.[pos + 3 * i + 1]) (int data.[pos + 3 * i + 2]))
                        pos <- pos + 3 * count
                        p
                else s.GlobalPalette
            if stop then ()
            elif pos >= n then
                partial <- true
                stop <- true
            else
            let minCode = int data.[pos]
            pos <- pos + 1
            // Collect the sub-blocks (bounded by the file size).
            let pieces = ResizeArray<int * int>()
            let mutable total = 0
            let mutable fin = false
            let mutable cut = false
            while not fin do
                if pos >= n then
                    fin <- true
                    cut <- true
                else
                    let len = int data.[pos]
                    pos <- pos + 1
                    if len = 0 then fin <- true
                    else
                        let avail = min len (n - pos)
                        if avail > 0 then
                            pieces.Add((pos, avail))
                            total <- total + avail
                        pos <- pos + len
                        if pos > n then
                            fin <- true
                            cut <- true
            if cut then
                partial <- true
                stop <- true
            // Disposal of this frame needs the canvas before it is drawn.
            let saved =
                if gce.Dispose = 3 then
                    let c = ctx.AllocPixels(int64 canvas.Length)
                    System.Array.Copy(canvas, c, canvas.Length)
                    c
                else [||]
            let fullPx = int64 fw * int64 fh
            let mutable decodedCount = 0
            // LZW output is bounded by its codes: n codes give at most n (n + 1) / 2 bytes
            // (each string is at most one longer than the previous one). A huge frame
            // rectangle with little data allocates only what the data can fill.
            let codes = int64 total * 8L / int64 (max 2 (minCode + 1)) + 1L
            let px = min fullPx (codes * (codes + 1L) / 2L)
            if px > 0L then
                if px > ctx.Limits.MaxPixels then fail (LimitExceeded "gif: frame too large")
                let src =
                    if pieces.Count = 1 then data
                    else
                        let b = ctx.AllocBytes(int64 total)
                        let mutable q = 0
                        for (o, l) in pieces do
                            System.Array.Copy(data, o, b, q, l)
                            q <- q + l
                        b
                let srcOff = if pieces.Count = 1 then fst pieces.[0] else 0
                let indices = ctx.AllocBytes px
                let res =
                    if minCode < 1 || minCode > 11 then { Length = 0; Complete = false }
                    else Lzw.into (LzwVariant.Gif minCode) src srcOff total indices 0 (int px)
                decodedCount <- res.Length
                // Draw the decoded rows (k * fw < decodedCount, so no overflow).
                let rows = if flags &&& 0x40 <> 0 then interlaceRows fh else Array.init fh id
                let transparent = gce.Transparent
                let palN = palette.Length
                let x0 = max 0 (-fx)
                let x1 = min fw (cw - fx)
                let rowsDecoded = if decodedCount = 0 then 0 else min fh ((decodedCount - 1) / fw + 1)
                for k in 0 .. rowsDecoded - 1 do
                    let y = fy + rows.[k]
                    let rowStart = k * fw
                    if y < ch then
                        let lim = min x1 (decodedCount - rowStart)
                        let dst = y * cw + fx
                        for x in x0 .. lim - 1 do
                            let ix = int indices.[rowStart + x]
                            if ix <> transparent && ix < palN then canvas.[dst + x] <- palette.[ix]
                if int64 decodedCount < fullPx then alpha <- true
                ctx.Release px
                if pieces.Count > 1 then ctx.Release(int64 total)
            if gce.Transparent >= 0 || fx > 0 || fy > 0 || fx + fw < cw || fy + fh < ch || palette.Length = 0 then alpha <- true
            if eachImage || gce.DelayMs > 0 then emit gce.DelayMs
            // Dispose for the next frame.
            match gce.Dispose with
            | 2 -> PixelBuffer.fillRect canvas cw ch fx fy fw fh 0u
            | 3 -> System.Array.Copy(saved, canvas, canvas.Length)
            | _ -> ()
            if saved.Length > 0 then ctx.Release(int64 saved.Length * 4L)
            gce <- noGce
        | _ ->
            // Unknown block: browsers stop here and keep what they have.
            stop <- true
    // The images after the last delay; no image at all shows the (transparent) canvas.
    if (pending || frames.Count = 0) && frames.Count < budget then
        if frames.Count = 0 && not pending then alpha <- true
        emit pendingDelay
    { Width = cw
      Height = ch
      Frames = List.ofSeq frames
      LoopCount = loop
      Orientation = 1
      Partial = partial
      HasAlpha = alpha || frames.Count > 1 || partial }
