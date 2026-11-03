/// WebP: RIFF container, simple lossy / lossless images, VP8X extended images with ALPH
/// and EXIF, and animations (ANIM / ANMF) composited as libwebp's WebPAnimDecoder does
/// (src/demux/anim_decode.c, MODE_RGBA). Still images follow WebPDecodeRGBA.
module Rbt.Image.Formats.WebP

open Rbt.Image
open Rbt.Image.Codecs
open System.Runtime.CompilerServices

[<Literal>]
let private AlphaFlag = 0x10
[<Literal>]
let private AnimationFlag = 0x02
[<Literal>]
let private AllValidFlags = 0x3E

type private Chunk = { Tag: string; Payload: int; Size: int }

let private tagAt (data: byte[]) (pos: int) =
    String.init 4 (fun i -> string (char data.[pos + i]))

/// Padded size of a chunk with payload size n, including the 8-byte header.
let inline private diskSize (n: int64) = (8L + n + 1L) &&& ~~~1L

/// End of the RIFF data: min(file, 8 + riff size).
let private riffEnd (data: byte[]) =
    if data.Length < 20 || not (Bytes.startsWith data 0 "RIFF") || not (Bytes.startsWith data 8 "WEBP") then
        invalid "webp: not a RIFF WEBP file"
    let size = int64 (Bytes.u32le data 4)
    if size < 12L then invalid "webp: RIFF size"
    if size > 0xFFFFFFF6L then invalid "webp: RIFF size"
    int (min (int64 data.Length) (size + 8L))

/// Chunk headers from pos to fin; stops at a header that does not fit.
let private chunks (data: byte[]) (pos0: int) (fin: int) : Chunk list =
    let acc = ResizeArray()
    let mutable pos = pos0
    while pos + 8 <= fin do
        let size = int64 (Bytes.u32le data (pos + 4))
        let avail = int (min size (int64 (fin - pos - 8)))
        acc.Add { Tag = tagAt data pos; Payload = pos + 8; Size = avail }
        let next = int64 pos + diskSize size
        pos <- if next > int64 fin then fin else int next
    List.ofSeq acc

let private exifOrientation (data: byte[]) (cs: Chunk list) =
    match cs |> List.tryFind (fun c -> c.Tag = "EXIF") with
    | None -> 1
    | Some c ->
        let start = if Bytes.startsWith data c.Payload "Exif\000\000" then c.Payload + 6 else c.Payload
        Exif.orientation data start (c.Payload + c.Size - start)

/// Image chunk information: lossless?, width, height, alpha hint.
let private imageInfo (data: byte[]) (c: Chunk) =
    if c.Tag = "VP8L" then
        match Vp8l.readHeader data c.Payload (c.Payload + c.Size) with
        | Some(w, h, a) -> true, w, h, a
        | None -> invalid "webp: bad VP8L header"
    else
        match Vp8.readHeader data c.Payload (c.Payload + c.Size) with
        | Some(w, h) -> false, w, h, false
        | None -> invalid "webp: bad VP8 header"

// ---------------------------------------------------------------------------------
// Alpha (alpha_dec.c).

[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
let private unfilterAlpha (filter: int) (plane: byte[]) (width: int) (rows: int) =
    for y in 0 .. rows - 1 do
        let row = y * width
        let prev = row - width
        match filter with
        | 1 ->
            let mutable pred = if y = 0 then 0 else int plane.[prev]
            for i in 0 .. width - 1 do
                let v = (pred + int plane.[row + i]) &&& 0xFF
                plane.[row + i] <- byte v
                pred <- v
        | 2 ->
            if y = 0 then
                let mutable pred = 0
                for i in 0 .. width - 1 do
                    let v = (pred + int plane.[row + i]) &&& 0xFF
                    plane.[row + i] <- byte v
                    pred <- v
            else
                for i in 0 .. width - 1 do
                    plane.[row + i] <- byte ((int plane.[prev + i] + int plane.[row + i]) &&& 0xFF)
        | 3 ->
            if y = 0 then
                let mutable pred = 0
                for i in 0 .. width - 1 do
                    let v = (pred + int plane.[row + i]) &&& 0xFF
                    plane.[row + i] <- byte v
                    pred <- v
            else
                let mutable top = int plane.[prev]
                let mutable topLeft = top
                let mutable left = top
                for i in 0 .. width - 1 do
                    top <- int plane.[prev + i]
                    let g = left + top - topLeft
                    let pred = if g &&& ~~~0xff = 0 then g elif g < 0 then 0 else 255
                    left <- (int plane.[row + i] + pred) &&& 0xFF
                    topLeft <- top
                    plane.[row + i] <- byte left
        | _ -> ()

/// Decode an ALPH payload for a width x height image. Returns the plane and the rows
/// decoded (the rest is transparent).
let private decodeAlpha (data: byte[]) (start: int) (size: int) (width: int) (height: int) (ctx: DecodeContext) : byte[] * int =
    if size <= 1 then invalid "webp: empty ALPH chunk"
    let hdr = int data.[start]
    let meth = hdr &&& 3
    let filter = (hdr >>> 2) &&& 3
    let pre = (hdr >>> 4) &&& 3
    if meth > 1 || pre > 1 || (hdr >>> 6) <> 0 then invalid "webp: ALPH header"
    let plane = ctx.AllocBytes(int64 width * int64 height)
    let rows =
        if meth = 0 then
            if size - 1 < width * height then truncated ()
            System.Array.Copy(data, start + 1, plane, 0, width * height)
            height
        else Vp8l.decodeAlpha data (start + 1) (start + size) width height ctx plane
    unfilterAlpha filter plane width rows
    plane, rows

// ---------------------------------------------------------------------------------
// One image (VP8 + optional ALPH, or VP8L) to straight ARGB.

type private Decoded = { W: int; H: int; Px: uint32[]; Partial: bool }

/// image: the VP8/VP8L chunk; its data runs to `dataEnd` (libwebp hands the decoder
/// everything after the chunk header). alpha: ALPH payload (start, size) for VP8.
let private decodeImage (data: byte[]) (image: Chunk) (dataEnd: int) (alpha: (int * int) option) (ctx: DecodeContext) : Decoded =
    if image.Tag = "VP8L" then
        let r = Vp8l.decode data image.Payload dataEnd ctx
        { W = r.Width; H = r.Height; Px = r.Pixels; Partial = r.Rows < r.Height }
    else
        let w, h =
            match Vp8.readHeader data image.Payload dataEnd with
            | Some wh -> wh
            | None -> invalid "webp: bad VP8 header"
        ctx.CheckDimensions(w, h)
        let plane, alphaRows =
            match alpha with
            | Some(s, n) ->
                let p, r = decodeAlpha data s n w h ctx
                p, r
            | None -> null, h
        let r = Vp8.decode data image.Payload dataEnd plane ctx
        let partial = r.Rows < r.Height || alphaRows < h
        if not (isNull plane) && alphaRows < h then
            // Rows without alpha data stay transparent.
            for i in alphaRows * w .. r.Rows * w - 1 do
                r.Pixels.[i] <- r.Pixels.[i] &&& 0x00FFFFFFu
        { W = r.Width; H = r.Height; Px = r.Pixels; Partial = partial }

// ---------------------------------------------------------------------------------
// Container parsing.

type private Frame =
    { X: int
      Y: int
      Duration: int
      DisposeBackground: bool
      Blend: bool
      Alpha: Chunk option
      Image: Chunk
      /// End of the frame payload (alpha .. image chunk, padded).
      End: int
      W: int
      H: int
      HasAlpha: bool }

type private Layout =
    | Still of image: Chunk * alpha: Chunk option * orientation: int * canvas: (int * int) option * flags: int
    | Animated of canvasW: int * canvasH: int * loop: int * frames: Frame list * frameCount: int * orientation: int * flags: int

/// Frames of an ANMF chunk payload (demux.c StoreFrame).
let private parseFrame (data: byte[]) (c: Chunk) : Frame option =
    if c.Size < 16 then invalid "webp: ANMF chunk too small"
    let p = c.Payload
    let x = 2 * Bytes.u24le data p
    let y = 2 * Bytes.u24le data (p + 3)
    let duration = Bytes.u24le data (p + 12)
    let bits = int data.[p + 15]
    let fin = c.Payload + c.Size
    let subs = chunks data (p + 16) fin
    let rec take (subs: Chunk list) (alpha: Chunk option) =
        match subs with
        | s :: rest when s.Tag = "ALPH" && alpha.IsNone -> take rest (Some s)
        | s :: _ when s.Tag = "VP8L" ->
            if alpha.IsSome then invalid "webp: ALPH before VP8L"
            Some(s, None)
        | s :: _ when s.Tag = "VP8 " -> Some(s, alpha)
        | _ -> None
    match take subs None with
    | None -> None
    | Some(img, alpha) ->
        let lossless, w, h, hint = imageInfo data img
        ignore lossless
        let imgEnd = int (min (int64 fin) (int64 img.Payload + ((int64 img.Size + 1L) &&& ~~~1L)))
        Some
            { X = x; Y = y; Duration = duration
              DisposeBackground = bits &&& 1 <> 0
              Blend = bits &&& 2 = 0
              Alpha = alpha; Image = img; End = imgEnd
              W = w; H = h; HasAlpha = hint || alpha.IsSome }

let private parse (data: byte[]) (framesWanted: int) : Layout =
    let fin = riffEnd data
    let top = chunks data 12 fin
    match top with
    | [] -> truncated ()
    | first :: rest when first.Tag = "VP8X" ->
        if Bytes.u32le data (first.Payload - 4) <> 10u then invalid "webp: VP8X size"
        if first.Size < 10 then truncated ()
        let flags = int data.[first.Payload]
        let cw = 1 + Bytes.u24le data (first.Payload + 4)
        let ch = 1 + Bytes.u24le data (first.Payload + 7)
        let orientation = exifOrientation data rest
        if flags &&& AnimationFlag <> 0 then
            if flags &&& ~~~AllValidFlags <> 0 then invalid "webp: VP8X flags"
            let mutable loop = 1
            let mutable seenAnim = false
            let frames = ResizeArray()
            let mutable count = 0
            for c in rest do
                match c.Tag with
                | "ANIM" ->
                    if not seenAnim then
                        if c.Size < 6 then invalid "webp: ANIM size"
                        seenAnim <- true
                        loop <- Bytes.u16le data (c.Payload + 4)
                | "ANMF" ->
                    if not seenAnim then invalid "webp: ANMF before ANIM"
                    count <- count + 1
                    if frames.Count < framesWanted then
                        match parseFrame data c with
                        | Some f ->
                            if f.X + f.W > cw || f.Y + f.H > ch then invalid "webp: frame outside the canvas"
                            frames.Add f
                        | None -> count <- count - 1
                | "VP8 " | "VP8L" | "ALPH" | "VP8X" -> invalid "webp: image chunk in an animation"
                | _ -> ()
            if count = 0 || (framesWanted > 0 && frames.Count = 0) then invalid "webp: animation without frames"
            Animated(cw, ch, loop, List.ofSeq frames, count, orientation, flags)
        else
            // ParseOptionalChunks: the last ALPH before the image chunk.
            let rec find (cs: Chunk list) (alpha: Chunk option) =
                match cs with
                | c :: _ when c.Tag = "VP8 " || c.Tag = "VP8L" -> c, alpha
                | c :: tail -> find tail (if c.Tag = "ALPH" then Some c else alpha)
                | [] -> truncated ()
            let image, alpha = find rest None
            Still(image, alpha, orientation, Some(cw, ch), flags)
    | first :: _ when first.Tag = "VP8 " || first.Tag = "VP8L" -> Still(first, None, 1, None, 0)
    | _ -> invalid "webp: no image chunk"

let private stillInfo (data: byte[]) (image: Chunk) (alpha: Chunk option) (canvas: (int * int) option) (flags: int) =
    let lossless, w, h, hint = imageInfo data image
    match canvas with
    | Some(cw, ch) when cw <> w || ch <> h -> invalid "webp: VP8X canvas does not match the image"
    | _ -> ()
    let hasAlpha = flags &&& AlphaFlag <> 0 || (if lossless then hint else alpha.IsSome)
    w, h, hasAlpha

let probe (data: byte[]) : ImageInfo =
    let swap o (w, h) = if o >= 5 then h, w else w, h
    match parse data 0 with
    | Still(image, alpha, orientation, canvas, flags) ->
        let w, h, a = stillInfo data image alpha canvas flags
        let dw, dh = swap orientation (w, h)
        { Format = ImageFormat.WebP; Width = dw; Height = dh; FrameCount = 1; HasAlpha = a; Orientation = orientation }
    | Animated(cw, ch, _, _, count, orientation, flags) ->
        let dw, dh = swap orientation (cw, ch)
        { Format = ImageFormat.WebP; Width = dw; Height = dh; FrameCount = max 1 count
          HasAlpha = true; Orientation = orientation }

// ---------------------------------------------------------------------------------
// Animation (anim_decode.c).

[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
let private blendRow (cur: uint32[]) (prev: uint32[]) (off: int) (n: int) =
    for i in off .. off + n - 1 do
        let s = cur.[i]
        if s < 0xFF000000u then cur.[i] <- PixelBuffer.blendOverStraight s prev.[i]

let private decodeAnimation (data: byte[]) (cw: int) (ch: int) (loop: int) (frames: Frame list) (orientation: int) (ctx: DecodeContext) : RawImage =
    ctx.CheckDimensions(cw, ch)
    let n = int64 cw * int64 ch
    let mutable prevDisposed = ctx.AllocPixels n
    let out = ResizeArray<RawFrame>()
    let mutable partial = false
    let mutable stop = false
    let mutable prev : Frame option = None
    let mutable prevKey = false
    let mutable remaining = frames
    while not stop && not remaining.IsEmpty do
        let f = remaining.Head
        remaining <- remaining.Tail
        let isFull (fr: Frame) = fr.W = cw && fr.H = ch
        let isKey =
            match prev with
            | None -> true
            | Some p ->
                if (not f.HasAlpha || not f.Blend) && isFull f then true
                else p.DisposeBackground && (isFull p || prevKey)
        let decoded =
            try
                let alpha = f.Alpha |> Option.map (fun a -> a.Payload, a.Size)
                Some(decodeImage data f.Image f.End alpha ctx)
            with DecodeFailure e ->
                if out.Count = 0 then raise (DecodeFailure e)
                None
        match decoded with
        | None ->
            partial <- true
            stop <- true
        | Some d ->
            let cur = ctx.AllocPixels n
            if not isKey then System.Array.Copy(prevDisposed, cur, int n)
            for y in 0 .. d.H - 1 do
                System.Array.Copy(d.Px, y * d.W, cur, (f.Y + y) * cw + f.X, d.W)
            ctx.Release(int64 d.Px.Length * 4L)
            if prev.IsSome && f.Blend && not isKey then
                let p = prev.Value
                for y in 0 .. d.H - 1 do
                    let cy = f.Y + y
                    let rowOff = cy * cw
                    if not p.DisposeBackground then blendRow cur prevDisposed (rowOff + f.X) d.W
                    else
                        // FindBlendRangeAtRow: blend only outside the previous frame's rect.
                        let srcMaxX = f.X + d.W
                        let dstMaxX = p.X + p.W
                        let dstMaxY = p.Y + p.H
                        if cy < p.Y || cy >= dstMaxY || f.X >= dstMaxX || srcMaxX <= p.X then
                            blendRow cur prevDisposed (rowOff + f.X) d.W
                        else
                            if f.X < p.X then blendRow cur prevDisposed (rowOff + f.X) (p.X - f.X)
                            if srcMaxX > dstMaxX then blendRow cur prevDisposed (rowOff + dstMaxX) (srcMaxX - dstMaxX)
            out.Add { Pixels = cur; DelayMs = f.Duration }
            if d.Partial then
                partial <- true
                stop <- true
            else
                // The next frame starts from this one, disposed.
                let disposed = ctx.AllocPixels n
                System.Array.Copy(cur, disposed, int n)
                if f.DisposeBackground then PixelBuffer.fillRect disposed cw ch f.X f.Y f.W f.H 0u
                ctx.Release(n * 4L)
                prevDisposed <- disposed
                prev <- Some f
                prevKey <- isKey
    { Width = cw; Height = ch; Frames = List.ofSeq out; LoopCount = loop; Orientation = orientation
      Partial = partial; HasAlpha = true }

let decode (data: byte[]) (ctx: DecodeContext) : RawImage =
    match parse data ctx.FrameBudget with
    | Still(image, alpha, orientation, canvas, flags) ->
        let w, h, hasAlpha = stillInfo data image alpha canvas flags
        ctx.CheckDimensions(w, h)
        let alphaData = if image.Tag = "VP8 " then alpha |> Option.map (fun a -> a.Payload, a.Size) else None
        let d = decodeImage data image data.Length alphaData ctx
        // A lossy image without ALPH is opaque; a lossless one may have alpha despite its hint.
        let anyAlpha = hasAlpha || (image.Tag = "VP8L" && not (Vp8l.isOpaque d.Px))
        { Width = d.W; Height = d.H; Frames = [ { Pixels = d.Px; DelayMs = 0 } ]; LoopCount = 1
          Orientation = orientation; Partial = d.Partial; HasAlpha = anyAlpha }
    | Animated(cw, ch, loop, frames, _, orientation, _) ->
        decodeAnimation data cw ch loop frames orientation ctx
