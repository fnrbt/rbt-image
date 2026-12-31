/// ICO / CUR decoder: the directory, BMP (DIB) entries and PNG entries.
///
/// A DIB entry stores twice the image height: the colour pixels, then a 1-bit AND mask
/// (1 = transparent) that gives the alpha when the pixels have none (bit depths below 32,
/// or a 32-bit entry whose alpha bytes are all zero). A PNG entry is a whole PNG file.
///
/// Which entry is decoded: `chooseEntry`. With DecodeOptions.MaxWidth / MaxHeight the
/// smallest entry at least as large as the bound (the largest when none is), without a
/// bound the largest; ties go to the highest bit depth. The size of an entry is the size
/// in its own header (the directory's byte-sized fields are only a fallback).
module Rbt.Image.Formats.Ico

open Rbt.Image
open Rbt.Image.Codecs

/// One directory entry, with the size and depth read from the entry's own header.
type IcoEntry =
    { Index: int
      Width: int
      Height: int
      BitCount: int
      IsPng: bool
      Offset: int
      Length: int }

let private pngSignature = [| 137uy; 80uy; 78uy; 71uy; 13uy; 10uy; 26uy; 10uy |]

let private isPngAt (data: byte[]) (pos: int) =
    pos >= 0 && pos + 8 <= data.Length
    && (let mutable ok = true
        for i in 0 .. 7 do
            if data.[pos + i] <> pngSignature.[i] then ok <- false
        ok)

[<Literal>]
let private MaxEntries = 256

/// Read the directory. Entries whose data lies outside the file are left out.
/// Caps directory entries at MaxEntries and deduplicates identical (Offset, Length) payloads.
let entries (data: byte[]) : IcoEntry[] =
    if data.Length < 6 then truncated ()
    let typ = Bytes.u16le data 2
    if Bytes.u16le data 0 <> 0 || (typ <> 1 && typ <> 2) then invalid "ico: bad header"
    let count = min MaxEntries (Bytes.u16le data 4)
    let result = ResizeArray<IcoEntry>()
    for i in 0 .. count - 1 do
        let e = 6 + 16 * i
        if e + 16 <= data.Length then
            let dw = int data.[e]
            let dh = int data.[e + 1]
            let dirBits = Bytes.u16le data (e + 6)
            let size = Bytes.u32le data (e + 8)
            let offset = Bytes.u32le data (e + 12)
            if offset < uint32 data.Length && offset >= 6u then
                let o = int offset
                let len = int (min (uint32 (data.Length - o)) (if size = 0u then uint32 (data.Length - o) else size))
                let mutable dup = false
                for j in 0 .. result.Count - 1 do
                    let prev = result.[j]
                    if prev.Offset = o && prev.Length = len then dup <- true
                if not dup then
                    let fallbackW = if dw = 0 then 256 else dw
                    let fallbackH = if dh = 0 then 256 else dh
                    if isPngAt data o then
                        let w, h, bits =
                            if o + 33 <= data.Length then
                                let w = Bytes.u32be data (o + 16)
                                let h = Bytes.u32be data (o + 20)
                                let depth = int data.[o + 24]
                                let channels = match int data.[o + 25] with | 2 -> 3 | 4 -> 2 | 6 -> 4 | _ -> 1
                                (if w > 0u && w < 0x10000u then int w else fallbackW),
                                (if h > 0u && h < 0x10000u then int h else fallbackH),
                                (if data.[o + 25] = 3uy then depth else min 32 (depth * channels))
                            else fallbackW, fallbackH, dirBits
                        result.Add { Index = i; Width = w; Height = h; BitCount = bits; IsPng = true; Offset = o; Length = len }
                    else
                        let parsed =
                            try Some (Bmp.parseDibHeader data o)
                            with DecodeFailure _ -> None
                        match parsed with
                        | Some hd when hd.Width > 0 && hd.Width < 0x10000 && hd.Height > 0 ->
                            result.Add { Index = i; Width = hd.Width; Height = max 1 (hd.Height / 2); BitCount = hd.BitCount
                                         IsPng = false; Offset = o; Length = len }
                        | _ -> ()
    result.ToArray()

/// Order of preference: better first (bit depth breaks ties).
let private better (a: IcoEntry) (b: IcoEntry) =
    let area (e: IcoEntry) = int64 e.Width * int64 e.Height
    if area a <> area b then compare (area b) (area a) else compare b.BitCount a.BitCount

/// The index (into `entries`) of the entry to decode for a target bound (0 = no bound on
/// that axis): the smallest entry at least maxWidth x maxHeight, else the largest; without
/// a bound the largest. Ties: the highest bit depth. -1 when there is no entry.
let chooseEntry (entries: IcoEntry[]) (maxWidth: int) (maxHeight: int) : int =
    if entries.Length = 0 then -1
    else
        let area (e: IcoEntry) = int64 e.Width * int64 e.Height
        let largest () =
            let mutable best = 0
            for i in 1 .. entries.Length - 1 do
                if better entries.[i] entries.[best] < 0 then best <- i
            best
        if maxWidth <= 0 && maxHeight <= 0 then largest ()
        else
            let fits (e: IcoEntry) = (maxWidth <= 0 || e.Width >= maxWidth) && (maxHeight <= 0 || e.Height >= maxHeight)
            let mutable best = -1
            for i in 0 .. entries.Length - 1 do
                let e = entries.[i]
                if fits e then
                    if best < 0 then best <- i
                    else
                        let b = entries.[best]
                        if area e < area b || (area e = area b && e.BitCount > b.BitCount) then best <- i
            if best >= 0 then best else largest ()

let private decodeEntry (data: byte[]) (ctx: DecodeContext) (e: IcoEntry) : RawImage =
    if e.IsPng then
        let png = ctx.AllocBytes(int64 e.Length)
        System.Array.Copy(data, e.Offset, png, 0, e.Length)
        Png.decode png ctx
    else
        let hd = Bmp.parseDibHeader data e.Offset
        let palette =
            if hd.BitCount <= 8 then
                let maxEntries = 1 <<< hd.BitCount
                (if hd.ColorsUsed > 0 && hd.ColorsUsed < maxEntries then hd.ColorsUsed else maxEntries) * hd.PaletteEntrySize
            else 0
        let img = Bmp.decodeDib ctx data hd e.Height (hd.PaletteStart + palette) (e.Offset + e.Length) true
        { Width = img.Width
          Height = img.Height
          Frames = [ { Pixels = img.Pixels; DelayMs = 0 } ]
          LoopCount = 1
          Orientation = 1
          Partial = img.Partial
          HasAlpha = true }

let private format (data: byte[]) = if Bytes.u16le data 2 = 2 then ImageFormat.Cur else ImageFormat.Ico

let probe (data: byte[]) : ImageInfo =
    let es = entries data
    let k = chooseEntry es 0 0
    if k < 0 then invalid "ico: no usable entry"
    { Format = format data
      Width = es.[k].Width
      Height = es.[k].Height
      FrameCount = 1
      HasAlpha = true
      Orientation = 1 }

let decode (data: byte[]) (ctx: DecodeContext) : RawImage =
    let es = entries data
    let k = chooseEntry es ctx.Options.MaxWidth ctx.Options.MaxHeight
    if k < 0 then invalid "ico: no usable entry"
    // The chosen entry first, then the others by preference when it cannot be decoded.
    let order = Array.append [| es.[k] |] (es |> Array.filter (fun e -> e.Index <> es.[k].Index) |> Array.sortWith better)
    let mutable result = None
    let mutable firstError = None
    let mutable i = 0
    while result.IsNone && i < order.Length do
        let before = ctx.Allocated
        try result <- Some (decodeEntry data ctx order.[i])
        with DecodeFailure e ->
            // The failed entry's buffers are garbage: give their budget back.
            ctx.Release(ctx.Allocated - before)
            if firstError.IsNone then firstError <- Some e
        i <- i + 1
    match result, firstError with
    | Some r, _ -> r
    | None, Some e -> fail e
    | None, None -> invalid "ico: no usable entry"
