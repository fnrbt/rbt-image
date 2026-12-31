/// BMP / DIB decoder.
///
/// Headers: BITMAPCOREHEADER (OS/2 1.x, 12 bytes), OS/2 2.x (16..64 bytes), INFO (40), V2
/// (52), V3 (56), V4 (108), V5 (124). Pixels: 1/2/4/8-bit palettes, 16 (5-5-5 by default)
/// and 32 bits with any channel masks, 24 bits, RLE8 / RLE4 (with end-of-line, delta and
/// end-of-bitmap; pixels the RLE data does not set are transparent, as browsers show them),
/// top-down (negative height), BI_PNG (an embedded PNG).
///
/// As stb_image (the former native helper): channel masks are scaled to 8 bits by bit
/// replication (wider masks keep their top 8 bits); a 32-bit image whose alpha bytes are
/// all zero is opaque, otherwise its alpha is used (also for BI_RGB); palette indices
/// outside the palette are opaque black. Not supported: BI_JPEG, OS/2 Huffman 1D and
/// RLE24, 64-bit pixels. Truncated pixel data gives the rows present (Partial = true).
module Rbt.Image.Formats.Bmp

open Rbt.Image
open Rbt.Image.Codecs

/// A parsed DIB header (BITMAPINFOHEADER and relatives).
type DibHeader =
    { HeaderSize: int
      Width: int
      /// Height as stored (an ICO entry stores twice the image height).
      Height: int
      TopDown: bool
      BitCount: int
      /// 0 RGB, 1 RLE8, 2 RLE4, 3 BITFIELDS, 4 JPEG, 5 PNG, 6 ALPHABITFIELDS; OS/2 2.x
      /// Huffman 1D and RLE24 are reported as 100 and 101.
      Compression: int
      ColorsUsed: int
      RedMask: uint32
      GreenMask: uint32
      BlueMask: uint32
      AlphaMask: uint32
      /// Where the palette starts and its entry size (3 for OS/2 1.x, else 4).
      PaletteStart: int
      PaletteEntrySize: int }

/// Parse the DIB header at data[pos].
let parseDibHeader (data: byte[]) (pos: int) : DibHeader =
    let size = Bytes.i32le data pos
    if size < 12 || size > 1024 then invalid (sprintf "bmp: unsupported header size %d" size)
    if size = 12 then
        let w = Bytes.u16le data (pos + 4)
        let h = Bytes.u16le data (pos + 6)
        let bpp = Bytes.u16le data (pos + 10)
        { HeaderSize = 12; Width = w; Height = h; TopDown = false; BitCount = bpp; Compression = 0; ColorsUsed = 0
          RedMask = 0u; GreenMask = 0u; BlueMask = 0u; AlphaMask = 0u
          PaletteStart = pos + 12; PaletteEntrySize = 3 }
    else
        if size < 16 then invalid (sprintf "bmp: unsupported header size %d" size)
        Bytes.ensure data pos size
        let w = Bytes.i32le data (pos + 4)
        let h = Bytes.i32le data (pos + 8)
        let bpp = Bytes.u16le data (pos + 14)
        let rd o = if o + 4 <= size then Bytes.u32le data (pos + o) else 0u
        let compRaw = int (rd 16)
        let os2 = size <> 40 && size <> 52 && size <> 56 && size <> 108 && size <> 124
        let compression =
            if os2 && compRaw = 3 then 100
            elif os2 && compRaw = 4 then 101
            else compRaw
        let colorsUsed = int (rd 32)
        let mutable palStart = pos + size
        let mutable r, g, b, a = 0u, 0u, 0u, 0u
        if compression = 3 || compression = 6 then
            if size >= 52 then
                r <- rd 40
                g <- rd 44
                b <- rd 48
                if size >= 56 then a <- rd 52
            else
                // Masks follow a 40-byte header.
                let n = if compression = 6 then 4 else 3
                Bytes.ensure data palStart (4 * n)
                r <- Bytes.u32le data palStart
                g <- Bytes.u32le data (palStart + 4)
                b <- Bytes.u32le data (palStart + 8)
                if n = 4 then a <- Bytes.u32le data (palStart + 12)
                palStart <- palStart + 4 * n
        elif compression = 0 then
            if bpp = 16 then
                r <- 0x7C00u
                g <- 0x03E0u
                b <- 0x001Fu
            elif bpp = 32 then
                r <- 0x00FF0000u
                g <- 0x0000FF00u
                b <- 0x000000FFu
                a <- 0xFF000000u
        if h = System.Int32.MinValue then invalid "bmp: bad height"
        { HeaderSize = size; Width = w; Height = abs h; TopDown = h < 0; BitCount = bpp; Compression = compression
          ColorsUsed = colorsUsed; RedMask = r; GreenMask = g; BlueMask = b; AlphaMask = a
          PaletteStart = palStart; PaletteEntrySize = 4 }

// ---- channel masks ------------------------------------------------------------------------

let private highBit (m: uint32) =
    let mutable n = -1
    let mutable v = m
    while v <> 0u do
        n <- n + 1
        v <- v >>> 1
    n

let private bitCount (m: uint32) =
    let mutable n = 0
    let mutable v = m
    while v <> 0u do
        n <- n + int (v &&& 1u)
        v <- v >>> 1
    n

let private mulTable = [| 0; 0xff; 0x55; 0x49; 0x11; 0x21; 0x41; 0x81; 0x01 |]
let private shiftTable = [| 0; 0; 0; 1; 0; 2; 4; 6; 0 |]

/// A mask's extraction parameters: (mask, shift to put the top bit at bit 7, bits <= 8).
type private Channel = { Mask: uint32; Shift: int; Bits: int }

let private channel (m: uint32) =
    if m = 0u then { Mask = 0u; Shift = 0; Bits = 0 }
    else { Mask = m; Shift = highBit m - 7; Bits = min 8 (bitCount m) }

/// stb_image's stbi__shiftsigned: the field scaled to 0..255 by bit replication.
let inline private extract (c: Channel) (v: uint32) : int =
    let mutable x = v &&& c.Mask
    x <- (if c.Shift < 0 then x <<< (-c.Shift) else x >>> c.Shift) &&& 0xFFu
    x <- x >>> (8 - c.Bits)
    (int x * mulTable.[c.Bits]) >>> shiftTable.[c.Bits]

// ---- decoding ------------------------------------------------------------------------------

/// The decoded pixels of a DIB (rows top to bottom).
type DibImage =
    { Pixels: uint32[]
      Width: int
      Height: int
      HasAlpha: bool
      /// For 16/32-bit images with an alpha mask: no pixel had a non-zero alpha (the
      /// pixels were made opaque).
      AlphaAllZero: bool
      Partial: bool }

let private readPalette (data: byte[]) (h: DibHeader) (limit: int) : uint32[] =
    if h.BitCount > 8 then [||]
    else
        let maxEntries = 1 <<< h.BitCount
        let count = if h.ColorsUsed > 0 && h.ColorsUsed < maxEntries then h.ColorsUsed else maxEntries
        let es = h.PaletteEntrySize
        let fit = max 0 ((min limit data.Length - h.PaletteStart) / es)
        let count = min count fit
        Array.init count (fun i ->
            let p = h.PaletteStart + es * i
            Argb.opaque (int data.[p + 2]) (int data.[p + 1]) (int data.[p]))

/// Decode RLE8 / RLE4 data into palette indices (-1 = not set), rows bottom-up as stored.
let private decodeRle (data: byte[]) (start: int) (fin: int) (w: int) (h: int) (rle4: bool) (idx: int16[]) : bool =
    let mutable p = start
    let mutable x = 0
    let mutable y = 0
    let mutable fin' = false
    let mutable complete = false
    let inline put (v: int) =
        if x >= 0 && x < w && y >= 0 && y < h then idx.[y * w + x] <- int16 v
        if x < w then x <- x + 1
    while not fin' do
        if p + 2 > fin then fin' <- true
        else
            let a = int data.[p]
            let b = int data.[p + 1]
            p <- p + 2
            if a > 0 then
                for i in 0 .. a - 1 do
                    put (if rle4 then (if i &&& 1 = 0 then b >>> 4 else b &&& 15) else b)
            else
                match b with
                | 0 ->
                    x <- 0
                    y <- y + 1
                | 1 ->
                    complete <- true
                    fin' <- true
                | 2 ->
                    if p + 2 > fin then fin' <- true
                    else
                        let nx = int64 x + int64 data.[p]
                        let ny = int64 y + int64 data.[p + 1]
                        x <- if nx >= int64 w then w else int nx
                        y <- if ny >= int64 h then h else int ny
                        p <- p + 2
                | n ->
                    let bytes = if rle4 then (n + 1) / 2 else n
                    let padded = (bytes + 1) &&& ~~~1
                    let avail = min bytes (fin - p)
                    for i in 0 .. n - 1 do
                        let byteIx = if rle4 then i / 2 else i
                        if byteIx < avail then
                            let v = int data.[p + byteIx]
                            put (if rle4 then (if i &&& 1 = 0 then v >>> 4 else v &&& 15) else v)
                    if avail < bytes then fin' <- true
                    p <- p + padded
            if y >= h then
                complete <- true
                fin' <- true
    complete

/// Decode a DIB whose header is at data[headerPos] and pixels at data[pixelPos ..
/// fileEnd). `height` is the image height (for ICO entries: half the stored height).
/// For ICO, pixelPos is just after the palette and the AND mask follows the pixels.
let decodeDib (ctx: DecodeContext) (data: byte[]) (h: DibHeader) (height: int) (pixelPos: int) (fileEnd: int) (ico: bool) : DibImage =
    let w = h.Width
    if w <= 0 || height <= 0 then invalid (sprintf "bmp: invalid dimensions %dx%d" w height)
    ctx.CheckDimensions(w, height)
    let bpp = h.BitCount
    let fileEnd = min fileEnd data.Length
    if pixelPos < 0 || pixelPos > fileEnd then truncated ()
    match h.Compression with
    | 4 -> unsupported "bmp: embedded JPEG"
    | 100 -> unsupported "bmp: OS/2 Huffman 1D"
    | 101 -> unsupported "bmp: OS/2 RLE24"
    | c when c > 6 || c < 0 -> unsupported (sprintf "bmp: compression %d" c)
    | _ -> ()
    let validBpp =
        match h.Compression with
        | 0 -> bpp = 1 || bpp = 2 || bpp = 4 || bpp = 8 || bpp = 16 || bpp = 24 || bpp = 32
        | 1 -> bpp = 8
        | 2 -> bpp = 4
        | 3 | 6 -> bpp = 16 || bpp = 32
        | _ -> false
    if not validBpp then
        if bpp = 64 then unsupported "bmp: 64-bit pixels" else invalid (sprintf "bmp: bad bit count %d for compression %d" bpp h.Compression)
    // No pixel data at all: nothing to show (checked before the canvas is allocated).
    let stride64 = (int64 w * int64 bpp + 31L) / 32L * 4L
    if pixelPos >= fileEnd || (h.Compression <> 1 && h.Compression <> 2 && int64 (fileEnd - pixelPos) < stride64) then truncated ()
    let px = ctx.AllocPixels(int64 w * int64 height)
    let palette = readPalette data h (if ico then fileEnd else pixelPos)
    let palN = palette.Length
    let inline pal (i: int) = if i < palN then palette.[i] else 0xFF000000u
    let rowOf (k: int) = if h.TopDown then k else height - 1 - k
    match h.Compression with
    | 1 | 2 ->
        let idx = ctx.AllocInt16(int64 w * int64 height)
        Array.fill idx 0 idx.Length -1s
        let complete = decodeRle data pixelPos fileEnd w height (h.Compression = 2) idx
        for k in 0 .. height - 1 do
            let d = rowOf k * w
            let s = k * w
            for x in 0 .. w - 1 do
                let v = int idx.[s + x]
                px.[d + x] <- if v < 0 then 0u else pal v
        { Pixels = px; Width = w; Height = height; HasAlpha = true; AlphaAllZero = false; Partial = not complete }
    | _ ->
    if stride64 > 0x7FFFFFFFL then fail (LimitExceeded "bmp: row too large")
    let stride = int stride64
    let avail = int64 (fileEnd - pixelPos)
    let rows = int (min (int64 height) (avail / stride64))
    let masked = bpp = 16 || bpp = 32
    let rc = channel h.RedMask
    let gc = channel h.GreenMask
    let bc = channel h.BlueMask
    let ac = channel h.AlphaMask
    let hasAlphaMask = masked && h.AlphaMask <> 0u
    let mutable anyAlpha = 0
    for k in 0 .. rows - 1 do
        let s = pixelPos + k * stride
        let d = rowOf k * w
        match bpp with
        | 1 | 2 | 4 ->
            let perByte = 8 / bpp
            let mask = (1 <<< bpp) - 1
            for x in 0 .. w - 1 do
                let b = int data.[s + x / perByte]
                let shift = 8 - bpp * (x % perByte + 1)
                px.[d + x] <- pal ((b >>> shift) &&& mask)
        | 8 ->
            for x in 0 .. w - 1 do
                px.[d + x] <- pal (int data.[s + x])
        | 24 ->
            for x in 0 .. w - 1 do
                let q = s + 3 * x
                px.[d + x] <- 0xFF000000u ||| (uint32 data.[q + 2] <<< 16) ||| (uint32 data.[q + 1] <<< 8) ||| uint32 data.[q]
        | 32 when h.RedMask = 0xFF0000u && h.GreenMask = 0xFF00u && h.BlueMask = 0xFFu && (h.AlphaMask = 0xFF000000u || h.AlphaMask = 0u) ->
            let opaque = if h.AlphaMask = 0u then 0xFF000000u else 0u
            for x in 0 .. w - 1 do
                let q = s + 4 * x
                let a = int data.[q + 3]
                anyAlpha <- anyAlpha ||| a
                px.[d + x] <- opaque ||| (uint32 a <<< 24) ||| (uint32 data.[q + 2] <<< 16) ||| (uint32 data.[q + 1] <<< 8) ||| uint32 data.[q]
        | _ ->
            let step = bpp / 8
            for x in 0 .. w - 1 do
                let q = s + step * x
                let v =
                    if step = 2 then uint32 data.[q] ||| (uint32 data.[q + 1] <<< 8)
                    else uint32 data.[q] ||| (uint32 data.[q + 1] <<< 8) ||| (uint32 data.[q + 2] <<< 16) ||| (uint32 data.[q + 3] <<< 24)
                let a = if hasAlphaMask then extract ac v else 255
                anyAlpha <- anyAlpha ||| a
                px.[d + x] <- Argb.pack (extract rc v) (extract gc v) (extract bc v) a
    let allZero = hasAlphaMask && anyAlpha = 0
    if allZero then
        for i in 0 .. px.Length - 1 do
            px.[i] <- px.[i] ||| 0xFF000000u
    let partial = rows < height
    if ico then
        // The AND mask: 1 = transparent. Used when the pixels carry no alpha.
        if not hasAlphaMask || allZero then
            let maskStride64 = (int64 w + 31L) / 32L * 4L
            let maskPos64 = int64 pixelPos + stride64 * int64 height
            if maskPos64 >= 0L && maskPos64 < int64 fileEnd then
                for k in 0 .. height - 1 do
                    let s64 = maskPos64 + int64 k * maskStride64
                    if s64 >= 0L && s64 + maskStride64 <= int64 fileEnd then
                        let s = int s64
                        let d = rowOf k * w
                        for x in 0 .. w - 1 do
                            if (int data.[s + (x >>> 3)] >>> (7 - (x &&& 7))) &&& 1 = 1 then px.[d + x] <- 0u
    { Pixels = px; Width = w; Height = height
      HasAlpha = ico || (hasAlphaMask && not allZero) || partial
      AlphaAllZero = allZero
      Partial = partial }

let private fileHeader (data: byte[]) =
    if data.Length < 18 then truncated ()
    if data.[0] <> byte 'B' || data.[1] <> byte 'M' then invalid "bmp: bad signature"
    let offset = Bytes.u32le data 10
    let h = parseDibHeader data 14
    h, offset

let probe (data: byte[]) : ImageInfo =
    let h, _ = fileHeader data
    if h.Compression = 5 then
        // Embedded PNG: its own header.
        let _, offset = fileHeader data
        let o = int (min offset 0x7FFFFFFFu)
        if o < data.Length then
            let info = Png.probe (Array.sub data o (data.Length - o))
            { info with Format = ImageFormat.Bmp }
        else truncated ()
    else
    { Format = ImageFormat.Bmp
      Width = h.Width
      Height = h.Height
      FrameCount = 1
      HasAlpha = h.Compression = 1 || h.Compression = 2 || h.AlphaMask <> 0u
      Orientation = 1 }

let decode (data: byte[]) (ctx: DecodeContext) : RawImage =
    let h, offset = fileHeader data
    let headerEnd = h.PaletteStart
    if offset > uint32 data.Length then truncated ()
    let offset = int offset
    if h.Compression = 5 then
        if offset >= data.Length then truncated ()
        let png = ctx.AllocBytes(int64 (data.Length - offset))
        System.Array.Copy(data, offset, png, 0, png.Length)
        Png.decode png ctx
    else
    if offset < headerEnd then invalid "bmp: pixel data offset inside the header"
    let img = decodeDib ctx data h h.Height offset data.Length false
    { Width = img.Width
      Height = img.Height
      Frames = [ { Pixels = img.Pixels; DelayMs = 0 } ]
      LoopCount = 1
      Orientation = 1
      Partial = img.Partial
      HasAlpha = img.HasAlpha }
