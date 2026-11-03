namespace Rbt.Image.Codecs

open Rbt.Image

/// Straight-alpha 0xAARRGGBB packing (bytes B, G, R, A in memory).
module Argb =
    let inline pack (r: int) (g: int) (b: int) (a: int) : uint32 =
        (uint32 a <<< 24) ||| (uint32 r <<< 16) ||| (uint32 g <<< 8) ||| uint32 b

    let inline opaque (r: int) (g: int) (b: int) : uint32 =
        0xFF000000u ||| (uint32 r <<< 16) ||| (uint32 g <<< 8) ||| uint32 b

    let inline a (p: uint32) = int (p >>> 24)
    let inline r (p: uint32) = int ((p >>> 16) &&& 0xFFu)
    let inline g (p: uint32) = int ((p >>> 8) &&& 0xFFu)
    let inline b (p: uint32) = int (p &&& 0xFFu)

/// A 32-bit pixel buffer with a stride (in pixels). Pixels are 0xAARRGGBB.
type PixelBuffer =
    { Width: int
      Height: int
      /// Pixels between the starts of consecutive rows (>= Width).
      Stride: int
      /// Index of pixel (0, 0) in Pixels.
      Offset: int
      Premultiplied: bool
      Pixels: uint32[] }

/// Pixel-buffer operations: premultiplication, rectangles, compositing of animation
/// frames, EXIF orientation. Functions taking a bare uint32[] treat it as stride = width.
module PixelBuffer =

    let create (ctx: DecodeContext) (width: int) (height: int) : PixelBuffer =
        ctx.CheckDimensions(width, height)
        { Width = width; Height = height; Stride = width; Offset = 0; Premultiplied = false
          Pixels = ctx.AllocPixels(int64 width * int64 height) }

    let ofBitmap (premultiplied: bool) (b: Bitmap) : PixelBuffer =
        { Width = b.Width; Height = b.Height; Stride = b.Width; Offset = 0; Premultiplied = premultiplied; Pixels = b.Pixels }

    /// Exact rounding of x / 255 for x in 0 .. 255*255.
    let inline div255 (x: uint32) =
        let t = x + 128u
        (t + (t >>> 8)) >>> 8

    let inline premultiplyPixel (p: uint32) : uint32 =
        let a = p >>> 24
        if a = 255u then p
        elif a = 0u then 0u
        else
            let r = div255 (((p >>> 16) &&& 0xFFu) * a)
            let g = div255 (((p >>> 8) &&& 0xFFu) * a)
            let b = div255 ((p &&& 0xFFu) * a)
            (a <<< 24) ||| (r <<< 16) ||| (g <<< 8) ||| b

    let inline unpremultiplyPixel (p: uint32) : uint32 =
        let a = p >>> 24
        if a = 255u then p
        elif a = 0u then 0u
        else
            let half = a / 2u
            let r = min 255u ((((p >>> 16) &&& 0xFFu) * 255u + half) / a)
            let g = min 255u ((((p >>> 8) &&& 0xFFu) * 255u + half) / a)
            let b = min 255u (((p &&& 0xFFu) * 255u + half) / a)
            (a <<< 24) ||| (r <<< 16) ||| (g <<< 8) ||| b

    /// Straight to premultiplied, in place: c' = round(c * a / 255).
    let premultiply (px: uint32[]) =
        for i in 0 .. px.Length - 1 do
            let p = px.[i]
            if p < 0xFF000000u then px.[i] <- premultiplyPixel p

    /// Premultiplied to straight, in place: c = round(c' * 255 / a).
    let unpremultiply (px: uint32[]) =
        for i in 0 .. px.Length - 1 do
            let p = px.[i]
            if p < 0xFF000000u then px.[i] <- unpremultiplyPixel p

    /// True when every pixel is opaque.
    let isOpaque (px: uint32[]) =
        let mutable ok = true
        let mutable i = 0
        while ok && i < px.Length do
            if px.[i] < 0xFF000000u then ok <- false
            i <- i + 1
        ok

    /// Fill a rectangle (clipped to the canvas) of a stride = width canvas.
    let fillRect (px: uint32[]) (canvasW: int) (canvasH: int) (x: int) (y: int) (w: int) (h: int) (value: uint32) =
        let x0 = max 0 x
        let y0 = max 0 y
        let x1 = min canvasW (x + w)
        let y1 = min canvasH (y + h)
        for yy in y0 .. y1 - 1 do
            let row = yy * canvasW
            for xx in x0 .. x1 - 1 do
                px.[row + xx] <- value

    /// Straight-alpha "source over", exactly as libwebp's BlendPixelNonPremult (used for
    /// WebP animation and APNG blend_op=OVER).
    let blendOverStraight (src: uint32) (dst: uint32) : uint32 =
        let sa = src >>> 24
        if sa = 255u then src
        elif sa = 0u then dst
        else
            let da = dst >>> 24
            let dfa = (da * (256u - sa)) >>> 8
            let ba = sa + dfa
            let scale = (1u <<< 24) / ba
            let inline ch shift =
                let sc = (src >>> shift) &&& 0xFFu
                let dc = (dst >>> shift) &&& 0xFFu
                // (sc*sa + dc*dfa) < 2^17, * scale (< 2^24 / ba) stays below 2^32.
                ((sc * sa + dc * dfa) * scale) >>> 24
            (ba <<< 24) ||| (ch 16 <<< 16) ||| (ch 8 <<< 8) ||| ch 0

    /// Copy (blend = false) or blend over (blend = true) a w x h straight-alpha sub-image
    /// (stride = w) onto the canvas at (x, y), clipped.
    let compose (canvas: uint32[]) (canvasW: int) (canvasH: int)
                (src: uint32[]) (x: int) (y: int) (w: int) (h: int) (blend: bool) =
        for sy in 0 .. h - 1 do
            let cy = y + sy
            if cy >= 0 && cy < canvasH then
                for sx in 0 .. w - 1 do
                    let cx = x + sx
                    if cx >= 0 && cx < canvasW then
                        let s = src.[sy * w + sx]
                        let ci = cy * canvasW + cx
                        canvas.[ci] <- if blend then blendOverStraight s canvas.[ci] else s

    /// Apply an EXIF orientation (1..8). Returns the new pixels, width and height.
    let orient (ctx: DecodeContext) (orientation: int) (src: uint32[]) (w: int) (h: int) : uint32[] * int * int =
        if orientation <= 1 || orientation > 8 then src, w, h
        else
        let swap = orientation >= 5
        let dw = if swap then h else w
        let dh = if swap then w else h
        let dst = ctx.AllocPixels(int64 w * int64 h)
        for dy in 0 .. dh - 1 do
            for dx in 0 .. dw - 1 do
                let sx, sy =
                    match orientation with
                    | 2 -> w - 1 - dx, dy
                    | 3 -> w - 1 - dx, h - 1 - dy
                    | 4 -> dx, h - 1 - dy
                    | 5 -> dy, dx
                    | 6 -> dy, h - 1 - dx
                    | 7 -> w - 1 - dy, h - 1 - dx
                    | _ -> w - 1 - dy, dx
                dst.[dy * dw + dx] <- src.[sy * w + sx]
        dst, dw, dh
