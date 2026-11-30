/// Native planes of a decoded HEIC image, the transformations that apply to them and their conversion to
/// 8-bit RGB. The conversion reproduces libheif 1.20 (which is what the files in the wild are viewed with):
/// the same coefficients, the same rounding and the same chroma handling, so that the result is identical
/// to its output rather than merely close.
module Rbt.Image.Formats.HeicPixels

open Rbt.Image
open Rbt.Image.Codecs

/// A decoded image in its native sample format (after the conformance window and grid assembly, before any
/// colour conversion).
type Planes =
    { Width: int
      Height: int
      /// 0 monochrome, 1 4:2:0, 2 4:2:2, 3 4:4:4.
      ChromaFormat: int
      BitDepthY: int
      BitDepthC: int
      Y: uint16[]
      Cb: uint16[]
      Cr: uint16[]
      ChromaWidth: int
      ChromaHeight: int
      /// Alpha at luma resolution, 8-bit values; null when there is none.
      Alpha: uint16[]
      /// Luma-resolution map, 1 where samples were decoded; null when the whole image was.
      Coverage: byte[]
      Partial: bool }

let subW (chroma: int) = if chroma = 1 || chroma = 2 then 2 else 1
let subH (chroma: int) = if chroma = 1 then 2 else 1

// ---------------------------------------------------------------------------------
// Geometry in the plane domain (libheif applies clap, irot and imir to the decoded planes).

/// 4:2:0 or 4:2:2 to 4:4:4 with libheif's bilinear filter (weights 3/4 and 1/4 towards the nearer neighbour,
/// edges clamped), which it applies before cropping at an offset that is odd in a subsampled direction.
/// (libheif's own border rows and columns are inconsistent with this filter, so images cropped that way differ
/// from it in the pixels that touch the picture border.)
let private upsample444To (ctx: DecodeContext) (p: Planes) (horizontal: bool) (vertical: bool) : Planes =
    let cw = p.ChromaWidth
    let ch = p.ChromaHeight
    let w = p.Width
    let h = p.Height
    let up (src: uint16[]) : uint16[] =
        let dst = ctx.Alloc<uint16>(int64 w * int64 h, 2)
        let inline at (x: int) (y: int) =
            let xx = if x < 0 then 0 elif x >= cw then cw - 1 else x
            let yy = if y < 0 then 0 elif y >= ch then ch - 1 else y
            int src.[yy * cw + xx]
        for y in 0 .. h - 1 do
            let i = y >>> (if vertical then 1 else 0)
            let j = if not vertical then i elif y &&& 1 = 0 then i - 1 else i + 1
            for x in 0 .. w - 1 do
                let ci = if horizontal then x >>> 1 else x
                let cj = if not horizontal then ci elif x &&& 1 = 0 then ci - 1 else ci + 1
                dst.[y * w + x] <-
                    if horizontal && vertical then
                        uint16 ((3 * (3 * at ci i + at cj i) + (3 * at ci j + at cj j) + 8) >>> 4)
                    elif horizontal then uint16 ((3 * at ci i + at cj i + 2) >>> 2)
                    else uint16 ((3 * at ci i + at ci j + 2) >>> 2)
        dst
    { p with Cb = up p.Cb; Cr = up p.Cr; ChromaFormat = 3; ChromaWidth = w; ChromaHeight = h }

let private upsample444 (ctx: DecodeContext) (p: Planes) : Planes =
    upsample444To ctx p true (p.ChromaFormat = 1)

/// Crop to the luma rectangle (x, y, w, h). Chroma planes are cut at the floor of the offset, as libheif does.
let crop (ctx: DecodeContext) (p0: Planes) (x: int) (y: int) (w: int) (h: int) : Planes =
    let p =
        if (p0.ChromaFormat = 1 && (x &&& 1 = 1 || y &&& 1 = 1)) || (p0.ChromaFormat = 2 && x &&& 1 = 1) then upsample444 ctx p0
        else p0
    if x < 0 || y < 0 || w <= 0 || h <= 0 || x + w > p.Width || y + h > p.Height then invalid "heic: crop outside the image"
    if x = 0 && y = 0 && w = p.Width && h = p.Height then p
    else
        let cut (src: uint16[]) (srcW: int) (x0: int) (y0: int) (cw: int) (ch: int) : uint16[] =
            if isNull src || Array.isEmpty src then src
            else
                let dst = ctx.Alloc<uint16>(int64 cw * int64 ch, 2)
                for yy in 0 .. ch - 1 do
                    Array.blit src ((y0 + yy) * srcW + x0) dst (yy * cw) cw
                dst
        let sw = subW p.ChromaFormat
        let sh = subH p.ChromaFormat
        let cx0 = x / sw
        let cy0 = y / sh
        let cw = if p.ChromaFormat = 0 then 0 else (x + w - 1) / sw - cx0 + 1
        let ch = if p.ChromaFormat = 0 then 0 else (y + h - 1) / sh - cy0 + 1
        let cutCov =
            if isNull p.Coverage then null
            else
                let d = ctx.AllocBytes(int64 w * int64 h)
                for yy in 0 .. h - 1 do
                    Array.blit p.Coverage ((y + yy) * p.Width + x) d (yy * w) w
                d
        { p with
            Width = w; Height = h
            Y = cut p.Y p.Width x y w h
            Cb = cut p.Cb p.ChromaWidth cx0 cy0 cw ch
            Cr = cut p.Cr p.ChromaWidth cx0 cy0 cw ch
            ChromaWidth = cw; ChromaHeight = ch
            Alpha = (if isNull p.Alpha then null else cut p.Alpha p.Width x y w h)
            Coverage = cutCov }

/// Rotate anticlockwise by quarter turns (1..3) and/or mirror, plane by plane.
let private remap (ctx: DecodeContext) (src: uint16[]) (sw: int) (sh: int) (quarter: int) (flipV: bool) (flipH: bool) : uint16[] * int * int =
    if isNull src || Array.isEmpty src then src, sw, sh
    else
        let swap = quarter &&& 1 = 1
        let dw = if swap then sh else sw
        let dh = if swap then sw else sh
        let dst = ctx.Alloc<uint16>(int64 dw * int64 dh, 2)
        for dy in 0 .. dh - 1 do
            for dx in 0 .. dw - 1 do
                let mx = if flipH then dw - 1 - dx else dx
                let my = if flipV then dh - 1 - dy else dy
                // Destination (mx, my) of a picture rotated anticlockwise by `quarter` quarter turns.
                let sx, sy =
                    match quarter with
                    | 0 -> mx, my
                    | 1 -> sw - 1 - my, mx
                    | 2 -> sw - 1 - mx, sh - 1 - my
                    | _ -> my, sh - 1 - mx
                dst.[dy * dw + dx] <- src.[sy * sw + sx]
        dst, dw, dh

/// Rotate anticlockwise by `quarter` quarter turns, then flip vertically / horizontally.
let rotateMirror (ctx: DecodeContext) (p: Planes) (quarter: int) (flipV: bool) (flipH: bool) : Planes =
    if quarter = 0 && not flipV && not flipH then p
    else
        let y, w, h = remap ctx p.Y p.Width p.Height quarter flipV flipH
        let cb, cw, ch = remap ctx p.Cb p.ChromaWidth p.ChromaHeight quarter flipV flipH
        let cr, _, _ = remap ctx p.Cr p.ChromaWidth p.ChromaHeight quarter flipV flipH
        let a, _, _ = remap ctx p.Alpha p.Width p.Height quarter flipV flipH
        let cov =
            if isNull p.Coverage then null
            else
                let c16 = Array.map uint16 p.Coverage
                let r, _, _ = remap ctx c16 p.Width p.Height quarter flipV flipH
                Array.map byte r
        let turned = { p with Width = w; Height = h; Y = y; Cb = cb; Cr = cr; ChromaWidth = cw; ChromaHeight = ch; Alpha = a; Coverage = cov }
        // A quarter turn of 4:2:2 leaves chroma that is subsampled vertically only, a layout libheif has no
        // converter for: it brings the chroma to full size first, with the same bilinear filter as above.
        if p.ChromaFormat = 2 && quarter &&& 1 = 1 then upsample444To ctx turned false true else turned

// ---------------------------------------------------------------------------------
// float32 emulation for the browser build: libheif computes in float, and the last bit decides a few rounding cases.

#if FABLE_COMPILER
/// Round a double to the nearest float32 (ties to even), with exact double arithmetic.
let private fround (x: float) : float =
    if x = 0.0 || System.Double.IsNaN x || System.Double.IsInfinity x then x
    else
        let m = abs x
        let mutable e = int (floor (System.Math.Log(m) / System.Math.Log(2.0)))
        while System.Math.Pow(2.0, float e) > m do
            e <- e - 1
        while System.Math.Pow(2.0, float (e + 1)) <= m do
            e <- e + 1
        let ulp = System.Math.Pow(2.0, float (e - 23))
        let q = m / ulp
        let r = floor q
        let frac = q - r
        let r2 = if frac > 0.5 || (frac = 0.5 && (r % 2.0) = 1.0) then r + 1.0 else r
        let v = r2 * ulp
        if x < 0.0 then -v else v
#endif

// ---------------------------------------------------------------------------------
// Colour conversion.

/// How libheif reads the colour description: the matrix and range of the file's colr nclx box or the SPS VUI.
type ColourSpec =
    { /// matrix_coefficients (2 = unspecified, which libheif treats as BT.601 with its literal constants).
      Matrix: int
      FullRange: bool }

let defaultColour = { Matrix = 2; FullRange = false }

/// Kr and Kb of the matrix coefficients libheif knows; None for unspecified or unsupported ones.
let private krKb (matrix: int) : (float * float) option =
    match matrix with
    | 1 -> Some(0.2126, 0.0722)
    | 4 -> Some(0.30, 0.11)
    | 5 | 6 -> Some(0.299, 0.114)
    | 7 -> Some(0.212, 0.087)
    | 9 | 10 -> Some(0.2627, 0.0593)
    | _ -> None

#if FABLE_COMPILER
let private toF32 (x: float) : float = fround x
#else
let inline private toF32 (x: float) : float = float (float32 x)
#endif

/// r_cr, b_cb, g_cb, g_cr as libheif has them (float32 values held in doubles).
let private coefficients (matrix: int) : float * float * float * float =
    match krKb matrix with
    | Some(kr0, kb0) ->
        let kr = toF32 kr0
        let kb = toF32 kb0
        let kg = toF32 (1.0 - toF32 (kr + kb))
        let rCr = toF32 (2.0 * toF32 (1.0 - kr))
        let bCb = toF32 (2.0 * toF32 (1.0 - kb))
        (rCr, bCb, toF32 (toF32 (-bCb * kb) / kg), toF32 (toF32 (-rCr * kr) / kg))
    | None -> (toF32 1.402, toF32 1.772, toF32 -0.344136, toF32 -0.714136)

let private roundHalfAway (v: float) : int = if v >= 0.0 then int (v + 0.5) else -(int (-v + 0.5))

let inline private clampInt (lo: int) (hi: int) (v: int) = if v < lo then lo elif v > hi then hi else v

/// Convert planes to straight 0xAARRGGBB pixels (alpha from the alpha plane, 255 otherwise; pixels without
/// decoded data are transparent black).
let toArgb (ctx: DecodeContext) (p: Planes) (spec: ColourSpec) : uint32[] =
    let w = p.Width
    let h = p.Height
    let out = ctx.AllocPixels(int64 w * int64 h)
    let bd = p.BitDepthY
    let sh8 = bd - 8
    let top = (1 <<< bd) - 1
    let inline pack (r: int) (g: int) (b: int) = 0xFF000000u ||| (uint32 r <<< 16) ||| (uint32 g <<< 8) ||| uint32 b
    if p.ChromaFormat = 0 then
        for i in 0 .. w * h - 1 do
            let v = int p.Y.[i] >>> sh8
            out.[i] <- pack v v v
    elif p.BitDepthC <> bd then unsupported "heic: luma and chroma bit depths differ"
    else
        let sw = subW p.ChromaFormat
        let shh = subH p.ChromaFormat
        let cwid = p.ChromaWidth
        if spec.Matrix = 0 && p.ChromaFormat = 3 then
            // GBR: the planes hold G, B, R.
            for i in 0 .. w * h - 1 do
                out.[i] <- pack (int p.Cr.[i] >>> sh8) (int p.Y.[i] >>> sh8) (int p.Cb.[i] >>> sh8)
        elif p.ChromaFormat = 1 && spec.FullRange then
            // libheif's 8-bit fixed-point path (the planes are first reduced to 8 bits).
            let rCr, bCb, gCb, gCr = coefficients spec.Matrix
            let cR = roundHalfAway (rCr * 256.0)
            let cB = roundHalfAway (bCb * 256.0)
            let cGb = roundHalfAway (gCb * 256.0)
            let cGr = roundHalfAway (gCr * 256.0)
            let py = p.Y
            let pcb = p.Cb
            let pcr = p.Cr
            for y in 0 .. h - 1 do
                let yr = y * w
                let cr0 = (y >>> 1) * cwid
                let mutable x = 0
                while x < w do
                    let ci = cr0 + (x >>> 1)
                    let cb = (int pcb.[ci] >>> sh8) - 128
                    let cr = (int pcr.[ci] >>> sh8) - 128
                    let rAdd = cR * cr + 128
                    let gAdd = cGb * cb + cGr * cr + 128
                    let bAdd = cB * cb + 128
                    let y0 = (int py.[yr + x] >>> sh8) <<< 8
                    out.[yr + x] <- pack (clampInt 0 255 ((y0 + rAdd) >>> 8)) (clampInt 0 255 ((y0 + gAdd) >>> 8)) (clampInt 0 255 ((y0 + bAdd) >>> 8))
                    if x + 1 < w then
                        let y1 = (int py.[yr + x + 1] >>> sh8) <<< 8
                        out.[yr + x + 1] <- pack (clampInt 0 255 ((y1 + rAdd) >>> 8)) (clampInt 0 255 ((y1 + gAdd) >>> 8)) (clampInt 0 255 ((y1 + bAdd) >>> 8))
                    x <- x + 2
        else
            // libheif's generic path: float32 arithmetic at the native bit depth, then reduced to 8 bits.
            let rCr, bCb, gCb, gCr = coefficients spec.Matrix
            let n = 1 <<< bd
            let mid = n >>> 1
            let off = 16 <<< sh8
            let yT = Array.zeroCreate<float> n
            let rT = Array.zeroCreate<float> n
            let bT = Array.zeroCreate<float> n
            let gbT = Array.zeroCreate<float> n
            let grT = Array.zeroCreate<float> n
            for v in 0 .. n - 1 do
                if spec.FullRange then
                    yT.[v] <- float v
                    let c = float (v - mid)
                    rT.[v] <- toF32 (rCr * c)
                    bT.[v] <- toF32 (bCb * c)
                    gbT.[v] <- toF32 (gCb * c)
                    grT.[v] <- toF32 (gCr * c)
                else
                    yT.[v] <- toF32 (float (v - off) * toF32 1.1689)
                    let c = toF32 (float (v - mid) * toF32 1.1429)
                    rT.[v] <- toF32 (rCr * c)
                    bT.[v] <- toF32 (bCb * c)
                    gbT.[v] <- toF32 (gCb * c)
                    grT.[v] <- toF32 (gCr * c)
            let inline q (v: float) : int =
                let t = toF32 (v + 0.5)
                (if t < 0.0 then 0 else clampInt 0 top (int t)) >>> sh8
            let cShift = if sw = 2 then 1 else 0
            let cvShift = if shh = 2 then 1 else 0
            for y in 0 .. h - 1 do
                let yr = y * w
                let cr0 = (y >>> cvShift) * cwid
                for x in 0 .. w - 1 do
                    let yi = int p.Y.[yr + x]
                    let ci = cr0 + (x >>> cShift)
                    let cb = int p.Cb.[ci]
                    let cr = int p.Cr.[ci]
                    let yv = yT.[yi]
                    let r = toF32 (yv + rT.[cr])
                    let b = toF32 (yv + bT.[cb])
                    let g = toF32 (toF32 (yv + gbT.[cb]) + grT.[cr])
                    out.[yr + x] <- pack (q r) (q g) (q b)
    // Alpha and undecoded areas.
    if not (isNull p.Alpha) || not (isNull p.Coverage) then
        let cov = p.Coverage
        for i in 0 .. w * h - 1 do
            if not (isNull cov) && cov.[i] = 0uy then out.[i] <- 0u
            elif not (isNull p.Alpha) then out.[i] <- (out.[i] &&& 0x00FFFFFFu) ||| (uint32 p.Alpha.[i] <<< 24)
    out
