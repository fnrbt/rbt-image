namespace Rbt.Image.Codecs

open System

/// Downscale-on-decode: output size for a bound, and an area-averaging resampler.
module Resample =

    /// Output size for a w x h image fitted into maxW x maxH (0 = unbounded), keeping
    /// the aspect ratio and never enlarging.
    let fitSize (w: int) (h: int) (maxW: int) (maxH: int) : int * int =
        let sx = if maxW > 0 && w > maxW then float maxW / float w else 1.0
        let sy = if maxH > 0 && h > maxH then float maxH / float h else 1.0
        let s = min sx sy
        if s >= 1.0 then w, h
        else
            let ow = max 1 (int (Math.Round(float w * s)))
            let oh = max 1 (int (Math.Round(float h * s)))
            let ow = if maxW > 0 then min maxW ow else ow
            let oh = if maxH > 0 then min maxH oh else oh
            ow, oh

    /// For each destination index along one axis: first source index, count, and the
    /// weights (exact area coverage, summing to 1) starting at Offsets.[i].
    type private AxisMap = { Start: int[]; Count: int[]; Offsets: int[]; Weights: float[] }

    let private axisMap (ctx: DecodeContext) (src: int) (origin: float) (extent: float) (dst: int) : AxisMap =
        let scale = extent / float dst
        let start = Array.zeroCreate dst
        let count = Array.zeroCreate dst
        let offsets = Array.zeroCreate dst
        // Count the weights first: one array of the exact size, within the budget (an
        // axis of millions of source pixels would otherwise grow a list outside it).
        let mutable total = 0L
        for i in 0 .. dst - 1 do
            let x0 = origin + float i * scale
            let x1 = origin + float (i + 1) * scale
            let s = min (src - 1) (int (floor (max 0.0 (min (float src) x0))))
            let e = max 1 (int (ceil (max 0.0 (min (float src) x1))))
            start.[i] <- s
            count.[i] <- max 1 (e - s)
            offsets.[i] <- int total
            total <- total + int64 count.[i]
            if total > int64 Int32.MaxValue then invalid "resampling weights too large"
        let weights = ctx.Alloc<float>(total, 8)
        for i in 0 .. dst - 1 do
            let x0 = origin + float i * scale
            let x1 = origin + float (i + 1) * scale
            for k in 0 .. count.[i] - 1 do
                let j = start.[i] + k
                let lo = if j = 0 then x0 else max x0 (float j)
                let hi = if j = src - 1 then x1 else min x1 (float (j + 1))
                weights.[offsets.[i] + k] <- (hi - lo) / (x1 - x0)
        { Start = start; Count = count; Offsets = offsets; Weights = weights }

    /// sRGB value 0..255 to linear light, 0..255 scale (floating point).
    let private toLinear : float[] =
        Array.init 256 (fun i ->
            let c = float i / 255.0
            255.0 * (if c <= 0.04045 then c / 12.92 else Math.Pow((c + 0.055) / 1.055, 2.4)))

    /// Linear light 0..255 (index = 16 * value, 4096 entries and one more) to sRGB 0..255, interpolated by the caller.
    let private toSrgb : float[] =
        Array.init 4097 (fun i ->
            let l = float i / 4096.0
            255.0 * (if l <= 0.0031308 then l * 12.92 else 1.055 * Math.Pow(l, 1.0 / 2.4) - 0.055))

    let private encodeLinear (v: float) : float =
        let t = (if v < 0.0 then 0.0 elif v > 255.0 then 255.0 else v) * (4096.0 / 255.0)
        let i = int t
        if i >= 4096 then toSrgb.[4096]
        else toSrgb.[i] + (t - float i) * (toSrgb.[i + 1] - toSrgb.[i])

    /// Convert one row of accumulated channels (alpha, r, g, b per pixel) to premultiplied pixels.
    let private finishRow (acc: float[]) (dst: uint32[]) (outBase: int) (dstW: int) (linear: bool) =
        if not linear then
            for x in 0 .. dstW - 1 do
                let inline ch i =
                    let v = int (acc.[x * 4 + i] + 0.5)
                    uint32 (if v < 0 then 0 elif v > 255 then 255 else v)
                let a = ch 0
                let r = min a (ch 1)
                let g = min a (ch 2)
                let b = min a (ch 3)
                dst.[outBase + x] <- (a <<< 24) ||| (r <<< 16) ||| (g <<< 8) ||| b
        else
            for x in 0 .. dstW - 1 do
                let af = acc.[x * 4]
                let a8 = int (af + 0.5)
                let a = if a8 < 0 then 0 elif a8 > 255 then 255 else a8
                if a = 0 then dst.[outBase + x] <- 0u
                else
                    let inline ch i =
                        // Straight linear colour, to sRGB, premultiplied again.
                        let s = encodeLinear (acc.[x * 4 + i] * 255.0 / af)
                        let v = int (s * af / 255.0 + 0.5)
                        uint32 (if v < 0 then 0 elif v > a then a else v)
                    dst.[outBase + x] <- (uint32 a <<< 24) ||| (ch 1 <<< 16) ||| (ch 2 <<< 8) ||| ch 3

    /// Area-filter a fractional source rectangle. Out-of-image samples use the
    /// nearest edge pixel. Input is premultiplied 0xAARRGGBB, tightly packed.
    /// The destination may be larger than an axis of the source rectangle.
    /// With `linear`, colour is averaged in linear light (sRGB decoded, averaged by coverage and alpha, encoded).
#if FABLE_COMPILER
    let downscaleRegionWith (linear: bool) (ctx: DecodeContext) (src: uint32[]) (srcW: int) (srcH: int)
#else
    let downscaleRegionWith (linear: bool) (ctx: DecodeContext) (src: ReadOnlyMemory<uint32>) (srcW: int) (srcH: int)
#endif
                        (sx: float) (sy: float) (sw: float) (sh: float) (dstW: int) (dstH: int) : uint32[] =
        if srcW <= 0 || srcH <= 0 || int64 srcW * int64 srcH > int64 src.Length ||
           Double.IsNaN sx || Double.IsInfinity sx || Double.IsNaN sy || Double.IsInfinity sy ||
           Double.IsNaN sw || Double.IsInfinity sw || Double.IsNaN sh || Double.IsInfinity sh ||
           Double.IsInfinity (sx + sw) || Double.IsInfinity (sy + sh) ||
           sw <= 0.0 || sh <= 0.0 || dstW <= 0 || dstH <= 0 then invalid "invalid resampling dimensions"
        let xm = axisMap ctx srcW sx sw dstW
        let ym = axisMap ctx srcH sy sh dstH
        let dst = ctx.AllocPixels(int64 dstW * int64 dstH)
        let row = Array.zeroCreate<float> (dstW * 4)
        let acc = Array.zeroCreate<float> (dstW * 4)
        let hrow (sy: int) =
#if !FABLE_COMPILER
            let src = src.Span
#endif
            let baseIx = sy * srcW
            for x in 0 .. dstW - 1 do
                let mutable a = 0.0
                let mutable r = 0.0
                let mutable g = 0.0
                let mutable b = 0.0
                let s = xm.Start.[x]
                let o = xm.Offsets.[x]
                for k in 0 .. xm.Count.[x] - 1 do
                    let p = src.[baseIx + s + k]
                    let w = xm.Weights.[o + k]
                    if not linear then
                        a <- a + w * float (p >>> 24)
                        r <- r + w * float ((p >>> 16) &&& 0xFFu)
                        g <- g + w * float ((p >>> 8) &&& 0xFFu)
                        b <- b + w * float (p &&& 0xFFu)
                    else
                        let pa = int (p >>> 24)
                        if pa = 255 then
                            a <- a + w * 255.0
                            r <- r + w * toLinear.[int ((p >>> 16) &&& 0xFFu)]
                            g <- g + w * toLinear.[int ((p >>> 8) &&& 0xFFu)]
                            b <- b + w * toLinear.[int (p &&& 0xFFu)]
                        elif pa > 0 then
                            // Straight colour from the premultiplied value, linear light, premultiplied again.
                            let inline lin (c: uint32) =
                                let idx = min 255 ((int c * 255 + pa / 2) / pa)
                                toLinear.[idx] * float pa / 255.0
                            a <- a + w * float pa
                            r <- r + w * lin ((p >>> 16) &&& 0xFFu)
                            g <- g + w * lin ((p >>> 8) &&& 0xFFu)
                            b <- b + w * lin (p &&& 0xFFu)
                row.[x * 4] <- a
                row.[x * 4 + 1] <- r
                row.[x * 4 + 2] <- g
                row.[x * 4 + 3] <- b
        for y in 0 .. dstH - 1 do
            Array.fill acc 0 acc.Length 0.0
            let s = ym.Start.[y]
            let o = ym.Offsets.[y]
            for k in 0 .. ym.Count.[y] - 1 do
                hrow (s + k)
                let w = ym.Weights.[o + k]
                for i in 0 .. acc.Length - 1 do
                    acc.[i] <- acc.[i] + w * row.[i]
            let outBase = y * dstW
            finishRow acc dst outBase dstW linear
        dst

#if FABLE_COMPILER
    let downscaleRegion (ctx: DecodeContext) (src: uint32[]) (srcW: int) (srcH: int)
#else
    let downscaleRegion (ctx: DecodeContext) (src: ReadOnlyMemory<uint32>) (srcW: int) (srcH: int)
#endif
                        (sx: float) (sy: float) (sw: float) (sh: float) (dstW: int) (dstH: int) : uint32[] =
        downscaleRegionWith false ctx src srcW srcH sx sy sw sh dstW dstH

    /// Area-averaging into a dstW x dstH bitmap from a source that arrives rectangle by rectangle (the tiles of a
    /// grid), without the source ever existing as one array. The source is srcW x srcH, the area filtered is the
    /// fractional rectangle (sx, sy, sw, sh) of it, and the weights are those of `downscaleRegion`. Rectangles are
    /// premultiplied pixels and may come in any order within a band of rows; call `RowsDone y` once every pixel
    /// of the source rows above y has been added, which completes (and frees the accumulators of) the output rows
    /// that depend on them only. Output rows are summed in the order the rectangles are added.
    type StreamingDownscaler(ctx: DecodeContext, srcW: int, srcH: int, sx: float, sy: float, sw: float, sh: float,
                             dstW: int, dstH: int, linear: bool) =
        do
            if srcW <= 0 || srcH <= 0 || dstW <= 0 || dstH <= 0 || sw <= 0.0 || sh <= 0.0
               || Double.IsNaN sx || Double.IsNaN sy || Double.IsNaN sw || Double.IsNaN sh then
                invalid "invalid resampling dimensions"
        let xm = axisMap ctx srcW sx sw dstW
        let ym = axisMap ctx srcH sy sh dstH
        let dst = ctx.AllocPixels(int64 dstW * int64 dstH)
        let acc : float[][] = Array.zeroCreate dstH
        let firstOy = ctx.AllocInt32(int64 srcH)
        let lastOy = ctx.AllocInt32(int64 srcH)
        let hrow = Array.zeroCreate<float> (dstW * 4)
        let mutable nextRow = 0
        do
            for i in 0 .. srcH - 1 do
                firstOy.[i] <- Int32.MaxValue
                lastOy.[i] <- -1
            for oy in 0 .. dstH - 1 do
                for k in 0 .. ym.Count.[oy] - 1 do
                    let r = ym.Start.[oy] + k
                    if oy < firstOy.[r] then firstOy.[r] <- oy
                    if oy > lastOy.[r] then lastOy.[r] <- oy

        member _.AddRect(pix: uint32[], stride: int, rx: int, ry: int, rw: int, rh: int) =
            if rw > 0 && rh > 0 && stride >= rw && pix.Length >= (rh - 1) * stride + rw then
                let mutable oxLo = dstW
                let mutable oxHi = -1
                for ox in 0 .. dstW - 1 do
                    if xm.Start.[ox] < rx + rw && xm.Start.[ox] + xm.Count.[ox] > rx then
                        if ox < oxLo then oxLo <- ox
                        oxHi <- ox
                if oxHi >= 0 then
                    for r in 0 .. rh - 1 do
                        let srow = ry + r
                        if srow >= 0 && srow < srcH && lastOy.[srow] >= firstOy.[srow] then
                            for ox in oxLo .. oxHi do
                                let mutable a = 0.0
                                let mutable cr = 0.0
                                let mutable cg = 0.0
                                let mutable cb = 0.0
                                let s = xm.Start.[ox]
                                let o = xm.Offsets.[ox]
                                let kLo = max 0 (rx - s)
                                let kHi = min (xm.Count.[ox] - 1) (rx + rw - 1 - s)
                                for k in kLo .. kHi do
                                    let p = pix.[r * stride + (s + k - rx)]
                                    let w = xm.Weights.[o + k]
                                    if not linear then
                                        a <- a + w * float (p >>> 24)
                                        cr <- cr + w * float ((p >>> 16) &&& 0xFFu)
                                        cg <- cg + w * float ((p >>> 8) &&& 0xFFu)
                                        cb <- cb + w * float (p &&& 0xFFu)
                                    else
                                        let pa = int (p >>> 24)
                                        if pa = 255 then
                                            a <- a + w * 255.0
                                            cr <- cr + w * toLinear.[int ((p >>> 16) &&& 0xFFu)]
                                            cg <- cg + w * toLinear.[int ((p >>> 8) &&& 0xFFu)]
                                            cb <- cb + w * toLinear.[int (p &&& 0xFFu)]
                                        elif pa > 0 then
                                            let inline lin (c: uint32) =
                                                let idx = min 255 ((int c * 255 + pa / 2) / pa)
                                                toLinear.[idx] * float pa / 255.0
                                            a <- a + w * float pa
                                            cr <- cr + w * lin ((p >>> 16) &&& 0xFFu)
                                            cg <- cg + w * lin ((p >>> 8) &&& 0xFFu)
                                            cb <- cb + w * lin (p &&& 0xFFu)
                                hrow.[ox * 4] <- a
                                hrow.[ox * 4 + 1] <- cr
                                hrow.[ox * 4 + 2] <- cg
                                hrow.[ox * 4 + 3] <- cb
                            for oy in firstOy.[srow] .. lastOy.[srow] do
                                let k = srow - ym.Start.[oy]
                                if k >= 0 && k < ym.Count.[oy] then
                                    let wy = ym.Weights.[ym.Offsets.[oy] + k]
                                    if isNull acc.[oy] then acc.[oy] <- ctx.Alloc<float>(int64 dstW * 4L, 8)
                                    let a = acc.[oy]
                                    for i in oxLo * 4 .. oxHi * 4 + 3 do
                                        a.[i] <- a.[i] + wy * hrow.[i]

        /// Every source pixel above row `y` has been added: complete the output rows that end there.
        member _.RowsDone(y: int) =
            while nextRow < dstH && ym.Start.[nextRow] + ym.Count.[nextRow] <= y do
                if isNull acc.[nextRow] then
                    for x in 0 .. dstW - 1 do
                        dst.[nextRow * dstW + x] <- 0u
                else
                    finishRow acc.[nextRow] dst (nextRow * dstW) dstW linear
                    acc.[nextRow] <- null
                    ctx.Release(int64 dstW * 32L)
                nextRow <- nextRow + 1

        /// The finished bitmap (all rows).
        member this.Finish() : uint32[] =
            this.RowsDone srcH
            dst

    /// Area-averaging downscale of premultiplied pixels, in linear light when `linear`. Returns the original
    /// array when dimensions are unchanged.
    let downscaleWith (linear: bool) (ctx: DecodeContext) (src: uint32[]) (srcW: int) (srcH: int) (dstW: int) (dstH: int) : uint32[] =
        if dstW = srcW && dstH = srcH then src
        else
            if dstW > srcW || dstH > srcH || dstW <= 0 || dstH <= 0 then invalid "downscale cannot enlarge"
#if FABLE_COMPILER
            downscaleRegionWith linear ctx src srcW srcH 0.0 0.0 (float srcW) (float srcH) dstW dstH
#else
            downscaleRegionWith linear ctx (ReadOnlyMemory<uint32>(src)) srcW srcH 0.0 0.0 (float srcW) (float srcH) dstW dstH
#endif

    /// Area-averaging downscale of premultiplied pixels (on the stored values). Returns the original
    /// array when dimensions are unchanged.
    let downscale (ctx: DecodeContext) (src: uint32[]) (srcW: int) (srcH: int) (dstW: int) (dstH: int) : uint32[] =
        downscaleWith false ctx src srcW srcH dstW dstH

    /// The unsharp-mask amount for a reduction by `ratio` (source size over output size) at `strength`
    /// (DecodeOptions.Sharpen): 0.12 per halving, at most 0.6, times the strength; 0 for no reduction.
    let sharpenAmount (strength: float) (ratio: float) : float =
        if strength <= 0.0 || ratio <= 1.0 then 0.0
        else strength * min 0.6 (0.12 * Math.Log(ratio) / Math.Log 2.0)

    /// Unsharp mask of premultiplied pixels in place: c + amount * (c - blur c), with the 3x3 binomial blur
    /// ([1 2 1] twice, edges replicated), clamped to 0 .. alpha. Alpha is unchanged.
    let sharpen (px: uint32[]) (w: int) (h: int) (amount: float) =
        let amt = int (Math.Floor(amount * 256.0 + 0.5))
        if amt > 0 && w > 0 && h > 0 && px.Length >= w * h then
            // Horizontally blurred rows (x4 scale) of three consecutive source rows, per channel.
            let ring = Array.init 3 (fun _ -> Array.zeroCreate<int> (w * 3))
            let hblur (y: int) (dst: int[]) =
                let o = y * w
                for x in 0 .. w - 1 do
                    let p0 = px.[o + (if x > 0 then x - 1 else 0)]
                    let p1 = px.[o + x]
                    let p2 = px.[o + (if x < w - 1 then x + 1 else w - 1)]
                    dst.[x * 3] <- int ((p0 >>> 16) &&& 0xFFu) + 2 * int ((p1 >>> 16) &&& 0xFFu) + int ((p2 >>> 16) &&& 0xFFu)
                    dst.[x * 3 + 1] <- int ((p0 >>> 8) &&& 0xFFu) + 2 * int ((p1 >>> 8) &&& 0xFFu) + int ((p2 >>> 8) &&& 0xFFu)
                    dst.[x * 3 + 2] <- int (p0 &&& 0xFFu) + 2 * int (p1 &&& 0xFFu) + int (p2 &&& 0xFFu)
            // Row y of the output needs blurred rows y-1, y, y+1 (clamped); slot = row index mod 3.
            hblur 0 ring.[0]
            if h > 1 then hblur 1 ring.[1]
            for y in 0 .. h - 1 do
                let up = ring.[(if y > 0 then y - 1 else 0) % 3]
                let mid = ring.[y % 3]
                let down = ring.[(if y < h - 1 then y + 1 else h - 1) % 3]
                let o = y * w
                for x in 0 .. w - 1 do
                    let p = px.[o + x]
                    let a = int (p >>> 24)
                    if a > 0 then
                        let inline ch (shift: int) (k: int) =
                            let c = int ((p >>> shift) &&& 0xFFu)
                            let blur = (up.[x * 3 + k] + 2 * mid.[x * 3 + k] + down.[x * 3 + k] + 8) >>> 4
                            let d = (c - blur) * amt
                            let v = c + (if d >= 0 then (d + 128) >>> 8 else -((128 - d) >>> 8))
                            uint32 (if v < 0 then 0 elif v > a then a else v)
                        px.[o + x] <- (p &&& 0xFF000000u) ||| (ch 16 0 <<< 16) ||| (ch 8 1 <<< 8) ||| ch 0 2
                // The next row's blur goes into the slot of the row that is no longer needed (y - 1).
                if y + 2 < h then hblur (y + 2) ring.[(y + 2) % 3]
