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

    /// Area-filter a fractional source rectangle. Out-of-image samples use the
    /// nearest edge pixel. Input is premultiplied 0xAARRGGBB, tightly packed.
    /// The destination may be larger than an axis of the source rectangle.
#if FABLE_COMPILER
    let downscaleRegion (ctx: DecodeContext) (src: uint32[]) (srcW: int) (srcH: int)
#else
    let downscaleRegion (ctx: DecodeContext) (src: ReadOnlyMemory<uint32>) (srcW: int) (srcH: int)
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
                    a <- a + w * float (p >>> 24)
                    r <- r + w * float ((p >>> 16) &&& 0xFFu)
                    g <- g + w * float ((p >>> 8) &&& 0xFFu)
                    b <- b + w * float (p &&& 0xFFu)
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
            for x in 0 .. dstW - 1 do
                let inline ch i =
                    let v = int (acc.[x * 4 + i] + 0.5)
                    uint32 (if v < 0 then 0 elif v > 255 then 255 else v)
                let a = ch 0
                let r = min a (ch 1)
                let g = min a (ch 2)
                let b = min a (ch 3)
                dst.[outBase + x] <- (a <<< 24) ||| (r <<< 16) ||| (g <<< 8) ||| b
        dst

    /// Area-averaging downscale of premultiplied pixels. Returns the original
    /// array when dimensions are unchanged.
    let downscale (ctx: DecodeContext) (src: uint32[]) (srcW: int) (srcH: int) (dstW: int) (dstH: int) : uint32[] =
        if dstW = srcW && dstH = srcH then src
        else
            if dstW > srcW || dstH > srcH || dstW <= 0 || dstH <= 0 then invalid "downscale cannot enlarge"
#if FABLE_COMPILER
            downscaleRegion ctx src srcW srcH 0.0 0.0 (float srcW) (float srcH) dstW dstH
#else
            downscaleRegion ctx (ReadOnlyMemory<uint32>(src)) srcW srcH 0.0 0.0 (float srcW) (float srcH) dstW dstH
#endif
