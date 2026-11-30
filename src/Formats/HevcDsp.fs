/// HEVC inverse transforms (8.6.4), exact integer, and scaling factor matrices (7.4.5).
/// All arithmetic is int32 and wraps the same way on .NET and under Fable.
module Rbt.Image.Formats.HevcDsp

open Rbt.Image.Formats.Hevc
open Rbt.Image.Formats.HevcCabac

// ---------------------------------------------------------------------------------
// The transform matrix: 32 x 32, rows are basis functions. The N-point matrix is rows k * (32 / N), first N columns.

/// Magnitudes for angle index a (cos(a * pi / 64) * 90.5), a = 1 .. 31.
let private magnitude =
    [| 0; 90; 90; 90; 89; 88; 87; 85; 83; 82; 80; 78; 75; 73; 70; 67; 64; 61; 57; 54; 50; 46; 43; 38; 36; 31; 25; 22; 18; 13; 9; 4 |]

/// transMatrix, flattened (k * 32 + n).
let matrix32 : int[] =
    Array.init 1024 (fun i ->
        let k = i / 32
        let n = i % 32
        if k = 0 then 64
        else
            let a = ((2 * n + 1) * k) % 128
            let a1 = if a > 64 then 128 - a else a
            if a1 > 32 then -magnitude.[64 - a1]
            elif a1 = 32 then 0
            else magnitude.[a1])

let private dstMatrix = [| 29; 55; 74; 84; 74; 74; 0; -74; 84; -29; -74; 55; 55; -84; 74; -29 |]

// ---------------------------------------------------------------------------------
// Inverse DCT of one vector.

/// Inverse N-point DCT of x.[xo .. xo + n - 1] (only indices up to `last` may be nonzero) into out.[oo ..].
/// `scr` is scratch space starting at `so` (at least 3 * n values).
let rec private idctRec (n: int) (x: int[]) (xo: int) (last: int) (out: int[]) (oo: int) (scr: int[]) (so: int) =
    if n = 4 then
        let x0 = x.[xo]
        let x1 = if last >= 1 then x.[xo + 1] else 0
        let x2 = if last >= 2 then x.[xo + 2] else 0
        let x3 = if last >= 3 then x.[xo + 3] else 0
        let e0 = 64 * (x0 + x2)
        let e1 = 64 * (x0 - x2)
        let o0 = 83 * x1 + 36 * x3
        let o1 = 36 * x1 - 83 * x3
        out.[oo] <- e0 + o0
        out.[oo + 3] <- e0 - o0
        out.[oo + 1] <- e1 + o1
        out.[oo + 2] <- e1 - o1
    else
        let h = n >>> 1
        for j in 0 .. h - 1 do
            scr.[so + j] <- if 2 * j <= last then x.[xo + 2 * j] else 0
        idctRec h scr so (last >>> 1) scr (so + h) scr (so + 2 * h)
        let step = 32 / n
        for m in 0 .. h - 1 do
            let mutable o = 0
            let mutable k = 1
            while k <= last do
                o <- o + matrix32.[k * step * 32 + m] * x.[xo + k]
                k <- k + 2
            let e = scr.[so + h + m]
            out.[oo + m] <- e + o
            out.[oo + n - 1 - m] <- e - o

/// Reusable scratch for the transforms (not thread safe: one per decoder instance).
type TransformScratch() =
    member val Col : int[] = Array.zeroCreate 32
    member val Out : int[] = Array.zeroCreate 32
    member val Scr : int[] = Array.zeroCreate 256
    member val Tmp : int[] = Array.zeroCreate 1024

#if !FABLE_COMPILER && !NETSTANDARD2_0
/// Vector twin of the scalar transform below for blocks of 8x8 and larger: the same sums in the same int32
/// arithmetic, computed for Vector<int>.Count outputs at a time (so the results are identical).
let private inverseDctVector (s: TransformScratch) (log2: int) (coeffs: int[]) (maxX: int) (maxY: int) (res: int[]) (bdShift: int) =
    let n = 1 <<< log2
    let step = 32 / n
    let cnt = System.Numerics.Vector<int>.Count
    let add = 1 <<< (bdShift - 1)
    let tmp = s.Tmp
    let nvx = (maxX + cnt) / cnt
    let lo = System.Numerics.Vector<int>(-32768)
    let hi = System.Numerics.Vector<int>(32767)
    let rnd1 = System.Numerics.Vector<int>(64)
    // Columns: tmp.[yOut][x] = clip16((sum over k of M[k][yOut] * coeffs[k][x] + 64) >> 7), for x < nvx * cnt.
    for yOut in 0 .. n - 1 do
        for vx in 0 .. nvx - 1 do
            let mutable acc = System.Numerics.Vector<int>.Zero
            for k in 0 .. maxY do
                acc <- acc + System.Numerics.Vector<int>(matrix32.[k * step * 32 + yOut]) * System.Numerics.Vector<int>(coeffs, k * n + vx * cnt)
            let g = System.Numerics.Vector.ShiftRightArithmetic(acc + rnd1, 7)
            System.Numerics.Vector.Min(System.Numerics.Vector.Max(g, lo), hi).CopyTo(tmp, yOut * n + vx * cnt)
    // Rows.
    let addV = System.Numerics.Vector<int>(add)
    for y in 0 .. n - 1 do
        for xv in 0 .. n / cnt - 1 do
            let mutable acc = System.Numerics.Vector<int>.Zero
            for k in 0 .. maxX do
                acc <- acc + System.Numerics.Vector<int>(tmp.[y * n + k]) * System.Numerics.Vector<int>(matrix32, k * step * 32 + xv * cnt)
            System.Numerics.Vector.ShiftRightArithmetic(acc + addV, bdShift).CopyTo(res, y * n + xv * cnt)
#endif

/// Inverse transform of an n x n block of coefficients (row-major, coeffs.[y * n + x]) into
/// res.[y * n + x]. `maxX` / `maxY` bound the nonzero coefficients. bdShift = 20 - bitDepth.
let inverseDct (s: TransformScratch) (log2: int) (coeffs: int[]) (maxX: int) (maxY: int) (res: int[]) (bdShift: int) =
    let n = 1 <<< log2
    let add = 1 <<< (bdShift - 1)
#if !FABLE_COMPILER && !NETSTANDARD2_0
    if (maxX <> 0 || maxY <> 0) && log2 >= 3 && Rbt.Image.Codecs.Simd.enabled () && System.Numerics.Vector<int>.Count <= n then
        inverseDctVector s log2 coeffs maxX maxY res bdShift
    else
#endif
    if maxX = 0 && maxY = 0 then
        let g = (64 * coeffs.[0] + 64) >>> 7
        let g = if g < -32768 then -32768 elif g > 32767 then 32767 else g
        let v = (64 * g + add) >>> bdShift
        for i in 0 .. n * n - 1 do
            res.[i] <- v
    else
        let tmp = s.Tmp
        let col = s.Col
        let out = s.Out
        let scr = s.Scr
        // Columns.
        for x in 0 .. maxX do
            for y in 0 .. maxY do
                col.[y] <- coeffs.[y * n + x]
            idctRec n col 0 maxY out 0 scr 0
            for y in 0 .. n - 1 do
                let g = (out.[y] + 64) >>> 7
                tmp.[y * n + x] <- if g < -32768 then -32768 elif g > 32767 then 32767 else g
        // Rows.
        for y in 0 .. n - 1 do
            let rowOff = y * n
            idctRec n tmp rowOff maxX out 0 scr 0
            for x in 0 .. n - 1 do
                res.[rowOff + x] <- (out.[x] + add) >>> bdShift

/// Inverse 4x4 DST (luma intra 4x4).
let inverseDst (coeffs: int[]) (res: int[]) (bdShift: int) =
    let add = 1 <<< (bdShift - 1)
    let tmp = Array.zeroCreate<int> 16
    for x in 0 .. 3 do
        for n in 0 .. 3 do
            let mutable e = 0
            for k in 0 .. 3 do
                e <- e + dstMatrix.[k * 4 + n] * coeffs.[k * 4 + x]
            let g = (e + 64) >>> 7
            tmp.[n * 4 + x] <- if g < -32768 then -32768 elif g > 32767 then 32767 else g
    for y in 0 .. 3 do
        for n in 0 .. 3 do
            let mutable e = 0
            for k in 0 .. 3 do
                e <- e + dstMatrix.[k * 4 + n] * tmp.[y * 4 + k]
            res.[y * 4 + n] <- (e + add) >>> bdShift

// ---------------------------------------------------------------------------------
// Scaling factors.

/// ScalingFactor for (sizeId 0..3, matrixId 0..5) as a row-major n x n matrix (factor.[y * n + x]).
let buildScalingFactors (sl: ScalingList) : int[][][] =
    Array.init 4 (fun sizeId ->
        Array.init 6 (fun matrixId ->
            let n = 4 <<< sizeId
            let m = Array.zeroCreate<int> (n * n)
            let list = sl.Lists.[sizeId].[matrixId]
            if sizeId = 0 then
                let sx = scanX.[2]
                let sy = scanY.[2]
                for i in 0 .. 15 do
                    m.[int sy.[i] * 4 + int sx.[i]] <- int list.[i]
            else
                let sx = scanX.[3]
                let sy = scanY.[3]
                let rep = n / 8
                for i in 0 .. 63 do
                    let bx = int sx.[i] * rep
                    let by = int sy.[i] * rep
                    for j in 0 .. rep - 1 do
                        for k in 0 .. rep - 1 do
                            m.[(by + j) * n + bx + k] <- int list.[i]
                if sizeId >= 2 then m.[0] <- sl.Dc.[sizeId].[matrixId]
            m))
