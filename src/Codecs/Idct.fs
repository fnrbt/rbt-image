namespace Rbt.Image.Codecs

/// JPEG inverse DCTs: libjpeg-turbo's accurate integer IDCT (jidctint.c, "islow") and the
/// reduced-size IDCTs of jidctred.c (4x4, 2x2, 1x1) used for DCT-scaled decoding.
///
/// Input: 64 dequantized coefficients in natural (row-major) order, `block.[0..63]`.
/// Output: samples written to `out.[outOff + row * stride + col]`.
///
/// Arithmetic is int32. All +, -, * and << are exact modulo 2^32 and every chain ends in an
/// arithmetic right shift before it is compared or range-limited, so .NET (which wraps at
/// each operation) and JavaScript (exact doubles below 2^53, wrapped by ToInt32 at the
/// shift) produce identical results even for hostile coefficients. For valid data nothing
/// overflows and the result is bit-exact with libjpeg-turbo.
module Idct =

    [<Literal>]
    let ConstBits = 13

    [<Literal>]
    let Pass1Bits = 2

    /// libjpeg's post-IDCT range limit: index (x & 1023) of the centred value x.
    let rangeLimit : byte[] =
        Array.init 1024 (fun i ->
            if i < 128 then byte (i + 128)
            elif i < 512 then 255uy
            elif i < 896 then 0uy
            else byte (i - 896))

    /// Accurate 8x8 IDCT (jpeg_idct_islow). `ws` is a 64-entry workspace.
    let islow (block: int[]) (ws: int[]) (out: byte[]) (outOff: int) (stride: int) =
        let rl = rangeLimit
        // Pass 1: columns from input, results in ws.
        for c in 0 .. 7 do
            if block.[8 + c] = 0 && block.[16 + c] = 0 && block.[24 + c] = 0 && block.[32 + c] = 0
               && block.[40 + c] = 0 && block.[48 + c] = 0 && block.[56 + c] = 0 then
                let dc = block.[c] <<< Pass1Bits
                ws.[c] <- dc
                ws.[8 + c] <- dc
                ws.[16 + c] <- dc
                ws.[24 + c] <- dc
                ws.[32 + c] <- dc
                ws.[40 + c] <- dc
                ws.[48 + c] <- dc
                ws.[56 + c] <- dc
            else
                let z2 = block.[16 + c]
                let z3 = block.[48 + c]
                let z1 = (z2 + z3) * 4433
                let tmp2 = z1 + z3 * -15137
                let tmp3 = z1 + z2 * 6270
                let z2 = block.[c]
                let z3 = block.[32 + c]
                let tmp0 = (z2 + z3) <<< ConstBits
                let tmp1 = (z2 - z3) <<< ConstBits
                let tmp10 = tmp0 + tmp3
                let tmp13 = tmp0 - tmp3
                let tmp11 = tmp1 + tmp2
                let tmp12 = tmp1 - tmp2
                let t0 = block.[56 + c]
                let t1 = block.[40 + c]
                let t2 = block.[24 + c]
                let t3 = block.[8 + c]
                let z1 = t0 + t3
                let z2 = t1 + t2
                let z3 = t0 + t2
                let z4 = t1 + t3
                let z5 = (z3 + z4) * 9633
                let t0 = t0 * 2446
                let t1 = t1 * 16819
                let t2 = t2 * 25172
                let t3 = t3 * 12299
                let z1 = z1 * -7373
                let z2 = z2 * -20995
                let z3 = z3 * -16069 + z5
                let z4 = z4 * -3196 + z5
                let t0 = t0 + z1 + z3
                let t1 = t1 + z2 + z4
                let t2 = t2 + z2 + z3
                let t3 = t3 + z1 + z4
                let r = 1 <<< (ConstBits - Pass1Bits - 1)
                ws.[c] <- (tmp10 + t3 + r) >>> (ConstBits - Pass1Bits)
                ws.[56 + c] <- (tmp10 - t3 + r) >>> (ConstBits - Pass1Bits)
                ws.[8 + c] <- (tmp11 + t2 + r) >>> (ConstBits - Pass1Bits)
                ws.[48 + c] <- (tmp11 - t2 + r) >>> (ConstBits - Pass1Bits)
                ws.[16 + c] <- (tmp12 + t1 + r) >>> (ConstBits - Pass1Bits)
                ws.[40 + c] <- (tmp12 - t1 + r) >>> (ConstBits - Pass1Bits)
                ws.[24 + c] <- (tmp13 + t0 + r) >>> (ConstBits - Pass1Bits)
                ws.[32 + c] <- (tmp13 - t0 + r) >>> (ConstBits - Pass1Bits)
        // Pass 2: rows from ws, to output.
        for row in 0 .. 7 do
            let w = row * 8
            let o = outOff + row * stride
            if ws.[w + 1] = 0 && ws.[w + 2] = 0 && ws.[w + 3] = 0 && ws.[w + 4] = 0
               && ws.[w + 5] = 0 && ws.[w + 6] = 0 && ws.[w + 7] = 0 then
                let v = rl.[((ws.[w] + (1 <<< (Pass1Bits + 2))) >>> (Pass1Bits + 3)) &&& 1023]
                out.[o] <- v
                out.[o + 1] <- v
                out.[o + 2] <- v
                out.[o + 3] <- v
                out.[o + 4] <- v
                out.[o + 5] <- v
                out.[o + 6] <- v
                out.[o + 7] <- v
            else
                let z2 = ws.[w + 2]
                let z3 = ws.[w + 6]
                let z1 = (z2 + z3) * 4433
                let tmp2 = z1 + z3 * -15137
                let tmp3 = z1 + z2 * 6270
                let tmp0 = (ws.[w] + ws.[w + 4]) <<< ConstBits
                let tmp1 = (ws.[w] - ws.[w + 4]) <<< ConstBits
                let tmp10 = tmp0 + tmp3
                let tmp13 = tmp0 - tmp3
                let tmp11 = tmp1 + tmp2
                let tmp12 = tmp1 - tmp2
                let t0 = ws.[w + 7]
                let t1 = ws.[w + 5]
                let t2 = ws.[w + 3]
                let t3 = ws.[w + 1]
                let z1 = t0 + t3
                let z2 = t1 + t2
                let z3 = t0 + t2
                let z4 = t1 + t3
                let z5 = (z3 + z4) * 9633
                let t0 = t0 * 2446
                let t1 = t1 * 16819
                let t2 = t2 * 25172
                let t3 = t3 * 12299
                let z1 = z1 * -7373
                let z2 = z2 * -20995
                let z3 = z3 * -16069 + z5
                let z4 = z4 * -3196 + z5
                let t0 = t0 + z1 + z3
                let t1 = t1 + z2 + z4
                let t2 = t2 + z2 + z3
                let t3 = t3 + z1 + z4
                let sh = ConstBits + Pass1Bits + 3
                let r = 1 <<< (sh - 1)
                out.[o] <- rl.[((tmp10 + t3 + r) >>> sh) &&& 1023]
                out.[o + 7] <- rl.[((tmp10 - t3 + r) >>> sh) &&& 1023]
                out.[o + 1] <- rl.[((tmp11 + t2 + r) >>> sh) &&& 1023]
                out.[o + 6] <- rl.[((tmp11 - t2 + r) >>> sh) &&& 1023]
                out.[o + 2] <- rl.[((tmp12 + t1 + r) >>> sh) &&& 1023]
                out.[o + 5] <- rl.[((tmp12 - t1 + r) >>> sh) &&& 1023]
                out.[o + 3] <- rl.[((tmp13 + t0 + r) >>> sh) &&& 1023]
                out.[o + 4] <- rl.[((tmp13 - t0 + r) >>> sh) &&& 1023]

    /// A block whose only non-zero coefficient is the DC term: islow gives one value.
    let inline dcValue (dc: int) : byte =
        rangeLimit.[((((dc <<< Pass1Bits)) + (1 <<< (Pass1Bits + 2))) >>> (Pass1Bits + 3)) &&& 1023]

    /// 4x4 output (jpeg_idct_4x4).
    let idct4 (block: int[]) (ws: int[]) (out: byte[]) (outOff: int) (stride: int) =
        let rl = rangeLimit
        for c in 0 .. 7 do
            if c <> 4 then
                if block.[8 + c] = 0 && block.[16 + c] = 0 && block.[24 + c] = 0
                   && block.[40 + c] = 0 && block.[48 + c] = 0 && block.[56 + c] = 0 then
                    let dc = block.[c] <<< Pass1Bits
                    ws.[c] <- dc
                    ws.[8 + c] <- dc
                    ws.[16 + c] <- dc
                    ws.[24 + c] <- dc
                else
                    let tmp0 = block.[c] <<< (ConstBits + 1)
                    let z2 = block.[16 + c]
                    let z3 = block.[48 + c]
                    let tmp2 = z2 * 15137 + z3 * -6270
                    let tmp10 = tmp0 + tmp2
                    let tmp12 = tmp0 - tmp2
                    let z1 = block.[56 + c]
                    let z2 = block.[40 + c]
                    let z3 = block.[24 + c]
                    let z4 = block.[8 + c]
                    let t0 = z1 * -1730 + z2 * 11893 + z3 * -17799 + z4 * 8697
                    let t2 = z1 * -4176 + z2 * -4926 + z3 * 7373 + z4 * 20995
                    let sh = ConstBits - Pass1Bits + 1
                    let r = 1 <<< (sh - 1)
                    ws.[c] <- (tmp10 + t2 + r) >>> sh
                    ws.[24 + c] <- (tmp10 - t2 + r) >>> sh
                    ws.[8 + c] <- (tmp12 + t0 + r) >>> sh
                    ws.[16 + c] <- (tmp12 - t0 + r) >>> sh
        for row in 0 .. 3 do
            let w = row * 8
            let o = outOff + row * stride
            if ws.[w + 1] = 0 && ws.[w + 2] = 0 && ws.[w + 3] = 0
               && ws.[w + 5] = 0 && ws.[w + 6] = 0 && ws.[w + 7] = 0 then
                let v = rl.[((ws.[w] + (1 <<< (Pass1Bits + 2))) >>> (Pass1Bits + 3)) &&& 1023]
                out.[o] <- v
                out.[o + 1] <- v
                out.[o + 2] <- v
                out.[o + 3] <- v
            else
                let tmp0 = ws.[w] <<< (ConstBits + 1)
                let tmp2 = ws.[w + 2] * 15137 + ws.[w + 6] * -6270
                let tmp10 = tmp0 + tmp2
                let tmp12 = tmp0 - tmp2
                let z1 = ws.[w + 7]
                let z2 = ws.[w + 5]
                let z3 = ws.[w + 3]
                let z4 = ws.[w + 1]
                let t0 = z1 * -1730 + z2 * 11893 + z3 * -17799 + z4 * 8697
                let t2 = z1 * -4176 + z2 * -4926 + z3 * 7373 + z4 * 20995
                let sh = ConstBits + Pass1Bits + 3 + 1
                let r = 1 <<< (sh - 1)
                out.[o] <- rl.[((tmp10 + t2 + r) >>> sh) &&& 1023]
                out.[o + 3] <- rl.[((tmp10 - t2 + r) >>> sh) &&& 1023]
                out.[o + 1] <- rl.[((tmp12 + t0 + r) >>> sh) &&& 1023]
                out.[o + 2] <- rl.[((tmp12 - t0 + r) >>> sh) &&& 1023]

    /// 2x2 output (jpeg_idct_2x2).
    let idct2 (block: int[]) (ws: int[]) (out: byte[]) (outOff: int) (stride: int) =
        let rl = rangeLimit
        for c in 0 .. 7 do
          if c = 0 || (c &&& 1) = 1 then
            if block.[8 + c] = 0 && block.[24 + c] = 0 && block.[40 + c] = 0 && block.[56 + c] = 0 then
                let dc = block.[c] <<< Pass1Bits
                ws.[c] <- dc
                ws.[8 + c] <- dc
            else
                let tmp10 = block.[c] <<< (ConstBits + 2)
                let t0 = block.[56 + c] * -5906 + block.[40 + c] * 6967 + block.[24 + c] * -10426 + block.[8 + c] * 29692
                let sh = ConstBits - Pass1Bits + 2
                let r = 1 <<< (sh - 1)
                ws.[c] <- (tmp10 + t0 + r) >>> sh
                ws.[8 + c] <- (tmp10 - t0 + r) >>> sh
        for row in 0 .. 1 do
            let w = row * 8
            let o = outOff + row * stride
            if ws.[w + 1] = 0 && ws.[w + 3] = 0 && ws.[w + 5] = 0 && ws.[w + 7] = 0 then
                let v = rl.[((ws.[w] + (1 <<< (Pass1Bits + 2))) >>> (Pass1Bits + 3)) &&& 1023]
                out.[o] <- v
                out.[o + 1] <- v
            else
                let tmp10 = ws.[w] <<< (ConstBits + 2)
                let t0 = ws.[w + 7] * -5906 + ws.[w + 5] * 6967 + ws.[w + 3] * -10426 + ws.[w + 1] * 29692
                let sh = ConstBits + Pass1Bits + 3 + 2
                let r = 1 <<< (sh - 1)
                out.[o] <- rl.[((tmp10 + t0 + r) >>> sh) &&& 1023]
                out.[o + 1] <- rl.[((tmp10 - t0 + r) >>> sh) &&& 1023]

    /// 1x1 output (jpeg_idct_1x1): the DC term only.
    let inline idct1Value (dc: int) : byte = rangeLimit.[((dc + 4) >>> 3) &&& 1023]

#if !FABLE_COMPILER && !NETSTANDARD2_0
/// .NET fast path for `Idct.islow` (AVX2): both passes on eight lanes, with the zero-column
/// and zero-row shortcuts as lane selects, so the result is bit-identical to the scalar
/// code for every input (the shortcuts differ from the full formula only on overflow).
module IdctFast =
    open System
    open System.Runtime.Intrinsics
    open System.Runtime.Intrinsics.X86

    let private ConstBits = Idct.ConstBits
    let private Pass1Bits = Idct.Pass1Bits

    let supported = Avx2.IsSupported

    type private V = Vector256<int>

    let inline private transpose (struct (r0: V, r1: V, r2: V, r3: V, r4: V, r5: V, r6: V, r7: V)) =
        let t0 = Avx2.UnpackLow(r0, r1)
        let t1 = Avx2.UnpackHigh(r0, r1)
        let t2 = Avx2.UnpackLow(r2, r3)
        let t3 = Avx2.UnpackHigh(r2, r3)
        let t4 = Avx2.UnpackLow(r4, r5)
        let t5 = Avx2.UnpackHigh(r4, r5)
        let t6 = Avx2.UnpackLow(r6, r7)
        let t7 = Avx2.UnpackHigh(r6, r7)
        let u0 = Avx2.UnpackLow(t0.AsInt64(), t2.AsInt64()).AsInt32()
        let u1 = Avx2.UnpackHigh(t0.AsInt64(), t2.AsInt64()).AsInt32()
        let u2 = Avx2.UnpackLow(t1.AsInt64(), t3.AsInt64()).AsInt32()
        let u3 = Avx2.UnpackHigh(t1.AsInt64(), t3.AsInt64()).AsInt32()
        let u4 = Avx2.UnpackLow(t4.AsInt64(), t6.AsInt64()).AsInt32()
        let u5 = Avx2.UnpackHigh(t4.AsInt64(), t6.AsInt64()).AsInt32()
        let u6 = Avx2.UnpackLow(t5.AsInt64(), t7.AsInt64()).AsInt32()
        let u7 = Avx2.UnpackHigh(t5.AsInt64(), t7.AsInt64()).AsInt32()
        struct (Avx2.Permute2x128(u0, u4, 0x20uy), Avx2.Permute2x128(u1, u5, 0x20uy),
                Avx2.Permute2x128(u2, u6, 0x20uy), Avx2.Permute2x128(u3, u7, 0x20uy),
                Avx2.Permute2x128(u0, u4, 0x31uy), Avx2.Permute2x128(u1, u5, 0x31uy),
                Avx2.Permute2x128(u2, u6, 0x31uy), Avx2.Permute2x128(u3, u7, 0x31uy))

    /// One 1-D pass of jidctint over 8 lanes: element i of the tuple is input i. Lanes whose
    /// inputs 1..7 are zero take `dc`, the others (value + round) >>> shift.
    let inline private pass (struct (x0: V, x1: V, x2: V, x3: V, x4: V, x5: V, x6: V, x7: V)) (dc: V) (shift: int) (round: int) =
        let inline k (c: int) = Vector256.Create c
        let zeroAc = Vector256.Equals(x1 ||| x2 ||| x3 ||| x4 ||| x5 ||| x6 ||| x7, V.Zero)
        let z1 = (x2 + x6) * k 4433
        let tmp2 = z1 + x6 * k -15137
        let tmp3 = z1 + x2 * k 6270
        let tmp0 = Vector256.ShiftLeft(x0 + x4, ConstBits)
        let tmp1 = Vector256.ShiftLeft(x0 - x4, ConstBits)
        let tmp10 = tmp0 + tmp3
        let tmp13 = tmp0 - tmp3
        let tmp11 = tmp1 + tmp2
        let tmp12 = tmp1 - tmp2
        let z1 = x7 + x1
        let z2 = x5 + x3
        let z3 = x7 + x3
        let z4 = x5 + x1
        let z5 = (z3 + z4) * k 9633
        let z1 = z1 * k -7373
        let z2 = z2 * k -20995
        let z3 = z3 * k -16069 + z5
        let z4 = z4 * k -3196 + z5
        let t0 = x7 * k 2446 + z1 + z3
        let t1 = x5 * k 16819 + z2 + z4
        let t2 = x3 * k 25172 + z2 + z3
        let t3 = x1 * k 12299 + z1 + z4
        let r = k round
        let inline d (v: V) = Vector256.ConditionalSelect(zeroAc, dc, Vector256.ShiftRightArithmetic(v + r, shift))
        struct (d (tmp10 + t3), d (tmp11 + t2), d (tmp12 + t1), d (tmp13 + t0),
                d (tmp13 - t0), d (tmp12 - t1), d (tmp11 - t2), d (tmp10 - t3))

    let inline private load (block: int[]) (i: int) : V = Vector256.Create<int>(block, 8 * i)

    /// Same contract as Idct.islow (no workspace needed).
    let islow (block: int[]) (out: byte[]) (outOff: int) (stride: int) =
        let x0 = load block 0
        // Pass 1 on columns: lane = column, tuple element i = row i.
        let p1 = pass (struct (x0, load block 1, load block 2, load block 3, load block 4, load block 5, load block 6, load block 7))
                      (Vector256.ShiftLeft(x0, Pass1Bits)) (ConstBits - Pass1Bits) (1 <<< (ConstBits - Pass1Bits - 1))
        // Pass 2 on rows: lane = row, element i = column i.
        let struct (w0, w1, w2, w3, w4, w5, w6, w7) = transpose p1
        let sh = ConstBits + Pass1Bits + 3
        let dc2 = Vector256.ShiftRightArithmetic(w0 + Vector256.Create(1 <<< (Pass1Bits + 2)), Pass1Bits + 3)
        let p2 = pass (struct (w0, w1, w2, w3, w4, w5, w6, w7)) dc2 sh (1 <<< (sh - 1))
        // Back to lane = column, element = row; then rangeLimit arithmetically:
        // rangeLimit.[m] = clamp(((m + 512) &&& 1023) - 384, 0, 255) for m = x &&& 1023.
        let struct (o0, o1, o2, o3, o4, o5, o6, o7) = transpose p2
        let m1023 = Vector256.Create 1023
        let c512 = Vector256.Create 512
        let c384 = Vector256.Create 384
        let c255 = Vector256.Create 255
        let inline put (i: int) (v: V) =
            let m = v &&& m1023
            let c = Vector256.Min(Vector256.Max(((m + c512) &&& m1023) - c384, V.Zero), c255)
            let s16 = Vector256.Narrow(c, c)
            let b8 = Vector256.Narrow(s16.AsUInt16(), s16.AsUInt16())
            let bytes = b8.GetLower().AsUInt64().ToScalar()
            let o = outOff + i * stride
            Buffers.Binary.BinaryPrimitives.WriteUInt64LittleEndian(Span<byte>(out, o, 8), bytes)
        put 0 o0
        put 1 o1
        put 2 o2
        put 3 o3
        put 4 o4
        put 5 o5
        put 6 o6
        put 7 o7
#endif

#if !FABLE_COMPILER && !NETSTANDARD2_0
/// .NET fast paths (AVX2) for the interior of libjpeg's fancy upsamplers; bit-identical to
/// the scalar loops in Jpeg.fs. Each returns the first input column it did not process.
module UpsampleFast =
    open System.Runtime.Intrinsics
    open System.Runtime.Intrinsics.X86

    let supported = Avx2.IsSupported

    let inline private ld (a: byte[]) (o: int) = Avx2.ConvertToVector256Int16(Vector128.Create<byte>(a, o))

    let inline private store (even: Vector256<int16>) (odd: Vector256<int16>) (dst: byte[]) (o: int) =
        let packed = Avx2.PackUnsignedSaturate(Avx2.UnpackLow(even, odd), Avx2.UnpackHigh(even, odd))
        packed.CopyTo(dst, o)

    /// h2v2_fancy_upsample, columns 1 .. while 16 fit: near row at i0, far row at i1.
    let h2v2 (plane: byte[]) (i0: int) (i1: int) (cw: int) (dst: byte[]) : int =
        let c3 = Vector256.Create 3s
        let b8 = Vector256.Create 8s
        let b7 = Vector256.Create 7s
        let mutable x = 1
        while x + 16 <= cw - 1 && i0 + x + 17 <= plane.Length && i1 + x + 17 <= plane.Length && 2 * x + 32 <= dst.Length do
            let cs = ld plane (i0 + x) * c3 + ld plane (i1 + x)
            let csp = ld plane (i0 + x - 1) * c3 + ld plane (i1 + x - 1)
            let csn = ld plane (i0 + x + 1) * c3 + ld plane (i1 + x + 1)
            let t = cs * c3
            store (Vector256.ShiftRightLogical(t + csp + b8, 4)) (Vector256.ShiftRightLogical(t + csn + b7, 4)) dst (2 * x)
            x <- x + 16
        x

    /// h2v1_fancy_upsample, columns 1 .. while 16 fit: input row at i0.
    let h2v1 (plane: byte[]) (i0: int) (cw: int) (dst: byte[]) : int =
        let c3 = Vector256.Create 3s
        let b1 = Vector256.Create 1s
        let b2 = Vector256.Create 2s
        let mutable x = 1
        while x + 16 <= cw - 1 && i0 + x + 17 <= plane.Length && 2 * x + 32 <= dst.Length do
            let t = ld plane (i0 + x) * c3
            store (Vector256.ShiftRightLogical(t + ld plane (i0 + x - 1) + b1, 2))
                  (Vector256.ShiftRightLogical(t + ld plane (i0 + x + 1) + b2, 2)) dst (2 * x)
            x <- x + 16
        x
#endif
