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
