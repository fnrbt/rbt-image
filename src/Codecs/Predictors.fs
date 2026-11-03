namespace Rbt.Image.Codecs

/// Row predictors: PNG filters (also PDF Flate/LZW predictors 10..15, which are the same
/// algorithm with a filter-type byte per row) and TIFF predictor 2.
module Predictors =

    let inline private paeth (a: int) (b: int) (c: int) =
        let pa = abs (b - c)
        let pb = abs (a - c)
        let pc = abs (a + b - c - c)
        if pa <= pb && pa <= pc then a elif pb <= pc then b else c

#if !FABLE_COMPILER
    /// row[i] += prev[i] for i < length, with System.Numerics.Vector (same result as scalar).
    let private upSimd (row: byte[]) (rowOffset: int) (prev: byte[]) (prevOffset: int) (length: int) =
        let w = System.Numerics.Vector<byte>.Count
        let mutable i = 0
        while i + w <= length do
            let a = System.Numerics.Vector<byte>(row, rowOffset + i)
            let b = System.Numerics.Vector<byte>(prev, prevOffset + i)
            (a + b).CopyTo(row, rowOffset + i)
            i <- i + w
        while i < length do
            row.[rowOffset + i] <- row.[rowOffset + i] + prev.[prevOffset + i]
            i <- i + 1
#endif

    /// Undo PNG filter `filter` (0 None, 1 Sub, 2 Up, 3 Average, 4 Paeth) in place on
    /// row[rowOffset .. rowOffset + length). `prev` holds the previous unfiltered row at
    /// prevOffset, or prevOffset < 0 for the first row (treated as zeros). bpp is the
    /// number of bytes per complete pixel, at least 1. Raises InvalidData for another filter.
    let unfilterRow (filter: int) (row: byte[]) (rowOffset: int) (prev: byte[]) (prevOffset: int) (length: int) (bpp: int) =
        let hasPrev = prevOffset >= 0
        let lead = min bpp length
        match filter with
        | 0 -> ()
        | 1 ->
            for i in rowOffset + bpp .. rowOffset + length - 1 do
                row.[i] <- row.[i] + row.[i - bpp]
        | 2 ->
            if hasPrev then
#if !FABLE_COMPILER
                if Simd.enabled () && length >= 2 * System.Numerics.Vector<byte>.Count then
                    upSimd row rowOffset prev prevOffset length
                else
#endif
                    let d = prevOffset - rowOffset
                    for i in rowOffset .. rowOffset + length - 1 do
                        row.[i] <- row.[i] + prev.[i + d]
        | 3 ->
            if hasPrev then
                let d = prevOffset - rowOffset
                for i in rowOffset .. rowOffset + lead - 1 do
                    row.[i] <- row.[i] + (prev.[i + d] >>> 1)
                for i in rowOffset + bpp .. rowOffset + length - 1 do
                    row.[i] <- row.[i] + byte ((int row.[i - bpp] + int prev.[i + d]) >>> 1)
            else
                for i in rowOffset + bpp .. rowOffset + length - 1 do
                    row.[i] <- row.[i] + (row.[i - bpp] >>> 1)
        | 4 ->
            if hasPrev then
                let d = prevOffset - rowOffset
                // paeth(0, b, 0) = b
                for i in rowOffset .. rowOffset + lead - 1 do
                    row.[i] <- row.[i] + prev.[i + d]
                for i in rowOffset + bpp .. rowOffset + length - 1 do
                    let a = int row.[i - bpp]
                    let b = int prev.[i + d]
                    let c = int prev.[i + d - bpp]
                    row.[i] <- row.[i] + byte (paeth a b c)
            else
                // paeth(a, 0, 0) = a: the Sub filter.
                for i in rowOffset + bpp .. rowOffset + length - 1 do
                    row.[i] <- row.[i] + row.[i - bpp]
        | f -> invalid (sprintf "unknown PNG filter type %d" f)

    /// PNG-style prediction over a buffer of `rows` rows, each a filter-type byte followed
    /// by rowBytes bytes (PNG scanlines, PDF predictors 10..15). Writes the unfiltered rows
    /// (without the type byte) to dst at dstOffset, rowBytes apart. Returns the number of
    /// complete rows (fewer when the input is short).
    let unfilterPng (src: byte[]) (srcOffset: int) (srcLength: int) (rowBytes: int) (bpp: int) (rows: int)
                    (dst: byte[]) (dstOffset: int) : int =
        let stride = rowBytes + 1
        let avail = min rows (srcLength / stride)
        for y in 0 .. avail - 1 do
            let s = srcOffset + y * stride
            let d = dstOffset + y * rowBytes
            System.Array.Copy(src, s + 1, dst, d, rowBytes)
            unfilterRow (int src.[s]) dst d dst (if y = 0 then -1 else d - rowBytes) rowBytes bpp
        avail

    /// TIFF predictor 2 (horizontal differencing), in place, for 8- or 16-bit
    /// (big-endian) samples with `colors` samples per pixel.
    let tiffHorizontal (data: byte[]) (offset: int) (rowBytes: int) (rows: int) (colors: int) (bitsPerComponent: int) =
        for y in 0 .. rows - 1 do
            let r = offset + y * rowBytes
            match bitsPerComponent with
            | 8 ->
                for i in colors .. rowBytes - 1 do
                    data.[r + i] <- data.[r + i] + data.[r + i - colors]
            | 16 ->
                let step = 2 * colors
                let mutable i = step
                while i + 1 < rowBytes do
                    let cur = (int data.[r + i] <<< 8) ||| int data.[r + i + 1]
                    let left = (int data.[r + i - step] <<< 8) ||| int data.[r + i - step + 1]
                    let v = (cur + left) &&& 0xFFFF
                    data.[r + i] <- byte (v >>> 8)
                    data.[r + i + 1] <- byte (v &&& 0xFF)
                    i <- i + 2
            | b -> unsupported (sprintf "TIFF predictor 2 with %d bits per component" b)
