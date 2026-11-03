namespace Rbt.Image.Codecs

/// Row predictors: PNG filters (also PDF Flate/LZW predictors 10..15, which are the same
/// algorithm with a filter-type byte per row) and TIFF predictor 2.
module Predictors =

    let inline private paeth (a: int) (b: int) (c: int) =
        let p = a + b - c
        let pa = abs (p - a)
        let pb = abs (p - b)
        let pc = abs (p - c)
        if pa <= pb && pa <= pc then a elif pb <= pc then b else c

    /// Undo PNG filter `filter` (0 None, 1 Sub, 2 Up, 3 Average, 4 Paeth) in place on
    /// row[rowOffset .. rowOffset + length). `prev` holds the previous unfiltered row at
    /// prevOffset, or prevOffset < 0 for the first row (treated as zeros). bpp is the
    /// number of bytes per complete pixel, at least 1. Raises InvalidData for another filter.
    let unfilterRow (filter: int) (row: byte[]) (rowOffset: int) (prev: byte[]) (prevOffset: int) (length: int) (bpp: int) =
        let hasPrev = prevOffset >= 0
        match filter with
        | 0 -> ()
        | 1 ->
            for i in bpp .. length - 1 do
                row.[rowOffset + i] <- row.[rowOffset + i] + row.[rowOffset + i - bpp]
        | 2 ->
            if hasPrev then
                for i in 0 .. length - 1 do
                    row.[rowOffset + i] <- row.[rowOffset + i] + prev.[prevOffset + i]
        | 3 ->
            for i in 0 .. length - 1 do
                let left = if i >= bpp then int row.[rowOffset + i - bpp] else 0
                let up = if hasPrev then int prev.[prevOffset + i] else 0
                row.[rowOffset + i] <- row.[rowOffset + i] + byte ((left + up) >>> 1)
        | 4 ->
            for i in 0 .. length - 1 do
                let a = if i >= bpp then int row.[rowOffset + i - bpp] else 0
                let b = if hasPrev then int prev.[prevOffset + i] else 0
                let c = if hasPrev && i >= bpp then int prev.[prevOffset + i - bpp] else 0
                row.[rowOffset + i] <- row.[rowOffset + i] + byte (paeth a b c)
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
