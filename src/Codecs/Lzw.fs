namespace Rbt.Image.Codecs

/// Which LZW dialect: GIF (LSB-first, variable minimum code size, width grows when the
/// next code reaches 2^width) or TIFF / PDF LZWDecode (MSB-first, 8-bit symbols, and with
/// EarlyChange the width grows one code earlier).
type LzwVariant =
    { MsbFirst: bool
      /// Bits per literal symbol: GIF's minimum code size (1..8, 1 behaves as 2), 8 for TIFF/PDF.
      MinCodeSize: int
      /// TIFF and PDF's default (EarlyChange = 1).
      EarlyChange: bool }

    static member Gif(minCodeSize: int) = { MsbFirst = false; MinCodeSize = minCodeSize; EarlyChange = false }
    static member Tiff = { MsbFirst = true; MinCodeSize = 8; EarlyChange = true }
    static member Pdf(earlyChange: bool) = { MsbFirst = true; MinCodeSize = 8; EarlyChange = earlyChange }

type LzwResult =
    { /// Bytes written.
      Length: int
      /// An end-of-information code was read (or the output was filled).
      Complete: bool }

module Lzw =
    [<Literal>]
    let private MaxCodes = 4096

    /// Decode data[offset .. offset + length) into dst[dstOffset .. dstOffset + dstLength).
    /// Stops at the end code, at the end of the input, when dst is full, or at an invalid
    /// code (what was decoded so far stays, as browsers show a damaged GIF).
    let into (variant: LzwVariant) (data: byte[]) (offset: int) (length: int)
             (dst: byte[]) (dstOffset: int) (dstLength: int) : LzwResult =
        let minSize = if variant.MsbFirst then variant.MinCodeSize else max 2 variant.MinCodeSize
        if minSize < 1 || minSize > 11 then invalid "lzw: bad minimum code size"
        let clear = 1 <<< minSize
        let eoi = clear + 1
        let prefix = Array.zeroCreate<int> MaxCodes
        let suffix = Array.zeroCreate<byte> MaxCodes
        let first = Array.zeroCreate<byte> MaxCodes
        let lens = Array.zeroCreate<int> MaxCodes
        for i in 0 .. clear - 1 do
            suffix.[i] <- byte (i &&& 0xFF)
            first.[i] <- byte (i &&& 0xFF)
            lens.[i] <- 1
        let fin = dstOffset + dstLength
        let mutable out = dstOffset
        let mutable width = minSize + 1
        let mutable next = eoi + 1
        let mutable prev = -1
        let mutable fin' = false
        let mutable complete = false
        let early = if variant.EarlyChange then 1 else 0
        let lsb = if variant.MsbFirst then Unchecked.defaultof<LsbBitReader> else LsbBitReader(data, offset, offset + length, false)
        let msb = if variant.MsbFirst then MsbBitReader(data, offset, offset + length, false, false) else Unchecked.defaultof<MsbBitReader>
        let totalBits = length * 8
        let mutable consumed = 0
        /// Write the string for `code` at out (clipped to dst).
        let emit (code: int) =
            let n = lens.[code]
            let mutable c = code
            let mutable p = out + n - 1
            while p >= out do
                if p < fin then dst.[p] <- suffix.[c]
                c <- prefix.[c]
                p <- p - 1
            out <- min fin (out + n)
        while not fin' do
            if consumed + width > totalBits then fin' <- true
            else
            let code = if variant.MsbFirst then msb.Read width else lsb.Read width
            consumed <- consumed + width
            if code = clear then
                width <- minSize + 1
                next <- eoi + 1
                prev <- -1
            elif code = eoi then
                complete <- true
                fin' <- true
            elif prev < 0 then
                if code >= clear then fin' <- true   // must start with a literal
                else
                    emit code
                    prev <- code
            else
                if code > next || (code = next && next >= MaxCodes) then fin' <- true
                else
                    let firstChar = if code < next then first.[code] else first.[prev]
                    if next < MaxCodes then
                        prefix.[next] <- prev
                        suffix.[next] <- firstChar
                        first.[next] <- first.[prev]
                        lens.[next] <- lens.[prev] + 1
                        next <- next + 1
                    emit code
                    prev <- code
                    if next + early >= (1 <<< width) && width < 12 then width <- width + 1
            if out >= fin then
                complete <- true
                fin' <- true
        { Length = out - dstOffset; Complete = complete }

    /// Decode into a new buffer of at most maxOutput bytes (accounted against ctx).
    let toArray (ctx: DecodeContext) (variant: LzwVariant) (data: byte[]) (offset: int) (length: int) (maxOutput: int) : byte[] * LzwResult =
        // LZW expands at most 4096x per... bounded by the code count: each code yields
        // at most 4096 bytes. Size the buffer from the input, capped by maxOutput.
        let bound = int (min (int64 maxOutput) ((int64 length * 8L / 9L + 1L) * 4096L))
        let dst = ctx.AllocBytes(int64 bound)
        let res = into variant data offset length dst 0 bound
        Array.sub dst 0 res.Length, res
