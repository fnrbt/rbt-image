namespace Rbt.Image.Codecs

/// LSB-first bit reader (DEFLATE, GIF LZW, WebP VP8L): the first bit of the stream is
/// bit 0 of the first byte. Reads data[start .. fin).
///
/// Past the end it feeds zero bits; `Overrun` says how many zero bytes were fed. When
/// `strict`, feeding more than 8 zero bytes past the end raises Truncated, so a decoder
/// loop that keeps consuming cannot spin on padding.
type LsbBitReader(data: byte[], start: int, fin: int, strict: bool) =
    let fin = max start (min fin data.Length)
    let mutable pos = start
    let mutable bits = 0u
    let mutable count = 0
    let mutable overrun = 0

    new(data: byte[]) = LsbBitReader(data, 0, data.Length, true)

    /// Make at least 25 bits available.
    member _.Refill() =
        while count <= 24 do
            if pos < fin then
                bits <- bits ||| (uint32 data.[pos] <<< count)
                pos <- pos + 1
            else
                overrun <- overrun + 1
                if strict && overrun > 8 then truncated ()
            count <- count + 8

    /// The next n bits (n <= 24) without consuming them. Call Refill first.
    member _.Peek(n: int) : int = int (bits &&& ((1u <<< n) - 1u))
    member _.PeekAll : uint32 = bits

    member _.Consume(n: int) =
        bits <- bits >>> n
        count <- count - n

    /// Read n bits (0 <= n <= 24) as an unsigned value.
    member this.Read(n: int) : int =
        if n = 0 then 0
        else
            if count < n then this.Refill()
            let v = int (bits &&& ((1u <<< n) - 1u))
            bits <- bits >>> n
            count <- count - n
            v

    member this.ReadBit() : int = this.Read 1

    /// Drop the bits up to the next byte boundary.
    member _.AlignToByte() =
        let drop = count &&& 7
        bits <- bits >>> drop
        count <- count - drop

    /// Index in data of the next byte not yet consumed. Byte-aligned readers only make
    /// sense after AlignToByte; buffered whole bytes are given back.
    member _.BytePosition : int =
        let buffered = count / 8
        let real = pos - start
        let fed = real + overrun
        start + (fed - buffered) |> min fin

    /// Restart reading at a byte position (drops buffered bits).
    member _.Seek(position: int) =
        pos <- max start (min fin position)
        bits <- 0u
        count <- 0
        overrun <- 0

    member _.Overrun = overrun
    /// True when bits from beyond the end of the data have been consumed.
    member _.IsPastEnd = (pos - start + overrun) * 8 - count > (fin - start) * 8
    member _.End = fin

/// MSB-first bit reader (JPEG entropy data, TIFF/PDF LZW): the first bit of the stream
/// is bit 7 of the first byte. Reads data[start .. fin).
///
/// With `jpegMarkers`, a 0xFF 0x00 pair reads as 0xFF and any other 0xFF xx stops the
/// stream there (zero bits are fed, `Marker` gives xx); the position stays at the marker.
/// Past the end zero bits are fed; when `strict`, more than 8 zero bytes raise Truncated.
type MsbBitReader(data: byte[], start: int, fin: int, jpegMarkers: bool, strict: bool) =
    let fin = max start (min fin data.Length)
    let mutable pos = start
    let mutable bits = 0u        // next bit is bit 31
    let mutable count = 0
    let mutable overrun = 0
    let mutable marker = -1

    new(data: byte[]) = MsbBitReader(data, 0, data.Length, false, true)

    /// Make at least 25 bits available.
    member _.Refill() =
        while count <= 24 do
            let mutable b = 0
            if marker < 0 && pos < fin then
                let v = int data.[pos]
                if jpegMarkers && v = 0xFF then
                    let next = if pos + 1 < fin then int data.[pos + 1] else -1
                    if next = 0 then
                        b <- 0xFF
                        pos <- pos + 2
                    else
                        // A marker (or 0xFF fill bytes before one, or the end).
                        marker <- (if next < 0 then 0 else next)
                        overrun <- overrun + 1
                else
                    b <- v
                    pos <- pos + 1
            else
                overrun <- overrun + 1
                if strict && overrun > 8 then truncated ()
            bits <- bits ||| (uint32 b <<< (24 - count))
            count <- count + 8

    /// The next n bits (1 <= n <= 24) without consuming them. Call Refill first.
    member _.Peek(n: int) : int = int (bits >>> (32 - n))
    member _.PeekAll : uint32 = bits
    member _.Count = count

    member _.Consume(n: int) =
        bits <- bits <<< n
        count <- count - n

    /// Read n bits (0 <= n <= 24) as an unsigned value.
    member this.Read(n: int) : int =
        if n = 0 then 0
        else
            if count < n then this.Refill()
            let v = int (bits >>> (32 - n))
            bits <- bits <<< n
            count <- count - n
            v

    member this.ReadBit() : int = this.Read 1

    member _.AlignToByte() =
        let drop = count &&& 7
        bits <- bits <<< drop
        count <- count - drop

    /// Restart at a byte position: drops buffered bits and any pending marker.
    member _.Seek(position: int) =
        pos <- max start (min fin position)
        bits <- 0u
        count <- 0
        overrun <- 0
        marker <- -1

    /// Position of the next byte the reader would fetch (at a marker: the 0xFF).
    member _.Position = pos
    /// The marker byte that stopped the stream (-1 if none; 0 = end of data).
    member _.Marker = marker
    member _.Overrun = overrun
    member _.End = fin
