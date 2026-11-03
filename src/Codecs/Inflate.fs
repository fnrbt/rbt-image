namespace Rbt.Image.Codecs

open Rbt.Image

/// Result of an inflate: Output.[0 .. Length) holds the decompressed bytes.
type InflateResult =
    { Output: byte[]
      Length: int
      /// The stream ended properly (final block), or the fixed output buffer was filled.
      /// False when the input was truncated or corrupt: Output holds what was decoded.
      Complete: bool }

/// DEFLATE (RFC 1951) and zlib (RFC 1950) decompression. Used by PNG; the same entry
/// points serve PDF FlateDecode. The Adler-32 checksum is not verified (as browsers).
module Inflate =

    let private lengthBase = [| 3; 4; 5; 6; 7; 8; 9; 10; 11; 13; 15; 17; 19; 23; 27; 31; 35; 43; 51; 59; 67; 83; 99; 115; 131; 163; 195; 227; 258 |]
    let private lengthExtra = [| 0; 0; 0; 0; 0; 0; 0; 0; 1; 1; 1; 1; 2; 2; 2; 2; 3; 3; 3; 3; 4; 4; 4; 4; 5; 5; 5; 5; 0 |]
    let private distBase = [| 1; 2; 3; 4; 5; 7; 9; 13; 17; 25; 33; 49; 65; 97; 129; 193; 257; 385; 513; 769; 1025; 1537; 2049; 3073; 4097; 6145; 8193; 12289; 16385; 24577 |]
    let private distExtra = [| 0; 0; 0; 0; 1; 1; 2; 2; 3; 3; 4; 4; 5; 5; 6; 6; 7; 7; 8; 8; 9; 9; 10; 10; 11; 11; 12; 12; 13; 13 |]
    let private clOrder = [| 16; 17; 18; 0; 8; 7; 9; 6; 10; 5; 11; 4; 12; 3; 13; 2; 14; 1; 15 |]

    let private fixedLit =
        lazy (Huffman.ofLengths (Array.init 288 (fun i -> if i < 144 then 8 elif i < 256 then 9 elif i < 280 then 7 else 8)) true)
    let private fixedDist = lazy (Huffman.ofLengths (Array.create 30 5) true)

    /// Output sink: a fixed buffer (stops when full) or a growing one (up to a limit).
    type private Sink(initial: byte[], start: int, fixedLength: int, grow: bool, limit: int, ctx: DecodeContext) =
        let mutable buf = initial
        let mutable pos = start
        let fin = if grow then System.Int32.MaxValue else start + fixedLength
        member _.Buffer = buf
        member _.Pos = pos
        member _.Full = pos >= fin
        /// Make room for n more bytes; false when a fixed buffer is full.
        member _.Room(n: int) : int =
            if not grow then min n (fin - pos)
            else
                if pos + n > buf.Length then
                    if pos + n > limit then fail (LimitExceeded(sprintf "inflate output exceeds %d bytes" limit))
                    let cap = min limit (max (pos + n) (max 4096 (if buf.Length > limit / 2 then limit else buf.Length * 2)))
                    ctx.Reserve(int64 (cap - buf.Length))
                    let nb = Array.zeroCreate<byte> cap
                    System.Array.Copy(buf, nb, pos)
                    buf <- nb
                n
        member _.Put(b: byte) =
            buf.[pos] <- b
            pos <- pos + 1
        member _.Copy(dist: int, len: int) =
            let mutable s = pos - dist
            for _ in 1 .. len do
                buf.[pos] <- buf.[s]
                pos <- pos + 1
                s <- s + 1
        member _.Write(src: byte[], off: int, len: int) =
            System.Array.Copy(src, off, buf, pos, len)
            pos <- pos + len

    let private readDynamic (r: LsbBitReader) =
        let hlit = r.Read 5 + 257
        let hdist = r.Read 5 + 1
        let hclen = r.Read 4 + 4
        if hlit > 286 || hdist > 30 then invalid "inflate: bad code counts"
        let clLens = Array.zeroCreate 19
        for i in 0 .. hclen - 1 do
            clLens.[clOrder.[i]] <- r.Read 3
        let cl = Huffman.ofLengths clLens true
        let lens = Array.zeroCreate (hlit + hdist)
        let mutable i = 0
        while i < hlit + hdist do
            let sym = Huffman.decodeLsb cl r
            if sym < 16 then
                lens.[i] <- sym
                i <- i + 1
            else
                let prev, rep =
                    match sym with
                    | 16 ->
                        if i = 0 then invalid "inflate: repeat with no previous length"
                        lens.[i - 1], 3 + r.Read 2
                    | 17 -> 0, 3 + r.Read 3
                    | _ -> 0, 11 + r.Read 7
                if i + rep > hlit + hdist then invalid "inflate: code lengths overflow"
                for _ in 1 .. rep do
                    lens.[i] <- prev
                    i <- i + 1
        if lens.[256] = 0 then invalid "inflate: no end-of-block code"
        Huffman.ofLengths (Array.sub lens 0 hlit) true, Huffman.ofLengths (Array.sub lens hlit hdist) true

    /// Decode blocks until the final block or the sink is full. Returns true when done.
    let private run (data: byte[]) (r: LsbBitReader) (sink: Sink) : bool =
        let mutable final = false
        let mutable stop = false
        while not final && not stop do
            final <- r.Read 1 = 1
            match r.Read 2 with
            | 0 ->
                r.AlignToByte()
                let len = r.Read 16
                let nlen = r.Read 16
                if len <> (~~~nlen &&& 0xFFFF) then invalid "inflate: stored block length mismatch"
                let p = r.BytePosition
                let avail = min len (r.End - p)
                let n = sink.Room avail
                sink.Write(data, p, n)
                r.Seek(p + n)
                if n < len then
                    if sink.Full then stop <- true else truncated ()
            | 3 -> invalid "inflate: reserved block type"
            | t ->
                let lit, dist = if t = 1 then fixedLit.Force(), fixedDist.Force() else readDynamic r
                let mutable endOfBlock = false
                while not endOfBlock && not stop do
                    let sym = Huffman.decodeLsb lit r
                    if sym < 256 then
                        if sink.Room 1 = 1 then sink.Put(byte sym) else stop <- true
                    elif sym = 256 then endOfBlock <- true
                    else
                        let li = sym - 257
                        if li >= 29 then invalid "inflate: bad length code"
                        let len = lengthBase.[li] + r.Read lengthExtra.[li]
                        let di = Huffman.decodeLsb dist r
                        if di >= 30 then invalid "inflate: bad distance code"
                        let d = distBase.[di] + r.Read distExtra.[di]
                        if d > sink.Pos then invalid "inflate: distance too far back"
                        let n = sink.Room len
                        sink.Copy(d, n)
                        if n < len then stop <- true
            if sink.Full && not final then stop <- true
        true

    let private zlibHeader (data: byte[]) (offset: int) (length: int) =
        if length < 2 then truncated ()
        let cmf = int data.[offset]
        let flg = int data.[offset + 1]
        if cmf &&& 0x0F <> 8 || (cmf >>> 4) > 7 || ((cmf <<< 8) ||| flg) % 31 <> 0 then invalid "zlib: bad header"
        if flg &&& 0x20 <> 0 then unsupported "zlib: preset dictionary"

    let private go (data: byte[]) (offset: int) (length: int) (zlib: bool) (sink: Sink) =
        if offset < 0 || length < 0 || offset + length > data.Length then invalid "inflate: range outside the data"
        let start =
            if zlib then
                zlibHeader data offset length
                offset + 2
            else offset
        let r = LsbBitReader(data, start, offset + length, true)
        let complete =
            try run data r sink
            with DecodeFailure Truncated -> false
        complete

    /// Inflate into dst[dstOffset .. dstOffset + dstLength), stopping when it is full.
    /// Raises InvalidData on corrupt data before any output; a corrupt or truncated
    /// stream after some output returns the partial output with Complete = false.
    let into (zlib: bool) (data: byte[]) (offset: int) (length: int) (dst: byte[]) (dstOffset: int) (dstLength: int) : InflateResult =
        let sink = Sink(dst, dstOffset, dstLength, false, 0, DecodeContext())
        let complete =
            try go data offset length zlib sink
            with DecodeFailure (InvalidData _) when sink.Pos > dstOffset -> false
        { Output = dst; Length = sink.Pos - dstOffset; Complete = complete || sink.Full }

    /// Inflate into a new buffer of at most maxOutput bytes (LimitExceeded beyond),
    /// accounted against ctx.
    let toArray (ctx: DecodeContext) (zlib: bool) (data: byte[]) (offset: int) (length: int) (maxOutput: int) : InflateResult =
        let initial = min maxOutput (max 1024 (min (length * 4) (64 * 1024 * 1024)))
        ctx.Reserve(int64 initial)
        let sink = Sink(Array.zeroCreate initial, 0, 0, true, maxOutput, ctx)
        let complete =
            try go data offset length zlib sink
            with DecodeFailure (InvalidData _) when sink.Pos > 0 -> false
        { Output = sink.Buffer; Length = sink.Pos; Complete = complete }
