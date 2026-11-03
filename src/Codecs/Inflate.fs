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

    // Block-loop results.
    [<Literal>]
    let private EndOfBlock = 0
    [<Literal>]
    let private OutputFull = 1
    [<Literal>]
    let private InputEnd = 2
    [<Literal>]
    let private Corrupt = 3

    /// Decoder state between calls of the block loop. The bit buffer holds only real input
    /// bits (Count of them); bits above Count read as zero, so a table lookup near the end
    /// of the input is valid and a code longer than Count means the input is truncated.
    [<AllowNullLiteral>]
    type private State(data: byte[], start: int, fin: int, out: byte[], outStart: int, outEnd: int) =
        member val Data = data
        member val Fin = fin
        member val Pos = start with get, set
        member val Bits = 0u with get, set
        member val Count = 0 with get, set
        member val Final = false with get, set
        /// 0 = block header next, 1 = stored block, 2 = Huffman block, 3 = done.
        member val Mode = 0 with get, set
        member val Stored = 0 with get, set
        member val Lit = Unchecked.defaultof<HuffmanTable> with get, set
        member val Dist = Unchecked.defaultof<HuffmanTable> with get, set
        /// A match cut short by a full output buffer.
        member val PendLen = 0 with get, set
        member val PendDist = 0 with get, set
        member val Out = out with get, set
        member val OutStart = outStart
        member val OutPos = outStart with get, set
        member val OutEnd = outEnd with get, set
        member val Error = "" with get, set

    let private refill (s: State) =
        let data = s.Data
        let fin = s.Fin
        let mutable b = s.Bits
        let mutable c = s.Count
        let mutable p = s.Pos
        while c <= 24 && p < fin do
            b <- b ||| (uint32 data.[p] <<< c)
            p <- p + 1
            c <- c + 8
        s.Bits <- b
        s.Count <- c
        s.Pos <- p

    /// Read n (0..16) bits; Truncated when the input has fewer.
    let private take (s: State) (n: int) : int =
        if n = 0 then 0
        else
            if s.Count < n then refill s
            if s.Count < n then truncated ()
            let v = int (s.Bits &&& ((1u <<< n) - 1u))
            s.Bits <- s.Bits >>> n
            s.Count <- s.Count - n
            v

    /// Decode one symbol (slow path: code-length codes).
    let private decodeSym (s: State) (t: HuffmanTable) : int =
        if s.Count < 16 then refill s
        let bb = s.Bits
        let mutable e = t.Table.[int (bb &&& ((1u <<< t.RootBits) - 1u))]
        if e = Huffman.Invalid then invalid "inflate: invalid code"
        if e < 0 then
            let v = ~~~e
            e <- t.Table.[(v >>> 5) + int ((bb >>> t.RootBits) &&& ((1u <<< (v &&& 31)) - 1u))]
            if e < 0 then invalid "inflate: invalid code"
        let len = e &&& 0xFF
        if len > s.Count then truncated ()
        s.Bits <- bb >>> len
        s.Count <- s.Count - len
        e >>> 8

    let private readDynamic (s: State) =
        let hlit = take s 5 + 257
        let hdist = take s 5 + 1
        // Mutable: Fable inlines a single-use immutable binding, which would put the
        // bit read into the loop bound below and repeat it on every iteration.
        let mutable hclen = take s 4 + 4
        if hlit > 286 || hdist > 30 then invalid "inflate: bad code counts"
        let clLens = Array.zeroCreate 19
        for i in 0 .. hclen - 1 do
            clLens.[clOrder.[i]] <- take s 3
        let cl = Huffman.ofLengths clLens true
        let lens = Array.zeroCreate (hlit + hdist)
        let mutable i = 0
        while i < hlit + hdist do
            let sym = decodeSym s cl
            if sym < 16 then
                lens.[i] <- sym
                i <- i + 1
            else
                let prev, rep =
                    match sym with
                    | 16 ->
                        if i = 0 then invalid "inflate: repeat with no previous length"
                        lens.[i - 1], 3 + take s 2
                    | 17 -> 0, 3 + take s 3
                    | _ -> 0, 11 + take s 7
                if i + rep > hlit + hdist then invalid "inflate: code lengths overflow"
                for _ in 1 .. rep do
                    lens.[i] <- prev
                    i <- i + 1
        if lens.[256] = 0 then invalid "inflate: no end-of-block code"
        s.Lit <- Huffman.ofLengths (Array.sub lens 0 hlit) true
        s.Dist <- Huffman.ofLengths (Array.sub lens hlit hdist) true

    /// Copy a match of n bytes from dist back (dist <= op - start already checked).
    let inline private copyMatch (out: byte[]) (op: int) (dist: int) (n: int) =
        if dist >= n && n > 32 then System.Array.Copy(out, op - dist, out, op, n)
        elif dist = 1 then
            let b = out.[op - 1]
            for k in op .. op + n - 1 do
                out.[k] <- b
        else
            let src = op - dist
            for k in 0 .. n - 1 do
                out.[op + k] <- out.[src + k]

    /// The Huffman block loop: literals and matches until end of block, a full output,
    /// the end of the input or corrupt data. Works on locals; writes the state back.
    let private huffBlock (s: State) : int =
        let data = s.Data
        let fin = s.Fin
        let out = s.Out
        let oend = s.OutEnd
        let ostart = s.OutStart
        let mutable op = s.OutPos
        let mutable p = s.Pos
        let mutable bb = s.Bits
        let mutable bc = s.Count
        let lt = s.Lit.Table
        let lroot = s.Lit.RootBits
        let lmask = (1u <<< lroot) - 1u
        let dt = s.Dist.Table
        let droot = s.Dist.RootBits
        let dmask = (1u <<< droot) - 1u
        let mutable result = -1
        // Finish a pending match first.
        if s.PendLen > 0 then
            let n = min s.PendLen (oend - op)
            copyMatch out op s.PendDist n
            op <- op + n
            s.PendLen <- s.PendLen - n
            if s.PendLen > 0 then result <- OutputFull
        while result < 0 do
            if bc <= 24 then
                while bc <= 24 && p < fin do
                    bb <- bb ||| (uint32 data.[p] <<< bc)
                    p <- p + 1
                    bc <- bc + 8
            let mutable e = lt.[int (bb &&& lmask)]
            if e < 0 then
                if e = Huffman.Invalid then e <- -1
                else
                    let v = ~~~e
                    e <- lt.[(v >>> 5) + int ((bb >>> lroot) &&& ((1u <<< (v &&& 31)) - 1u))]
            if e < 0 then
                s.Error <- "inflate: invalid literal/length code"
                result <- Corrupt
            else
            let len = e &&& 0xFF
            if len > bc then result <- InputEnd
            else
            let sym = e >>> 8
            if sym < 256 then
                if op < oend then
                    out.[op] <- byte sym
                    op <- op + 1
                    bb <- bb >>> len
                    bc <- bc - len
                else result <- OutputFull
            elif sym = 256 then
                bb <- bb >>> len
                bc <- bc - len
                result <- EndOfBlock
            elif op >= oend then result <- OutputFull
            else
                bb <- bb >>> len
                bc <- bc - len
                let li = sym - 257
                if li >= 29 then
                    s.Error <- "inflate: bad length code"
                    result <- Corrupt
                else
                let ex = lengthExtra.[li]
                if bc < ex then result <- InputEnd
                else
                let mlen = lengthBase.[li] + int (bb &&& ((1u <<< ex) - 1u))
                bb <- bb >>> ex
                bc <- bc - ex
                if bc <= 24 then
                    while bc <= 24 && p < fin do
                        bb <- bb ||| (uint32 data.[p] <<< bc)
                        p <- p + 1
                        bc <- bc + 8
                let mutable d = dt.[int (bb &&& dmask)]
                if d < 0 then
                    if d = Huffman.Invalid then d <- -1
                    else
                        let v = ~~~d
                        d <- dt.[(v >>> 5) + int ((bb >>> droot) &&& ((1u <<< (v &&& 31)) - 1u))]
                if d < 0 then
                    s.Error <- "inflate: invalid distance code"
                    result <- Corrupt
                else
                let dlen = d &&& 0xFF
                if dlen > bc then result <- InputEnd
                else
                bb <- bb >>> dlen
                bc <- bc - dlen
                let di = d >>> 8
                if di >= 30 then
                    s.Error <- "inflate: bad distance code"
                    result <- Corrupt
                else
                let dex = distExtra.[di]
                if bc < dex then
                    while bc <= 24 && p < fin do
                        bb <- bb ||| (uint32 data.[p] <<< bc)
                        p <- p + 1
                        bc <- bc + 8
                if bc < dex then result <- InputEnd
                else
                let dist = distBase.[di] + int (bb &&& ((1u <<< dex) - 1u))
                bb <- bb >>> dex
                bc <- bc - dex
                if dist > op - ostart then
                    s.Error <- "inflate: distance too far back"
                    result <- Corrupt
                else
                let n = min mlen (oend - op)
                copyMatch out op dist n
                op <- op + n
                if n < mlen then
                    s.PendLen <- mlen - n
                    s.PendDist <- dist
                    result <- OutputFull
        s.OutPos <- op
        s.Pos <- p
        s.Bits <- bb
        s.Count <- bc
        result

    /// Run until the stream ends (true) or the output is full (false). Raises Truncated
    /// or InvalidData; the state keeps the output position for partial results.
    let private step (s: State) : bool =
        let mutable full = false
        while s.Mode <> 3 && not full do
            match s.Mode with
            | 0 ->
                s.Final <- take s 1 = 1
                match take s 2 with
                | 0 ->
                    let drop = s.Count &&& 7
                    s.Bits <- s.Bits >>> drop
                    s.Count <- s.Count - drop
                    let len = take s 16
                    let nlen = take s 16
                    if len <> (~~~nlen &&& 0xFFFF) then invalid "inflate: stored block length mismatch"
                    // Give back the whole bytes still in the bit buffer.
                    s.Pos <- s.Pos - s.Count / 8
                    s.Bits <- 0u
                    s.Count <- 0
                    s.Stored <- len
                    s.Mode <- 1
                | 1 ->
                    s.Lit <- fixedLit.Force()
                    s.Dist <- fixedDist.Force()
                    s.Mode <- 2
                | 2 ->
                    readDynamic s
                    s.Mode <- 2
                | _ -> invalid "inflate: reserved block type"
            | 1 ->
                let room = s.OutEnd - s.OutPos
                let avail = s.Fin - s.Pos
                let n = min s.Stored (min room avail)
                System.Array.Copy(s.Data, s.Pos, s.Out, s.OutPos, n)
                s.Pos <- s.Pos + n
                s.OutPos <- s.OutPos + n
                s.Stored <- s.Stored - n
                if s.Stored = 0 then s.Mode <- (if s.Final then 3 else 0)
                elif n = room then full <- true
                else truncated ()
            | _ ->
                match huffBlock s with
                | EndOfBlock -> s.Mode <- (if s.Final then 3 else 0)
                | OutputFull -> full <- true
                | InputEnd -> truncated ()
                | _ -> invalid s.Error
        not full

    let private zlibHeader (data: byte[]) (offset: int) (length: int) =
        if length < 2 then truncated ()
        let cmf = int data.[offset]
        let flg = int data.[offset + 1]
        if cmf &&& 0x0F <> 8 || (cmf >>> 4) > 7 || ((cmf <<< 8) ||| flg) % 31 <> 0 then invalid "zlib: bad header"
        if flg &&& 0x20 <> 0 then unsupported "zlib: preset dictionary"

    let private streamStart (data: byte[]) (offset: int) (length: int) (zlib: bool) =
        if offset < 0 || length < 0 || offset > data.Length - length then invalid "inflate: range outside the data"
        if zlib then
            zlibHeader data offset length
            offset + 2
        else offset

    /// Inflate into dst[dstOffset .. dstOffset + dstLength), stopping when it is full.
    /// Raises InvalidData on corrupt data before any output; a corrupt or truncated
    /// stream after some output returns the partial output with Complete = false.
    let into (zlib: bool) (data: byte[]) (offset: int) (length: int) (dst: byte[]) (dstOffset: int) (dstLength: int) : InflateResult =
        if dstOffset < 0 || dstLength < 0 || dstOffset > dst.Length - dstLength then invalid "inflate: output range outside the buffer"
        let start = streamStart data offset length zlib
        let s = State(data, start, offset + length, dst, dstOffset, dstOffset + dstLength)
        let complete =
            try
                step s |> ignore
                true
            with
            | DecodeFailure Truncated -> false
            | DecodeFailure (InvalidData _) when s.OutPos > dstOffset -> false
        { Output = dst; Length = s.OutPos - dstOffset; Complete = complete }

    /// Inflate into a new buffer of at most maxOutput bytes (LimitExceeded beyond),
    /// accounted against ctx.
    let toArray (ctx: DecodeContext) (zlib: bool) (data: byte[]) (offset: int) (length: int) (maxOutput: int) : InflateResult =
        let start = streamStart data offset length zlib
        let maxOutput = max 0 maxOutput
        let initial = min maxOutput (max 1024 (min (length * 4) (64 * 1024 * 1024)))
        ctx.Reserve(int64 initial)
        let s = State(data, start, offset + length, Array.zeroCreate initial, 0, initial)
        let complete =
            try
                while not (step s) do
                    // Output full: grow.
                    let buf = s.Out
                    if buf.Length >= maxOutput then fail (LimitExceeded(sprintf "inflate output exceeds %d bytes" maxOutput))
                    let cap = if buf.Length > maxOutput / 2 then maxOutput else max 4096 (buf.Length * 2)
                    ctx.Reserve(int64 (cap - buf.Length))
                    let nb = Array.zeroCreate<byte> cap
                    System.Array.Copy(buf, nb, s.OutPos)
                    s.Out <- nb
                    s.OutEnd <- cap
                true
            with
            | DecodeFailure Truncated -> false
            | DecodeFailure (InvalidData _) when s.OutPos > 0 -> false
        { Output = s.Out; Length = s.OutPos; Complete = complete }
