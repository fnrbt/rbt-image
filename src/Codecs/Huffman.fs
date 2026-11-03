namespace Rbt.Image.Codecs

/// A canonical Huffman code as a two-level lookup table, decodable from an MSB-first
/// stream (JPEG) or an LSB-first stream (DEFLATE, VP8L: code bits packed MSB of the code
/// first, so the table is indexed by bit-reversed codes).
///
/// Table entry: >= 0 is (symbol <<< 8) ||| length; Invalid marks a code that is not
/// assigned (incomplete code); other negative values link to a second-level table
/// (~(base <<< 5 ||| subBits)).
type HuffmanTable =
    { RootBits: int
      MaxLength: int
      LsbFirst: bool
      Table: int[]
      /// Number of symbols with a code.
      Symbols: int }

module Huffman =
    [<Literal>]
    let Invalid = -2147483648

    [<Literal>]
    let MaxCodeLength = 16

    let inline private reverse (code: int) (len: int) =
        let mutable c = code
        let mutable r = 0
        for _ in 1 .. len do
            r <- (r <<< 1) ||| (c &&& 1)
            c <- c >>> 1
        r

    /// Build from JPEG-style counts (counts.[l] = number of codes of length l, 1..16)
    /// and the symbols in increasing code order. Raises InvalidData on an over-
    /// subscribed code; an incomplete code is allowed (unused codes decode as invalid).
    let ofCounts (counts: int[]) (symbols: int[]) (lsbFirst: bool) : HuffmanTable =
        let mutable maxLen = 0
        let mutable total = 0
        for l in 1 .. min (counts.Length - 1) MaxCodeLength do
            if counts.[l] > 0 then maxLen <- l
            total <- total + counts.[l]
        if total > symbols.Length then invalid "huffman: more codes than symbols"
        if total = 0 then
            { RootBits = 1; MaxLength = 0; LsbFirst = lsbFirst; Table = [| Invalid; Invalid |]; Symbols = 0 }
        else
        let root = min maxLen 10
        let subBits = maxLen - root
        // Assign canonical codes.
        let codes = Array.zeroCreate total
        let lens = Array.zeroCreate total
        let mutable code = 0
        let mutable k = 0
        for l in 1 .. maxLen do
            for _ in 1 .. counts.[l] do
                if code >= (1 <<< l) then invalid "huffman: oversubscribed code"
                codes.[k] <- code
                lens.[k] <- l
                code <- code + 1
                k <- k + 1
            code <- code <<< 1
        // Count second-level tables (one per root prefix of a long code).
        let prefixOf i =
            let c = codes.[i]
            let l = lens.[i]
            let p = c >>> (l - root)
            if lsbFirst then reverse p root else p
        let linkIndex = Array.create (1 <<< root) -1
        let mutable nLinks = 0
        if subBits > 0 then
            for i in 0 .. total - 1 do
                if lens.[i] > root then
                    let p = prefixOf i
                    if linkIndex.[p] < 0 then
                        linkIndex.[p] <- nLinks
                        nLinks <- nLinks + 1
        let rootSize = 1 <<< root
        let subSize = 1 <<< subBits
        let table = Array.create (rootSize + nLinks * subSize) Invalid
        for p in 0 .. rootSize - 1 do
            if linkIndex.[p] >= 0 then
                table.[p] <- ~~~(((rootSize + linkIndex.[p] * subSize) <<< 5) ||| subBits)
        for i in 0 .. total - 1 do
            let c = codes.[i]
            let l = lens.[i]
            let entry = (symbols.[i] <<< 8) ||| l
            if l <= root then
                let fill = 1 <<< (root - l)
                if lsbFirst then
                    let r = reverse c l
                    for j in 0 .. fill - 1 do
                        table.[r ||| (j <<< l)] <- entry
                else
                    let b = c <<< (root - l)
                    for j in 0 .. fill - 1 do
                        table.[b + j] <- entry
            else
                let p = prefixOf i
                let baseIx = rootSize + linkIndex.[p] * subSize
                let rest = l - root
                let low = c &&& ((1 <<< rest) - 1)
                let fill = 1 <<< (maxLen - l)
                if lsbFirst then
                    let r = reverse low rest
                    for j in 0 .. fill - 1 do
                        table.[baseIx + (r ||| (j <<< rest))] <- entry
                else
                    let b = low <<< (maxLen - l)
                    for j in 0 .. fill - 1 do
                        table.[baseIx + b + j] <- entry
        { RootBits = root; MaxLength = maxLen; LsbFirst = lsbFirst; Table = table; Symbols = total }

    /// Build from code lengths per symbol (0 = no code), codes assigned in symbol order
    /// within each length (DEFLATE, VP8L).
    let ofLengths (lengths: int[]) (lsbFirst: bool) : HuffmanTable =
        let counts = Array.zeroCreate (MaxCodeLength + 1)
        for l in lengths do
            if l < 0 || l > MaxCodeLength then invalid "huffman: code length out of range"
            if l > 0 then counts.[l] <- counts.[l] + 1
        let offsets = Array.zeroCreate (MaxCodeLength + 2)
        for l in 1 .. MaxCodeLength do
            offsets.[l + 1] <- offsets.[l] + counts.[l]
        let total = offsets.[MaxCodeLength + 1]
        let symbols = Array.zeroCreate total
        for s in 0 .. lengths.Length - 1 do
            let l = lengths.[s]
            if l > 0 then
                symbols.[offsets.[l]] <- s
                offsets.[l] <- offsets.[l] + 1
        ofCounts counts symbols lsbFirst

    /// A code with a single symbol that takes no bits (VP8L "simple" codes).
    let single (symbol: int) (lsbFirst: bool) : HuffmanTable =
        { RootBits = 1; MaxLength = 0; LsbFirst = lsbFirst; Table = [| symbol <<< 8; symbol <<< 8 |]; Symbols = 1 }

    /// Decode one symbol from an LSB-first reader. Raises InvalidData on an unassigned code.
    let decodeLsb (t: HuffmanTable) (r: LsbBitReader) : int =
        r.Refill()
        let e = t.Table.[r.Peek t.RootBits]
        if e >= 0 then
            r.Consume(e &&& 0xFF)
            e >>> 8
        elif e = Invalid then invalid "huffman: invalid code"
        else
            let v = ~~~e
            let sub = v &&& 31
            let bits = r.Peek(t.RootBits + sub)
            let e2 = t.Table.[(v >>> 5) + (bits >>> t.RootBits)]
            if e2 < 0 then invalid "huffman: invalid code"
            r.Consume(e2 &&& 0xFF)
            e2 >>> 8

    /// Decode one symbol from an MSB-first reader. Raises InvalidData on an unassigned code.
    let decodeMsb (t: HuffmanTable) (r: MsbBitReader) : int =
        r.Refill()
        let e = t.Table.[r.Peek t.RootBits]
        if e >= 0 then
            r.Consume(e &&& 0xFF)
            e >>> 8
        elif e = Invalid then invalid "huffman: invalid code"
        else
            let v = ~~~e
            let sub = v &&& 31
            let bits = r.Peek(t.RootBits + sub)
            let e2 = t.Table.[(v >>> 5) + (bits &&& ((1 <<< sub) - 1))]
            if e2 < 0 then invalid "huffman: invalid code"
            r.Consume(e2 &&& 0xFF)
            e2 >>> 8
