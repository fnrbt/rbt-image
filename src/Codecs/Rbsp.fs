namespace Rbt.Image.Codecs

open System

/// MSB-first bit reader with Exp-Golomb codes, over a raw byte sequence payload (RBSP) as H.264 and
/// HEVC define them (emulation prevention bytes already removed, see `Nal.unescape`).
/// Reads data[start .. fin). Reading past the end raises Truncated.
type RbspReader(data: byte[], start: int, fin: int) =
    let fin = max start (min fin data.Length)
    let mutable pos = start      // byte holding the next bit
    let mutable bit = 0          // bits already consumed from data[pos], 0..7

    new(data: byte[]) = RbspReader(data, 0, data.Length)

    /// Bits not yet read.
    member _.BitsLeft : int64 = int64 (fin - pos) * 8L - int64 bit

    /// True when the next bit is at a byte boundary.
    member _.IsByteAligned = bit = 0

    /// Index in data of the byte holding the next bit (the next byte once aligned).
    member _.BytePosition = pos

    /// Index in data of the end of the readable range.
    member _.End = fin

    member _.ReadBit() : int =
        if pos >= fin then truncated ()
        let v = (int data.[pos] >>> (7 - bit)) &&& 1
        bit <- bit + 1
        if bit = 8 then
            bit <- 0
            pos <- pos + 1
        v

    member this.ReadFlag() : bool = this.ReadBit() = 1

    /// u(n), 0 <= n <= 31.
    member this.ReadBits(n: int) : int =
        if n < 0 || n > 31 then invalid "rbsp: bit count"
        if this.BitsLeft < int64 n then truncated ()
        let mutable v = 0
        let mutable left = n
        while left > 0 do
            let take = min left (8 - bit)
            let b = (int data.[pos] >>> (8 - bit - take)) &&& ((1 <<< take) - 1)
            v <- (v <<< take) ||| b
            bit <- bit + take
            left <- left - take
            if bit = 8 then
                bit <- 0
                pos <- pos + 1
        v

    /// u(32).
    member this.ReadUInt32() : uint32 =
        let hi = this.ReadBits 16
        let lo = this.ReadBits 16
        (uint32 hi <<< 16) ||| uint32 lo

    /// u(n) for n up to 62.
    member this.ReadBits64(n: int) : int64 =
        if n < 0 || n > 62 then invalid "rbsp: bit count"
        let mutable v = 0L
        let mutable left = n
        while left > 0 do
            let take = min left 16
            v <- (v <<< take) ||| int64 (this.ReadBits take)
            left <- left - take
        v

    member this.Skip(n: int64) =
        if n < 0L || this.BitsLeft < n then truncated ()
        let total = int64 bit + n
        pos <- pos + int (total / 8L)
        bit <- int (total % 8L)

    /// ue(v) restricted to values below 2^31 - 1 (the syntax elements of HEVC fit).
    member this.ReadUe() : int =
        let mutable zeros = 0
        while this.ReadBit() = 0 do
            zeros <- zeros + 1
            if zeros > 30 then invalid "rbsp: Exp-Golomb code too long"
        if zeros = 0 then 0 else (1 <<< zeros) - 1 + this.ReadBits zeros

    /// se(v).
    member this.ReadSe() : int =
        let k = this.ReadUe()
        if k &&& 1 = 1 then (k + 1) / 2 else -(k / 2)

    /// ue(v) checked against an inclusive range.
    member this.ReadUeRange(name: string, lo: int, hi: int) : int =
        let v = this.ReadUe()
        if v < lo || v > hi then invalid (sprintf "hevc: %s %d out of range %d..%d" name v lo hi)
        v

    member this.ReadSeRange(name: string, lo: int, hi: int) : int =
        let v = this.ReadSe()
        if v < lo || v > hi then invalid (sprintf "hevc: %s %d out of range %d..%d" name v lo hi)
        v

    /// Drop the bits up to the next byte boundary.
    member _.AlignToByte() =
        if bit <> 0 then
            bit <- 0
            pos <- pos + 1

    /// more_rbsp_data(): true when there is data before the rbsp_trailing_bits (the last 1 bit
    /// of the payload and the zero bits after it).
    member _.MoreRbspData() : bool =
        let mutable last = fin - 1
        while last >= pos && data.[last] = 0uy do
            last <- last - 1
        if last < pos then false
        else
            let b = int data.[last]
            let mutable tz = 0
            while (b >>> tz) &&& 1 = 0 do
                tz <- tz + 1
            // Position of the trailing 1 bit, counted in bits from the start of data[last].
            let stopBit = 7 - tz
            if last > pos then true else bit < stopBit

/// One NAL unit in the source bytes. Start and End delimit the whole unit including its 2-byte header.
type NalUnit =
    { /// nal_unit_type (6 bits).
      Type: int
      LayerId: int
      /// TemporalId (nuh_temporal_id_plus1 - 1).
      TemporalId: int
      Start: int
      End: int }
    /// First byte after the NAL unit header.
    member n.PayloadStart = n.Start + 2

/// The RBSP of a NAL unit and where emulation prevention bytes were removed.
type Rbsp =
    { Data: byte[]
      /// Positions, in the escaped payload (counted from the first byte after the NAL header), of
      /// the removed 0x03 bytes. Slice entry point offsets count these bytes.
      Removed: int[] }

module Nal =
    [<Literal>]
    let Vps = 32
    [<Literal>]
    let Sps = 33
    [<Literal>]
    let Pps = 34
    [<Literal>]
    let Aud = 35
    [<Literal>]
    let Eos = 36
    [<Literal>]
    let Eob = 37
    [<Literal>]
    let PrefixSei = 39
    [<Literal>]
    let SuffixSei = 40

    let isIrap (t: int) = t >= 16 && t <= 23
    let isIdr (t: int) = t = 19 || t = 20
    let isSlice (t: int) = t <= 9 || (t >= 16 && t <= 21)

    /// Parse the 2-byte NAL unit header at data[pos]; the unit is data[pos .. fin).
    let header (data: byte[]) (pos: int) (fin: int) : NalUnit =
        if fin - pos < 2 then invalid "hevc: NAL unit shorter than its header"
        let b0 = int data.[pos]
        let b1 = int data.[pos + 1]
        if b0 &&& 0x80 <> 0 then invalid "hevc: forbidden_zero_bit set"
        let tid = (b1 &&& 7) - 1
        if tid < 0 then invalid "hevc: nuh_temporal_id_plus1 is zero"
        { Type = (b0 >>> 1) &&& 0x3F
          LayerId = ((b0 &&& 1) <<< 5) ||| (b1 >>> 3)
          TemporalId = tid
          Start = pos
          End = fin }

    /// Split data[start .. fin) into NAL units that each carry a big-endian length of lengthSize
    /// bytes (HEIF / ISOBMFF sample format).
    let splitLengthPrefixed (data: byte[]) (start: int) (fin: int) (lengthSize: int) : NalUnit list =
        if lengthSize < 1 || lengthSize > 4 then invalid "hevc: NAL length size"
        if start < 0 || fin > data.Length || start > fin then truncated ()
        let acc = ResizeArray<NalUnit>()
        let mutable pos = start
        while pos < fin do
            if fin - pos < lengthSize then invalid "hevc: truncated NAL length"
            let mutable len = 0L
            for i in 0 .. lengthSize - 1 do
                len <- (len <<< 8) ||| int64 data.[pos + i]
            pos <- pos + lengthSize
            if len > int64 (fin - pos) then invalid "hevc: NAL unit exceeds the data"
            // A zero length (padding some writers leave after the last unit) holds no unit.
            if len = 1L then invalid "hevc: NAL unit shorter than its header"
            if len > 0L then acc.Add(header data pos (pos + int len))
            pos <- pos + int len
        List.ofSeq acc

    /// Split an Annex B byte stream (start codes 00 00 01) into NAL units.
    let splitAnnexB (data: byte[]) (start: int) (fin: int) : NalUnit list =
        if start < 0 || fin > data.Length || start > fin then truncated ()
        let acc = ResizeArray<NalUnit>()
        let startCodeAt p = p + 3 <= fin && data.[p] = 0uy && data.[p + 1] = 0uy && data.[p + 2] = 1uy
        let mutable p = start
        while p < fin && not (startCodeAt p) do
            p <- p + 1
        while p < fin do
            let begin' = p + 3
            let mutable q = begin'
            while q < fin && not (startCodeAt q) do
                q <- q + 1
            // Trailing zero bytes belong to the next start code or the stream, not the NAL unit.
            let mutable e = q
            while e > begin' && data.[e - 1] = 0uy do
                e <- e - 1
            if e - begin' >= 2 then acc.Add(header data begin' e)
            p <- q
        List.ofSeq acc

    /// The RBSP of the NAL unit payload data[start .. fin): emulation prevention bytes
    /// (00 00 03 -> 00 00) removed. The allocation is accounted in ctx.
    let unescape (ctx: DecodeContext) (data: byte[]) (start: int) (fin: int) : Rbsp =
        if start < 0 || fin > data.Length || start > fin then truncated ()
        let out = ctx.AllocBytes(int64 (fin - start))
        let removed = ResizeArray<int>()
        let mutable n = 0
        let mutable zeros = 0
        for i in start .. fin - 1 do
            let b = data.[i]
            if zeros >= 2 && b = 3uy then
                removed.Add(i - start)
                zeros <- 0
            else
                out.[n] <- b
                n <- n + 1
                zeros <- if b = 0uy then zeros + 1 else 0
        { Data = (if n = out.Length then out else Array.sub out 0 n)
          Removed = removed.ToArray() }
