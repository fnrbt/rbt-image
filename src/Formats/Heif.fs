/// HEIF container (ISO/IEC 23008-12 on ISOBMFF, ISO/IEC 14496-12): the boxes of a still image
/// file: ftyp, meta with hdlr, pitm, iinf/infe, iloc (versions 0-2, construction methods 0 and 1),
/// iref, iprp (ipco, ipma) and the properties ispe, hvcC, irot, imir, clap, colr, pixi and auxC.
/// Item data is addressed as ranges of the source bytes (copied only when an item has several
/// extents). Every malformed structure raises DecodeFailure; nothing indexes outside the data.
module Rbt.Image.Formats.Heif

open Rbt.Image
open Rbt.Image.Codecs

/// A box in the source bytes: Start is its first byte, Payload the first byte after its header,
/// End the first byte after the box.
type Box = { Type: string; Start: int; Payload: int; End: int }

type Item =
    { Id: int
      /// Four character item type: hvc1, grid, iovl, iden, Exif, mime, av01, jpeg, ...
      Type: string
      Name: string
      /// Hidden items (flag 1 of infe) are not meant for display (thumbnails, tiles of a grid, ...).
      Hidden: bool
      ProtectionIndex: int }

type Extent = { Offset: int64; Length: int64 }

type ItemLocation =
    { ItemId: int
      /// 0 file offset, 1 idat offset, 2 item offset.
      ConstructionMethod: int
      DataReferenceIndex: int
      BaseOffset: int64
      Extents: Extent[] }

type ItemReference =
    { Type: string
      From: int
      To: int[] }

/// Clean aperture: the visible region as rationals (width, height, centre offsets).
type CleanAperture =
    { WidthN: int64
      WidthD: int64
      HeightN: int64
      HeightD: int64
      HorizOffN: int64
      HorizOffD: int64
      VertOffN: int64
      VertOffD: int64 }

type Colour =
    /// colr nclx: colour primaries, transfer characteristics, matrix coefficients (ISO/IEC 23091-2), full range.
    | Nclx of primaries: int * transfer: int * matrix: int * fullRange: bool
    /// colr rICC / prof: the ICC profile at data[start .. start + length).
    | Icc of start: int * length: int
    | OtherColour of string

type Property =
    | Ispe of width: int * height: int
    | HvcC of Hevc.HvcConfig
    /// Rotation anticlockwise in units of 90 degrees (0..3).
    | Irot of int
    /// Mirror axis bit as stored. libheif flips top and bottom for 0 and left and right for 1.
    | Imir of int
    | Clap of CleanAperture
    | Colr of Colour
    /// Bits per channel.
    | Pixi of int[]
    /// auxiliary type URN and the subtype bytes' length.
    | AuxC of urn: string
    | Other of string

/// A property association of one item: the (1-based) property index and whether it is essential.
type Association = { Index: int; Essential: bool }

type Heif =
    { MajorBrand: string
      MinorVersion: uint32
      CompatibleBrands: string list
      /// meta handler type: pict for images.
      HandlerType: string
      PrimaryItem: int
      Items: Item[]
      ItemById: Map<int, Item>
      Locations: Map<int, ItemLocation>
      References: ItemReference[]
      /// ipco children in order; ipma indices are 1-based into this array.
      Properties: Property[]
      Associations: Map<int, Association[]>
      /// The idat payload range (start, end) when present.
      Idat: (int * int) option
      /// Number of top-level boxes seen (including those skipped).
      TopLevelBoxes: int }

/// A contiguous piece of bytes: Data[Start .. End).
type Slice = { Data: byte[]; Start: int; End: int }

// ---------------------------------------------------------------------------------
// Box reading.

let private fourcc (data: byte[]) (pos: int) : string =
    Bytes.ensure data pos 4
    String.init 4 (fun i -> string (char data.[pos + i]))

let private u64be (data: byte[]) (pos: int) : int64 =
    let hi = Bytes.u32be data pos
    let lo = Bytes.u32be data (pos + 4)
    if hi >= 0x80000000u then invalid "heif: 64-bit value out of range"
    (int64 hi <<< 32) ||| int64 lo

/// Read the box header at pos; the box must lie inside [pos, limit).
let readBox (data: byte[]) (pos: int) (limit: int) (topLevel: bool) : Box =
    if limit - pos < 8 then (if topLevel then truncated () else invalid "heif: box header does not fit")
    let size32 = Bytes.u32be data pos
    let typ = fourcc data (pos + 4)
    let mutable header = 8
    let mutable size = int64 size32
    if size32 = 1u then
        size <- u64be data (pos + 8)
        header <- 16
    elif size32 = 0u then size <- int64 (limit - pos)
    if typ = "uuid" then header <- header + 16
    if size < int64 header then invalid (sprintf "heif: box '%s' size %d" typ size)
    if size > int64 (limit - pos) then
        if topLevel then truncated () else invalid (sprintf "heif: box '%s' overruns its parent" typ)
    { Type = typ; Start = pos; Payload = pos + header; End = pos + int size }

/// The boxes in [start, fin).
let private boxesIn (data: byte[]) (start: int) (fin: int) : Box list =
    let acc = ResizeArray<Box>()
    let mutable pos = start
    while pos < fin do
        let b = readBox data pos fin false
        acc.Add b
        pos <- b.End
    List.ofSeq acc

/// Version and flags of a FullBox; returns (version, flags, payload start of the content).
let private fullBox (data: byte[]) (b: Box) : int * int * int =
    if b.End - b.Payload < 4 then invalid (sprintf "heif: box '%s' too short" b.Type)
    let v = Bytes.u8 data b.Payload
    let flags = (Bytes.u8 data (b.Payload + 1) <<< 16) ||| Bytes.u16be data (b.Payload + 2)
    v, flags, b.Payload + 4

/// A cursor reading inside one box: every read is checked against the box end.
type private Cursor(data: byte[], start: int, fin: int) =
    let mutable pos = start
    member _.Pos = pos
    member _.End = fin
    member _.Left = fin - pos
    member _.Need(n: int) = if n < 0 || fin - pos < n then invalid "heif: box content too short"
    member this.U8() : int =
        this.Need 1
        let v = int data.[pos]
        pos <- pos + 1
        v
    member this.U16() : int =
        this.Need 2
        let v = Bytes.u16be data pos
        pos <- pos + 2
        v
    member this.U32() : uint32 =
        this.Need 4
        let v = Bytes.u32be data pos
        pos <- pos + 4
        v
    member this.I32() : int = int (this.U32())
    member this.Skip(n: int) =
        this.Need n
        pos <- pos + n
    /// Unsigned integer of 0, 4 or 8 bytes (iloc fields).
    member this.UN(size: int) : int64 =
        match size with
        | 0 -> 0L
        | 4 -> int64 (this.U32())
        | 8 ->
            this.Need 8
            let v = u64be data pos
            pos <- pos + 8
            v
        | _ -> invalid "heif: field size"
    /// Null-terminated string (or the rest of the box when unterminated).
    member this.CString() : string =
        let s = pos
        while pos < fin && data.[pos] <> 0uy do
            pos <- pos + 1
        let str = String.init (pos - s) (fun i -> string (char data.[s + i]))
        if pos < fin then pos <- pos + 1
        str

// ---------------------------------------------------------------------------------
// Boxes of meta.

let private parseIinf (data: byte[]) (b: Box) : Item[] =
    let v, _, p = fullBox data b
    let c = Cursor(data, p, b.End)
    let count = if v = 0 then c.U16() else int (c.U32())
    let kids = boxesIn data c.Pos b.End
    let items = ResizeArray<Item>()
    for k in kids do
        if k.Type = "infe" then
            let ver, flags, q = fullBox data k
            let ic = Cursor(data, q, k.End)
            if ver <= 1 then
                let id = ic.U16()
                let prot = ic.U16()
                let name = ic.CString()
                items.Add { Id = id; Type = "hvc1"; Name = name; Hidden = flags &&& 1 <> 0; ProtectionIndex = prot }
            elif ver = 2 || ver = 3 then
                let id = if ver = 2 then ic.U16() else int (ic.U32())
                let prot = ic.U16()
                ic.Need 4
                let typ = fourcc data ic.Pos
                ic.Skip 4
                let name = ic.CString()
                items.Add { Id = id; Type = typ; Name = name; Hidden = flags &&& 1 <> 0; ProtectionIndex = prot }
            else unsupported (sprintf "heif: infe version %d" ver)
    if items.Count > count then invalid "heif: more infe boxes than the iinf count"
    items.ToArray()

let private parseIloc (data: byte[]) (b: Box) : ItemLocation list =
    let v, _, p = fullBox data b
    if v > 2 then unsupported (sprintf "heif: iloc version %d" v)
    let c = Cursor(data, p, b.End)
    let sizes1 = c.U8()
    let sizes2 = c.U8()
    let offsetSize = sizes1 >>> 4
    let lengthSize = sizes1 &&& 15
    let baseSize = sizes2 >>> 4
    let indexSize = if v = 1 || v = 2 then sizes2 &&& 15 else 0
    let valid s = s = 0 || s = 4 || s = 8
    if not (valid offsetSize && valid lengthSize && valid baseSize && valid indexSize) then invalid "heif: iloc field sizes"
    let itemCount = if v < 2 then int64 (c.U16()) else int64 (c.U32())
    // Each item takes at least 6 bytes: a count beyond the box is damage, not work.
    if itemCount * 6L > int64 c.Left then invalid "heif: iloc item count exceeds the box"
    let result = ResizeArray<ItemLocation>()
    for _ in 1L .. itemCount do
        let id = if v < 2 then c.U16() else int (c.U32())
        let meth = if v = 1 || v = 2 then c.U16() &&& 15 else 0
        let dref = c.U16()
        let baseOffset = c.UN baseSize
        let extentCount = c.U16()
        if int64 extentCount * int64 (indexSize + offsetSize + lengthSize) > int64 c.Left then
            invalid "heif: iloc extent count exceeds the box"
        let extents =
            Array.init extentCount (fun _ ->
                c.UN indexSize |> ignore
                let off = c.UN offsetSize
                let len = c.UN lengthSize
                { Offset = off; Length = len })
        result.Add { ItemId = id; ConstructionMethod = meth; DataReferenceIndex = dref; BaseOffset = baseOffset; Extents = extents }
    List.ofSeq result

let private parseIref (data: byte[]) (b: Box) : ItemReference[] =
    let v, _, p = fullBox data b
    if v > 1 then unsupported (sprintf "heif: iref version %d" v)
    let acc = ResizeArray<ItemReference>()
    for k in boxesIn data p b.End do
        let c = Cursor(data, k.Payload, k.End)
        let from = if v = 0 then c.U16() else int (c.U32())
        let n = c.U16()
        if int64 n * (if v = 0 then 2L else 4L) > int64 c.Left then invalid "heif: iref count exceeds the box"
        let toIds = Array.init n (fun _ -> if v = 0 then c.U16() else int (c.U32()))
        acc.Add { Type = k.Type; From = from; To = toIds }
    acc.ToArray()

let private parseProperty (data: byte[]) (b: Box) : Property =
    match b.Type with
    | "ispe" ->
        let _, _, p = fullBox data b
        let c = Cursor(data, p, b.End)
        let w = c.U32()
        let h = c.U32()
        if w > 0x7FFFFFFFu || h > 0x7FFFFFFFu then invalid "heif: ispe size out of range"
        Ispe(int w, int h)
    | "hvcC" -> HvcC(Hevc.parseHvcC data b.Payload b.End)
    | "irot" ->
        let c = Cursor(data, b.Payload, b.End)
        Irot(c.U8() &&& 3)
    | "imir" ->
        let c = Cursor(data, b.Payload, b.End)
        Imir(c.U8() &&& 1)
    | "clap" ->
        let c = Cursor(data, b.Payload, b.End)
        let n () = int64 (c.U32())
        let s () = int64 (c.I32())
        let wn = n ()
        let wd = n ()
        let hn = n ()
        let hd = n ()
        let hon = s ()
        let hod = n ()
        let von = s ()
        let vod = n ()
        if wd = 0L || hd = 0L || hod = 0L || vod = 0L then invalid "heif: clap with a zero denominator"
        Clap { WidthN = wn; WidthD = wd; HeightN = hn; HeightD = hd; HorizOffN = hon; HorizOffD = hod; VertOffN = von; VertOffD = vod }
    | "colr" ->
        let c = Cursor(data, b.Payload, b.End)
        c.Need 4
        let typ = fourcc data c.Pos
        c.Skip 4
        match typ with
        | "nclx" ->
            let pr = c.U16()
            let tr = c.U16()
            let mx = c.U16()
            let full = c.U8() &&& 0x80 <> 0
            Colr(Nclx(pr, tr, mx, full))
        | "rICC" | "prof" -> Colr(Icc(c.Pos, c.Left))
        | t -> Colr(OtherColour t)
    | "pixi" ->
        let _, _, p = fullBox data b
        let c = Cursor(data, p, b.End)
        let n = c.U8()
        c.Need n
        Pixi(Array.init n (fun _ -> c.U8()))
    | "auxC" ->
        let _, _, p = fullBox data b
        let c = Cursor(data, p, b.End)
        AuxC(c.CString())
    | t -> Other t

let private parseIpma (data: byte[]) (b: Box) : (int * Association[]) list =
    let v, flags, p = fullBox data b
    if v > 1 then unsupported (sprintf "heif: ipma version %d" v)
    let c = Cursor(data, p, b.End)
    let count = int64 (c.U32())
    if count * 3L > int64 c.Left then invalid "heif: ipma entry count exceeds the box"
    let acc = ResizeArray<int * Association[]>()
    for _ in 1L .. count do
        let id = if v = 0 then c.U16() else int (c.U32())
        let n = c.U8()
        let assoc =
            Array.init n (fun _ ->
                if flags &&& 1 <> 0 then
                    let x = c.U16()
                    { Index = x &&& 0x7FFF; Essential = x &&& 0x8000 <> 0 }
                else
                    let x = c.U8()
                    { Index = x &&& 0x7F; Essential = x &&& 0x80 <> 0 })
        acc.Add((id, assoc))
    List.ofSeq acc

// ---------------------------------------------------------------------------------
// The file.

/// Parse the structure of a HEIF file. Item data is not read.
let parse (data: byte[]) : Heif =
    let top = ResizeArray<Box>()
    let mutable pos = 0
    while pos < data.Length do
        let b = readBox data pos data.Length true
        top.Add b
        pos <- b.End
    if top.Count = 0 || top.[0].Type <> "ftyp" then invalid "heif: the file does not start with ftyp"
    let ftyp = top.[0]
    if ftyp.End - ftyp.Payload < 8 then invalid "heif: ftyp too short"
    let major = fourcc data ftyp.Payload
    let minor = Bytes.u32be data (ftyp.Payload + 4)
    let brands = [ for p in ftyp.Payload + 8 .. 4 .. ftyp.End - 4 -> fourcc data p ]
    let metas = top |> Seq.filter (fun b -> b.Type = "meta") |> List.ofSeq
    let meta =
        match metas with
        | [ m ] -> m
        | [] ->
            if top |> Seq.exists (fun b -> b.Type = "moov") then unsupported "heif: image sequence without a meta box"
            else invalid "heif: no meta box"
        | _ -> invalid "heif: more than one meta box"
    let _, _, metaStart = fullBox data meta
    let kids = boxesIn data metaStart meta.End
    let once (name: string) =
        match kids |> List.filter (fun k -> k.Type = name) with
        | [] -> None
        | [ k ] -> Some k
        | _ -> invalid (sprintf "heif: more than one '%s' box" name)
    let handler =
        match once "hdlr" with
        | Some h ->
            let _, _, p = fullBox data h
            if h.End - p < 8 then invalid "heif: hdlr too short"
            fourcc data (p + 4)
        | None -> invalid "heif: no hdlr box"
    let primary =
        match once "pitm" with
        | Some b ->
            let v, _, p = fullBox data b
            let c = Cursor(data, p, b.End)
            if v = 0 then c.U16() else int (c.U32())
        | None -> invalid "heif: no pitm box"
    let items =
        match once "iinf" with
        | Some b -> parseIinf data b
        | None -> invalid "heif: no iinf box"
    let seen = System.Collections.Generic.HashSet<int>()
    for it in items do
        if not (seen.Add it.Id) then invalid (sprintf "heif: duplicate item id %d" it.Id)
    let locations =
        match once "iloc" with
        | Some b ->
            let mutable m = Map.empty
            for l in parseIloc data b do
                if m.ContainsKey l.ItemId then invalid (sprintf "heif: duplicate iloc entry for item %d" l.ItemId)
                m <- m.Add(l.ItemId, l)
            m
        | None -> invalid "heif: no iloc box"
    let refs =
        match once "iref" with
        | Some b -> parseIref data b
        | None -> [||]
    let props, assoc =
        match once "iprp" with
        | None -> [||], Map.empty
        | Some iprp ->
            let pk = boxesIn data iprp.Payload iprp.End
            let props =
                match pk |> List.filter (fun k -> k.Type = "ipco") with
                | [ ipco ] -> boxesIn data ipco.Payload ipco.End |> List.map (parseProperty data) |> Array.ofList
                | [] -> [||]
                | _ -> invalid "heif: more than one ipco box"
            let mutable assoc = Map.empty
            for k in pk do
                if k.Type = "ipma" then
                    for (id, a) in parseIpma data k do
                        if assoc |> Map.containsKey id then invalid (sprintf "heif: duplicate ipma entry for item %d" id)
                        for x in a do
                            if x.Index > props.Length then invalid (sprintf "heif: property index %d beyond ipco" x.Index)
                        assoc <- assoc.Add(id, a)
            props, assoc
    { MajorBrand = major; MinorVersion = minor; CompatibleBrands = brands; HandlerType = handler
      PrimaryItem = primary; Items = items
      ItemById = (items |> Array.map (fun i -> i.Id, i) |> Map.ofArray)
      Locations = locations; References = refs
      Properties = props; Associations = assoc
      Idat = (match once "idat" with Some b -> Some(b.Payload, b.End) | None -> None)
      TopLevelBoxes = top.Count }

// ---------------------------------------------------------------------------------
// Queries.

let tryItem (h: Heif) (id: int) : Item option = h.ItemById.TryFind id

let item (h: Heif) (id: int) : Item =
    match tryItem h id with
    | Some i -> i
    | None -> invalid (sprintf "heif: item %d does not exist" id)

/// The properties associated with an item, in association order, with their essential flag and box type.
let propertiesOf (h: Heif) (id: int) : (Property * bool) list =
    match h.Associations.TryFind id with
    | None -> []
    | Some a ->
        [ for x in a do
            if x.Index > 0 then yield h.Properties.[x.Index - 1], x.Essential ]

/// Box type names of an item's associated properties that are essential and not understood.
let unknownEssential (h: Heif) (id: int) : string list =
    [ for (p, essential) in propertiesOf h id do
        match p with
        | Other t when essential -> yield t
        | _ -> () ]

/// Items that reference `target` with reference type `kind` (for example thmb, auxl, cdsc).
let referencedBy (h: Heif) (kind: string) (target: int) : int list =
    [ for r in h.References do
        if r.Type = kind && Array.contains target r.To then yield r.From ]

/// Items that `source` references with reference type `kind` (dimg for the tiles of a grid).
let referencesOf (h: Heif) (kind: string) (source: int) : int list =
    [ for r in h.References do
        if r.Type = kind && r.From = source then yield! r.To ]

/// The bytes of an item. One extent is returned as a range of the file without copying; several
/// are concatenated into a new array accounted in ctx.
let itemData (ctx: DecodeContext) (data: byte[]) (h: Heif) (id: int) : Slice =
    let loc =
        match h.Locations.TryFind id with
        | Some l -> l
        | None -> invalid (sprintf "heif: item %d has no location" id)
    if loc.DataReferenceIndex <> 0 then unsupported "heif: item data in another file"
    let baseStart, limit =
        match loc.ConstructionMethod with
        | 0 -> 0L, int64 data.Length
        | 1 ->
            match h.Idat with
            | Some(s, e) -> int64 s, int64 e
            | None -> invalid "heif: construction method 1 without an idat box"
        | m -> unsupported (sprintf "heif: iloc construction method %d" m)
    let range (e: Extent) =
        let start = baseStart + loc.BaseOffset + e.Offset
        // An extent length of 0 extends to the end of the file (method 0) or of idat (method 1).
        let length = if e.Length = 0L then limit - start else e.Length
        if start < baseStart || length < 0L || start > limit || length > limit - start then
            invalid (sprintf "heif: extent of item %d lies outside the file" id)
        int start, int (start + length)
    match loc.Extents with
    | [||] -> { Data = data; Start = 0; End = 0 }
    | [| e |] ->
        let s, f = range e
        { Data = data; Start = s; End = f }
    | es ->
        let ranges = es |> Array.map range
        let total = ranges |> Array.sumBy (fun (s, f) -> int64 (f - s))
        let out = ctx.AllocBytes total
        let mutable o = 0
        for (s, f) in ranges do
            System.Array.Copy(data, s, out, o, f - s)
            o <- o + (f - s)
        { Data = out; Start = 0; End = out.Length }

/// Derived `grid` item (ISO/IEC 23008-12 6.6.2.3).
type Grid =
    { Rows: int
      Columns: int
      OutputWidth: int
      OutputHeight: int }

let parseGrid (s: Slice) : Grid =
    if s.End - s.Start < 8 then invalid "heif: grid descriptor too short"
    let c = Cursor(s.Data, s.Start, s.End)
    let version = c.U8()
    if version <> 0 then unsupported (sprintf "heif: grid version %d" version)
    let flags = c.U8()
    let rows = c.U8() + 1
    let cols = c.U8() + 1
    let w, h =
        if flags &&& 1 <> 0 then
            let w = c.U32()
            let h = c.U32()
            if w > 0x7FFFFFFFu || h > 0x7FFFFFFFu then invalid "heif: grid output size out of range"
            int w, int h
        else
            let w = c.U16()
            let h = c.U16()
            w, h
    if w = 0 || h = 0 then invalid "heif: grid output size is zero"
    { Rows = rows; Columns = cols; OutputWidth = w; OutputHeight = h }
