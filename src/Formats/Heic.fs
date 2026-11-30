/// HEIC (HEIF with HEVC coded images, what iPhones write): resolves the primary item of a HEIF
/// file to its coded image or grid of tiles, reads the HEVC parameter sets, and reports the
/// display geometry. `probe` is header-only. `decode` checks the file as far as the syntax goes
/// (container, parameter sets, slice headers) and then reports that HEVC pixel decoding is not
/// implemented yet.
module Rbt.Image.Formats.Heic

open Rbt.Image
open Rbt.Image.Codecs

/// A transformative property of the primary item, in the order the file applies them.
type Transform =
    /// Crop to the rectangle (x, y, width, height) of the image as it is at that point.
    | Crop of x: int * y: int * width: int * height: int
    /// Rotate anticlockwise by this many quarter turns (1..3).
    | Rotate of int
    /// imir axis as libheif (and so the files in the wild) read it: 0 flips top and bottom, 1 flips left and right.
    | Mirror of axis: int

/// Parameter sets by id, as collected from hvcC and in-band NAL units (later ones replace earlier).
type ParameterSets =
    { Vps: Map<int, Hevc.Vps>
      Sps: Map<int, Hevc.Sps>
      Pps: Map<int, Hevc.Pps> }

/// One HEVC coded image: a primary item of type hvc1 or one tile of a grid.
type CodedImage =
    { ItemId: int
      Config: Hevc.HvcConfig
      /// The item data (a length-prefixed NAL unit sequence).
      Data: Heif.Slice
      /// The VCL NAL units of the data (slice segments), then any others, in file order.
      Nals: NalUnit list
      ParameterSets: ParameterSets
      /// The SPS and PPS the first slice refers to.
      Sps: Hevc.Sps
      Pps: Hevc.Pps
      /// Header of every slice segment NAL unit, in order.
      Slices: Hevc.SliceHeader list }

type PrimaryKind =
    /// An item of type hvc1.
    | Single of itemId: int
    /// A grid item: descriptor and tile item ids in row-major order.
    | TiledGrid of Heif.Grid * tiles: int list
    /// Anything else (iovl, iden, av01, jpeg...): the type name.
    | OtherKind of string

type HeicInfo =
    { File: Heif.Heif
      PrimaryId: int
      Kind: PrimaryKind
      /// Size of the coded image (the grid's output size) before the transformative properties.
      CodedWidth: int
      CodedHeight: int
      Transforms: Transform list
      /// Size after clap and irot (what the viewer shows).
      DisplayWidth: int
      DisplayHeight: int
      /// The EXIF orientation (1..8) equal to the net rotation and mirroring of the transforms.
      Orientation: int
      /// The auxiliary alpha item of the primary item.
      AlphaItem: int option
      /// The alpha plane is premultiplied (the primary item has a 'prem' reference to it).
      AlphaPremultiplied: bool
      Colour: Heif.Colour list
      /// The SPS of the first coded image, parsed from its hvcC (None for OtherKind).
      Sps: Hevc.Sps option
      Config: Hevc.HvcConfig option }

// ---------------------------------------------------------------------------------
// Brands.

let private heicBrands = [ "heic"; "heix"; "heim"; "heis"; "hevc"; "hevx"; "hevm"; "hevs"; "mif1"; "msf1" ]

/// True for the ftyp brands that mark a HEIC file.
let isHeicBrand (brand: string) = List.contains brand heicBrands

// ---------------------------------------------------------------------------------
// Geometry.

/// The clean aperture rectangle inside a width x height image (ISO/IEC 14496-12 12.1.4).
let cropRect (c: Heif.CleanAperture) (width: int) (height: int) : Transform =
    // As libheif: left = trunc(pcx - (w-1)/2), top = round(pcy - (h-1)/2), the last column and row
    // are rounded and the size follows from them.
    let w = float c.WidthN / float c.WidthD
    let h = float c.HeightN / float c.HeightD
    let pcx = float c.HorizOffN / float c.HorizOffD + float (width - 1) / 2.0
    let pcy = float c.VertOffN / float c.VertOffD + float (height - 1) / 2.0
    let left = int (pcx - (w - 1.0) / 2.0)
    let top = int (floor (pcy - (h - 1.0) / 2.0 + 0.5))
    let right = int (floor (w - 1.0 + float left + 0.5))
    let bottom = int (floor (h - 1.0 + float top + 0.5))
    if left < 0 || top < 0 || right < left || bottom < top || right >= width || bottom >= height then
        invalid "heic: clap outside the image"
    Crop(left, top, right - left + 1, bottom - top + 1)

/// EXIF orientation equal to the rotations and mirrors in order. Each is a 2x2 matrix on
/// coordinates with y down; the result is matched to the eight orientations.
let orientationOf (transforms: Transform list) : int =
    let mul (a, b, c, d) (e, f, g, h) = (e * a + f * c, e * b + f * d, g * a + h * c, g * b + h * d)
    let mutable m = (1, 0, 0, 1)
    for t in transforms do
        match t with
        | Rotate 1 -> m <- mul m (0, 1, -1, 0)
        | Rotate 2 -> m <- mul m (-1, 0, 0, -1)
        | Rotate 3 -> m <- mul m (0, -1, 1, 0)
        | Mirror 0 -> m <- mul m (1, 0, 0, -1)
        | Mirror _ -> m <- mul m (-1, 0, 0, 1)
        | _ -> ()
    match m with
    | (1, 0, 0, 1) -> 1
    | (-1, 0, 0, 1) -> 2
    | (-1, 0, 0, -1) -> 3
    | (1, 0, 0, -1) -> 4
    | (0, 1, 1, 0) -> 5
    | (0, -1, 1, 0) -> 6
    | (0, -1, -1, 0) -> 7
    | _ -> 8

// ---------------------------------------------------------------------------------
// Parameter sets and coded images.

let emptyParameterSets = { Vps = Map.empty; Sps = Map.empty; Pps = Map.empty }

/// Add a parameter set NAL unit (types VPS, SPS, PPS in layer 0; others are ignored).
let private addParameterSet (ctx: DecodeContext) (data: byte[]) (sets: ParameterSets) (n: NalUnit) : ParameterSets =
    if n.LayerId <> 0 then sets
    else
        match n.Type with
        | Nal.Vps ->
            let v = Hevc.parseVps (Nal.unescape ctx data n.PayloadStart n.End).Data
            { sets with Vps = sets.Vps.Add(v.Id, v) }
        | Nal.Sps ->
            let s = Hevc.parseSps (Nal.unescape ctx data n.PayloadStart n.End).Data
            { sets with Sps = sets.Sps.Add(s.Id, s) }
        | Nal.Pps ->
            let p = Hevc.parsePps (Nal.unescape ctx data n.PayloadStart n.End).Data
            { sets with Pps = sets.Pps.Add(p.Id, p) }
        | _ -> sets

/// Parameter sets of an hvcC record.
let parameterSetsOf (ctx: DecodeContext) (data: byte[]) (config: Hevc.HvcConfig) : ParameterSets =
    let mutable sets = emptyParameterSets
    for (_, _, nals) in config.Arrays do
        for n in nals do
            sets <- addParameterSet ctx data sets n
    sets

let private hvcCOf (h: Heif.Heif) (id: int) : Hevc.HvcConfig =
    match Heif.propertiesOf h id |> List.tryPick (fun (p, _) -> match p with Heif.HvcC c -> Some c | _ -> None) with
    | Some c -> c
    | None -> invalid (sprintf "heic: item %d has no hvcC property" id)

let private ispeOf (h: Heif.Heif) (id: int) : (int * int) option =
    Heif.propertiesOf h id |> List.tryPick (fun (p, _) -> match p with Heif.Ispe(w, hh) -> Some(w, hh) | _ -> None)

/// The SPS an hvcC record holds (the first one of the base layer).
let private spsOfConfig (ctx: DecodeContext) (data: byte[]) (config: Hevc.HvcConfig) : Hevc.Sps option =
    let sets = parameterSetsOf ctx data config
    if sets.Sps.IsEmpty then None else Some (sets.Sps |> Seq.head).Value

/// Read a coded image completely as far as syntax goes: item data split into NAL units, parameter
/// sets (hvcC and in-band) and the header of each slice segment.
let loadCodedImage (ctx: DecodeContext) (data: byte[]) (h: Heif.Heif) (itemId: int) : CodedImage =
    let it = Heif.item h itemId
    if it.Type <> "hvc1" && it.Type <> "hev1" then unsupported (sprintf "heic: item type '%s'" it.Type)
    if it.ProtectionIndex <> 0 then unsupported "heic: protected item"
    match Heif.unknownEssential h itemId with
    | [] -> ()
    | t :: _ -> unsupported (sprintf "heic: essential property '%s'" t)
    let config = hvcCOf h itemId
    let slice = Heif.itemData ctx data h itemId
    let nals = Nal.splitLengthPrefixed slice.Data slice.Start slice.End config.LengthSize
    let mutable sets = parameterSetsOf ctx data config
    // Parameter sets in the item data (in-band) come before the slices that use them.
    let mutable prev = None
    let slices = ResizeArray<Hevc.SliceHeader>()
    let vcl = ResizeArray<NalUnit>()
    let other = ResizeArray<NalUnit>()
    for n in nals do
        if n.LayerId <> 0 then ()
        elif Nal.isSlice n.Type then
            vcl.Add n
            let rbsp = (Nal.unescape ctx slice.Data n.PayloadStart n.End).Data
            let known = sets
            let ppsOf id =
                match known.Pps.TryFind id with
                | Some p -> p
                | None -> invalid (sprintf "heic: slice refers to missing PPS %d" id)
            let spsOf (p: Hevc.Pps) =
                match known.Sps.TryFind p.SpsId with
                | Some s -> s
                | None -> invalid (sprintf "heic: PPS refers to missing SPS %d" p.SpsId)
            let hdr = Hevc.parseSliceHeader rbsp n.Type spsOf ppsOf prev
            ctx.Release(int64 rbsp.Length)
            prev <- Some hdr
            slices.Add hdr
        else
            other.Add n
            sets <- addParameterSet ctx slice.Data sets n
    if slices.Count = 0 then invalid "heic: no slice in the item data"
    if not slices.[0].FirstSliceSegmentInPic then invalid "heic: the first slice segment is not first_slice_segment_in_pic"
    let pps = sets.Pps.[slices.[0].PpsId]
    let sps = sets.Sps.[pps.SpsId]
    { ItemId = itemId; Config = config; Data = slice; Nals = List.ofSeq vcl @ List.ofSeq other
      ParameterSets = sets; Sps = sps; Pps = pps; Slices = List.ofSeq slices }

// ---------------------------------------------------------------------------------
// The file.

let private checkTileAgainst (first: Hevc.Sps) (s: Hevc.Sps) =
    if s.Width <> first.Width || s.Height <> first.Height || s.ChromaFormatIdc <> first.ChromaFormatIdc
       || s.BitDepthLuma <> first.BitDepthLuma || s.BitDepthChroma <> first.BitDepthChroma then
        invalid "heic: the tiles of a grid differ in format"

/// Clap, irot and imir of an item, in association order.
let private transformsOf (h: Heif.Heif) (id: int) (width: int) (height: int) : Transform list * int * int =
    let mutable w = width
    let mutable hh = height
    let acc = ResizeArray<Transform>()
    for (p, _) in Heif.propertiesOf h id do
        match p with
        | Heif.Clap c ->
            let crop = cropRect c w hh
            (match crop with
             | Crop(_, _, cw, ch) ->
                w <- cw
                hh <- ch
             | _ -> ())
            acc.Add crop
        | Heif.Irot a when a <> 0 ->
            acc.Add(Rotate a)
            if a &&& 1 = 1 then
                let t = w
                w <- hh
                hh <- t
        | Heif.Imir axis -> acc.Add(Mirror axis)
        | _ -> ()
    List.ofSeq acc, w, hh

let private checkEssential (h: Heif.Heif) (id: int) =
    match Heif.unknownEssential h id with
    | [] -> ()
    | t :: _ -> unsupported (sprintf "heic: essential property '%s'" t)

/// What an item is, before and after its own transformations: the kind of its pixel source, the
/// coded size, the transformations of the chain (innermost first), and the size after them.
/// Identity items (iden) pass their single dimg input through, so the chain can be several items long.
let rec private resolve (ctx: DecodeContext) (data: byte[]) (h: Heif.Heif) (id: int) (depth: int)
        : PrimaryKind * int * int * Hevc.HvcConfig option * Hevc.Sps option * Transform list =
    if depth > 8 then invalid "heic: chain of derived images too deep"
    let it = Heif.item h id
    if it.ProtectionIndex <> 0 then unsupported "heic: protected item"
    checkEssential h id
    match it.Type with
    | "hvc1" | "hev1" ->
        let config = hvcCOf h id
        let sps = spsOfConfig ctx data config
        let w, hh =
            match ispeOf h id, sps with
            | Some(w, hh), Some s ->
                if w <> s.CroppedWidth || hh <> s.CroppedHeight then
                    invalid (sprintf "heic: ispe %dx%d does not match the SPS %dx%d" w hh s.CroppedWidth s.CroppedHeight)
                w, hh
            | Some(w, hh), None -> w, hh
            | None, Some s -> s.CroppedWidth, s.CroppedHeight
            | None, None -> invalid "heic: no ispe property and no SPS in hvcC"
        let ts, _, _ = transformsOf h id w hh
        Single id, w, hh, Some config, sps, ts
    | "grid" ->
        let grid = Heif.parseGrid (Heif.itemData ctx data h id)
        let tiles = Heif.referencesOf h "dimg" id
        if tiles.Length <> grid.Rows * grid.Columns then
            invalid (sprintf "heic: grid of %dx%d tiles lists %d" grid.Columns grid.Rows tiles.Length)
        let mutable firstSps = None
        let mutable firstConfig = None
        let mutable tileW = 0
        let mutable tileH = 0
        for t in tiles do
            let it = Heif.item h t
            if it.Type <> "hvc1" && it.Type <> "hev1" then unsupported (sprintf "heic: grid tile of type '%s'" it.Type)
            let config = hvcCOf h t
            let sps = spsOfConfig ctx data config
            let tw, th =
                match ispeOf h t, sps with
                | Some(w, hh), _ -> w, hh
                | None, Some s -> s.CroppedWidth, s.CroppedHeight
                | None, None -> invalid "heic: grid tile without ispe or SPS"
            (match sps with
             | Some s ->
                if tw <> s.CroppedWidth || th <> s.CroppedHeight then invalid "heic: tile ispe does not match its SPS"
                (match firstSps with
                 | None -> firstSps <- Some s
                 | Some f -> checkTileAgainst f s)
             | None -> ())
            if firstConfig.IsNone then
                firstConfig <- Some config
                tileW <- tw
                tileH <- th
            elif tw <> tileW || th <> tileH then invalid "heic: grid tiles differ in size"
        if int64 grid.OutputWidth > int64 grid.Columns * int64 tileW || int64 grid.OutputHeight > int64 grid.Rows * int64 tileH then
            invalid "heic: grid output is larger than its tiles"
        let ts, _, _ = transformsOf h id grid.OutputWidth grid.OutputHeight
        TiledGrid(grid, tiles), grid.OutputWidth, grid.OutputHeight, firstConfig, firstSps, ts
    | "iden" ->
        match Heif.referencesOf h "dimg" id with
        | [ source ] ->
            let kind, w, hh, config, sps, inner = resolve ctx data h source (depth + 1)
            // The source's own transformations come first, then this item's.
            let _, iw, ih = transformsOf h source w hh
            let own, _, _ = transformsOf h id iw ih
            kind, w, hh, config, sps, inner @ own
        | _ -> invalid "heic: an identity item needs exactly one input"
    | other ->
        let w, hh =
            match ispeOf h id with
            | Some(w, hh) -> w, hh
            | None -> invalid "heic: no ispe property"
        let ts, _, _ = transformsOf h id w hh
        OtherKind other, w, hh, None, None, ts

/// Analyse the container of a HEIC file: the primary item, its geometry and alpha.
let analyze (data: byte[]) : HeicInfo =
    let ctx = DecodeContext()
    let h = Heif.parse data
    if h.HandlerType <> "pict" then unsupported (sprintf "heic: meta handler '%s'" h.HandlerType)
    let kind, codedW, codedH, config, sps, transforms = resolve ctx data h h.PrimaryItem 0
    if codedW <= 0 || codedH <= 0 then invalid "heic: empty image"
    // Display size: the transformations in order (crops are validated against the size at that point).
    let mutable w = codedW
    let mutable hh = codedH
    for t in transforms do
        match t with
        | Crop(_, _, cw, ch) ->
            w <- cw
            hh <- ch
        | Rotate a when a &&& 1 = 1 ->
            let x = w
            w <- hh
            hh <- x
        | _ -> ()
    let primary = h.PrimaryItem
    let alpha =
        Heif.referencedBy h "auxl" primary
        |> List.tryFind (fun id ->
            Heif.propertiesOf h id
            |> List.exists (fun (p, _) ->
                match p with
                | Heif.AuxC urn -> urn.Contains "alpha" || urn.EndsWith ":auxid:1"
                | _ -> false))
    let premultiplied =
        match alpha with
        | Some a -> Heif.referencesOf h "prem" primary |> List.contains a
        | None -> false
    let colours = [ for (p, _) in Heif.propertiesOf h primary do match p with Heif.Colr c -> yield c | _ -> () ]
    { File = h; PrimaryId = primary; Kind = kind; CodedWidth = codedW; CodedHeight = codedH
      Transforms = transforms; DisplayWidth = w; DisplayHeight = hh; Orientation = orientationOf transforms
      AlphaItem = alpha; AlphaPremultiplied = premultiplied; Colour = colours; Sps = sps; Config = config }

/// Header only: format, display size, alpha.
let probe (data: byte[]) : ImageInfo =
    let a = analyze data
    // Rotation and mirroring are reported as the orientation; the size is the display size.
    { Format = ImageFormat.Heic; Width = a.DisplayWidth; Height = a.DisplayHeight; FrameCount = 1
      HasAlpha = a.AlphaItem.IsSome; Orientation = a.Orientation }

// ---------------------------------------------------------------------------------
// Decoding to native planes.

open HeicPixels

let private decodeCoded (ctx: DecodeContext) (ci: CodedImage) : HevcPicture.Picture * bool =
    let ppsOf id = ci.ParameterSets.Pps.[id]
    let vcl = ci.Nals |> List.filter (fun n -> n.LayerId = 0 && Nal.isSlice n.Type)
    let slices = List.zip vcl ci.Slices
    HevcSlice.decodePicture ctx ci.Sps ppsOf ci.Data.Data slices

/// The decoded picture cropped to its conformance window.
let private cropPicture (ctx: DecodeContext) (pic: HevcPicture.Picture) (partial: bool) : Planes =
    let sps = pic.Sps
    let l, r, t, b = sps.CropLuma
    let w = pic.Width - l - r
    let h = pic.Height - t - b
    if w <= 0 || h <= 0 then invalid "hevc: conformance window leaves no picture"
    let chroma = if pic.ChromaType = 0 then 0 else sps.ChromaFormatIdc
    let cut (src: uint16[]) (srcW: int) (x0: int) (y0: int) (cw: int) (ch: int) : uint16[] =
        if x0 = 0 && y0 = 0 && cw = srcW && src.Length = cw * ch then src
        else
            let dst = ctx.Alloc<uint16>(int64 cw * int64 ch, 2)
            for y in 0 .. ch - 1 do
                Array.blit src ((y0 + y) * srcW + x0) dst (y * cw) cw
            dst
    let y = cut pic.PlaneY pic.Width l t w h
    let sw = subW chroma
    let sh = subH chroma
    let cwid = if chroma = 0 then 0 else w / sw
    let chei = if chroma = 0 then 0 else h / sh
    let cb = if chroma = 0 then [||] else cut pic.PlaneCb pic.ChromaWidth (l / sw) (t / sh) cwid chei
    let cr = if chroma = 0 then [||] else cut pic.PlaneCr pic.ChromaWidth (l / sw) (t / sh) cwid chei
    let coverage =
        if not partial then null
        else
            let m = ctx.AllocBytes(int64 w * int64 h)
            let ctb = sps.CtbSize
            let ctbW = pic.Layout.CtbW
            for yy in 0 .. h - 1 do
                for xx in 0 .. w - 1 do
                    let cx = (xx + l) / ctb
                    let cy = (yy + t) / ctb
                    if pic.CtbDecoded.[cy * ctbW + cx] <> 0uy then m.[yy * w + xx] <- 1uy
            m
    { Width = w; Height = h; ChromaFormat = chroma; BitDepthY = sps.BitDepthLuma; BitDepthC = sps.BitDepthChroma
      Y = y; Cb = cb; Cr = cr; ChromaWidth = cwid; ChromaHeight = chei; Alpha = null; Coverage = coverage; Partial = partial }

let private decodeItem (ctx: DecodeContext) (data: byte[]) (h: Heif.Heif) (itemId: int) : Planes =
    let ci = loadCodedImage ctx data h itemId
    let before = ctx.Allocated
    let pic, partial = decodeCoded ctx ci
    let planes = cropPicture ctx pic partial
    // The picture's working buffers are no longer referenced; the planes it hands over stay accounted.
    let retained =
        (int64 planes.Y.Length + int64 planes.Cb.Length + int64 planes.Cr.Length) * 2L
        + (if isNull planes.Coverage then 0L else int64 planes.Coverage.Length)
    ctx.Release(max 0L (ctx.Allocated - before - retained))
    planes

/// Number of threads a grid of tiles is decoded on (.NET only; 1 decodes on the calling thread). The result does not
/// depend on it.
let mutable maxThreads : int =
#if FABLE_COMPILER
    1
#else
    max 1 (min 8 System.Environment.ProcessorCount)
#endif

/// Run `work ctx i` for i in 0 .. count-1 on up to `threads` threads (.NET only; Fable and threads = 1 run in order on
/// the calling thread). Each worker accounts its allocations in its own context (same options, an equal share of the
/// remaining budget); the first failure is raised after all workers have stopped.
let private runParallel (ctx: DecodeContext) (count: int) (threads: int) (work: DecodeContext -> int -> unit) =
#if FABLE_COMPILER
    for i in 0 .. count - 1 do
        work ctx i
#else
    if threads <= 1 || count <= 1 then
        for i in 0 .. count - 1 do
            work ctx i
    else
        let threads = min threads count
        let remaining = max 0L (ctx.Limits.MaxAllocationBytes - ctx.Allocated)
        let opts = { ctx.Options with Limits = { ctx.Limits with MaxAllocationBytes = remaining / int64 threads } }
        let gate = obj ()
        let mutable failure : exn = null
        let next = ref 0
        let worker () =
            let tctx = DecodeContext(opts)
            let mutable go = true
            while go do
                let i = System.Threading.Interlocked.Increment(next) - 1
                if i >= count || not (isNull (System.Threading.Volatile.Read(&failure))) then go <- false
                else
                    try
                        work tctx i
                        tctx.Release(tctx.Allocated)
                    with ex ->
                        lock gate (fun () -> if isNull failure then failure <- ex)
                        go <- false
        let tasks = Array.init (threads - 1) (fun _ -> System.Threading.Tasks.Task.Run(worker))
        worker ()
        System.Threading.Tasks.Task.WaitAll(tasks)
        if not (isNull failure) then raise failure
#endif

/// Decode the primary item (a coded image or a grid) to native planes, before transformations.
let decodePlanes (ctx: DecodeContext) (data: byte[]) (a: HeicInfo) : Planes =
    match a.Kind with
    | Single id -> decodeItem ctx data a.File id
    | TiledGrid(grid, tiles) ->
        let w = grid.OutputWidth
        let hh = grid.OutputHeight
        ctx.CheckDimensions(w, hh)
        let sps = match a.Sps with Some s -> s | None -> invalid "heic: grid without an SPS"
        let chroma = if sps.ChromaArrayType = 0 then 0 else sps.ChromaFormatIdc
        let sw = subW chroma
        let sh = subH chroma
        let tileW = sps.CroppedWidth
        let tileH = sps.CroppedHeight
        let cwid = if chroma = 0 then 0 else (w + sw - 1) / sw
        let chei = if chroma = 0 then 0 else (hh + sh - 1) / sh
        let canvas =
            { Width = w; Height = hh; ChromaFormat = chroma; BitDepthY = sps.BitDepthLuma; BitDepthC = sps.BitDepthChroma
              Y = ctx.Alloc<uint16>(int64 w * int64 hh, 2)
              Cb = (if chroma = 0 then [||] else ctx.Alloc<uint16>(int64 cwid * int64 chei, 2))
              Cr = (if chroma = 0 then [||] else ctx.Alloc<uint16>(int64 cwid * int64 chei, 2))
              ChromaWidth = cwid; ChromaHeight = chei; Alpha = null; Coverage = null; Partial = false }
        let tileArr = List.toArray tiles
        let gate = obj ()
        let mutable coverage : byte[] = null
        let mutable anyPartial = false
        let copy (src: uint16[]) (srcW: int) (srcH: int) (dst: uint16[]) (dstW: int) (dstH: int) (dx: int) (dy: int) =
            let cw = min srcW (dstW - dx)
            let ch = min srcH (dstH - dy)
            if cw > 0 && ch > 0 then
                for y in 0 .. ch - 1 do
                    Array.blit src (y * srcW) dst ((dy + y) * dstW + dx) cw
        // Decode tile `index` with `tctx` and place it on the canvas (tiles cover disjoint rectangles).
        let place (tctx: DecodeContext) (index: int) =
            let tp = decodeItem tctx data a.File tileArr.[index]
            if tp.ChromaFormat <> chroma || tp.BitDepthY <> canvas.BitDepthY || tp.BitDepthC <> canvas.BitDepthC then
                invalid "heic: the tiles of a grid differ in format"
            let col = index % grid.Columns
            let row = index / grid.Columns
            let x0 = col * tp.Width
            let y0 = row * tp.Height
            copy tp.Y tp.Width tp.Height canvas.Y w hh x0 y0
            if chroma <> 0 then
                copy tp.Cb tp.ChromaWidth tp.ChromaHeight canvas.Cb cwid chei (x0 / sw) (y0 / sh)
                copy tp.Cr tp.ChromaWidth tp.ChromaHeight canvas.Cr cwid chei (x0 / sw) (y0 / sh)
            if tp.Partial then
                lock gate (fun () ->
                    anyPartial <- true
                    if isNull coverage then
                        coverage <- ctx.AllocBytes(int64 w * int64 hh)
                        Array.fill coverage 0 coverage.Length 1uy)
                for y in 0 .. tp.Height - 1 do
                    for x in 0 .. tp.Width - 1 do
                        let gx = x0 + x
                        let gy = y0 + y
                        if gx < w && gy < hh then coverage.[gy * w + gx] <- tp.Coverage.[y * tp.Width + x]
        // The tiles are independent pictures. Chroma of neighbouring tiles must not share samples (odd tile sizes
        // with subsampling), or the order of writing would matter.
        let aligned = tileW % sw = 0 && tileH % sh = 0
        let threads = if aligned then min maxThreads tileArr.Length else 1
        runParallel ctx tileArr.Length threads place
        { canvas with Coverage = coverage; Partial = anyPartial }
    | OtherKind t -> unsupported (sprintf "heic: primary item of type '%s'" t)

/// The matrix and range libheif converts with: the colr nclx box, else the SPS VUI, else BT.601 limited range.
let private colourOf (a: HeicInfo) : ColourSpec =
    match a.Colour |> List.tryPick (fun c -> match c with Heif.Nclx(_, _, m, f) -> Some(m, f) | _ -> None) with
    | Some(m, f) -> { Matrix = m; FullRange = f }
    | None ->
        match a.Sps with
        | Some s ->
            match s.Vui with
            | Some v -> { Matrix = v.MatrixCoefficients; FullRange = v.VideoFullRange }
            | None -> defaultColour
        | None -> defaultColour

/// The alpha plane as 8-bit values at the size of the image, from the auxiliary alpha item.
let private decodeAlpha (ctx: DecodeContext) (data: byte[]) (a: HeicInfo) (alphaId: int) (width: int) (height: int) : uint16[] =
    let ap = decodeItem ctx data a.File alphaId
    let shift = ap.BitDepthY - 8
    let out = ctx.Alloc<uint16>(int64 width * int64 height, 2)
    for y in 0 .. height - 1 do
        let sy = if ap.Height = height then y else int (int64 y * int64 ap.Height / int64 height)
        for x in 0 .. width - 1 do
            let sx = if ap.Width = width then x else int (int64 x * int64 ap.Width / int64 width)
            out.[y * width + x] <- uint16 (int ap.Y.[sy * ap.Width + sx] >>> shift)
    out

/// Decode the primary item to straight-alpha pixels. Clean apertures are always applied; rotation and mirroring
/// are applied unless DecodeOptions.ApplyOrientation is false (they are mandatory display transformations of HEIF,
/// not a hint like EXIF orientation, which a HEIC file's EXIF item must not add to).
let decode (data: byte[]) (ctx: DecodeContext) : RawImage =
    let a = analyze data
    ctx.CheckDimensions(a.CodedWidth, a.CodedHeight)
    let mutable p = decodePlanes ctx data a
    match a.AlphaItem with
    | Some id when (Heif.item a.File id).Type = "hvc1" ->
        p <- { p with Alpha = decodeAlpha ctx data a id p.Width p.Height }
    | _ -> ()
    // libheif applies clap, irot and imir to the decoded planes, in the order of the property association, and
    // converts the result to RGB: the same here, so that the chroma phase of cropped and turned images agrees.
    // With ApplyOrientation = false the rotations and mirrors are left out (clean apertures are still applied).
    let turn = ctx.Options.ApplyOrientation
    for t in a.Transforms do
        match t with
        | Crop(x, y, w, h) -> p <- crop ctx p x y w h
        | Rotate q when turn -> p <- rotateMirror ctx p q false false
        | Mirror 0 when turn -> p <- rotateMirror ctx p 0 true false
        | Mirror _ when turn -> p <- rotateMirror ctx p 0 false true
        | _ -> ()
    let pixels = toArgb ctx p (colourOf a)
    if a.AlphaPremultiplied && not (isNull p.Alpha) then PixelBuffer.unpremultiply pixels
    { Width = p.Width; Height = p.Height
      Frames = [ { Pixels = pixels; DelayMs = 0 } ]
      LoopCount = 1
      Orientation = 1
      Partial = p.Partial
      HasAlpha = not (isNull p.Alpha) || p.Partial }

/// Switch for the tile-wise downscale of `decodeFitted` (false: always assemble the whole picture first, as
/// before). The pixels are the same up to one level of rounding.
let mutable tileWise : bool = true

/// Decode a grid of tiles straight to the bounded size DecodeOptions.MaxWidth/MaxHeight ask for, tile by tile: each
/// tile is converted to RGB and area-averaged into the output (Resample.StreamingDownscaler: the weights of the whole
/// canvas, so the seams between tiles are those of downscaling the assembled picture), and the canvas, in planes or
/// in RGB, never exists. Orientation (irot, imir) is applied to the small result. Returns None when the usual path
/// has to be taken: not a grid, an alpha item, no downscale needed, or geometry whose chroma phase the tile-wise
/// conversion could not reproduce exactly (a clean aperture at an odd offset, a rotation of an odd-sized or 4:2:2
/// picture, a second crop).
let decodeFitted (data: byte[]) (ctx: DecodeContext) : RawImage option =
    let o = ctx.Options
    if not tileWise || (o.MaxWidth <= 0 && o.MaxHeight <= 0) then None
    else
    let a = analyze data
    match a.Kind, a.AlphaItem, a.Sps with
    | TiledGrid(grid, tiles), None, Some sps ->
        let cropOpt, rest =
            match a.Transforms with
            | Crop(x, y, w, h) :: r -> Some(x, y, w, h), r
            | r -> None, r
        let single = rest |> List.forall (fun t -> match t with Crop _ -> false | _ -> true)
        let orientation = if o.ApplyOrientation then orientationOf rest else 1
        let w = grid.OutputWidth
        let hh = grid.OutputHeight
        let cx, cy, cw, ch = defaultArg cropOpt (0, 0, w, hh)
        let chroma = if sps.ChromaArrayType = 0 then 0 else sps.ChromaFormatIdc
        let sw = subW chroma
        let sh = subH chroma
        let tileW = sps.CroppedWidth
        let tileH = sps.CroppedHeight
        let exact =
            single
            && tileW % sw = 0 && tileH % sh = 0
            && cx % sw = 0 && cy % sh = 0
            && (orientation = 1 || (cw % sw = 0 && ch % sh = 0 && chroma <> 2))
        let swap = orientation >= 5
        let dispW, dispH = if swap then ch, cw else cw, ch
        let outW, outH = Resample.fitSize dispW dispH o.MaxWidth o.MaxHeight
        if not exact || (outW = dispW && outH = dispH) then None
        else
        ctx.CheckDimensions(a.CodedWidth, a.CodedHeight)
        ctx.CheckDimensions(w, hh)
        let tw, th = if swap then outH, outW else outW, outH
        let ds = Resample.StreamingDownscaler(ctx, w, hh, float cx, float cy, float cw, float ch, tw, th, o.LinearLight)
        let spec = colourOf a
        let tileArr = List.toArray tiles
        let mutable anyPartial = false
        let colLo = cx / tileW
        let colHi = (cx + cw - 1) / tileW
        let cols = colHi - colLo + 1
        // The rows of tiles that meet the picture area, and the converted tiles of each (RGB, one array per tile).
        let rows = [| for row in 0 .. grid.Rows - 1 do if row * tileH < cy + ch && (row + 1) * tileH > cy then yield row |]
        let argb : uint32[][][] = Array.init rows.Length (fun _ -> Array.zeroCreate cols)
        let partial : bool[][] = Array.init rows.Length (fun _ -> Array.zeroCreate cols)
        let work (tctx: DecodeContext) (r: int) (i: int) =
            let tp = decodeItem tctx data a.File tileArr.[rows.[r] * grid.Columns + colLo + i]
            if tp.ChromaFormat <> chroma || tp.BitDepthY <> sps.BitDepthLuma || tp.BitDepthC <> sps.BitDepthChroma then
                invalid "heic: the tiles of a grid differ in format"
            argb.[r].[i] <- toArgb tctx tp spec
            partial.[r].[i] <- tp.Partial
            // The planes are no longer referenced.
            tctx.Release((int64 tp.Y.Length + int64 tp.Cb.Length + int64 tp.Cr.Length) * 2L
                         + (if isNull tp.Coverage then 0L else int64 tp.Coverage.Length))
        // Add the tiles of row r (in column order, whatever thread decoded them) to the output.
        let consume (r: int) (release: bool) =
            let y0 = rows.[r] * tileH
            for i in 0 .. cols - 1 do
                let x0 = (colLo + i) * tileW
                ds.AddRect(argb.[r].[i], tileW, x0, y0, min tileW (w - x0), min tileH (hh - y0))
                if partial.[r].[i] then anyPartial <- true
                if release then ctx.Release(int64 argb.[r].[i].Length * 4L)
                argb.[r].[i] <- null
            ds.RowsDone(min hh (y0 + tileH))
        let threads = min maxThreads (cols * rows.Length)
#if FABLE_COMPILER
        for r in 0 .. rows.Length - 1 do
            for i in 0 .. cols - 1 do
                work ctx r i
            consume r true
#else
        if threads <= 1 then
            for r in 0 .. rows.Length - 1 do
                for i in 0 .. cols - 1 do
                    work ctx r i
                consume r true
        else
            // Workers decode and convert tiles in row-major order, at most two rows ahead of the one being added;
            // the calling thread adds finished rows while they go on (the sums keep the same order).
            let remainingBudget = max 0L (ctx.Limits.MaxAllocationBytes - ctx.Allocated)
            let opts = { ctx.Options with Limits = { ctx.Limits with MaxAllocationBytes = remainingBudget / int64 (threads + 1) } }
            let gate = obj ()
            let mutable failure : exn = null
            let pending = Array.create rows.Length cols
            let mutable consumed = 0
            let next = ref 0
            let total = rows.Length * cols
            let worker () =
                let tctx = DecodeContext(opts)
                let mutable go = true
                while go do
                    let idx = System.Threading.Interlocked.Increment(next) - 1
                    if idx >= total then go <- false
                    else
                        let r = idx / cols
                        try
                            lock gate (fun () ->
                                while r > consumed + 2 && isNull failure do
                                    System.Threading.Monitor.Wait gate |> ignore)
                            if isNull (System.Threading.Volatile.Read(&failure)) then
                                work tctx r (idx % cols)
                                tctx.Release(tctx.Allocated)
                            lock gate (fun () ->
                                pending.[r] <- pending.[r] - 1
                                System.Threading.Monitor.PulseAll gate)
                        with ex ->
                            lock gate (fun () ->
                                if isNull failure then failure <- ex
                                System.Threading.Monitor.PulseAll gate)
                            go <- false
            let tasks = Array.init threads (fun _ -> System.Threading.Tasks.Task.Run(worker))
            try
                try
                    for r in 0 .. rows.Length - 1 do
                        lock gate (fun () ->
                            while pending.[r] > 0 && isNull failure do
                                System.Threading.Monitor.Wait gate |> ignore)
                        if not (isNull (System.Threading.Volatile.Read(&failure))) then raise failure
                        consume r false
                        lock gate (fun () ->
                            consumed <- consumed + 1
                            System.Threading.Monitor.PulseAll gate)
                with ex ->
                    lock gate (fun () ->
                        if isNull failure then failure <- ex
                        System.Threading.Monitor.PulseAll gate)
                    reraise ()
            finally
                System.Threading.Tasks.Task.WaitAll(tasks)
#endif
        let pixels = ds.Finish()
        if o.Sharpen > 0.0 then
            let ratio = float (max dispW dispH) / float (max outW outH)
            Resample.sharpen pixels tw th (Resample.sharpenAmount o.Sharpen ratio)
        let oriented, ow, oh = PixelBuffer.orient ctx orientation pixels tw th
        Some { Width = ow; Height = oh
               Frames = [ { Pixels = oriented; DelayMs = 0 } ]
               LoopCount = 1
               Orientation = 1
               Partial = anyPartial
               HasAlpha = anyPartial }
    | _ -> None
