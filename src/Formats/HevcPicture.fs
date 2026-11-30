/// A decoded HEVC picture: the sample planes and the per-block data the in-loop filters and the
/// availability derivation need.
module Rbt.Image.Formats.HevcPicture

open Rbt.Image
open Rbt.Image.Codecs
open Rbt.Image.Formats.Hevc

/// Picture geometry and tile structure derived from an SPS and a PPS (6.5.1, 6.5.2).
type Layout(sps: Sps, pps: Pps) =
    let ctbW = sps.PicWidthInCtbs
    let ctbH = sps.PicHeightInCtbs
    let colBd, rowBd = tileBoundaries sps pps
    let nCtb = ctbW * ctbH
    let rsToTs = Array.zeroCreate<int> nCtb
    let tsToRs = Array.zeroCreate<int> nCtb
    let tileId = Array.zeroCreate<int> nCtb // indexed by Rs address
    do
        let mutable ts = 0
        for tr in 0 .. pps.NumTileRows - 1 do
            for tc in 0 .. pps.NumTileColumns - 1 do
                for y in rowBd.[tr] .. rowBd.[tr + 1] - 1 do
                    for x in colBd.[tc] .. colBd.[tc + 1] - 1 do
                        let rs = y * ctbW + x
                        rsToTs.[rs] <- ts
                        tsToRs.[ts] <- rs
                        tileId.[rs] <- tr * pps.NumTileColumns + tc
                        ts <- ts + 1
    member _.CtbW = ctbW
    member _.CtbH = ctbH
    member _.NumCtbs = nCtb
    member _.ColBd = colBd
    member _.RowBd = rowBd
    member _.RsToTs = rsToTs
    member _.TsToRs = tsToRs
    member _.TileId = tileId

/// Decoded picture. Planes are uint16 whatever the bit depth. Metadata is kept on a 4x4 luma grid
/// (`W4` columns) unless stated otherwise.
type Picture(ctx: DecodeContext, sps: Sps, pps: Pps) =
    let width = sps.Width
    let height = sps.Height
    let layout = Layout(sps, pps)
    let chromaType = sps.ChromaArrayType
    let w4 = (width + 3) >>> 2
    let h4 = (height + 3) >>> 2
    let log2MinCb = sps.Log2MinCbSize
    let minCbW = (width + (1 <<< log2MinCb) - 1) >>> log2MinCb
    let minCbH = (height + (1 <<< log2MinCb) - 1) >>> log2MinCb
    let cw = if chromaType = 0 then 0 else width / sps.SubWidthC
    let ch = if chromaType = 0 then 0 else height / sps.SubHeightC
    do
        ctx.CheckDimensions(width, height)
    let planeY = ctx.Alloc<uint16>(int64 width * int64 height, 2)
    let planeCb = if chromaType = 0 then [||] else ctx.Alloc<uint16>(int64 cw * int64 ch, 2)
    let planeCr = if chromaType = 0 then [||] else ctx.Alloc<uint16>(int64 cw * int64 ch, 2)
    let nCtb = layout.NumCtbs
    member _.Sps = sps
    member _.Pps = pps
    member _.Layout = layout
    member _.Width = width
    member _.Height = height
    member _.ChromaWidth = cw
    member _.ChromaHeight = ch
    member _.ChromaType = chromaType
    member _.PlaneY = planeY
    member _.PlaneCb = planeCb
    member _.PlaneCr = planeCr
    member _.W4 = w4
    member _.H4 = h4
    member _.MinCbW = minCbW
    member _.MinCbH = minCbH
    /// Z-scan order address of each 4x4 block (MinTbAddrZs at 4x4 granularity).
    member val ZAddr : int[] =
        (let a = ctx.AllocInt32(int64 w4 * int64 h4)
         let shift = 2 * (sps.Log2CtbSize - 2)
         let n4 = 1 <<< (sps.Log2CtbSize - 2)
         for y in 0 .. h4 - 1 do
             for x in 0 .. w4 - 1 do
                 let rs = (y / n4) * layout.CtbW + (x / n4)
                 let mutable z = 0
                 for b in 0 .. sps.Log2CtbSize - 3 do
                     z <- z ||| (((x >>> b) &&& 1) <<< (2 * b)) ||| (((y >>> b) &&& 1) <<< (2 * b + 1))
                 a.[y * w4 + x] <- (layout.RsToTs.[rs] <<< shift) + z
         a)
    /// Luma intra prediction mode per 4x4 block.
    member val IntraMode : byte[] = ctx.AllocBytes(int64 w4 * int64 h4)
    /// Coding quadtree depth per minimum coding block.
    member val CtDepth : byte[] = ctx.AllocBytes(int64 minCbW * int64 minCbH)
    /// QpY per minimum coding block.
    member val QpY : sbyte[] = ctx.Alloc<sbyte>(int64 minCbW * int64 minCbH, 1)
    /// 1 where in-loop filters must leave the samples alone (pcm with loop filter disabled, transquant bypass).
    member val NoFilter : byte[] = ctx.AllocBytes(int64 minCbW * int64 minCbH)
    /// Deblocking: 1 where the left (vertical edge) / top (horizontal edge) boundary of the 4x4 block is a filtered edge.
    member val VEdge : byte[] = ctx.AllocBytes(int64 w4 * int64 h4)
    member val HEdge : byte[] = ctx.AllocBytes(int64 w4 * int64 h4)
    // Per CTB (raster address) data.
    member val CtbSliceAddr : int[] = (let a = ctx.AllocInt32(int64 nCtb) in Array.fill a 0 a.Length -1; a)
    member val CtbDecoded : byte[] = ctx.AllocBytes(int64 nCtb)
    member val CtbBetaOffset : sbyte[] = ctx.Alloc<sbyte>(int64 nCtb, 1)
    member val CtbTcOffset : sbyte[] = ctx.Alloc<sbyte>(int64 nCtb, 1)
    member val CtbLfAcrossSlices : byte[] = ctx.AllocBytes(int64 nCtb)
    member val SaoType : byte[] = ctx.AllocBytes(int64 nCtb * 3L)
    member val SaoBandOrClass : byte[] = ctx.AllocBytes(int64 nCtb * 3L)
    member val SaoOffsets : int16[] = ctx.AllocInt16(int64 nCtb * 12L)
    /// Any deblocking edge or SAO parameter was set.
    member val AnyDeblock : bool = false with get, set
    member val AnySao : bool = false with get, set
