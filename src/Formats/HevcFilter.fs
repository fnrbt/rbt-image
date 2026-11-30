/// HEVC in-loop filters: the deblocking filter (8.7.2) and sample adaptive offset (8.7.3), run over
/// a whole picture after all its slices are decoded (deblocking first, then SAO).
module Rbt.Image.Formats.HevcFilter

open Rbt.Image
open Rbt.Image.Codecs
open Rbt.Image.Formats.Hevc
open Rbt.Image.Formats.HevcPicture

let private betaTable : byte[] =
    Array.append (Array.zeroCreate<byte> 16)
        (Array.append (Array.init 13 (fun i -> byte (6 + i))) (Array.init 23 (fun i -> byte (20 + 2 * i))))

let private tcTable : byte[] =
    [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0
       1; 1; 1; 1; 1; 1; 1; 1; 1
       2; 2; 2; 2; 3; 3; 3; 3; 4; 4; 4; 5; 5; 6; 6; 7; 8; 9; 10; 11; 13; 14; 16; 18; 20; 22; 24 |]
    |> Array.map byte

/// QpC as a function of qPi for ChromaArrayType = 1 (Table 8-10).
let chromaQpTable (qPi: int) : int =
    if qPi < 30 then qPi
    elif qPi >= 43 then qPi - 6
    else
        match qPi with
        | 30 -> 29 | 31 -> 30 | 32 -> 31 | 33 -> 32 | 34 -> 33 | 35 -> 33 | 36 -> 34
        | 37 -> 34 | 38 -> 35 | 39 -> 35 | 40 -> 36 | 41 -> 36 | 42 -> 37 | _ -> 37

let inline private clip3 (lo: int) (hi: int) (v: int) = if v < lo then lo elif v > hi then hi else v

// ---------------------------------------------------------------------------------
// Deblocking.

/// Filter one 4-line luma edge segment. `o` is the index of q0 on line 0, `xs` the step across the edge,
/// `ys` the step along it.
let private filterLuma (pl: uint16[]) (o: int) (xs: int) (ys: int) (beta: int) (tc: int) (noP: bool) (noQ: bool) (maxVal: int) =
    let inline px (i: int) (k: int) = int pl.[o + k * ys - (i + 1) * xs]
    let inline qx (i: int) (k: int) = int pl.[o + k * ys + i * xs]
    let dp0 = abs (px 2 0 - 2 * px 1 0 + px 0 0)
    let dp3 = abs (px 2 3 - 2 * px 1 3 + px 0 3)
    let dq0 = abs (qx 2 0 - 2 * qx 1 0 + qx 0 0)
    let dq3 = abs (qx 2 3 - 2 * qx 1 3 + qx 0 3)
    let dpq0 = dp0 + dq0
    let dpq3 = dp3 + dq3
    let dp = dp0 + dp3
    let dq = dq0 + dq3
    let d = dpq0 + dpq3
    if d < beta then
        let dSam0 =
            2 * dpq0 < (beta >>> 2) && abs (px 3 0 - px 0 0) + abs (qx 0 0 - qx 3 0) < (beta >>> 3)
            && abs (px 0 0 - qx 0 0) < ((5 * tc + 1) >>> 1)
        let dSam3 =
            2 * dpq3 < (beta >>> 2) && abs (px 3 3 - px 0 3) + abs (qx 0 3 - qx 3 3) < (beta >>> 3)
            && abs (px 0 3 - qx 0 3) < ((5 * tc + 1) >>> 1)
        let strong = dSam0 && dSam3
        let side = (beta + (beta >>> 1)) >>> 3
        let dEp = dp < side
        let dEq = dq < side
        for k in 0 .. 3 do
            let b = o + k * ys
            let p0 = int pl.[b - xs]
            let p1 = int pl.[b - 2 * xs]
            let p2 = int pl.[b - 3 * xs]
            let q0 = int pl.[b]
            let q1 = int pl.[b + xs]
            let q2 = int pl.[b + 2 * xs]
            if strong then
                let p3 = int pl.[b - 4 * xs]
                let q3 = int pl.[b + 3 * xs]
                if not noP then
                    pl.[b - xs] <- uint16 (clip3 (p0 - 2 * tc) (p0 + 2 * tc) ((p2 + 2 * p1 + 2 * p0 + 2 * q0 + q1 + 4) >>> 3))
                    pl.[b - 2 * xs] <- uint16 (clip3 (p1 - 2 * tc) (p1 + 2 * tc) ((p2 + p1 + p0 + q0 + 2) >>> 2))
                    pl.[b - 3 * xs] <- uint16 (clip3 (p2 - 2 * tc) (p2 + 2 * tc) ((2 * p3 + 3 * p2 + p1 + p0 + q0 + 4) >>> 3))
                if not noQ then
                    pl.[b] <- uint16 (clip3 (q0 - 2 * tc) (q0 + 2 * tc) ((p1 + 2 * p0 + 2 * q0 + 2 * q1 + q2 + 4) >>> 3))
                    pl.[b + xs] <- uint16 (clip3 (q1 - 2 * tc) (q1 + 2 * tc) ((p0 + q0 + q1 + q2 + 2) >>> 2))
                    pl.[b + 2 * xs] <- uint16 (clip3 (q2 - 2 * tc) (q2 + 2 * tc) ((p0 + q0 + q1 + 3 * q2 + 2 * q3 + 4) >>> 3))
            else
                let delta0 = (9 * (q0 - p0) - 3 * (q1 - p1) + 8) >>> 4
                if abs delta0 < tc * 10 then
                    let delta = clip3 (-tc) tc delta0
                    if not noP then
                        pl.[b - xs] <- uint16 (clip3 0 maxVal (p0 + delta))
                        if dEp then
                            let dP = clip3 (-(tc >>> 1)) (tc >>> 1) ((((p2 + p0 + 1) >>> 1) - p1 + delta) >>> 1)
                            pl.[b - 2 * xs] <- uint16 (clip3 0 maxVal (p1 + dP))
                    if not noQ then
                        pl.[b] <- uint16 (clip3 0 maxVal (q0 - delta))
                        if dEq then
                            let dQ = clip3 (-(tc >>> 1)) (tc >>> 1) ((((q2 + q0 + 1) >>> 1) - q1 - delta) >>> 1)
                            pl.[b + xs] <- uint16 (clip3 0 maxVal (q1 + dQ))

/// Filter `count` lines of a chroma edge. `o` is q0 on line 0.
let private filterChroma (pl: uint16[]) (o: int) (xs: int) (ys: int) (count: int) (tc: int) (noP: bool) (noQ: bool) (maxVal: int) =
    for k in 0 .. count - 1 do
        let b = o + k * ys
        let p0 = int pl.[b - xs]
        let p1 = int pl.[b - 2 * xs]
        let q0 = int pl.[b]
        let q1 = int pl.[b + xs]
        let delta = clip3 (-tc) tc ((((q0 - p0) <<< 2) + p1 - q1 + 4) >>> 3)
        if not noP then pl.[b - xs] <- uint16 (clip3 0 maxVal (p0 + delta))
        if not noQ then pl.[b] <- uint16 (clip3 0 maxVal (q0 - delta))

let private deblockDirection (pic: Picture) (vertical: bool) =
    let sps = pic.Sps
    let pps = pic.Pps
    let w4 = pic.W4
    let h4 = pic.H4
    let edges = if vertical then pic.VEdge else pic.HEdge
    let log2Cb = sps.Log2MinCbSize
    let minCbW = pic.MinCbW
    let log2Ctb = sps.Log2CtbSize
    let ctbW = pic.Layout.CtbW
    let bdY = sps.BitDepthLuma
    let bdC = sps.BitDepthChroma
    let maxY = (1 <<< bdY) - 1
    let maxC = (1 <<< bdC) - 1
    let chroma = pic.ChromaType <> 0
    let subW = sps.SubWidthC
    let subH = sps.SubHeightC
    let cwid = pic.ChromaWidth
    let width = pic.Width
    for y4 in 0 .. h4 - 1 do
        for x4 in 0 .. w4 - 1 do
            if edges.[y4 * w4 + x4] <> 0uy then
                let x = x4 * 4
                let y = y4 * 4
                // The Q block is (x, y); the P block is left of / above it.
                let px = if vertical then x - 1 else x
                let py = if vertical then y else y - 1
                let qIdx = (y >>> log2Cb) * minCbW + (x >>> log2Cb)
                let pIdx = (py >>> log2Cb) * minCbW + (px >>> log2Cb)
                let qpQ = int pic.QpY.[qIdx]
                let qpP = int pic.QpY.[pIdx]
                let noP = pic.NoFilter.[pIdx] <> 0uy
                let noQ = pic.NoFilter.[qIdx] <> 0uy
                let ctb = (y >>> log2Ctb) * ctbW + (x >>> log2Ctb)
                let betaOff = int pic.CtbBetaOffset.[ctb]
                let tcOff = int pic.CtbTcOffset.[ctb]
                // Luma.
                let qpL = (qpQ + qpP + 1) >>> 1
                let qB = clip3 0 51 (qpL + (betaOff <<< 1))
                let beta = int betaTable.[qB] * (1 <<< (bdY - 8))
                let qT = clip3 0 53 (qpL + 2 + (tcOff <<< 1))
                let tc = int tcTable.[qT] * (1 <<< (bdY - 8))
                let o = y * width + x
                if vertical then filterLuma pic.PlaneY o 1 width beta tc noP noQ maxY
                else filterLuma pic.PlaneY o width 1 beta tc noP noQ maxY
                // Chroma: edges on the 8-sample chroma grid.
                if chroma then
                    let onGrid = if vertical then ((x / subW) &&& 7) = 0 else ((y / subH) &&& 7) = 0
                    if onGrid then
                        let xc = x / subW
                        let yc = y / subH
                        let count = if vertical then 4 / subH else 4 / subW
                        let oc = yc * cwid + xc
                        for c in 0 .. 1 do
                            let off = if c = 0 then pps.CbQpOffset else pps.CrQpOffset
                            let qPi = ((qpQ + qpP + 1) >>> 1) + off
                            let qpC = if pic.ChromaType = 1 then chromaQpTable qPi else min qPi 51
                            let qTc = clip3 0 53 (qpC + 2 + (tcOff <<< 1))
                            let tcC = int tcTable.[qTc] * (1 <<< (bdC - 8))
                            let pl = if c = 0 then pic.PlaneCb else pic.PlaneCr
                            if vertical then filterChroma pl oc 1 cwid count tcC noP noQ maxC
                            else filterChroma pl oc cwid 1 count tcC noP noQ maxC

let deblock (pic: Picture) =
    if pic.AnyDeblock then
        deblockDirection pic true
        deblockDirection pic false

// ---------------------------------------------------------------------------------
// Sample adaptive offset.

/// Whether samples of CTB `nb` may be used by SAO of CTB `cur` (picture bounds are the caller's business).
let private saoNeighbourOk (pic: Picture) (cur: int) (nb: int) : bool =
    if pic.CtbDecoded.[nb] = 0uy then false
    else
        let lay = pic.Layout
        let sliceOk =
            if pic.CtbSliceAddr.[nb] = pic.CtbSliceAddr.[cur] then true
            elif lay.RsToTs.[nb] < lay.RsToTs.[cur] then pic.CtbLfAcrossSlices.[cur] <> 0uy
            else pic.CtbLfAcrossSlices.[nb] <> 0uy
        sliceOk && (pic.Pps.LoopFilterAcrossTilesEnabled || lay.TileId.[nb] = lay.TileId.[cur])

let private saoPlane (pic: Picture) (c: int) =
    let sps = pic.Sps
    let lay = pic.Layout
    let ctbW = lay.CtbW
    let ctbH = lay.CtbH
    let nCtb = lay.NumCtbs
    let mutable any = false
    for ctb in 0 .. nCtb - 1 do
        if pic.SaoType.[ctb * 3 + c] <> 0uy then any <- true
    if any then
        let plane = if c = 0 then pic.PlaneY elif c = 1 then pic.PlaneCb else pic.PlaneCr
        let src = Array.copy plane
        let subW = if c = 0 then 1 else sps.SubWidthC
        let subH = if c = 0 then 1 else sps.SubHeightC
        let pw = if c = 0 then pic.Width else pic.ChromaWidth
        let ph = if c = 0 then pic.Height else pic.ChromaHeight
        let bd = if c = 0 then sps.BitDepthLuma else sps.BitDepthChroma
        let maxVal = (1 <<< bd) - 1
        let ctbSw = sps.CtbSize / subW
        let ctbSh = sps.CtbSize / subH
        let log2Cb = sps.Log2MinCbSize
        let minCbW = pic.MinCbW
        let hasNoFilter = pic.NoFilter |> Array.exists (fun v -> v <> 0uy)
        let ok = Array.zeroCreate<bool> 9
        let eoOff = Array.zeroCreate<int> 5
        let bandTable = Array.zeroCreate<int> 32
        for ctb in 0 .. nCtb - 1 do
            let typ = int pic.SaoType.[ctb * 3 + c]
            if typ <> 0 && pic.CtbDecoded.[ctb] <> 0uy then
                let rx = ctb % ctbW
                let ry = ctb / ctbW
                let x0 = rx * ctbSw
                let y0 = ry * ctbSh
                let x1 = min pw (x0 + ctbSw) - 1
                let y1 = min ph (y0 + ctbSh) - 1
                let ob = (ctb * 3 + c) * 4
                // Does sample (x, y) take part (pcm with loop filter disabled / transquant bypass keep theirs)?
                let inline skip (x: int) (y: int) =
                    hasNoFilter && pic.NoFilter.[((y * subH) >>> log2Cb) * minCbW + ((x * subW) >>> log2Cb)] <> 0uy
                if typ = 1 then
                    for i in 0 .. 31 do
                        bandTable.[i] <- 0
                    let pos = int pic.SaoBandOrClass.[ctb * 3 + c]
                    for k in 0 .. 3 do
                        bandTable.[(k + pos) &&& 31] <- int pic.SaoOffsets.[ob + k]
                    let shift = bd - 5
                    for y in y0 .. y1 do
                        let row = y * pw
                        for x in x0 .. x1 do
                            let v = int src.[row + x]
                            let off = bandTable.[v >>> shift]
                            if off <> 0 && not (skip x y) then plane.[row + x] <- uint16 (clip3 0 maxVal (v + off))
                else
                    let cls = int pic.SaoBandOrClass.[ctb * 3 + c]
                    let dx = if cls = 0 then 1 elif cls = 1 then 0 elif cls = 2 then 1 else -1
                    let dy = if cls = 0 then 0 else 1
                    // Neighbour CTB availability for the 3x3 neighbourhood.
                    for j in 0 .. 2 do
                        for i in 0 .. 2 do
                            let nx = rx + i - 1
                            let ny = ry + j - 1
                            ok.[j * 3 + i] <-
                                if i = 1 && j = 1 then true
                                elif nx < 0 || ny < 0 || nx >= ctbW || ny >= ctbH then false
                                else saoNeighbourOk pic ctb (ny * ctbW + nx)
                    // raw edge index 2 + sign + sign -> offset
                    eoOff.[0] <- int pic.SaoOffsets.[ob]
                    eoOff.[1] <- int pic.SaoOffsets.[ob + 1]
                    eoOff.[2] <- 0
                    eoOff.[3] <- int pic.SaoOffsets.[ob + 2]
                    eoOff.[4] <- int pic.SaoOffsets.[ob + 3]
                    // Samples whose both neighbours lie inside the CTB need no availability test.
                    let inline cell (nx: int) (ny: int) =
                        if nx < 0 || ny < 0 || nx >= pw || ny >= ph then false
                        else
                            let ci = (if nx < x0 then 0 elif nx > x1 then 2 else 1)
                            let cj = (if ny < y0 then 0 elif ny > y1 then 2 else 1)
                            ok.[cj * 3 + ci]
                    let inline sample (x: int) (y: int) (check: bool) =
                        let ax = x - dx
                        let ay = y - dy
                        let bx = x + dx
                        let by = y + dy
                        if (not check || (cell ax ay && cell bx by)) && not (skip x y) then
                            let row = y * pw
                            let v = int src.[row + x]
                            let a = int src.[ay * pw + ax]
                            let b = int src.[by * pw + bx]
                            let sa = if v > a then 1 elif v < a then -1 else 0
                            let sb = if v > b then 1 elif v < b then -1 else 0
                            let off = eoOff.[2 + sa + sb]
                            if off <> 0 then plane.[row + x] <- uint16 (clip3 0 maxVal (v + off))
                    for y in y0 .. y1 do
                        if y = y0 || y = y1 then
                            for x in x0 .. x1 do
                                sample x y true
                        else
                            sample x0 y true
                            for x in x0 + 1 .. x1 - 1 do
                                sample x y false
                            if x1 > x0 then sample x1 y true

let sao (pic: Picture) =
    if pic.AnySao then
        for c in 0 .. (if pic.ChromaType = 0 then 0 else 2) do
            saoPlane pic c
