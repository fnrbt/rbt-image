/// HEVC CABAC tables (ITU-T H.265 9.3): context index layout, initial values for I slices, the
/// arithmetic decoder state transition and range tables, and the residual coding scan orders.
/// The decoding engine itself lives in the slice decoder class (HevcSlice.fs) so that its state is
/// plain fields of the class that uses it.
module Rbt.Image.Formats.HevcCabac

/// Offsets of the context variables of each syntax element in one flat table.
module Ctx =
    [<Literal>]
    let SaoMerge = 0
    [<Literal>]
    let SaoType = 1
    [<Literal>]
    let SplitCu = 2 // 3
    [<Literal>]
    let TransquantBypass = 5
    [<Literal>]
    let PartMode = 6
    [<Literal>]
    let PrevIntraLumaPred = 7
    [<Literal>]
    let IntraChromaPredMode = 8
    [<Literal>]
    let SplitTransform = 9 // 3
    [<Literal>]
    let CbfLuma = 12 // 2
    [<Literal>]
    let CbfChroma = 14 // 5
    [<Literal>]
    let CuQpDeltaAbs = 19 // 2
    [<Literal>]
    let CuChromaQpOffsetFlag = 21
    [<Literal>]
    let CuChromaQpOffsetIdx = 22
    [<Literal>]
    let TransformSkip = 23 // 2 (luma, chroma)
    [<Literal>]
    let LastX = 25 // 18
    [<Literal>]
    let LastY = 43 // 18
    [<Literal>]
    let CodedSubBlock = 61 // 4
    [<Literal>]
    let SigCoeff = 65 // 44
    [<Literal>]
    let Greater1 = 109 // 24
    [<Literal>]
    let Greater2 = 133 // 6
    [<Literal>]
    let ExplicitRdpcm = 139 // 2
    [<Literal>]
    let ExplicitRdpcmDir = 141 // 2
    [<Literal>]
    let ResScaleAbs = 143 // 8
    [<Literal>]
    let ResScaleSign = 151 // 2
    [<Literal>]
    let Count = 153

/// initValue of every context variable for initType 0 (I slices), in the order of Ctx.
let initValues : byte[] =
    [| 153                 // sao_merge
       200                 // sao_type_idx
       139; 141; 157       // split_cu_flag
       154                 // cu_transquant_bypass_flag
       184                 // part_mode
       184                 // prev_intra_luma_pred_flag
       63                  // intra_chroma_pred_mode
       153; 138; 138       // split_transform_flag
       111; 141            // cbf_luma
       94; 138; 182; 154; 154 // cbf_cb, cbf_cr
       154; 154            // cu_qp_delta_abs
       154                 // cu_chroma_qp_offset_flag
       154                 // cu_chroma_qp_offset_idx
       139; 139            // transform_skip_flag
       // last_sig_coeff_x_prefix
       110; 110; 124; 125; 140; 153; 125; 127; 140; 109; 111; 143; 127; 111; 79; 108; 123; 63
       // last_sig_coeff_y_prefix
       110; 110; 124; 125; 140; 153; 125; 127; 140; 109; 111; 143; 127; 111; 79; 108; 123; 63
       91; 171; 134; 141   // coded_sub_block_flag
       // sig_coeff_flag, then the two transform_skip_context entries
       111; 111; 125; 110; 110; 94; 124; 108; 124; 107; 125; 141; 179; 153; 125; 107
       125; 141; 179; 153; 125; 107; 125; 141; 179; 153; 125; 140; 139; 182; 182; 152
       136; 152; 136; 153; 136; 139; 111; 136; 139; 111
       141; 111
       // coeff_abs_level_greater1_flag
       140; 92; 137; 138; 140; 152; 138; 139; 153; 74; 149; 92; 139; 107; 122; 152
       140; 179; 166; 182; 140; 227; 122; 197
       // coeff_abs_level_greater2_flag
       138; 153; 136; 167; 152; 152
       139; 139            // explicit_rdpcm_flag
       139; 139            // explicit_rdpcm_dir_flag
       154; 154; 154; 154; 154; 154; 154; 154 // log2_res_scale_abs_plus1
       154; 154            // res_scale_sign_flag
    |]
    |> Array.map byte

/// rangeTabLps[pStateIdx][qRangeIdx], flattened (pStateIdx * 4 + qRangeIdx).
let rangeTabLps : byte[] =
    [| 128; 176; 208; 240; 128; 167; 197; 227; 128; 158; 187; 216; 123; 150; 178; 205
       116; 142; 169; 195; 111; 135; 160; 185; 105; 128; 152; 175; 100; 122; 144; 166
       95; 116; 137; 158; 90; 110; 130; 150; 85; 104; 123; 142; 81; 99; 117; 135
       77; 94; 111; 128; 73; 89; 105; 122; 69; 85; 100; 116; 66; 80; 95; 110
       62; 76; 90; 104; 59; 72; 86; 99; 56; 69; 81; 94; 53; 65; 77; 89
       51; 62; 73; 85; 48; 59; 69; 80; 46; 56; 66; 76; 43; 53; 63; 72
       41; 50; 59; 69; 39; 48; 56; 65; 37; 45; 54; 62; 35; 43; 51; 59
       33; 41; 48; 56; 32; 39; 46; 53; 30; 37; 43; 50; 29; 35; 41; 48
       27; 33; 39; 45; 26; 31; 37; 43; 24; 30; 35; 41; 23; 28; 33; 39
       22; 27; 32; 37; 21; 26; 30; 35; 20; 24; 29; 33; 19; 23; 27; 31
       18; 22; 26; 30; 17; 21; 25; 28; 16; 20; 23; 27; 15; 19; 22; 25
       14; 18; 21; 24; 14; 17; 20; 23; 13; 16; 19; 22; 12; 15; 18; 21
       12; 14; 17; 20; 11; 14; 16; 19; 11; 13; 15; 18; 10; 12; 15; 17
       10; 12; 14; 16; 9; 11; 13; 15; 9; 11; 12; 14; 8; 10; 12; 14
       8; 9; 11; 13; 7; 9; 11; 12; 7; 9; 10; 12; 7; 8; 10; 11
       6; 8; 9; 11; 6; 7; 9; 10; 6; 7; 8; 9; 2; 2; 2; 2 |]
    |> Array.map byte

let private transIdxLps =
    [| 0; 0; 1; 2; 2; 4; 4; 5; 6; 7; 8; 9; 9; 11; 11; 12; 13; 13; 15; 15; 16; 16; 18; 18; 19; 19; 21; 21; 22; 22; 23; 24
       24; 25; 26; 26; 27; 27; 28; 29; 29; 30; 30; 30; 31; 32; 32; 33; 33; 33; 34; 34; 35; 35; 35; 36; 36; 36; 37; 37; 37; 38; 38; 63 |]

/// A context model is one byte: (pStateIdx <<< 1) ||| valMps. Next model after decoding the MPS / the LPS.
let nextMps : byte[] =
    Array.init 128 (fun m ->
        let s = m >>> 1
        let mps = m &&& 1
        let n = if s < 62 then s + 1 else s
        byte ((n <<< 1) ||| mps))

let nextLps : byte[] =
    Array.init 128 (fun m ->
        let s = m >>> 1
        let mps = m &&& 1
        let mps' = if s = 0 then 1 - mps else mps
        byte ((transIdxLps.[s] <<< 1) ||| mps'))

/// Number of renormalisation shifts after an LPS of the given range (indexed by range >>> 3).
let renormTable : byte[] =
    Array.init 32 (fun i ->
        // LPS ranges are 6..240; after the shift the range is at least 256.
        let r = max 1 (i <<< 3)
        let mutable n = 0
        let mutable v = r
        // For i = 0 the range is 6 or 7 (ranges below 8): 6 shifts bring 6 to 384, 7 to 448; shifts of 6 are right.
        while v < 256 do
            v <- v <<< 1
            n <- n + 1
        byte (if i = 0 then 6 else n))

/// Initial context model for initValue at the given slice QP.
let initModel (initValue: int) (sliceQp: int) : byte =
    let slopeIdx = initValue >>> 4
    let offsetIdx = initValue &&& 15
    let m = slopeIdx * 5 - 45
    let n = (offsetIdx <<< 3) - 16
    let qp = max 0 (min 51 sliceQp)
    let pre = max 1 (min 126 (((m * qp) >>> 4) + n))
    let mps = if pre <= 63 then 0 else 1
    let state = if mps = 1 then pre - 64 else 63 - pre
    byte ((state <<< 1) ||| mps)

/// ctxIdxMap of sig_coeff_flag for 4x4 blocks, by (y * 4 + x).
let sigCtxIdxMap4x4 : byte[] = [| 0; 1; 4; 5; 2; 3; 4; 5; 6; 6; 8; 8; 7; 7; 8; 8 |] |> Array.map byte

// ---------------------------------------------------------------------------------
// Scans (6.5.3 - 6.5.5). Each scan lists positions as (x, y) packed as x ||| (y <<< 4)... two arrays are used
// so that no unpacking is needed: scanX.[scanIdx].[log2Size] and scanY, for blocks of 2x2 (sub-block scan of
// an 8x8 transform block), 4x4 (sub-block scan of 16x16, or a 4x4 block), 8x8 (sub-block scan of 32x32).

let private buildScan (scanIdx: int) (size: int) : (int * int)[] =
    let r = Array.zeroCreate<int * int> (size * size)
    match scanIdx with
    | 0 ->
        let mutable i = 0
        let mutable x = 0
        let mutable y = 0
        let mutable stop = false
        while not stop do
            while y >= 0 do
                if x < size && y < size then
                    r.[i] <- (x, y)
                    i <- i + 1
                y <- y - 1
                x <- x + 1
            y <- x
            x <- 0
            if i >= size * size then stop <- true
    | 1 ->
        let mutable i = 0
        for y in 0 .. size - 1 do
            for x in 0 .. size - 1 do
                r.[i] <- (x, y)
                i <- i + 1
    | _ ->
        let mutable i = 0
        for x in 0 .. size - 1 do
            for y in 0 .. size - 1 do
                r.[i] <- (x, y)
                i <- i + 1
    r

/// scanX.[scanIdx * 4 + log2Size].[i]: x of the i-th position of the scan of a (1 <<< log2Size) square, log2Size 0..3.
let scanX : byte[][] =
    Array.init 12 (fun k -> buildScan (k / 4) (1 <<< (k % 4)) |> Array.map (fun (x, _) -> byte x))
let scanY : byte[][] =
    Array.init 12 (fun k -> buildScan (k / 4) (1 <<< (k % 4)) |> Array.map (fun (_, y) -> byte y))
