namespace Rbt.Image.Codecs

open System

/// ICC input profiles converted to display sRGB. Matrix/TRC profiles and lut8/lut16
/// A2B0 profiles are supported, with explicit RGB/CMYK B2A0 LUT inverses when available.
module Icc =
    type Transform3 = float -> float -> float -> struct(float * float * float)
    type Transform4 = float -> float -> float -> struct(float * float * float * float)
    type ForwardTransform = float -> float -> float -> float -> struct(float * float * float)
    type Profile =
        private
            { Channels: int
              Transform: ForwardTransform
              ToPcs: ForwardTransform option
              FromPcs: Transform3 option
              FromPcs4: Transform4 option }

    /// Unclipped D50 XYZ PCS transforms, available only where explicitly supported.
    let tryToPcs profile = profile.ToPcs
    /// The RGB inverse returns three normalized device components.
    let tryFromPcs profile = profile.FromPcs
    /// The CMYK inverse returns four normalized device components, including K.
    let tryFromPcs4 profile = profile.FromPcs4

    let components profile = profile.Channels
    /// Input values are normalized ICC device components; output is encoded sRGB (0..1).
    let toRgbComponents profile c0 c1 c2 c3 = profile.Transform c0 c1 c2 c3
    let toRgb profile (values: float[]) =
        if isNull values || values.Length <> profile.Channels then invalidArg "values" "ICC component count mismatch"
        profile.Transform values.[0] (if profile.Channels > 1 then values.[1] else 0.0)
            (if profile.Channels > 2 then values.[2] else 0.0) (if profile.Channels > 3 then values.[3] else 0.0)

    let private clamp v = max 0.0 (min 1.0 v)
    let private signature (b: byte[]) p =
        String([| for i in p .. p+3 -> char b.[i] |])
    let private u16 (b: byte[]) p = (int b.[p] <<< 8) ||| int b.[p+1]
    let private u32 (b: byte[]) p =
        (uint32 b.[p] <<< 24) ||| (uint32 b.[p+1] <<< 16) ||| (uint32 b.[p+2] <<< 8) ||| uint32 b.[p+3]
    let private s15Fixed (b: byte[]) p = float (int32 (u32 b p)) / 65536.0
    let private safe (b: byte[]) p n = p >= 0 && n >= 0 && p <= b.Length && n <= b.Length - p
    let private srgb v = let x = clamp v in if x <= 0.0031308 then 12.92*x else 1.055 * Math.Pow(x, 1.0/2.4) - 0.055
    // D50 PCS XYZ -> Bradford-adapted D65 linear sRGB (ICC sRGB profile).
    let xyzD50ToRgb x y z =
        struct(srgb (3.1338561*x - 1.6168667*y - 0.4906146*z),
               srgb (-0.9787684*x + 1.9161415*y + 0.0334540*z),
               srgb (0.0719453*x - 0.2289914*y + 1.4052427*z))

    /// Encoded sRGB to D50 XYZ, without clipping the resulting PCS coordinates.
    let rgbToXyzD50 r g b =
        let linear v = let v = clamp v in if v <= 0.04045 then v / 12.92 else Math.Pow((v + 0.055) / 1.055, 2.4)
        let r,g,b = linear r, linear g, linear b
        struct(0.4360747*r + 0.3850649*g + 0.1430804*b,
               0.2225045*r + 0.7168786*g + 0.0606169*b,
               0.0139322*r + 0.0971045*g + 0.7141733*b)
    // Bradford chromatic adaptation from a profile media white to the D50 PCS white.
    let adaptXYZToD50 (struct(wx,wy,wz)) x y z =
        let inline coneX x y z = 0.8951*x+0.2664*y-0.1614*z
        let inline coneY x y z = -0.7502*x+1.7135*y+0.0367*z
        let inline coneZ x y z = 0.0389*x-0.0685*y+1.0296*z
        let sx,sy,sz = coneX wx wy wz, coneY wx wy wz, coneZ wx wy wz
        if sx <= 0.0 || sy <= 0.0 || sz <= 0.0 then struct(x,y,z) else
        let cx = coneX x y z * coneX 0.9642 1.0 0.8249 / sx
        let cy = coneY x y z * coneY 0.9642 1.0 0.8249 / sy
        let cz = coneZ x y z * coneZ 0.9642 1.0 0.8249 / sz
        struct(0.9869929*cx-0.1470543*cy+0.1599627*cz,
               0.4323053*cx+0.5183603*cy+0.0492912*cz,
               -0.0085287*cx+0.0400428*cy+0.9684867*cz)
    let labToXyz (struct(wx,wy,wz)) l a b =
        let fy = (l + 16.0) / 116.0
        let fx = fy + a / 500.0
        let fz = fy - b / 200.0
        let inline inv t = if t > 6.0/29.0 then t*t*t else 3.0*(6.0/29.0)*(6.0/29.0)*(t - 4.0/29.0)
        struct(wx*inv fx, wy*inv fy, wz*inv fz)
    let private toPcs pcs sampleBytes a b c =
        if pcs = "Lab " then
            let struct(l,aa,bb) =
                if sampleBytes = 2 then
                    struct(a * 65535.0 * 100.0 / 65280.0,
                           b * 65535.0 / 256.0 - 128.0,
                           c * 65535.0 / 256.0 - 128.0)
                else struct(a*100.0, b*255.0-128.0, c*255.0-128.0)
            labToXyz (struct(0.9642,1.0,0.8249)) l aa bb
        else struct(a,b,c)

    let private curve (b: byte[]) offset size =
        if size < 12 || not (safe b offset size) then None else
        match signature b offset with
        | "curv" ->
            let n = int (u32 b (offset+8))
            if n < 0 || n > (size-12)/2 then None
            elif n = 0 then Some clamp
            elif n = 1 then
                let gamma = float (u16 b (offset+12)) / 256.0
                if gamma <= 0.0 then None else Some (fun x -> Math.Pow(clamp x, gamma))
            else
                let table = Array.init n (fun i -> float (u16 b (offset+12+2*i)) / 65535.0)
                Some (fun x ->
                    let p = clamp x * float (n-1)
                    let i = min (n-2) (int p)
                    table.[i] + (p-float i)*(table.[i+1]-table.[i]))
        | "para" when size >= 16 ->
            let kind = u16 b (offset+8)
            let count = match kind with 0 -> 1 | 1 -> 3 | 2 -> 4 | 3 -> 5 | 4 -> 7 | _ -> 0
            if count = 0 || size < 12+4*count then None else
            let p = Array.init count (fun i -> s15Fixed b (offset+12+4*i))
            if p.[0] <= 0.0 || (count >= 3 && p.[1] = 0.0) then None else
            Some (fun x ->
                let x = clamp x
                let power v = Math.Pow(max 0.0 v, p.[0])
                match kind with
                | 0 -> power x
                | 1 -> if x < -p.[2]/p.[1] then 0.0 else power (p.[1]*x+p.[2])
                | 2 -> if x < -p.[2]/p.[1] then p.[3] else power (p.[1]*x+p.[2])+p.[3]
                | 3 -> if x < p.[4] then p.[3]*x else power (p.[1]*x+p.[2])
                | _ -> if x < p.[4] then p.[3]*x+p.[6] else power (p.[1]*x+p.[2])+p.[5])
        | _ -> None

    // An inverse is exposed only for curves whose inverse is known analytically.
    // Flat or non-monotonic sampled curves do not define a unique inverse.
    let private inverseCurve (b: byte[]) offset size =
        if size < 12 || not (safe b offset size) then None else
        match signature b offset with
        | "curv" ->
            let n = int (u32 b (offset+8))
            if n < 0 || n > (size-12)/2 then None
            elif n = 0 then Some clamp
            elif n = 1 then
                let gamma = float (u16 b (offset+12)) / 256.0
                if gamma <= 0.0 then None else Some (fun x -> Math.Pow(clamp x, 1.0/gamma))
            else
                let table = Array.init n (fun i -> float (u16 b (offset+12+2*i)) / 65535.0)
                if [1 .. n-1] |> List.exists (fun i -> table.[i] <= table.[i-1]) then None
                else Some (fun x ->
                    if x <= table.[0] then 0.0
                    elif x >= table.[n-1] then 1.0
                    else
                        let mutable lo = 0
                        let mutable hi = n-1
                        while hi-lo > 1 do
                            let mid = (lo+hi)/2
                            if table.[mid] <= x then lo <- mid else hi <- mid
                        (float lo + (x-table.[lo])/(table.[hi]-table.[lo])) / float (n-1))
        | "para" when size >= 16 && u16 b (offset+8) = 0 ->
            let gamma = s15Fixed b (offset+12)
            if gamma <= 0.0 then None else Some (fun x -> Math.Pow(clamp x, 1.0/gamma))
        | "para" when size >= 32 && (u16 b (offset+8) = 3 || u16 b (offset+8) = 4) ->
            let kind = u16 b (offset+8)
            if kind = 4 && size < 40 then None else
            let g,a,c,slope,d = s15Fixed b (offset+12), s15Fixed b (offset+16), s15Fixed b (offset+20), s15Fixed b (offset+24), s15Fixed b (offset+28)
            let e,f = if kind = 4 then s15Fixed b (offset+32), s15Fixed b (offset+36) else 0.0,0.0
            if g <= 0.0 || a <= 0.0 || slope <= 0.0 || d < 0.0 || d > 1.0 || a*d+c < 0.0 then None
            else
                let lower = slope*d+f
                let upper = Math.Pow(a*d+c,g)+e
                if abs (lower-upper) > 0.0001 then None
                else Some (fun y ->
                    if y < lower then clamp ((y-f)/slope)
                    else clamp ((Math.Pow(max 0.0 (y-e),1.0/g)-c)/a))
        | _ -> None

    // ICC.1 lut8Type/lut16Type: the matrix precedes the input tables and is
    // used only when the LUT input is PCSXYZ (a B2A transform). The CLUT's
    // output channel count is independent of the input channel count.
    let private lut (b: byte[]) offset size channels outputs inputXyz =
        if size < 48 || not (safe b offset size) then None else
        let sigType = signature b offset
        if sigType <> "mft1" && sigType <> "mft2" then None else
        if sigType = "mft2" && size < 52 then None else
        let ni, no, grid = int b.[offset+8], int b.[offset+9], int b.[offset+10]
        let inCount, outCount, sampleBytes =
            if sigType = "mft1" then 256, 256, 1
            else u16 b (offset+48), u16 b (offset+50), 2
        let total = if ni <> channels || grid < 2 || grid > 33 then 1000001L else
                    [1 .. ni] |> List.fold (fun n _ -> n * int64 grid) 1L
        let required = 48L + (if sigType = "mft2" then 4L else 0L) +
                       int64 sampleBytes * (int64 ni * int64 inCount + total * int64 no + int64 no * int64 outCount)
        if ni <> channels || (ni <> 3 && ni <> 4) || no <> outputs || (no <> 3 && no <> 4) ||
           grid < 2 || grid > 33 || inCount < 2 || outCount < 2 ||
           total > 1000000L || required > int64 size ||
           (sigType = "mft2" && (inCount > 4096 || outCount > 4096)) then None else
        let mutable p = offset + (if sigType = "mft1" then 48 else 52)
        let sample () =
            let v = if sampleBytes = 1 then float b.[p]/255.0 else float (u16 b p)/65535.0
            p <- p + sampleBytes
            v
        let inTables = Array.init ni (fun _ -> Array.init inCount (fun _ -> sample ()))
        let clut = Array.init (int total * no) (fun _ -> sample ())
        let outTables = Array.init no (fun _ -> Array.init outCount (fun _ -> sample ()))
        let matrix = Array.init 9 (fun i -> s15Fixed b (offset+12+i*4))
        let table (t: float[]) x =
            let v = clamp x * float (t.Length-1)
            let i = min (t.Length-2) (int v)
            t.[i] + (v-float i)*(t.[i+1]-t.[i])
        let transform c0 c1 c2 c3 =
            let struct(c0,c1,c2) =
                if inputXyz then
                    struct(matrix.[0]*c0+matrix.[1]*c1+matrix.[2]*c2,
                           matrix.[3]*c0+matrix.[4]*c1+matrix.[5]*c2,
                           matrix.[6]*c0+matrix.[7]*c1+matrix.[8]*c2)
                else struct(c0,c1,c2)
            let x0 = table inTables.[0] c0
            let x1 = table inTables.[1] c1
            let x2 = table inTables.[2] c2
            let x3 = if ni > 3 then table inTables.[3] c3 else 0.0
            let p0 = clamp x0 * float (grid-1)
            let p1 = clamp x1 * float (grid-1)
            let p2 = clamp x2 * float (grid-1)
            let p3 = clamp x3 * float (grid-1)
            let l0 = min (grid-2) (int p0)
            let l1 = min (grid-2) (int p1)
            let l2 = min (grid-2) (int p2)
            let l3 = min (grid-2) (int p3)
            let mutable out0 = 0.0
            let mutable out1 = 0.0
            let mutable out2 = 0.0
            let mutable out3 = 0.0
            // First input varies slowest in ICC CLUT order.
            let inline coordinate corner bit pos low =
                let t = pos - float low
                let upper = (corner &&& bit) <> 0
                struct((if upper then t else 1.0-t), low + (if upper then 1 else 0))
            for corner in 0 .. (1 <<< ni)-1 do
                let struct(w0,i0) = coordinate corner 1 p0 l0
                let struct(w1,i1) = coordinate corner 2 p1 l1
                let struct(w2,i2) = coordinate corner 4 p2 l2
                let struct(w3,i3) = if ni = 4 then coordinate corner 8 p3 l3 else struct(1.0,0)
                let weight = w0*w1*w2*(if ni = 4 then w3 else 1.0)
                let index = if ni = 4 then ((i0*grid+i1)*grid+i2)*grid+i3
                            else (i0*grid+i1)*grid+i2
                let index = index*no
                out0 <- out0 + weight*clut.[index]
                out1 <- out1 + weight*clut.[index+1]
                out2 <- out2 + weight*clut.[index+2]
                if no = 4 then out3 <- out3 + weight*clut.[index+3]
            struct(table outTables.[0] out0, table outTables.[1] out1, table outTables.[2] out2,
                   if no = 4 then table outTables.[3] out3 else 0.0)
        Some (sampleBytes, transform)

    let private encodePcs pcs sampleBytes x y z =
        if pcs = "XYZ " then
            let scale = if sampleBytes = 1 then 128.0/255.0 else 32768.0/65535.0
            struct(x*scale,y*scale,z*scale)
        else
            let inline f t =
                if t > 216.0/24389.0 then Math.Pow(t,1.0/3.0)
                else t * (841.0/108.0) + 4.0/29.0
            let fx,fy,fz = f (x/0.9642), f y, f (z/0.8249)
            let l,a,b = 116.0*fy-16.0, 500.0*(fx-fy), 200.0*(fy-fz)
            if sampleBytes = 1 then struct(l/100.0, (a+128.0)/255.0, (b+128.0)/255.0)
            else struct(l*65280.0/(100.0*65535.0),
                        (a+128.0)*256.0/65535.0, (b+128.0)*256.0/65535.0)

    /// Parse an ICC input profile; never substitutes a device-space transform on failure.
    let tryParse (bytes: byte[]) =
        if isNull bytes || bytes.Length < 132 then None else
        let size = uint64 (u32 bytes 0)
        if size < 132UL || size > uint64 bytes.Length || signature bytes 36 <> "acsp" ||
           not (List.contains (signature bytes 12) ["scnr";"mntr";"prtr";"spac"]) then None else
        let input = signature bytes 16
        let channels = match input with "GRAY" -> 1 | "RGB " -> 3 | "CMYK" -> 4 | _ -> 0
        let pcs = signature bytes 20
        let tagCount = uint64 (u32 bytes 128)
        if channels = 0 || (pcs <> "XYZ " && pcs <> "Lab ") || tagCount > (size-132UL)/12UL then None else
        let tags =
            [| for i in 0 .. int tagCount-1 do
                let p = 132+12*i
                let offset, length = uint64 (u32 bytes (p+4)), uint64 (u32 bytes (p+8))
                if offset >= 128UL && length >= 12UL && offset+length <= size then
                    yield signature bytes p, (int offset, int length) |]
            |> Map.ofArray
        let tag name = Map.tryFind name tags
        let curveTag name = tag name |> Option.bind (fun (p,n) -> curve bytes p n)
        let inverseCurveTag name = tag name |> Option.bind (fun (p,n) -> inverseCurve bytes p n)
        let xyzTag name =
            tag name |> Option.bind (fun (p,n) ->
                if n < 20 || signature bytes p <> "XYZ " then None
                else Some (s15Fixed bytes (p+8), s15Fixed bytes (p+12), s15Fixed bytes (p+16)))
        match tag "A2B0" with
        | Some (p,n) ->
            lut bytes p n channels 3 false |> Option.map (fun (sampleBytes, transform) ->
                let toPcs c0 c1 c2 c3 =
                    let struct(a,b,c,_) = transform c0 c1 c2 c3
                    let scale = if pcs = "XYZ " then (if sampleBytes = 1 then 255.0/128.0 else 65535.0/32768.0) else 1.0
                    toPcs pcs sampleBytes (a*scale) (b*scale) (c*scale)
                let inverse =
                    tag "B2A0" |> Option.bind (fun (p,n) ->
                        // Non-XYZ inputs require an identity matrix.
                        let identity = n >= 48 && ([0..8] |> List.forall (fun i ->
                            int32 (u32 bytes (p+12+4*i)) = (if i % 4 = 0 then 65536 else 0)))
                        if pcs <> "XYZ " && not identity then None else
                        lut bytes p n 3 channels (pcs = "XYZ ") |> Option.map (fun (width, inverse) ->
                            fun x y z ->
                                let struct(a,b,c) = encodePcs pcs width x y z
                                inverse a b c 0.0))
                let fromPcs =
                    if channels = 3 then inverse |> Option.map (fun inverse ->
                        fun x y z ->
                            let struct(a,b,c,_) = inverse x y z
                            struct(a,b,c))
                    else None
                let fromPcs4 = if channels = 4 then inverse else None
                { Channels = channels; ToPcs = Some toPcs; FromPcs = fromPcs; FromPcs4 = fromPcs4
                  Transform = fun c0 c1 c2 c3 ->
                    let struct(x,y,z) = toPcs c0 c1 c2 c3
                    xyzD50ToRgb x y z })
        | None ->
            match channels, pcs with
            | 1, "XYZ " ->
                curveTag "kTRC" |> Option.map (fun trc ->
                    let white = xyzTag "wtpt" |> Option.defaultValue (0.9642,1.0,0.8249)
                    let toPcs c0 _ _ _ =
                        let y = trc c0
                        let wx,wy,wz = white
                        adaptXYZToD50 (struct(wx,wy,wz)) (wx*y) (wy*y) (wz*y)
                    { Channels = 1; ToPcs = Some toPcs; FromPcs = None; FromPcs4 = None; Transform = fun c0 _ _ _ ->
                        let struct(x,y,z) = toPcs c0 0.0 0.0 0.0
                        xyzD50ToRgb x y z })
            | 3, "XYZ " ->
                match curveTag "rTRC", curveTag "gTRC", curveTag "bTRC", xyzTag "rXYZ", xyzTag "gXYZ", xyzTag "bXYZ" with
                | Some rt, Some gt, Some bt, Some (rx,ry,rz), Some (gx,gy,gz), Some (bx,by,bz) ->
                    let toPcs c0 c1 c2 _ =
                        let r,g,b = rt c0, gt c1, bt c2
                        struct(rx*r+gx*g+bx*b, ry*r+gy*g+by*b, rz*r+gz*g+bz*b)
                    let determinant = rx*(gy*bz-by*gz) - gx*(ry*bz-by*rz) + bx*(ry*gz-gy*rz)
                    let fromPcs =
                        match inverseCurveTag "rTRC", inverseCurveTag "gTRC", inverseCurveTag "bTRC" with
                        | Some ri, Some gi, Some bi when abs determinant > 1e-12 ->
                            Some (fun x y z ->
                                let r = ((gy*bz-by*gz)*x + (bx*gz-gx*bz)*y + (gx*by-bx*gy)*z) / determinant
                                let g = ((by*rz-ry*bz)*x + (rx*bz-bx*rz)*y + (bx*ry-rx*by)*z) / determinant
                                let b = ((ry*gz-gy*rz)*x + (gx*rz-rx*gz)*y + (rx*gy-gx*ry)*z) / determinant
                                struct(ri r, gi g, bi b))
                        | _ -> None
                    Some { Channels = 3; ToPcs = Some toPcs; FromPcs = fromPcs; FromPcs4 = None; Transform = fun c0 c1 c2 _ ->
                        let struct(x,y,z) = toPcs c0 c1 c2 0.0
                        xyzD50ToRgb x y z }
                | _ -> None
            | _ -> None
