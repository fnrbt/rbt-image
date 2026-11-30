namespace Rbt.Image

open System
open Rbt.Image.Codecs
open Rbt.Image.Formats

/// Entry points: format detection, header probe and decode.
/// None of these throw; failures come back as DecodeError.
[<AbstractClass; Sealed>]
type ImageDecoder =

    /// Detect the format from the first bytes of data[offset .. offset + length).
    static member DetectFormat(data: byte[], offset: int, length: int) : ImageFormat =
        let n = max 0 (min length (data.Length - offset))
        let byteAt i = data.[offset + i]
        let at i (s: string) =
            n >= i + s.Length
            && (let mutable ok = true
                for k in 0 .. s.Length - 1 do
                    if byteAt (i + k) <> byte s.[k] then ok <- false
                ok)
        if n >= 8 && byteAt 0 = 0x89uy && at 1 "PNG\r\n\026\n" then ImageFormat.Png
        elif n >= 3 && byteAt 0 = 0xFFuy && byteAt 1 = 0xD8uy && byteAt 2 = 0xFFuy then ImageFormat.Jpeg
        elif at 0 "GIF87a" || at 0 "GIF89a" then ImageFormat.Gif
        elif at 0 "RIFF" && at 8 "WEBP" then ImageFormat.WebP
        elif at 0 "BM" && n >= 14 then ImageFormat.Bmp
        elif n >= 6 && byteAt 0 = 0uy && byteAt 1 = 0uy && byteAt 3 = 0uy && (byteAt 2 = 1uy || byteAt 2 = 2uy)
             && (byteAt 4 <> 0uy || byteAt 5 <> 0uy) then
            if byteAt 2 = 1uy then ImageFormat.Ico else ImageFormat.Cur
        elif at 4 "ftyp" then
            // ISOBMFF: AVIF when the major or a compatible brand is avif/avis, else HEIC for the
            // HEIF brands (mif1 and msf1 are shared with AVIF, so AVIF wins).
            let boxSize = (int (byteAt 0) <<< 24) ||| (int (byteAt 1) <<< 16) ||| (int (byteAt 2) <<< 8) ||| int (byteAt 3)
            let fin = min n (if boxSize >= 16 then boxSize else n)
            let mutable avif = false
            let mutable heic = false
            let mutable off = 8
            while not avif && off + 4 <= fin && off <= 128 do
                if off <> 12 then
                    if at off "avif" || at off "avis" then avif <- true
                    elif at off "heic" || at off "heix" || at off "heim" || at off "heis" || at off "hevc"
                         || at off "hevx" || at off "hevm" || at off "hevs" || at off "mif1" || at off "msf1" then
                        heic <- true
                off <- off + 4
            if avif then ImageFormat.Avif elif heic then ImageFormat.Heic else ImageFormat.Unknown
        else ImageFormat.Unknown

    static member DetectFormat(data: byte[]) : ImageFormat =
        ImageDecoder.DetectFormat(data, 0, data.Length)

    /// Read the header only: format, display size, frame count, alpha.
    static member Probe(data: byte[]) : Result<ImageInfo, DecodeError> =
        let run () =
            match ImageDecoder.DetectFormat data with
            | ImageFormat.Png -> Png.probe data
            | ImageFormat.Jpeg -> Jpeg.probe data
            | ImageFormat.Gif -> Gif.probe data
            | ImageFormat.Bmp -> Bmp.probe data
            | ImageFormat.Ico | ImageFormat.Cur -> Ico.probe data
            | ImageFormat.WebP -> WebP.probe data
            | ImageFormat.Heic -> Heic.probe data
            | f -> fail (UnsupportedFormat f)
        Codec.run run

    /// Decode to pixels (see Bitmap for the layout).
    static member Decode(data: byte[], options: DecodeOptions) : Result<DecodedImage, DecodeError> =
        let run () =
            let ctx = DecodeContext(options)
            let format = ImageDecoder.DetectFormat data
            let info, raw =
                match format with
                | ImageFormat.Png -> Png.probe data, Png.decode data ctx
                | ImageFormat.Jpeg -> Jpeg.probe data, Jpeg.decode data ctx
                | ImageFormat.Gif -> Gif.probe data, Gif.decode data ctx
                | ImageFormat.Bmp -> Bmp.probe data, Bmp.decode data ctx
                | ImageFormat.Ico | ImageFormat.Cur -> Ico.probe data, Ico.decode data ctx
                | ImageFormat.WebP -> WebP.probe data, WebP.decode data ctx
                | ImageFormat.Heic ->
                    // A grid bound to a smaller size is decoded and downscaled tile by tile.
                    Heic.probe data, (match Heic.decodeFitted data ctx with Some r -> r | None -> Heic.decode data ctx)
                | f -> fail (UnsupportedFormat f)
            if List.isEmpty raw.Frames then fail Truncated
            let orientation = if options.ApplyOrientation then raw.Orientation else 1
            let swap = orientation >= 5
            // The bound applies to the displayed image.
            let dispW, dispH = if swap then raw.Height, raw.Width else raw.Width, raw.Height
            let outW, outH = Resample.fitSize dispW dispH options.MaxWidth options.MaxHeight
            let scaledW, scaledH = if swap then outH, outW else outW, outH
            let frames =
                raw.Frames
                |> List.map (fun f ->
                    let px = f.Pixels
                    if px.Length <> raw.Width * raw.Height then
                        fail (InternalError "frame size does not match the canvas")
                    // Resampling needs premultiplied colour; straight output without
                    // resampling never goes through premultiplication (it is lossy).
                    let resize = scaledW <> raw.Width || scaledH <> raw.Height
                    let premul = raw.HasAlpha && (options.Premultiply || resize)
                    if premul then PixelBuffer.premultiply px
                    let scaled = Resample.downscaleWith options.LinearLight ctx px raw.Width raw.Height scaledW scaledH
                    if resize && options.Sharpen > 0.0 then
                        // The ratio against the file's own size (a JPEG decoded with DCT scaling counts too).
                        let ratio = float (max info.Width info.Height) / float (max outW outH)
                        Resample.sharpen scaled scaledW scaledH (Resample.sharpenAmount options.Sharpen ratio)
                    let oriented, w, h = PixelBuffer.orient ctx orientation scaled scaledW scaledH
                    if premul && not options.Premultiply then PixelBuffer.unpremultiply oriented
                    { Bitmap = { Width = w; Height = h; Pixels = oriented }; DelayMs = f.DelayMs })
                |> List.toArray
            { Info = info
              Frames = frames
              LoopCount = raw.LoopCount
              IsPartial = raw.Partial }
        Codec.run run

    static member Decode(data: byte[]) = ImageDecoder.Decode(data, DecodeOptions.Default)
