namespace Rbt.Image

open System
open Rbt.Image.Codecs
open Rbt.Image.Formats

/// What `Rendition.make` is asked for.
type RenditionOptions =
    { /// The longest side of the result in pixels (aspect kept, never enlarged). 0 = the size of the image.
      MaxDimension: int
      /// JPEG quality 1..100.
      Quality: int
      Subsampling: JpegSubsampling
      /// Optimal Huffman tables (about 5 to 10 % smaller files, a little slower).
      OptimizeHuffman: bool
      /// Colour behind transparent pixels (0xAARRGGBB, alpha ignored). Default white.
      Background: uint32
      /// Carry the source's ICC profile (JPEG, PNG, WebP, HEIC) over to the rendition, so that wide-gamut
      /// pictures (iPhone Display P3) keep their colours. Pixels are never converted. EXIF and everything else
      /// is dropped whatever this says.
      KeepIccProfile: bool
      /// Average in linear light when shrinking (see DecodeOptions.LinearLight).
      LinearLight: bool
      /// Sharpen after shrinking (see DecodeOptions.Sharpen).
      Sharpen: float
      Limits: DecodeLimits }

    static member Default =
        { MaxDimension = 4096
          Quality = 85
          Subsampling = Yuv420
          OptimizeHuffman = true
          Background = 0xFFFFFFFFu
          KeepIccProfile = true
          LinearLight = false
          Sharpen = 0.0
          Limits = DecodeLimits.Default }

type RenditionResult =
    { /// The encoded file.
      Bytes: byte[]
      Width: int
      Height: int
      /// The format of Bytes: always Jpeg.
      Format: ImageFormat
      /// The format the picture came from.
      SourceFormat: ImageFormat }

/// Renditions for display: a picture of any supported format, shrunk while it is decoded (a JPEG in the DCT, a HEIC grid
/// tile by tile, so the full-size picture is never held), turned upright, and written as a baseline JPEG without
/// EXIF, GPS or any other metadata.
module Rendition =

    // ---- ICC profiles of the sources

    /// A plausible ICC profile: size field, signature, and the data colour space we can pair with the pixels.
    let private usable (profile: byte[]) (gray: bool) : bool =
        profile.Length >= 128 && profile.Length <= 16 * 1024 * 1024
        && Bytes.u32be profile 0 = uint32 profile.Length
        && Bytes.startsWith profile 36 "acsp"
        && Bytes.startsWith profile 16 (if gray then "GRAY" else "RGB ")

    let private jpegIcc (data: byte[]) : byte[] =
        let chunks = Collections.Generic.Dictionary<int, byte[]>()
        let mutable count = 0
        let mutable p = 2
        let mutable go = true
        while go && p + 4 <= data.Length do
            if data.[p] <> 0xFFuy then go <- false
            else
                let m = int data.[p + 1]
                if m = 0xFF then p <- p + 1
                elif m = 0xDA || m = 0xD9 then go <- false
                elif m = 0x01 || (m >= 0xD0 && m <= 0xD8) then p <- p + 2
                else
                    let len = Bytes.u16be data (p + 2)
                    if len < 2 || p + 2 + len > data.Length then go <- false
                    else
                        if m = 0xE2 && len >= 16 && Bytes.startsWith data (p + 4) "ICC_PROFILE\000" then
                            let seq = int data.[p + 4 + 12]
                            count <- int data.[p + 4 + 13]
                            if not (chunks.ContainsKey seq) then chunks.[seq] <- Array.sub data (p + 4 + 14) (len - 16)
                        p <- p + 2 + len
        if count = 0 || chunks.Count <> count then null
        else
            let parts = [| for i in 1 .. count -> (match chunks.TryGetValue i with | true, c -> c | _ -> null) |]
            if parts |> Array.exists isNull then null else Array.concat parts

    let private pngIcc (data: byte[]) : byte[] =
        let mutable p = 8
        let mutable result : byte[] = null
        let mutable go = true
        while go && p + 12 <= data.Length do
            let len = int (Bytes.u32be data p)
            if len < 0 || p + 12 + len > data.Length then go <- false
            elif Bytes.startsWith data (p + 4) "iCCP" then
                // name, 0, compression method 0, zlib data
                let mutable q = p + 8
                while q < p + 8 + len && data.[q] <> 0uy do
                    q <- q + 1
                if q + 2 < p + 8 + len && data.[q + 1] = 0uy then
                    let r = Inflate.toArray (DecodeContext()) true data (q + 2) (p + 8 + len - q - 2) (16 * 1024 * 1024)
                    if r.Complete then result <- Array.sub r.Output 0 r.Length
                go <- false
            elif Bytes.startsWith data (p + 4) "PLTE" || Bytes.startsWith data (p + 4) "IDAT" then go <- false
            else p <- p + 12 + len
        result

    let private webpIcc (data: byte[]) : byte[] =
        let mutable p = 12
        let mutable result : byte[] = null
        while isNull result && p + 8 <= data.Length do
            let len = int (Bytes.u32le data (p + 4))
            if len < 0 || p + 8 + len > data.Length then p <- data.Length
            else
                if Bytes.startsWith data p "ICCP" then result <- Array.sub data (p + 8) len
                p <- p + 8 + len + (len &&& 1)
        result

    let private heicIcc (data: byte[]) : byte[] =
        let a = Heic.analyze data
        match a.Colour |> List.tryPick (fun c -> match c with Heif.Icc(s, l) -> Some(s, l) | _ -> None) with
        | Some(s, l) when s >= 0 && l > 0 && s + l <= data.Length -> Array.sub data s l
        | _ -> null

    /// The embedded ICC profile of an encoded image, or null (not present, not a format that carries one, or damaged).
    let iccProfile (data: byte[]) : byte[] =
        try
            match ImageDecoder.DetectFormat data with
            | ImageFormat.Jpeg -> jpegIcc data
            | ImageFormat.Png -> pngIcc data
            | ImageFormat.WebP -> webpIcc data
            | ImageFormat.Heic -> heicIcc data
            | _ -> null
        with _ -> null

    let private makeUnguarded (data: byte[]) (options: RenditionOptions) : Result<RenditionResult, DecodeError> =
        let max = if options.MaxDimension < 0 then 0 else options.MaxDimension
        let decodeOptions =
            { DecodeOptions.Default with
                Limits = options.Limits
                MaxWidth = max
                MaxHeight = max
                LinearLight = options.LinearLight
                Sharpen = options.Sharpen }
        match ImageDecoder.Decode(data, decodeOptions) with
        | Error e -> Error e
        | Ok img ->
            let bitmap = img.Frames.[0].Bitmap
            let icc =
                if options.KeepIccProfile then
                    let p = iccProfile data
                    if not (isNull p) && Codec.run (fun () -> usable p false) = Ok true then p else null
                else null
            let encodeOptions =
                { JpegEncodeOptions.Default with
                    Quality = options.Quality
                    Subsampling = options.Subsampling
                    OptimizeHuffman = options.OptimizeHuffman
                    Background = options.Background
                    Premultiplied = true
                    IccProfile = icc }
            match ImageEncoder.EncodeJpeg(bitmap, encodeOptions) with
            | Error e -> Error e
            | Ok bytes ->
                Ok { Bytes = bytes
                     Width = bitmap.Width
                     Height = bitmap.Height
                     Format = ImageFormat.Jpeg
                     SourceFormat = img.Info.Format }

    /// Decode, shrink, orient and encode. Never throws: unexpected exceptions come back as InternalError.
    let make (data: byte[]) (options: RenditionOptions) : Result<RenditionResult, DecodeError> =
        match Codec.run (fun () -> makeUnguarded data options) with
        | Ok r -> r
        | Error e -> Error e
