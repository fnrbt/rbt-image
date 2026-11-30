namespace Rbt.Image

open Rbt.Image.Codecs
open Rbt.Image.Formats

/// Image encoding. Like `ImageDecoder`, nothing here throws: failures come back as DecodeError.
[<AbstractClass; Sealed>]
type ImageEncoder =

    /// Encode a bitmap (0xAARRGGBB pixels, premultiplied unless `options.Premultiplied` is false) as a baseline
    /// JPEG. Transparent pixels are composited over `options.Background`. The output is deterministic and equal
    /// on .NET and in Fable; it holds no EXIF or other metadata (only JFIF and, if given, the ICC profile).
    static member EncodeJpeg(bitmap: Bitmap, options: JpegEncodeOptions) : Result<byte[], DecodeError> =
        Codec.run (fun () ->
            if isNull (box bitmap) || isNull bitmap.Pixels then invalid "jpeg encode: no pixels"
            JpegEncode.encode bitmap.Width bitmap.Height bitmap.Pixels options)

    static member EncodeJpeg(bitmap: Bitmap) : Result<byte[], DecodeError> =
        ImageEncoder.EncodeJpeg(bitmap, JpegEncodeOptions.Default)
