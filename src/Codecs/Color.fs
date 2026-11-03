namespace Rbt.Image.Codecs

/// Unpacking of packed samples (bit depths 1, 2, 4, 8, 16, MSB-first within a byte as PNG,
/// PDF and TIFF store them) and scaling to 8 bits.
module Unpack =

    /// Read `count` samples of `bitDepth` bits starting at src[offset] into dst[dstOffset..]
    /// as raw values (0 .. 2^bitDepth - 1). 16-bit samples are big-endian.
    let samples (bitDepth: int) (src: byte[]) (offset: int) (count: int) (dst: int[]) (dstOffset: int) =
        match bitDepth with
        | 8 ->
            for i in 0 .. count - 1 do
                dst.[dstOffset + i] <- int src.[offset + i]
        | 16 ->
            for i in 0 .. count - 1 do
                dst.[dstOffset + i] <- (int src.[offset + 2 * i] <<< 8) ||| int src.[offset + 2 * i + 1]
        | 1 | 2 | 4 ->
            let perByte = 8 / bitDepth
            let mask = (1 <<< bitDepth) - 1
            for i in 0 .. count - 1 do
                let b = int src.[offset + i / perByte]
                let shift = 8 - bitDepth * (i % perByte + 1)
                dst.[dstOffset + i] <- (b >>> shift) &&& mask
        | _ -> invalid (sprintf "unsupported bit depth %d" bitDepth)

    /// Scale a raw sample of `bitDepth` bits to 0..255 (low depths replicate bits as
    /// PNG requires; 16 bits keep the high byte, as stb_image and libpng's strip_16 do).
    let inline scaleTo8 (bitDepth: int) (v: int) : int =
        match bitDepth with
        | 8 -> v
        | 16 -> v >>> 8
        | 1 -> v * 255
        | 2 -> v * 85
        | 4 -> v * 17
        | _ -> (v * 255) / ((1 <<< bitDepth) - 1)

    /// Bytes in one packed row of `width` pixels of `channels` samples of `bitDepth` bits.
    let rowBytes (width: int) (channels: int) (bitDepth: int) : int =
        int ((int64 width * int64 channels * int64 bitDepth + 7L) / 8L)

/// Colour conversions to straight 0xAARRGGBB.
module Color =

    let inline clamp255 (v: int) = if v < 0 then 0 elif v > 255 then 255 else v

    let inline gray (y: int) : uint32 = Argb.opaque y y y

    // ---- YCbCr (JFIF, full range) ------------------------------------------------------
    // libjpeg-turbo's jdcolor.c tables (16-bit fixed point, ONE_HALF rounding), the
    // arithmetic browsers' JPEG decoders use. stb_image's (the former native helper)
    // differs from it by at most 1 per channel.

    let scaleBits = 16
    let oneHalf = 1 <<< (scaleBits - 1)
    let inline fix (x: float) = int (x * float (1 <<< scaleBits) + 0.5)

    /// Cr -> R term, Cb -> B term, and the two G terms (pre-scaled), indexed by 0..255.
    let crR = Array.init 256 (fun i -> (fix 1.40200 * (i - 128) + oneHalf) >>> scaleBits)
    let cbB = Array.init 256 (fun i -> (fix 1.77200 * (i - 128) + oneHalf) >>> scaleBits)
    let crG = Array.init 256 (fun i -> -(fix 0.71414) * (i - 128))
    let cbG = Array.init 256 (fun i -> -(fix 0.34414) * (i - 128) + oneHalf)

    let inline ycbcr (y: int) (cb: int) (cr: int) : uint32 =
        let r = clamp255 (y + crR.[cr])
        let g = clamp255 (y + ((cbG.[cb] + crG.[cr]) >>> scaleBits))
        let b = clamp255 (y + cbB.[cb])
        Argb.opaque r g b

    /// YCbCr rows to pixels: dst[dstOffset + i] for i < count.
    let ycbcrRow (y: byte[]) (yOff: int) (cb: byte[]) (cbOff: int) (cr: byte[]) (crOff: int)
                 (dst: uint32[]) (dstOffset: int) (count: int) =
        for i in 0 .. count - 1 do
            dst.[dstOffset + i] <- ycbcr (int y.[yOff + i]) (int cb.[cbOff + i]) (int cr.[crOff + i])

    // ---- CMYK ---------------------------------------------------------------------------

    /// CMYK as Adobe writes it in JPEG (inverted: 255 = no ink) to RGB, the way browsers
    /// (and stb_image) do it without a colour profile: r = c * k / 255.
    let inline cmykInverted (c: int) (m: int) (y: int) (k: int) : uint32 =
        let inline mul a b =
            let t = a * b + 128
            (t + (t >>> 8)) >>> 8
        Argb.opaque (mul c k) (mul m k) (mul y k)

    /// Plain CMYK (0 = no ink, as PDF DeviceCMYK and non-Adobe files store it).
    let inline cmyk (c: int) (m: int) (y: int) (k: int) : uint32 =
        cmykInverted (255 - c) (255 - m) (255 - y) (255 - k)

    /// YCCK (Adobe transform 2) to RGB, as libjpeg (ycck_cmyk_convert) and stb_image do:
    /// the YCC part converts to R'G'B', the stored (inverted) CMY is 255 - R'..., and K is
    /// stored inverted; then cmykInverted.
    let inline ycck (y: int) (cb: int) (cr: int) (k: int) : uint32 =
        let p = ycbcr y cb cr
        cmykInverted (255 - Argb.r p) (255 - Argb.g p) (255 - Argb.b p) k

    // ---- Palettes ------------------------------------------------------------------------

    /// Expand palette indices to pixels; an index outside the palette gives `outside`.
    let expandPalette (indices: int[]) (iOff: int) (count: int) (palette: uint32[]) (outside: uint32)
                      (dst: uint32[]) (dstOffset: int) =
        let n = palette.Length
        for i in 0 .. count - 1 do
            let ix = indices.[iOff + i]
            dst.[dstOffset + i] <- if ix >= 0 && ix < n then palette.[ix] else outside
