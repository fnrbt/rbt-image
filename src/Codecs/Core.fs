// Building blocks shared by every codec: failure signalling, the per-decode allocation
// budget, bounds-checked byte reads and EXIF orientation.
//
// Codec functions in Rbt.Image.Codecs raise DecodeFailure for a clean failure (corrupt,
// truncated, over a limit). Use `Codec.run` to get a Result instead. Any other exception
// escaping a codec is a bug.
//
// Contract for a whole-file format decoder (Rbt.Image.Formats.<Format>):
//   probe  : byte[] -> ImageInfo            (header only)
//   decode : byte[] -> DecodeContext -> RawImage
// Pixels are produced as straight (non-premultiplied) 0xAARRGGBB; ImageDecoder
// premultiplies, applies orientation and downscales.
namespace Rbt.Image.Codecs

open System
open Rbt.Image

exception DecodeFailure of DecodeError

[<AutoOpen>]
module Fail =
    let inline fail (e: DecodeError) : 'a = raise (DecodeFailure e)
    let inline invalid (msg: string) : 'a = raise (DecodeFailure(InvalidData msg))
    let inline truncated () : 'a = raise (DecodeFailure Truncated)
    let inline unsupported (msg: string) : 'a = raise (DecodeFailure(UnsupportedFeature msg))

/// Switch for the System.Numerics.Vector code paths (.NET only). The scalar paths are the
/// reference; the conformance gate runs both. Under Fable this is always false.
module Simd =
#if FABLE_COMPILER
    let enabled () = false
    let setEnabled (_: bool) = ()
#else
    let mutable private on = System.Numerics.Vector.IsHardwareAccelerated
    let enabled () = on
    let setEnabled (value: bool) = on <- value && System.Numerics.Vector.IsHardwareAccelerated
#endif

module Codec =
    /// Run a codec function, turning DecodeFailure and unexpected exceptions into Error.
    let run (f: unit -> 'T) : Result<'T, DecodeError> =
        try Ok (f ())
        with
        | DecodeFailure e -> Error e
#if !FABLE_COMPILER
        | :? OutOfMemoryException -> Error (LimitExceeded "out of memory")
        | :? InsufficientExecutionStackException -> Error (LimitExceeded "stack")
        | ex ->
            // The innermost frame tells which codec line failed (fuzzing, bug reports).
            let at =
                match ex.StackTrace with
                | null -> ""
                | st -> (st.Split('\n').[0]).Trim()
            Error (InternalError (ex.GetType().Name + ": " + ex.Message + " " + at))
#else
        | ex -> Error (InternalError ex.Message)
#endif

/// A frame on the full canvas, straight alpha 0xAARRGGBB, Width*Height pixels.
type RawFrame = { Pixels: uint32[]; DelayMs: int }

type RawImage =
    { /// Size of the frames as decoded (stored orientation; a JPEG decoded with DCT
      /// scaling reports the scaled size).
      Width: int
      Height: int
      Frames: RawFrame list
      LoopCount: int
      /// EXIF orientation 1..8 found in the file (1 if none).
      Orientation: int
      /// The decode stopped early on truncated/corrupt data; frames hold what was decoded.
      Partial: bool
      HasAlpha: bool }

/// Per-decode state: options and the allocation budget. Codecs allocate every buffer whose
/// size depends on the input through it, so a hostile header cannot allocate without bound.
type DecodeContext(options: DecodeOptions) =
    let mutable allocated = 0L
    new() = DecodeContext(DecodeOptions.Default)
    member _.Options = options
    member _.Limits = options.Limits
    member _.Allocated = allocated

    /// Account for `bytes` of allocation; raises LimitExceeded when over budget.
    member _.Reserve(bytes: int64) =
        if bytes < 0L then fail (LimitExceeded "negative allocation")
        allocated <- allocated + bytes
        if allocated > options.Limits.MaxAllocationBytes then
            fail (LimitExceeded(sprintf "allocation budget of %d bytes exceeded" options.Limits.MaxAllocationBytes))

    /// Return budget for a buffer that is no longer referenced.
    member _.Release(bytes: int64) = allocated <- max 0L (allocated - bytes)

    /// Check a canvas size against MaxPixels (and sanity: positive, int-addressable).
    member _.CheckDimensions(width: int, height: int) =
        if width <= 0 || height <= 0 then invalid (sprintf "invalid dimensions %dx%d" width height)
        let px = int64 width * int64 height
        if px > options.Limits.MaxPixels then
            fail (LimitExceeded(sprintf "%dx%d exceeds the %d pixel limit" width height options.Limits.MaxPixels))
        if px > 0x1FFF_FFFFL then fail (LimitExceeded(sprintf "%dx%d is too large to address" width height))

    /// Check an element count and account for `count * elementSize` bytes.
    member this.ReserveArray(count: int64, elementSize: int) =
        if count < 0L || count > 0x7FFFFFC7L then fail (LimitExceeded(sprintf "array of %d elements" count))
        this.Reserve(count * int64 elementSize)

    /// Allocate an array of `count` elements of `elementSize` bytes, within budget. Inline so
    /// that Fable sees the element type (a non-inline generic zeroCreate gives an untyped
    /// array of nulls under Fable).
    member inline this.Alloc<'T>(count: int64, elementSize: int) : 'T[] =
        this.ReserveArray(count, elementSize)
        Array.zeroCreate<'T> (int count)

    member this.AllocBytes(count: int64) : byte[] =
        this.ReserveArray(count, 1)
        Array.zeroCreate<byte> (int count)
    member this.AllocPixels(count: int64) : uint32[] =
        this.ReserveArray(count, 4)
        Array.zeroCreate<uint32> (int count)
    member this.AllocInt16(count: int64) : int16[] =
        this.ReserveArray(count, 2)
        Array.zeroCreate<int16> (int count)
    member this.AllocInt32(count: int64) : int32[] =
        this.ReserveArray(count, 4)
        Array.zeroCreate<int32> (int count)

    /// Frames still allowed (Animate=false means 1).
    member _.FrameBudget = if options.Animate then max 1 options.Limits.MaxFrames else 1

/// Bounds-checked big/little-endian reads. Out-of-range reads raise Truncated.
module Bytes =
    let inline ensure (data: byte[]) (pos: int) (count: int) =
        if pos < 0 || count < 0 || pos > data.Length - count then truncated ()

    let u8 (data: byte[]) (pos: int) : int =
        ensure data pos 1
        int data.[pos]

    let u16be (data: byte[]) (pos: int) : int =
        ensure data pos 2
        (int data.[pos] <<< 8) ||| int data.[pos + 1]

    let u16le (data: byte[]) (pos: int) : int =
        ensure data pos 2
        int data.[pos] ||| (int data.[pos + 1] <<< 8)

    let u24le (data: byte[]) (pos: int) : int =
        ensure data pos 3
        int data.[pos] ||| (int data.[pos + 1] <<< 8) ||| (int data.[pos + 2] <<< 16)

    let u32be (data: byte[]) (pos: int) : uint32 =
        ensure data pos 4
        (uint32 data.[pos] <<< 24) ||| (uint32 data.[pos + 1] <<< 16) ||| (uint32 data.[pos + 2] <<< 8) ||| uint32 data.[pos + 3]

    let u32le (data: byte[]) (pos: int) : uint32 =
        ensure data pos 4
        uint32 data.[pos] ||| (uint32 data.[pos + 1] <<< 8) ||| (uint32 data.[pos + 2] <<< 16) ||| (uint32 data.[pos + 3] <<< 24)

    let i32le (data: byte[]) (pos: int) : int = int (u32le data pos)

    /// True when data[pos..] starts with the ASCII string s.
    let startsWith (data: byte[]) (pos: int) (s: string) =
        pos >= 0 && data.Length - pos >= s.Length
        && (let mutable ok = true
            for i in 0 .. s.Length - 1 do
                if data.[pos + i] <> byte s.[i] then ok <- false
            ok)

/// EXIF orientation from a TIFF-structured EXIF block (starting at the "II"/"MM" header).
module Exif =
    /// The orientation (1..8) in the TIFF data at data[start..start+length), or 1.
    let orientation (data: byte[]) (start: int) (length: int) : int =
        try
            let fin = min data.Length (start + length)
            if start < 0 || start + 8 > fin then 1
            else
                let little =
                    if data.[start] = byte 'I' && data.[start + 1] = byte 'I' then Some true
                    elif data.[start] = byte 'M' && data.[start + 1] = byte 'M' then Some false
                    else None
                match little with
                | None -> 1
                | Some le ->
                    let rd16 p =
                        if p < 0 || p + 2 > fin then -1
                        elif le then Bytes.u16le data p
                        else Bytes.u16be data p
                    let rd32 p =
                        if p < 0 || p + 4 > fin then -1L
                        elif le then int64 (Bytes.u32le data p)
                        else int64 (Bytes.u32be data p)
                    let ifd = rd32 (start + 4)
                    if ifd < 8L || ifd > int64 (fin - start) then 1
                    else
                        let ifdPos = start + int ifd
                        let count = rd16 ifdPos
                        let mutable result = 1
                        let mutable i = 0
                        while i < count && i < 512 do
                            let e = ifdPos + 2 + i * 12
                            if e + 12 <= fin && rd16 e = 0x0112 then
                                let v = rd16 (e + 8)
                                if v >= 1 && v <= 8 then result <- v
                                i <- count
                            i <- i + 1
                        result
        with DecodeFailure _ -> 1
