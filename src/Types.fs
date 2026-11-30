namespace Rbt.Image

/// The container format of an encoded image, detected from its first bytes.
[<RequireQualifiedAccess>]
type ImageFormat =
    | Png
    | Jpeg
    | Gif
    | Bmp
    | Ico
    | Cur
    | WebP
    /// HEIC / HEIF with HEVC images (iPhone photos): single images and grids, intra (I slice) coding only.
    | Heic
    /// Recognised but not decoded by this library.
    | Avif
    | Unknown

/// What the header says, read without decoding pixels.
type ImageInfo =
    { Format: ImageFormat
      /// Display size: for a JPEG or WebP with an EXIF orientation that swaps the axes
      /// (orientations 5 to 8) this is the size after rotation.
      Width: int
      Height: int
      /// 1 for a still image. GIF, APNG and animated WebP report the number of frames.
      FrameCount: int
      /// True when the image may contain non-opaque pixels (alpha channel, tRNS,
      /// transparent colour index, ...). False guarantees an opaque decode.
      HasAlpha: bool
      /// EXIF orientation 1..8 (1 = as stored). Applied by decode unless disabled.
      Orientation: int }

/// Why a decode or probe produced no image.
type DecodeError =
    /// Not a format this library decodes (includes AVIF and anything unrecognised).
    | UnsupportedFormat of ImageFormat
    /// A valid file that uses a feature this library does not implement.
    | UnsupportedFeature of string
    /// The data is corrupt and nothing displayable could be recovered.
    | InvalidData of string
    /// The data ends before anything displayable was decoded.
    | Truncated
    /// The image exceeds DecodeLimits (pixels, allocation or frames).
    | LimitExceeded of string
    /// A decoder bug caught by the safety net. Never expected; the fuzzer counts these.
    | InternalError of string

/// Bounds on the work a decode may do. Every decode checks them before allocating.
type DecodeLimits =
    { /// Largest canvas (width * height) accepted.
      MaxPixels: int64
      /// Largest total of the big buffers (pixels, planes, frame canvases, inflate output)
      /// one decode may allocate.
      MaxAllocationBytes: int64
      /// Animated images: at most this many frames are decoded; the rest are dropped.
      MaxFrames: int }

    static member Default =
        { MaxPixels = 268_435_456L          // 16384 x 16384
          MaxAllocationBytes = 2_147_483_648L
          MaxFrames = 2000 }

type DecodeOptions =
    { Limits: DecodeLimits
      /// Downscale so the image fits in MaxWidth x MaxHeight, keeping the aspect ratio and
      /// never enlarging. 0 means no bound on that axis. JPEG uses DCT scaling first.
      MaxWidth: int
      MaxHeight: int
      /// Decode every frame of an animation. When false only the first frame is decoded.
      Animate: bool
      /// Apply the EXIF orientation (JPEG, WebP). When false pixels are as stored.
      ApplyOrientation: bool
      /// Output premultiplied alpha (the renderer's format). When false colour is straight.
      Premultiply: bool
      /// Downscaling only: average in linear light (sRGB decoded, averaged, encoded again) instead of on the
      /// stored values. Slower; keeps small bright details from darkening. Off by default.
      LinearLight: bool
      /// Downscaling only: unsharp-mask the result. 0 = off (the default). 1 = the standard strength, an amount
      /// that grows with the reduction ratio (about 0.12 per halving, at most 0.6); other values scale it.
      Sharpen: float }

    static member Default =
        { Limits = DecodeLimits.Default
          MaxWidth = 0
          MaxHeight = 0
          Animate = false
          ApplyOrientation = true
          Premultiply = true
          LinearLight = false
          Sharpen = 0.0 }

/// Pixels of one frame. Each uint32 is 0xAARRGGBB, i.e. bytes B, G, R, A in memory
/// (BGRA little-endian), premultiplied unless DecodeOptions.Premultiply is false.
/// Row-major, stride = Width.
type Bitmap =
    { Width: int
      Height: int
      Pixels: uint32[] }

/// One displayable frame: the whole canvas with blending and disposal already applied.
type Frame =
    { Bitmap: Bitmap
      /// Display time in milliseconds as stored in the file (no browser clamping).
      DelayMs: int }

type DecodedImage =
    { Info: ImageInfo
      /// At least one frame. Width/Height of each frame are the output size (after
      /// downscaling and orientation).
      Frames: Frame[]
      /// Animation loop count: 0 = forever. 1 for still images.
      LoopCount: int
      /// True when the data was truncated or corrupt part-way and the frames hold what
      /// could be decoded (undecoded pixels are transparent black), as browsers show it.
      IsPartial: bool }

/// Chroma subsampling of an encoded JPEG.
type JpegSubsampling =
    /// 4:2:0: chroma at half width and height (what cjpeg and browsers write by default).
    | Yuv420
    /// 4:4:4: chroma at full resolution.
    | Yuv444

/// Options of the JPEG encoder (baseline sequential, 8 bit, Huffman coded).
type JpegEncodeOptions =
    { /// 1 (smallest) to 100 (best), the IJG scale of the standard quantisation tables (libjpeg's `-quality`).
      Quality: int
      Subsampling: JpegSubsampling
      /// Write one grey component (the luma of the pixels) instead of YCbCr.
      Grayscale: bool
      /// Compute Huffman tables for this image (smaller files, a second pass over the coefficients)
      /// instead of the standard tables of ITU T.81 Annex K.
      OptimizeHuffman: bool
      /// Transparent pixels are composited over this colour (0xAARRGGBB; alpha is ignored). Default white.
      Background: uint32
      /// The input pixels are premultiplied (what `ImageDecoder` returns by default). False: straight alpha.
      Premultiplied: bool
      /// An ICC profile to embed (APP2 chunks), or null for none. No EXIF or other metadata is ever written.
      IccProfile: byte[] }

    static member Default =
        { Quality = 85
          Subsampling = Yuv420
          Grayscale = false
          OptimizeHuffman = false
          Background = 0xFFFFFFFFu
          Premultiplied = true
          IccProfile = null }
