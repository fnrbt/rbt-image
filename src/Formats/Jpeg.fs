/// Jpeg decoder. Placeholder.
module Rbt.Image.Formats.Jpeg

open Rbt.Image
open Rbt.Image.Codecs

let probe (data: byte[]) : ImageInfo = unsupported "Jpeg is not implemented yet"

let decode (data: byte[]) (ctx: DecodeContext) : RawImage = unsupported "Jpeg is not implemented yet"
