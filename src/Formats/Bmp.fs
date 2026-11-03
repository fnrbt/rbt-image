/// Bmp decoder. Placeholder.
module Rbt.Image.Formats.Bmp

open Rbt.Image
open Rbt.Image.Codecs

let probe (data: byte[]) : ImageInfo = unsupported "Bmp is not implemented yet"

let decode (data: byte[]) (ctx: DecodeContext) : RawImage = unsupported "Bmp is not implemented yet"
