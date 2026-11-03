/// Gif decoder. Placeholder.
module Rbt.Image.Formats.Gif

open Rbt.Image
open Rbt.Image.Codecs

let probe (data: byte[]) : ImageInfo = unsupported "Gif is not implemented yet"

let decode (data: byte[]) (ctx: DecodeContext) : RawImage = unsupported "Gif is not implemented yet"
