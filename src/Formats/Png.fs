/// Png decoder. Placeholder.
module Rbt.Image.Formats.Png

open Rbt.Image
open Rbt.Image.Codecs

let probe (data: byte[]) : ImageInfo = unsupported "Png is not implemented yet"

let decode (data: byte[]) (ctx: DecodeContext) : RawImage = unsupported "Png is not implemented yet"
