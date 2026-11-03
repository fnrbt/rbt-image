/// Ico decoder. Placeholder.
module Rbt.Image.Formats.Ico

open Rbt.Image
open Rbt.Image.Codecs

let probe (data: byte[]) : ImageInfo = unsupported "Ico is not implemented yet"

let decode (data: byte[]) (ctx: DecodeContext) : RawImage = unsupported "Ico is not implemented yet"
