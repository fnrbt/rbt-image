/// WebP decoder. Placeholder.
module Rbt.Image.Formats.WebP

open Rbt.Image
open Rbt.Image.Codecs

let probe (data: byte[]) : ImageInfo = unsupported "WebP is not implemented yet"

let decode (data: byte[]) (ctx: DecodeContext) : RawImage = unsupported "WebP is not implemented yet"
