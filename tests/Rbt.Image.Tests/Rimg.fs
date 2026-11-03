/// Reference images written by tools/ref/refdecode (straight RGBA, all frames).
module Rbt.Image.Tests.Rimg

open System
open System.IO

type RefImage = { Width: int; Height: int; Loop: int; Frames: (int * uint32[]) list }

/// RGBA bytes to 0xAARRGGBB.
let ofRgba (bytes: byte[]) (offset: int) (count: int) : uint32[] =
    Array.init count (fun i ->
        let p = offset + 4 * i
        (uint32 bytes.[p + 3] <<< 24) ||| (uint32 bytes.[p] <<< 16) ||| (uint32 bytes.[p + 1] <<< 8) ||| uint32 bytes.[p + 2])

let read (path: string) : RefImage =
    let d = File.ReadAllBytes path
    if d.Length < 20 || Text.Encoding.ASCII.GetString(d, 0, 4) <> "RIMG" then failwithf "%s: not an RIMG file" path
    let u32 o = int (BitConverter.ToUInt32(d, o))
    let w, h, n, loop = u32 4, u32 8, u32 12, u32 16
    let size = w * h
    let frames =
        [ for k in 0 .. n - 1 do
            let o = 20 + k * (4 + size * 4)
            yield u32 o, ofRgba d (o + 4) size ]
    { Width = w; Height = h; Loop = loop; Frames = frames }

/// Where tools/conformance.sh put the reference for a corpus file (rel to tests/corpus).
let refPath (cacheDir: string) (rel: string) = Path.Combine(cacheDir, rel + ".rimg")
let errPath (cacheDir: string) (rel: string) = Path.Combine(cacheDir, rel + ".err")
