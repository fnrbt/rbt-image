// Copyright 2012 Mozilla Foundation
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
// http://www.apache.org/licenses/LICENSE-2.0
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.
//
// Port of pdf.js src/core/arithmetic_decoder.js, JPEG 2000 Annex C.
module Rbt.Image.Codecs.ArithmeticDecoder

// (Qe, next MPS state, next LPS state, switch MPS)
let private qeTable =
    [| (0x5601,1,1,1); (0x3401,2,6,0); (0x1801,3,9,0); (0x0ac1,4,12,0)
       (0x0521,5,29,0); (0x0221,38,33,0); (0x5601,7,6,1); (0x5401,8,14,0)
       (0x4801,9,14,0); (0x3801,10,14,0); (0x3001,11,17,0); (0x2401,12,18,0)
       (0x1c01,13,20,0); (0x1601,29,21,0); (0x5601,15,14,1); (0x5401,16,14,0)
       (0x5101,17,15,0); (0x4801,18,16,0); (0x3801,19,17,0); (0x3401,20,18,0)
       (0x3001,21,19,0); (0x2801,22,19,0); (0x2401,23,20,0); (0x2201,24,21,0)
       (0x1c01,25,22,0); (0x1801,26,23,0); (0x1601,27,24,0); (0x1401,28,25,0)
       (0x1201,29,26,0); (0x1101,30,27,0); (0x0ac1,31,28,0); (0x09c1,32,29,0)
       (0x08a1,33,30,0); (0x0521,34,31,0); (0x0441,35,32,0); (0x02a1,36,33,0)
       (0x0221,37,34,0); (0x0141,38,35,0); (0x0111,39,36,0); (0x0085,40,37,0)
       (0x0049,41,38,0); (0x0025,42,39,0); (0x0015,43,40,0); (0x0009,44,41,0)
       (0x0005,45,42,0); (0x0001,45,43,0); (0x5601,46,46,0) |]

/// QM arithmetic decoder. Context bytes contain the probability state in bits
/// 1..7 and the most probable symbol in bit 0. End is exclusive.
type Decoder(data: byte[], start: int, endExclusive: int) =
    do
        if isNull data || start < 0 || endExclusive > data.Length || start >= endExclusive then
            invalidArg "data" "Invalid arithmetic-coded data range"

    let mutable bp = start
    let mutable chigh = int data.[start]
    let mutable clow = 0
    let mutable ct = 0
    let mutable a = 0x8000

    let byteIn () =
        let current = if bp < endExclusive then int data.[bp] else 0xff
        if current = 0xff then
            let next = if bp + 1 < endExclusive then int data.[bp + 1] else 0xff
            if next > 0x8f then
                clow <- clow + 0xff00
                ct <- 8
            else
                bp <- bp + 1
                clow <- clow + (next <<< 9)
                ct <- 7
        else
            bp <- bp + 1
            clow <- clow + (if bp < endExclusive then int data.[bp] <<< 8 else 0xff00)
            ct <- 8
        if clow > 0xffff then
            chigh <- chigh + (clow >>> 16)
            clow <- clow &&& 0xffff

    do
        byteIn ()
        chigh <- ((chigh <<< 7) &&& 0xffff) ||| ((clow >>> 9) &&& 0x7f)
        clow <- (clow <<< 7) &&& 0xffff
        ct <- ct - 7

    member _.ReadBit(contexts: byte[], pos: int) : int =
        let mutable state = int contexts.[pos] >>> 1
        let mutable mps = int contexts.[pos] &&& 1
        let qe, nmps, nlps, switchFlag = qeTable.[state]
        let mutable interval = a - qe
        let mutable result = 0
        let mutable renormalize = true
        if chigh < qe then
            if interval < qe then
                interval <- qe
                result <- mps
                state <- nmps
            else
                interval <- qe
                result <- 1 ^^^ mps
                if switchFlag = 1 then mps <- result
                state <- nlps
        else
            chigh <- chigh - qe
            if (interval &&& 0x8000) <> 0 then
                a <- interval
                result <- mps
                renormalize <- false
            elif interval < qe then
                result <- 1 ^^^ mps
                if switchFlag = 1 then mps <- result
                state <- nlps
            else
                result <- mps
                state <- nmps
        if renormalize then
            let mutable looping = true
            while looping do
                if ct = 0 then byteIn ()
                interval <- interval <<< 1
                chigh <- ((chigh <<< 1) &&& 0xffff) ||| ((clow >>> 15) &&& 1)
                clow <- (clow <<< 1) &&& 0xffff
                ct <- ct - 1
                looping <- (interval &&& 0x8000) = 0
            a <- interval
            contexts.[pos] <- byte ((state <<< 1) ||| mps)
        result
