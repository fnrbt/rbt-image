/// WebP lossy (VP8 key frame) decoder: a port of libwebp 1.5.0 (src/dec/vp8_dec.c,
/// tree_dec.c, quant_dec.c, frame_dec.c, src/dsp/dec.c, src/utils/bit_reader*) with the
/// same integer arithmetic, followed by WebPDecodeRGBA's output path (fancy upsampling,
/// src/dsp/upsampling.c and yuv.h). No dithering, like libwebp's default options.
module Rbt.Image.Formats.Vp8

open Rbt.Image
open Rbt.Image.Codecs
open System.Runtime.CompilerServices

// Tables from libwebp 1.5.0 (src/dec/tree_dec.c, src/dec/quant_dec.c), extracted by script.
/// [type][band][ctx][proba] = 4 x 8 x 3 x 11
let private kCoeffsProba0 : byte[] =
    [|
       128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       253uy; 136uy; 254uy; 255uy; 228uy; 219uy; 128uy; 128uy; 128uy; 128uy; 128uy
       189uy; 129uy; 242uy; 255uy; 227uy; 213uy; 255uy; 219uy; 128uy; 128uy; 128uy
       106uy; 126uy; 227uy; 252uy; 214uy; 209uy; 255uy; 255uy; 128uy; 128uy; 128uy
       1uy; 98uy; 248uy; 255uy; 236uy; 226uy; 255uy; 255uy; 128uy; 128uy; 128uy
       181uy; 133uy; 238uy; 254uy; 221uy; 234uy; 255uy; 154uy; 128uy; 128uy; 128uy
       78uy; 134uy; 202uy; 247uy; 198uy; 180uy; 255uy; 219uy; 128uy; 128uy; 128uy
       1uy; 185uy; 249uy; 255uy; 243uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       184uy; 150uy; 247uy; 255uy; 236uy; 224uy; 128uy; 128uy; 128uy; 128uy; 128uy
       77uy; 110uy; 216uy; 255uy; 236uy; 230uy; 128uy; 128uy; 128uy; 128uy; 128uy
       1uy; 101uy; 251uy; 255uy; 241uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       170uy; 139uy; 241uy; 252uy; 236uy; 209uy; 255uy; 255uy; 128uy; 128uy; 128uy
       37uy; 116uy; 196uy; 243uy; 228uy; 255uy; 255uy; 255uy; 128uy; 128uy; 128uy
       1uy; 204uy; 254uy; 255uy; 245uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       207uy; 160uy; 250uy; 255uy; 238uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       102uy; 103uy; 231uy; 255uy; 211uy; 171uy; 128uy; 128uy; 128uy; 128uy; 128uy
       1uy; 152uy; 252uy; 255uy; 240uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       177uy; 135uy; 243uy; 255uy; 234uy; 225uy; 128uy; 128uy; 128uy; 128uy; 128uy
       80uy; 129uy; 211uy; 255uy; 194uy; 224uy; 128uy; 128uy; 128uy; 128uy; 128uy
       1uy; 1uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       246uy; 1uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       198uy; 35uy; 237uy; 223uy; 193uy; 187uy; 162uy; 160uy; 145uy; 155uy; 62uy
       131uy; 45uy; 198uy; 221uy; 172uy; 176uy; 220uy; 157uy; 252uy; 221uy; 1uy
       68uy; 47uy; 146uy; 208uy; 149uy; 167uy; 221uy; 162uy; 255uy; 223uy; 128uy
       1uy; 149uy; 241uy; 255uy; 221uy; 224uy; 255uy; 255uy; 128uy; 128uy; 128uy
       184uy; 141uy; 234uy; 253uy; 222uy; 220uy; 255uy; 199uy; 128uy; 128uy; 128uy
       81uy; 99uy; 181uy; 242uy; 176uy; 190uy; 249uy; 202uy; 255uy; 255uy; 128uy
       1uy; 129uy; 232uy; 253uy; 214uy; 197uy; 242uy; 196uy; 255uy; 255uy; 128uy
       99uy; 121uy; 210uy; 250uy; 201uy; 198uy; 255uy; 202uy; 128uy; 128uy; 128uy
       23uy; 91uy; 163uy; 242uy; 170uy; 187uy; 247uy; 210uy; 255uy; 255uy; 128uy
       1uy; 200uy; 246uy; 255uy; 234uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       109uy; 178uy; 241uy; 255uy; 231uy; 245uy; 255uy; 255uy; 128uy; 128uy; 128uy
       44uy; 130uy; 201uy; 253uy; 205uy; 192uy; 255uy; 255uy; 128uy; 128uy; 128uy
       1uy; 132uy; 239uy; 251uy; 219uy; 209uy; 255uy; 165uy; 128uy; 128uy; 128uy
       94uy; 136uy; 225uy; 251uy; 218uy; 190uy; 255uy; 255uy; 128uy; 128uy; 128uy
       22uy; 100uy; 174uy; 245uy; 186uy; 161uy; 255uy; 199uy; 128uy; 128uy; 128uy
       1uy; 182uy; 249uy; 255uy; 232uy; 235uy; 128uy; 128uy; 128uy; 128uy; 128uy
       124uy; 143uy; 241uy; 255uy; 227uy; 234uy; 128uy; 128uy; 128uy; 128uy; 128uy
       35uy; 77uy; 181uy; 251uy; 193uy; 211uy; 255uy; 205uy; 128uy; 128uy; 128uy
       1uy; 157uy; 247uy; 255uy; 236uy; 231uy; 255uy; 255uy; 128uy; 128uy; 128uy
       121uy; 141uy; 235uy; 255uy; 225uy; 227uy; 255uy; 255uy; 128uy; 128uy; 128uy
       45uy; 99uy; 188uy; 251uy; 195uy; 217uy; 255uy; 224uy; 128uy; 128uy; 128uy
       1uy; 1uy; 251uy; 255uy; 213uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       203uy; 1uy; 248uy; 255uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       137uy; 1uy; 177uy; 255uy; 224uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       253uy; 9uy; 248uy; 251uy; 207uy; 208uy; 255uy; 192uy; 128uy; 128uy; 128uy
       175uy; 13uy; 224uy; 243uy; 193uy; 185uy; 249uy; 198uy; 255uy; 255uy; 128uy
       73uy; 17uy; 171uy; 221uy; 161uy; 179uy; 236uy; 167uy; 255uy; 234uy; 128uy
       1uy; 95uy; 247uy; 253uy; 212uy; 183uy; 255uy; 255uy; 128uy; 128uy; 128uy
       239uy; 90uy; 244uy; 250uy; 211uy; 209uy; 255uy; 255uy; 128uy; 128uy; 128uy
       155uy; 77uy; 195uy; 248uy; 188uy; 195uy; 255uy; 255uy; 128uy; 128uy; 128uy
       1uy; 24uy; 239uy; 251uy; 218uy; 219uy; 255uy; 205uy; 128uy; 128uy; 128uy
       201uy; 51uy; 219uy; 255uy; 196uy; 186uy; 128uy; 128uy; 128uy; 128uy; 128uy
       69uy; 46uy; 190uy; 239uy; 201uy; 218uy; 255uy; 228uy; 128uy; 128uy; 128uy
       1uy; 191uy; 251uy; 255uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       223uy; 165uy; 249uy; 255uy; 213uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       141uy; 124uy; 248uy; 255uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       1uy; 16uy; 248uy; 255uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       190uy; 36uy; 230uy; 255uy; 236uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy
       149uy; 1uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       1uy; 226uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       247uy; 192uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       240uy; 128uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       1uy; 134uy; 252uy; 255uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       213uy; 62uy; 250uy; 255uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       55uy; 93uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       202uy; 24uy; 213uy; 235uy; 186uy; 191uy; 220uy; 160uy; 240uy; 175uy; 255uy
       126uy; 38uy; 182uy; 232uy; 169uy; 184uy; 228uy; 174uy; 255uy; 187uy; 128uy
       61uy; 46uy; 138uy; 219uy; 151uy; 178uy; 240uy; 170uy; 255uy; 216uy; 128uy
       1uy; 112uy; 230uy; 250uy; 199uy; 191uy; 247uy; 159uy; 255uy; 255uy; 128uy
       166uy; 109uy; 228uy; 252uy; 211uy; 215uy; 255uy; 174uy; 128uy; 128uy; 128uy
       39uy; 77uy; 162uy; 232uy; 172uy; 180uy; 245uy; 178uy; 255uy; 255uy; 128uy
       1uy; 52uy; 220uy; 246uy; 198uy; 199uy; 249uy; 220uy; 255uy; 255uy; 128uy
       124uy; 74uy; 191uy; 243uy; 183uy; 193uy; 250uy; 221uy; 255uy; 255uy; 128uy
       24uy; 71uy; 130uy; 219uy; 154uy; 170uy; 243uy; 182uy; 255uy; 255uy; 128uy
       1uy; 182uy; 225uy; 249uy; 219uy; 240uy; 255uy; 224uy; 128uy; 128uy; 128uy
       149uy; 150uy; 226uy; 252uy; 216uy; 205uy; 255uy; 171uy; 128uy; 128uy; 128uy
       28uy; 108uy; 170uy; 242uy; 183uy; 194uy; 254uy; 223uy; 255uy; 255uy; 128uy
       1uy; 81uy; 230uy; 252uy; 204uy; 203uy; 255uy; 192uy; 128uy; 128uy; 128uy
       123uy; 102uy; 209uy; 247uy; 188uy; 196uy; 255uy; 233uy; 128uy; 128uy; 128uy
       20uy; 95uy; 153uy; 243uy; 164uy; 173uy; 255uy; 203uy; 128uy; 128uy; 128uy
       1uy; 222uy; 248uy; 255uy; 216uy; 213uy; 128uy; 128uy; 128uy; 128uy; 128uy
       168uy; 175uy; 246uy; 252uy; 235uy; 205uy; 255uy; 255uy; 128uy; 128uy; 128uy
       47uy; 116uy; 215uy; 255uy; 211uy; 212uy; 255uy; 255uy; 128uy; 128uy; 128uy
       1uy; 121uy; 236uy; 253uy; 212uy; 214uy; 255uy; 255uy; 128uy; 128uy; 128uy
       141uy; 84uy; 213uy; 252uy; 201uy; 202uy; 255uy; 219uy; 128uy; 128uy; 128uy
       42uy; 80uy; 160uy; 240uy; 162uy; 185uy; 255uy; 205uy; 128uy; 128uy; 128uy
       1uy; 1uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       244uy; 1uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
       238uy; 1uy; 255uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy; 128uy
    |]
let private kCoeffsUpdateProba : byte[] =
    [|
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       176uy; 246uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       223uy; 241uy; 252uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       249uy; 253uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 244uy; 252uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       234uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 246uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       239uy; 253uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 248uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       251uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 253uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       251uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 254uy; 253uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       250uy; 255uy; 254uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       217uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       225uy; 252uy; 241uy; 253uy; 255uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy
       234uy; 250uy; 241uy; 250uy; 253uy; 255uy; 253uy; 254uy; 255uy; 255uy; 255uy
       255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       223uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       238uy; 253uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 248uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       249uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       247uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 253uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       252uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 254uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       250uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       186uy; 251uy; 250uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       234uy; 251uy; 244uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       251uy; 251uy; 243uy; 253uy; 254uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy
       255uy; 253uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       236uy; 253uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       251uy; 253uy; 253uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       248uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       250uy; 254uy; 252uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       248uy; 254uy; 249uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 253uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       246uy; 253uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       252uy; 254uy; 251uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 254uy; 252uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       248uy; 254uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       253uy; 255uy; 254uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 251uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       245uy; 251uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       253uy; 253uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 251uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       252uy; 253uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 252uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       249uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 253uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       250uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       254uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
       255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy; 255uy
    |]
/// [top][left][9]
let private kBModesProba : byte[] =
    [|
       231uy; 120uy; 48uy; 89uy; 115uy; 113uy; 120uy; 152uy; 112uy
       152uy; 179uy; 64uy; 126uy; 170uy; 118uy; 46uy; 70uy; 95uy
       175uy; 69uy; 143uy; 80uy; 85uy; 82uy; 72uy; 155uy; 103uy
       56uy; 58uy; 10uy; 171uy; 218uy; 189uy; 17uy; 13uy; 152uy
       114uy; 26uy; 17uy; 163uy; 44uy; 195uy; 21uy; 10uy; 173uy
       121uy; 24uy; 80uy; 195uy; 26uy; 62uy; 44uy; 64uy; 85uy
       144uy; 71uy; 10uy; 38uy; 171uy; 213uy; 144uy; 34uy; 26uy
       170uy; 46uy; 55uy; 19uy; 136uy; 160uy; 33uy; 206uy; 71uy
       63uy; 20uy; 8uy; 114uy; 114uy; 208uy; 12uy; 9uy; 226uy
       81uy; 40uy; 11uy; 96uy; 182uy; 84uy; 29uy; 16uy; 36uy
       134uy; 183uy; 89uy; 137uy; 98uy; 101uy; 106uy; 165uy; 148uy
       72uy; 187uy; 100uy; 130uy; 157uy; 111uy; 32uy; 75uy; 80uy
       66uy; 102uy; 167uy; 99uy; 74uy; 62uy; 40uy; 234uy; 128uy
       41uy; 53uy; 9uy; 178uy; 241uy; 141uy; 26uy; 8uy; 107uy
       74uy; 43uy; 26uy; 146uy; 73uy; 166uy; 49uy; 23uy; 157uy
       65uy; 38uy; 105uy; 160uy; 51uy; 52uy; 31uy; 115uy; 128uy
       104uy; 79uy; 12uy; 27uy; 217uy; 255uy; 87uy; 17uy; 7uy
       87uy; 68uy; 71uy; 44uy; 114uy; 51uy; 15uy; 186uy; 23uy
       47uy; 41uy; 14uy; 110uy; 182uy; 183uy; 21uy; 17uy; 194uy
       66uy; 45uy; 25uy; 102uy; 197uy; 189uy; 23uy; 18uy; 22uy
       88uy; 88uy; 147uy; 150uy; 42uy; 46uy; 45uy; 196uy; 205uy
       43uy; 97uy; 183uy; 117uy; 85uy; 38uy; 35uy; 179uy; 61uy
       39uy; 53uy; 200uy; 87uy; 26uy; 21uy; 43uy; 232uy; 171uy
       56uy; 34uy; 51uy; 104uy; 114uy; 102uy; 29uy; 93uy; 77uy
       39uy; 28uy; 85uy; 171uy; 58uy; 165uy; 90uy; 98uy; 64uy
       34uy; 22uy; 116uy; 206uy; 23uy; 34uy; 43uy; 166uy; 73uy
       107uy; 54uy; 32uy; 26uy; 51uy; 1uy; 81uy; 43uy; 31uy
       68uy; 25uy; 106uy; 22uy; 64uy; 171uy; 36uy; 225uy; 114uy
       34uy; 19uy; 21uy; 102uy; 132uy; 188uy; 16uy; 76uy; 124uy
       62uy; 18uy; 78uy; 95uy; 85uy; 57uy; 50uy; 48uy; 51uy
       193uy; 101uy; 35uy; 159uy; 215uy; 111uy; 89uy; 46uy; 111uy
       60uy; 148uy; 31uy; 172uy; 219uy; 228uy; 21uy; 18uy; 111uy
       112uy; 113uy; 77uy; 85uy; 179uy; 255uy; 38uy; 120uy; 114uy
       40uy; 42uy; 1uy; 196uy; 245uy; 209uy; 10uy; 25uy; 109uy
       88uy; 43uy; 29uy; 140uy; 166uy; 213uy; 37uy; 43uy; 154uy
       61uy; 63uy; 30uy; 155uy; 67uy; 45uy; 68uy; 1uy; 209uy
       100uy; 80uy; 8uy; 43uy; 154uy; 1uy; 51uy; 26uy; 71uy
       142uy; 78uy; 78uy; 16uy; 255uy; 128uy; 34uy; 197uy; 171uy
       41uy; 40uy; 5uy; 102uy; 211uy; 183uy; 4uy; 1uy; 221uy
       51uy; 50uy; 17uy; 168uy; 209uy; 192uy; 23uy; 25uy; 82uy
       138uy; 31uy; 36uy; 171uy; 27uy; 166uy; 38uy; 44uy; 229uy
       67uy; 87uy; 58uy; 169uy; 82uy; 115uy; 26uy; 59uy; 179uy
       63uy; 59uy; 90uy; 180uy; 59uy; 166uy; 93uy; 73uy; 154uy
       40uy; 40uy; 21uy; 116uy; 143uy; 209uy; 34uy; 39uy; 175uy
       47uy; 15uy; 16uy; 183uy; 34uy; 223uy; 49uy; 45uy; 183uy
       46uy; 17uy; 33uy; 183uy; 6uy; 98uy; 15uy; 32uy; 183uy
       57uy; 46uy; 22uy; 24uy; 128uy; 1uy; 54uy; 17uy; 37uy
       65uy; 32uy; 73uy; 115uy; 28uy; 128uy; 23uy; 128uy; 205uy
       40uy; 3uy; 9uy; 115uy; 51uy; 192uy; 18uy; 6uy; 223uy
       87uy; 37uy; 9uy; 115uy; 59uy; 77uy; 64uy; 21uy; 47uy
       104uy; 55uy; 44uy; 218uy; 9uy; 54uy; 53uy; 130uy; 226uy
       64uy; 90uy; 70uy; 205uy; 40uy; 41uy; 23uy; 26uy; 57uy
       54uy; 57uy; 112uy; 184uy; 5uy; 41uy; 38uy; 166uy; 213uy
       30uy; 34uy; 26uy; 133uy; 152uy; 116uy; 10uy; 32uy; 134uy
       39uy; 19uy; 53uy; 221uy; 26uy; 114uy; 32uy; 73uy; 255uy
       31uy; 9uy; 65uy; 234uy; 2uy; 15uy; 1uy; 118uy; 73uy
       75uy; 32uy; 12uy; 51uy; 192uy; 255uy; 160uy; 43uy; 51uy
       88uy; 31uy; 35uy; 67uy; 102uy; 85uy; 55uy; 186uy; 85uy
       56uy; 21uy; 23uy; 111uy; 59uy; 205uy; 45uy; 37uy; 192uy
       55uy; 38uy; 70uy; 124uy; 73uy; 102uy; 1uy; 34uy; 98uy
       125uy; 98uy; 42uy; 88uy; 104uy; 85uy; 117uy; 175uy; 82uy
       95uy; 84uy; 53uy; 89uy; 128uy; 100uy; 113uy; 101uy; 45uy
       75uy; 79uy; 123uy; 47uy; 51uy; 128uy; 81uy; 171uy; 1uy
       57uy; 17uy; 5uy; 71uy; 102uy; 57uy; 53uy; 41uy; 49uy
       38uy; 33uy; 13uy; 121uy; 57uy; 73uy; 26uy; 1uy; 85uy
       41uy; 10uy; 67uy; 138uy; 77uy; 110uy; 90uy; 47uy; 114uy
       115uy; 21uy; 2uy; 10uy; 102uy; 255uy; 166uy; 23uy; 6uy
       101uy; 29uy; 16uy; 10uy; 85uy; 128uy; 101uy; 196uy; 26uy
       57uy; 18uy; 10uy; 102uy; 102uy; 213uy; 34uy; 20uy; 43uy
       117uy; 20uy; 15uy; 36uy; 163uy; 128uy; 68uy; 1uy; 26uy
       102uy; 61uy; 71uy; 37uy; 34uy; 53uy; 31uy; 243uy; 192uy
       69uy; 60uy; 71uy; 38uy; 73uy; 119uy; 28uy; 222uy; 37uy
       68uy; 45uy; 128uy; 34uy; 1uy; 47uy; 11uy; 245uy; 171uy
       62uy; 17uy; 19uy; 70uy; 146uy; 85uy; 55uy; 62uy; 70uy
       37uy; 43uy; 37uy; 154uy; 100uy; 163uy; 85uy; 160uy; 1uy
       63uy; 9uy; 92uy; 136uy; 28uy; 64uy; 32uy; 201uy; 85uy
       75uy; 15uy; 9uy; 9uy; 64uy; 255uy; 184uy; 119uy; 16uy
       86uy; 6uy; 28uy; 5uy; 64uy; 255uy; 25uy; 248uy; 1uy
       56uy; 8uy; 17uy; 132uy; 137uy; 255uy; 55uy; 116uy; 128uy
       58uy; 15uy; 20uy; 82uy; 135uy; 57uy; 26uy; 121uy; 40uy
       164uy; 50uy; 31uy; 137uy; 154uy; 133uy; 25uy; 35uy; 218uy
       51uy; 103uy; 44uy; 131uy; 131uy; 123uy; 31uy; 6uy; 158uy
       86uy; 40uy; 64uy; 135uy; 148uy; 224uy; 45uy; 183uy; 128uy
       22uy; 26uy; 17uy; 131uy; 240uy; 154uy; 14uy; 1uy; 209uy
       45uy; 16uy; 21uy; 91uy; 64uy; 222uy; 7uy; 1uy; 197uy
       56uy; 21uy; 39uy; 155uy; 60uy; 138uy; 23uy; 102uy; 213uy
       83uy; 12uy; 13uy; 54uy; 192uy; 255uy; 68uy; 47uy; 28uy
       85uy; 26uy; 85uy; 85uy; 128uy; 128uy; 32uy; 146uy; 171uy
       18uy; 11uy; 7uy; 63uy; 144uy; 171uy; 4uy; 4uy; 246uy
       35uy; 27uy; 10uy; 146uy; 174uy; 171uy; 12uy; 26uy; 128uy
       190uy; 80uy; 35uy; 99uy; 180uy; 80uy; 126uy; 54uy; 45uy
       85uy; 126uy; 47uy; 87uy; 176uy; 51uy; 41uy; 20uy; 32uy
       101uy; 75uy; 128uy; 139uy; 118uy; 146uy; 116uy; 128uy; 85uy
       56uy; 41uy; 15uy; 176uy; 236uy; 85uy; 37uy; 9uy; 62uy
       71uy; 30uy; 17uy; 119uy; 118uy; 255uy; 17uy; 18uy; 138uy
       101uy; 38uy; 60uy; 138uy; 55uy; 70uy; 43uy; 26uy; 142uy
       146uy; 36uy; 19uy; 30uy; 171uy; 255uy; 97uy; 27uy; 20uy
       138uy; 45uy; 61uy; 62uy; 219uy; 1uy; 81uy; 188uy; 64uy
       32uy; 41uy; 20uy; 117uy; 151uy; 142uy; 20uy; 21uy; 163uy
       112uy; 19uy; 12uy; 61uy; 195uy; 128uy; 48uy; 4uy; 24uy
    |]
let private kDcTable : int[] =
    [|
       4; 5; 6; 7; 8; 9; 10; 10; 11; 12; 13; 14; 15; 16; 17; 17
       18; 19; 20; 20; 21; 21; 22; 22; 23; 23; 24; 25; 25; 26; 27; 28
       29; 30; 31; 32; 33; 34; 35; 36; 37; 37; 38; 39; 40; 41; 42; 43
       44; 45; 46; 46; 47; 48; 49; 50; 51; 52; 53; 54; 55; 56; 57; 58
       59; 60; 61; 62; 63; 64; 65; 66; 67; 68; 69; 70; 71; 72; 73; 74
       75; 76; 76; 77; 78; 79; 80; 81; 82; 83; 84; 85; 86; 87; 88; 89
       91; 93; 95; 96; 98; 100; 101; 102; 104; 106; 108; 110; 112; 114; 116; 118
       122; 124; 126; 128; 130; 132; 134; 136; 138; 140; 143; 145; 148; 151; 154; 157
    |]
let private kAcTable : int[] =
    [|
       4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 14; 15; 16; 17; 18; 19
       20; 21; 22; 23; 24; 25; 26; 27; 28; 29; 30; 31; 32; 33; 34; 35
       36; 37; 38; 39; 40; 41; 42; 43; 44; 45; 46; 47; 48; 49; 50; 51
       52; 53; 54; 55; 56; 57; 58; 60; 62; 64; 66; 68; 70; 72; 74; 76
       78; 80; 82; 84; 86; 88; 90; 92; 94; 96; 98; 100; 102; 104; 106; 108
       110; 112; 114; 116; 119; 122; 125; 128; 131; 134; 137; 140; 143; 146; 149; 152
       155; 158; 161; 164; 167; 170; 173; 177; 181; 185; 189; 193; 197; 201; 205; 209
       213; 217; 221; 225; 229; 234; 239; 245; 249; 254; 259; 264; 269; 274; 279; 284
    |]

let private kYModesIntra4 = [| 0; 1; -1; 2; -2; 3; 4; 6; -3; 5; -4; -5; -6; 7; -7; 8; -8; -9 |]
let private kZigzag = [| 0; 1; 4; 8; 5; 2; 3; 6; 9; 12; 13; 10; 7; 11; 14; 15 |]
let private kBands = [| 0; 1; 2; 3; 6; 4; 5; 6; 6; 6; 6; 6; 6; 6; 6; 7; 0 |]
let private kCat3 = [| 173; 148; 140 |]
let private kCat4 = [| 176; 155; 140; 135 |]
let private kCat5 = [| 180; 157; 141; 134; 130 |]
let private kCat6 = [| 254; 254; 243; 230; 196; 177; 153; 140; 133; 130; 129 |]
let private kCat3456 = [| kCat3; kCat4; kCat5; kCat6 |]

/// Shift that renormalises a range in 1..255: 7 - floor(log2 range).
let private kNormShift =
    Array.init 256 (fun r ->
        if r = 0 then 0
        else
            let mutable l = 0
            while (r >>> (l + 1)) <> 0 do
                l <- l + 1
            7 - l)

// ---------------------------------------------------------------------------------
// Boolean decoder (bit_reader_utils.c / bit_reader_inl_utils.h with BITS = 24).

[<AllowNullLiteral>]
type internal BoolDecoder(data: byte[], start: int, size: int) =
    let fin = start + size
    let loadMax = fin - 3          // three bytes at a time while pos < loadMax
    let mutable pos = start
    let mutable value = 0          // < 2^31
    let mutable range = 254        // range - 1
    let mutable bits = -8
    let mutable eof = false
    let norm = kNormShift

    member private _.LoadNewBytes() =
        if pos < loadMax then
            value <- (value <<< 24) ||| (int data.[pos] <<< 16) ||| (int data.[pos + 1] <<< 8) ||| int data.[pos + 2]
            pos <- pos + 3
            bits <- bits + 24
        elif pos < fin then
            bits <- bits + 8
            value <- int data.[pos] ||| (value <<< 8)
            pos <- pos + 1
        elif not eof then
            value <- value <<< 8
            bits <- bits + 8
            eof <- true
        else bits <- 0

    member this.Init() = this.LoadNewBytes()

    member _.Eof = eof

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member this.GetBit(prob: int) : int =
        if bits < 0 then this.LoadNewBytes()
        let p = bits
        let split = (range * prob) >>> 8
        let v = value >>> p
        let mutable r = 0
        let bit =
            if v > split then
                r <- range - split
                value <- value - ((split + 1) <<< p)
                1
            else
                r <- split + 1
                0
        let shift = norm.[r]
        bits <- bits - shift
        range <- (r <<< shift) - 1
        bit

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    member this.GetSigned(v: int) : int =
        if bits < 0 then this.LoadNewBytes()
        let p = bits
        let split = range >>> 1
        let vv = value >>> p
        let mask = (split - vv) >>> 31
        bits <- bits - 1
        range <- (range + mask) ||| 1
        value <- value - (((split + 1) &&& mask) <<< p)
        (v ^^^ mask) - mask

    member this.GetValue(n: int) : int =
        let mutable v = 0
        let mutable k = n
        while k > 0 do
            k <- k - 1
            v <- v ||| (this.GetBit 0x80 <<< k)
        v

    member this.GetSignedValue(n: int) : int =
        let v = this.GetValue n
        if this.GetBit 0x80 <> 0 then -v else v

    member this.Get() = this.GetBit 0x80

let private boolDecoder (data: byte[]) (start: int) (size: int) =
    let b = BoolDecoder(data, start, size)
    b.Init()
    b

// ---------------------------------------------------------------------------------
// Headers.

/// Width and height of a VP8 key frame at data[start..], or None (VP8GetInfo).
let readHeader (data: byte[]) (start: int) (fin: int) : (int * int) option =
    let size = fin - start
    if start < 0 || fin > data.Length || size < 10 then None
    elif not (data.[start + 3] = 0x9duy && data.[start + 4] = 0x01uy && data.[start + 5] = 0x2auy) then None
    else
        let bits = int data.[start] ||| (int data.[start + 1] <<< 8) ||| (int data.[start + 2] <<< 16)
        let w = ((int data.[start + 7] <<< 8) ||| int data.[start + 6]) &&& 0x3fff
        let h = ((int data.[start + 9] <<< 8) ||| int data.[start + 8]) &&& 0x3fff
        if bits &&& 1 <> 0 then None                    // not a key frame
        elif ((bits >>> 1) &&& 7) > 3 then None          // unknown profile
        elif (bits >>> 4) &&& 1 = 0 then None            // invisible
        elif (bits >>> 5) >= size then None              // partition length
        elif w = 0 || h = 0 then None
        else Some(w, h)

type private FInfo =
    { Limit: int
      ILevel: int
      Inner: bool
      HevThresh: int }

let private noFilter = { Limit = 0; ILevel = 0; Inner = false; HevThresh = 0 }

// ---------------------------------------------------------------------------------
// Transforms and predictors (dsp/dec.c). Work buffer layout as libwebp's yuv_b_.

[<Literal>]
let private BPS = 32
[<Literal>]
let private YOff = 40          // BPS * 1 + 8
[<Literal>]
let private UOff = 584         // YOff + BPS * 16 + BPS
[<Literal>]
let private VOff = 600         // UOff + 16

let inline private clip8 (v: int) = if v &&& ~~~0xff = 0 then v elif v < 0 then 0 else 255
let inline private mul1 (a: int) = ((a * 20091) >>> 16) + a
let inline private mul2 (a: int) = (a * 35468) >>> 16
let inline private wrap16 (v: int) = ((v + 32768) &&& 0xFFFF) - 32768

let private transformOne (src: int[]) (si: int) (dst: byte[]) (di: int) (tmp: int[]) =
    let mutable s = si
    let mutable t = 0
    for _ in 0 .. 3 do
        let a = src.[s] + src.[s + 8]
        let b = src.[s] - src.[s + 8]
        let c = mul2 src.[s + 4] - mul1 src.[s + 12]
        let d = mul1 src.[s + 4] + mul2 src.[s + 12]
        tmp.[t] <- a + d
        tmp.[t + 1] <- b + c
        tmp.[t + 2] <- b - c
        tmp.[t + 3] <- a - d
        t <- t + 4
        s <- s + 1
    t <- 0
    let mutable d0 = di
    for _ in 0 .. 3 do
        let dc = tmp.[t] + 4
        let a = dc + tmp.[t + 8]
        let b = dc - tmp.[t + 8]
        let c = mul2 tmp.[t + 4] - mul1 tmp.[t + 12]
        let d = mul1 tmp.[t + 4] + mul2 tmp.[t + 12]
        dst.[d0] <- byte (clip8 (int dst.[d0] + ((a + d) >>> 3)))
        dst.[d0 + 1] <- byte (clip8 (int dst.[d0 + 1] + ((b + c) >>> 3)))
        dst.[d0 + 2] <- byte (clip8 (int dst.[d0 + 2] + ((b - c) >>> 3)))
        dst.[d0 + 3] <- byte (clip8 (int dst.[d0 + 3] + ((a - d) >>> 3)))
        t <- t + 1
        d0 <- d0 + BPS

let private transformAC3 (src: int[]) (si: int) (dst: byte[]) (di: int) =
    let a = src.[si] + 4
    let c4 = mul2 src.[si + 4]
    let d4 = mul1 src.[si + 4]
    let c1 = mul2 src.[si + 1]
    let d1 = mul1 src.[si + 1]
    let inline store2 (y: int) (dc: int) =
        let o = di + y * BPS
        dst.[o] <- byte (clip8 (int dst.[o] + ((dc + d1) >>> 3)))
        dst.[o + 1] <- byte (clip8 (int dst.[o + 1] + ((dc + c1) >>> 3)))
        dst.[o + 2] <- byte (clip8 (int dst.[o + 2] + ((dc - c1) >>> 3)))
        dst.[o + 3] <- byte (clip8 (int dst.[o + 3] + ((dc - d1) >>> 3)))
    store2 0 (a + d4)
    store2 1 (a + c4)
    store2 2 (a - c4)
    store2 3 (a - d4)

let private transformDC (src: int[]) (si: int) (dst: byte[]) (di: int) =
    let dc = src.[si] + 4
    let add = dc >>> 3
    for j in 0 .. 3 do
        let o = di + j * BPS
        for i in 0 .. 3 do
            dst.[o + i] <- byte (clip8 (int dst.[o + i] + add))

let private transformWHT (src: int[]) (si: int) (out: int[]) (tmp: int[]) =
    for i in 0 .. 3 do
        let a0 = src.[si + i] + src.[si + 12 + i]
        let a1 = src.[si + 4 + i] + src.[si + 8 + i]
        let a2 = src.[si + 4 + i] - src.[si + 8 + i]
        let a3 = src.[si + i] - src.[si + 12 + i]
        tmp.[i] <- a0 + a1
        tmp.[8 + i] <- a0 - a1
        tmp.[4 + i] <- a3 + a2
        tmp.[12 + i] <- a3 - a2
    let mutable o = 0
    for i in 0 .. 3 do
        let dc = tmp.[i * 4] + 3
        let a0 = dc + tmp.[3 + i * 4]
        let a1 = tmp.[1 + i * 4] + tmp.[2 + i * 4]
        let a2 = tmp.[1 + i * 4] - tmp.[2 + i * 4]
        let a3 = dc - tmp.[3 + i * 4]
        out.[o] <- wrap16 ((a0 + a1) >>> 3)
        out.[o + 16] <- wrap16 ((a3 + a2) >>> 3)
        out.[o + 32] <- wrap16 ((a0 - a1) >>> 3)
        out.[o + 48] <- wrap16 ((a3 - a2) >>> 3)
        o <- o + 64

let inline private avg3 (a: int) (b: int) (c: int) = (a + 2 * b + c + 2) >>> 2
let inline private avg2 (a: int) (b: int) = (a + b + 1) >>> 1

let private trueMotion (d: byte[]) (o: int) (size: int) =
    let top = o - BPS
    let tl = int d.[top - 1]
    for y in 0 .. size - 1 do
        let row = o + y * BPS
        let l = int d.[row - 1] - tl
        for x in 0 .. size - 1 do
            d.[row + x] <- byte (clip8 (int d.[top + x] + l))

let private fill (d: byte[]) (o: int) (size: int) (v: int) =
    let b = byte v
    for y in 0 .. size - 1 do
        let row = o + y * BPS
        for x in 0 .. size - 1 do
            d.[row + x] <- b

let private predLuma16 (mode: int) (d: byte[]) (o: int) =
    match mode with
    | 0 ->
        let mutable dc = 16
        for j in 0 .. 15 do
            dc <- dc + int d.[o - 1 + j * BPS] + int d.[o + j - BPS]
        fill d o 16 (dc >>> 5)
    | 1 -> trueMotion d o 16
    | 2 ->
        for j in 0 .. 15 do
            System.Array.Copy(d, o - BPS, d, o + j * BPS, 16)
    | 3 ->
        for j in 0 .. 15 do
            let row = o + j * BPS
            let v = d.[row - 1]
            for x in 0 .. 15 do
                d.[row + x] <- v
    | 4 ->
        let mutable dc = 8
        for j in 0 .. 15 do
            dc <- dc + int d.[o - 1 + j * BPS]
        fill d o 16 (dc >>> 4)
    | 5 ->
        let mutable dc = 8
        for i in 0 .. 15 do
            dc <- dc + int d.[o + i - BPS]
        fill d o 16 (dc >>> 4)
    | _ -> fill d o 16 0x80

let private predChroma8 (mode: int) (d: byte[]) (o: int) =
    match mode with
    | 0 ->
        let mutable dc = 8
        for i in 0 .. 7 do
            dc <- dc + int d.[o + i - BPS] + int d.[o - 1 + i * BPS]
        fill d o 8 (dc >>> 4)
    | 1 -> trueMotion d o 8
    | 2 ->
        for j in 0 .. 7 do
            System.Array.Copy(d, o - BPS, d, o + j * BPS, 8)
    | 3 ->
        for j in 0 .. 7 do
            let row = o + j * BPS
            let v = d.[row - 1]
            for x in 0 .. 7 do
                d.[row + x] <- v
    | 4 ->
        // no top
        let mutable dc = 4
        for i in 0 .. 7 do
            dc <- dc + int d.[o - 1 + i * BPS]
        fill d o 8 (dc >>> 3)
    | 5 ->
        // no left
        let mutable dc = 4
        for i in 0 .. 7 do
            dc <- dc + int d.[o + i - BPS]
        fill d o 8 (dc >>> 3)
    | _ -> fill d o 8 0x80

let private predLuma4 (mode: int) (d: byte[]) (o: int) =
    let inline dst x y (v: int) = d.[o + x + y * BPS] <- byte v
    let inline top i = int d.[o + i - BPS]
    let inline left j = int d.[o - 1 + j * BPS]
    match mode with
    | 0 ->
        let mutable dc = 4
        for i in 0 .. 3 do
            dc <- dc + top i + left i
        fill d o 4 (dc >>> 3)
    | 1 -> trueMotion d o 4
    | 2 ->
        let v0 = avg3 (top -1) (top 0) (top 1)
        let v1 = avg3 (top 0) (top 1) (top 2)
        let v2 = avg3 (top 1) (top 2) (top 3)
        let v3 = avg3 (top 2) (top 3) (top 4)
        for y in 0 .. 3 do
            dst 0 y v0
            dst 1 y v1
            dst 2 y v2
            dst 3 y v3
    | 3 ->
        let a = top -1
        let b = left 0
        let c = left 1
        let dd = left 2
        let e = left 3
        let r0 = avg3 a b c
        let r1 = avg3 b c dd
        let r2 = avg3 c dd e
        let r3 = avg3 dd e e
        for x in 0 .. 3 do
            dst x 0 r0
            dst x 1 r1
            dst x 2 r2
            dst x 3 r3
    | 4 ->
        // RD
        let i = left 0
        let j = left 1
        let k = left 2
        let l = left 3
        let x = top -1
        let a = top 0
        let b = top 1
        let c = top 2
        let dd = top 3
        dst 0 3 (avg3 j k l)
        let v = avg3 i j k in (dst 1 3 v; dst 0 2 v)
        let v = avg3 x i j in (dst 2 3 v; dst 1 2 v; dst 0 1 v)
        let v = avg3 a x i in (dst 3 3 v; dst 2 2 v; dst 1 1 v; dst 0 0 v)
        let v = avg3 b a x in (dst 3 2 v; dst 2 1 v; dst 1 0 v)
        let v = avg3 c b a in (dst 3 1 v; dst 2 0 v)
        dst 3 0 (avg3 dd c b)
    | 5 ->
        // VR
        let i = left 0
        let j = left 1
        let k = left 2
        let x = top -1
        let a = top 0
        let b = top 1
        let c = top 2
        let dd = top 3
        let v = avg2 x a in (dst 0 0 v; dst 1 2 v)
        let v = avg2 a b in (dst 1 0 v; dst 2 2 v)
        let v = avg2 b c in (dst 2 0 v; dst 3 2 v)
        dst 3 0 (avg2 c dd)
        dst 0 3 (avg3 k j i)
        dst 0 2 (avg3 j i x)
        let v = avg3 i x a in (dst 0 1 v; dst 1 3 v)
        let v = avg3 x a b in (dst 1 1 v; dst 2 3 v)
        let v = avg3 a b c in (dst 2 1 v; dst 3 3 v)
        dst 3 1 (avg3 b c dd)
    | 6 ->
        // LD
        let a = top 0
        let b = top 1
        let c = top 2
        let dd = top 3
        let e = top 4
        let f = top 5
        let g = top 6
        let h = top 7
        dst 0 0 (avg3 a b c)
        let v = avg3 b c dd in (dst 1 0 v; dst 0 1 v)
        let v = avg3 c dd e in (dst 2 0 v; dst 1 1 v; dst 0 2 v)
        let v = avg3 dd e f in (dst 3 0 v; dst 2 1 v; dst 1 2 v; dst 0 3 v)
        let v = avg3 e f g in (dst 3 1 v; dst 2 2 v; dst 1 3 v)
        let v = avg3 f g h in (dst 3 2 v; dst 2 3 v)
        dst 3 3 (avg3 g h h)
    | 7 ->
        // VL
        let a = top 0
        let b = top 1
        let c = top 2
        let dd = top 3
        let e = top 4
        let f = top 5
        let g = top 6
        let h = top 7
        dst 0 0 (avg2 a b)
        let v = avg2 b c in (dst 1 0 v; dst 0 2 v)
        let v = avg2 c dd in (dst 2 0 v; dst 1 2 v)
        let v = avg2 dd e in (dst 3 0 v; dst 2 2 v)
        dst 0 1 (avg3 a b c)
        let v = avg3 b c dd in (dst 1 1 v; dst 0 3 v)
        let v = avg3 c dd e in (dst 2 1 v; dst 1 3 v)
        let v = avg3 dd e f in (dst 3 1 v; dst 2 3 v)
        dst 3 2 (avg3 e f g)
        dst 3 3 (avg3 f g h)
    | 8 ->
        // HD
        let i = left 0
        let j = left 1
        let k = left 2
        let l = left 3
        let x = top -1
        let a = top 0
        let b = top 1
        let c = top 2
        let v = avg2 i x in (dst 0 0 v; dst 2 1 v)
        let v = avg2 j i in (dst 0 1 v; dst 2 2 v)
        let v = avg2 k j in (dst 0 2 v; dst 2 3 v)
        dst 0 3 (avg2 l k)
        dst 3 0 (avg3 a b c)
        dst 2 0 (avg3 x a b)
        let v = avg3 i x a in (dst 1 0 v; dst 3 1 v)
        let v = avg3 j i x in (dst 1 1 v; dst 3 2 v)
        let v = avg3 k j i in (dst 1 2 v; dst 3 3 v)
        dst 1 3 (avg3 l k j)
    | _ ->
        // HU
        let i = left 0
        let j = left 1
        let k = left 2
        let l = left 3
        dst 0 0 (avg2 i j)
        let v = avg2 j k in (dst 2 0 v; dst 0 1 v)
        let v = avg2 k l in (dst 2 1 v; dst 0 2 v)
        dst 1 0 (avg3 i j k)
        let v = avg3 j k l in (dst 3 0 v; dst 1 1 v)
        let v = avg3 k l l in (dst 3 1 v; dst 1 2 v)
        dst 3 2 l
        dst 2 2 l
        dst 0 3 l
        dst 1 3 l
        dst 2 3 l
        dst 3 3 l

// ---------------------------------------------------------------------------------
// Loop filter (dsp/dec.c), on a plane with a stride. The per-pixel helpers of libwebp
// (NeedsFilter2, Hev, DoFilter2/4/6) are fused so each sample is loaded once.

let inline private sclip1 (v: int) = if v < -128 then -128 elif v > 127 then 127 else v
let inline private sclip2 (v: int) = if v < -16 then -16 elif v > 15 then 15 else v
let inline private clip1 (v: int) = if v &&& ~~~0xff = 0 then v elif v < 0 then 0 else 255
let inline private iabs (v: int) = if v < 0 then -v else v

/// SimpleVFilter16 (step = stride, along = 1) / SimpleHFilter16 (step = 1, along = stride).
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private simpleFilter16 (p: byte[]) (i: int) (step: int) (along: int) (thresh: int) =
    let thresh2 = 2 * thresh + 1
    let mutable o = i
    for _ in 0 .. 15 do
        let p1 = int p.[o - 2 * step]
        let p0 = int p.[o - step]
        let q0 = int p.[o]
        let q1 = int p.[o + step]
        if 4 * iabs (p0 - q0) + iabs (p1 - q1) <= thresh2 then
            let a = 3 * (q0 - p0) + sclip1 (p1 - q1)
            let a1 = sclip2 ((a + 4) >>> 3)
            let a2 = sclip2 ((a + 3) >>> 3)
            p.[o - step] <- byte (clip1 (p0 + a2))
            p.[o] <- byte (clip1 (q0 - a1))
        o <- o + along

/// FilterLoop26 (macroblock edges) when strong = true, FilterLoop24 (inner edges) otherwise.
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private filterLoop (strong: bool) (p: byte[]) (i: int) (hstride: int) (vstride: int) (size: int)
                       (thresh: int) (it: int) (hevThresh: int) =
    let thresh2 = 2 * thresh + 1
    let mutable o = i
    for _ in 0 .. size - 1 do
        let p1 = int p.[o - 2 * hstride]
        let p0 = int p.[o - hstride]
        let q0 = int p.[o]
        let q1 = int p.[o + hstride]
        if 4 * iabs (p0 - q0) + iabs (p1 - q1) <= thresh2 then
            let p3 = int p.[o - 4 * hstride]
            let p2 = int p.[o - 3 * hstride]
            let q2 = int p.[o + 2 * hstride]
            let q3 = int p.[o + 3 * hstride]
            if iabs (p3 - p2) <= it && iabs (p2 - p1) <= it && iabs (p1 - p0) <= it
               && iabs (q3 - q2) <= it && iabs (q2 - q1) <= it && iabs (q1 - q0) <= it then
                if iabs (p1 - p0) > hevThresh || iabs (q1 - q0) > hevThresh then
                    // DoFilter2
                    let a = 3 * (q0 - p0) + sclip1 (p1 - q1)
                    let a1 = sclip2 ((a + 4) >>> 3)
                    let a2 = sclip2 ((a + 3) >>> 3)
                    p.[o - hstride] <- byte (clip1 (p0 + a2))
                    p.[o] <- byte (clip1 (q0 - a1))
                elif strong then
                    // DoFilter6
                    let a = sclip1 (3 * (q0 - p0) + sclip1 (p1 - q1))
                    let a1 = (27 * a + 63) >>> 7
                    let a2 = (18 * a + 63) >>> 7
                    let a3 = (9 * a + 63) >>> 7
                    p.[o - 3 * hstride] <- byte (clip1 (p2 + a3))
                    p.[o - 2 * hstride] <- byte (clip1 (p1 + a2))
                    p.[o - hstride] <- byte (clip1 (p0 + a1))
                    p.[o] <- byte (clip1 (q0 - a1))
                    p.[o + hstride] <- byte (clip1 (q1 - a2))
                    p.[o + 2 * hstride] <- byte (clip1 (q2 - a3))
                else
                    // DoFilter4
                    let a = 3 * (q0 - p0)
                    let a1 = sclip2 ((a + 4) >>> 3)
                    let a2 = sclip2 ((a + 3) >>> 3)
                    let a3 = (a1 + 1) >>> 1
                    p.[o - 2 * hstride] <- byte (clip1 (p1 + a3))
                    p.[o - hstride] <- byte (clip1 (p0 + a2))
                    p.[o] <- byte (clip1 (q0 - a1))
                    p.[o + hstride] <- byte (clip1 (q1 - a3))
        o <- o + vstride


#if !FABLE_COMPILER && !NETSTANDARD2_0
/// Vector twins of the filters across a horizontal edge (the samples of one edge are
/// contiguous): 8 positions at a time in 16-bit lanes. Same integer arithmetic as the
/// scalar code, so the output is identical.
module private VFilter =
    open System
    open System.Runtime.Intrinsics

    let enabled = Vector128.IsHardwareAccelerated

    let inline load (p: byte[]) (off: int) : Vector128<int16> =
        let v = Vector64.Create<byte>(ReadOnlySpan<byte>(p, off, 8))
        Vector128.WidenLower(Vector128.Create(v, Vector64<byte>.Zero)).AsInt16()

    let inline store (p: byte[]) (off: int) (v: Vector128<int16>) =
        let c = Vector128.Min(Vector128.Max(v, Vector128<int16>.Zero), Vector128.Create(255s))
        Vector128.Narrow(c.AsUInt16(), c.AsUInt16()).GetLower().CopyTo(Span<byte>(p, off, 8))

    let inline clampV (lo: int16) (hi: int16) (v: Vector128<int16>) =
        Vector128.Min(Vector128.Max(v, Vector128.Create lo), Vector128.Create hi)

    let inline sra (v: Vector128<int16>) (n: int) = Vector128.ShiftRightArithmetic(v, n)

    /// filterLoop with hstride = stride and vstride = 1, for `size` (8 or 16) positions.
    let filterLoop (strong: bool) (p: byte[]) (i: int) (stride: int) (size: int) (thresh: int) (it: int) (hevThresh: int) =
        let t2 = Vector128.Create(int16 (2 * thresh + 1))
        let itv = Vector128.Create(int16 it)
        let hevv = Vector128.Create(int16 hevThresh)
        let three = Vector128.Create 3s
        let mutable o = i
        for _ in 0 .. (size >>> 3) - 1 do
            let p3 = load p (o - 4 * stride)
            let p2 = load p (o - 3 * stride)
            let p1 = load p (o - 2 * stride)
            let p0 = load p (o - stride)
            let q0 = load p o
            let q1 = load p (o + stride)
            let q2 = load p (o + 2 * stride)
            let q3 = load p (o + 3 * stride)
            let ap1p0 = Vector128.Abs(p1 - p0)
            let aq1q0 = Vector128.Abs(q1 - q0)
            let m =
                Vector128.LessThanOrEqual(Vector128.Abs(p0 - q0) * Vector128.Create 4s + Vector128.Abs(p1 - q1), t2)
                &&& Vector128.LessThanOrEqual(Vector128.Abs(p3 - p2), itv)
                &&& Vector128.LessThanOrEqual(Vector128.Abs(p2 - p1), itv)
                &&& Vector128.LessThanOrEqual(ap1p0, itv)
                &&& Vector128.LessThanOrEqual(Vector128.Abs(q3 - q2), itv)
                &&& Vector128.LessThanOrEqual(Vector128.Abs(q2 - q1), itv)
                &&& Vector128.LessThanOrEqual(aq1q0, itv)
            if Vector128.ExtractMostSignificantBits(m) <> 0u then
                let hev = Vector128.GreaterThan(ap1p0, hevv) ||| Vector128.GreaterThan(aq1q0, hevv)
                let mHev = m &&& hev
                let mNot = Vector128.AndNot(m, hev)
                // DoFilter2 (hev lanes)
                let sp1q1 = clampV (-128s) 127s (p1 - q1)
                let a = (q0 - p0) * three + sp1q1
                let f2a1 = clampV (-16s) 15s (sra (a + Vector128.Create 4s) 3)
                let f2a2 = clampV (-16s) 15s (sra (a + three) 3)
                let mutable np0 = Vector128.ConditionalSelect(mHev, p0 + f2a2, p0)
                let mutable nq0 = Vector128.ConditionalSelect(mHev, q0 - f2a1, q0)
                if strong then
                    let a6 = clampV (-128s) 127s a
                    let a1 = sra (a6 * Vector128.Create 27s + Vector128.Create 63s) 7
                    let a2 = sra (a6 * Vector128.Create 18s + Vector128.Create 63s) 7
                    let a3 = sra (a6 * Vector128.Create 9s + Vector128.Create 63s) 7
                    np0 <- Vector128.ConditionalSelect(mNot, p0 + a1, np0)
                    nq0 <- Vector128.ConditionalSelect(mNot, q0 - a1, nq0)
                    store p (o - 3 * stride) (Vector128.ConditionalSelect(mNot, p2 + a3, p2))
                    store p (o - 2 * stride) (Vector128.ConditionalSelect(mNot, p1 + a2, p1))
                    store p (o + stride) (Vector128.ConditionalSelect(mNot, q1 - a2, q1))
                    store p (o + 2 * stride) (Vector128.ConditionalSelect(mNot, q2 - a3, q2))
                else
                    let a4 = (q0 - p0) * three
                    let a1 = clampV (-16s) 15s (sra (a4 + Vector128.Create 4s) 3)
                    let a2 = clampV (-16s) 15s (sra (a4 + three) 3)
                    let a3 = sra (a1 + Vector128.Create 1s) 1
                    np0 <- Vector128.ConditionalSelect(mNot, p0 + a2, np0)
                    nq0 <- Vector128.ConditionalSelect(mNot, q0 - a1, nq0)
                    store p (o - 2 * stride) (Vector128.ConditionalSelect(mNot, p1 + a3, p1))
                    store p (o + stride) (Vector128.ConditionalSelect(mNot, q1 - a3, q1))
                store p (o - stride) np0
                store p o nq0
            o <- o + 8

    /// SimpleVFilter16.
    let simpleFilter16 (p: byte[]) (i: int) (stride: int) (thresh: int) =
        let t2 = Vector128.Create(int16 (2 * thresh + 1))
        let three = Vector128.Create 3s
        let mutable o = i
        for _ in 0 .. 1 do
            let p1 = load p (o - 2 * stride)
            let p0 = load p (o - stride)
            let q0 = load p o
            let q1 = load p (o + stride)
            let m = Vector128.LessThanOrEqual(Vector128.Abs(p0 - q0) * Vector128.Create 4s + Vector128.Abs(p1 - q1), t2)
            if Vector128.ExtractMostSignificantBits(m) <> 0u then
                let a = (q0 - p0) * three + clampV (-128s) 127s (p1 - q1)
                let a1 = clampV (-16s) 15s (sra (a + Vector128.Create 4s) 3)
                let a2 = clampV (-16s) 15s (sra (a + three) 3)
                store p (o - stride) (Vector128.ConditionalSelect(m, p0 + a2, p0))
                store p o (Vector128.ConditionalSelect(m, q0 - a1, q0))
            o <- o + 8

    /// Filters across a vertical edge: the 8 x 8 neighbourhood is transposed into
    /// `scratch` (64 bytes), filtered as a horizontal edge, and written back.
    let filterLoopH (scratch: byte[]) (strong: bool) (p: byte[]) (i: int) (stride: int) (size: int) (thresh: int) (it: int) (hevThresh: int) =
        let mutable o = i
        for _ in 0 .. (size >>> 3) - 1 do
            for r in 0 .. 7 do
                let row = o + r * stride - 4
                for c in 0 .. 7 do
                    scratch.[c * 8 + r] <- p.[row + c]
            filterLoop strong scratch 32 8 8 thresh it hevThresh
            for r in 0 .. 7 do
                let row = o + r * stride - 4
                for c in 1 .. 6 do
                    p.[row + c] <- scratch.[c * 8 + r]
            o <- o + 8 * stride

    /// SimpleHFilter16 through a 4 x 16 transposition.
    let simpleFilterH (scratch: byte[]) (p: byte[]) (i: int) (stride: int) (thresh: int) =
        for r in 0 .. 15 do
            let row = i + r * stride - 2
            for c in 0 .. 3 do
                scratch.[c * 16 + r] <- p.[row + c]
        simpleFilter16 scratch 32 16 thresh
        for r in 0 .. 15 do
            let row = i + r * stride - 2
            p.[row + 1] <- scratch.[16 + r]
            p.[row + 2] <- scratch.[32 + r]
#endif

/// Filters across a horizontal edge (step = stride): vector path when enabled.
let private filterLoopV (strong: bool) (p: byte[]) (i: int) (stride: int) (size: int) (thresh: int) (it: int) (hevThresh: int) =
#if !FABLE_COMPILER && !NETSTANDARD2_0
    if VFilter.enabled && Simd.enabled () then VFilter.filterLoop strong p i stride size thresh it hevThresh
    else
#endif
    filterLoop strong p i stride 1 size thresh it hevThresh

let private simpleFilterV (p: byte[]) (i: int) (stride: int) (thresh: int) =
#if !FABLE_COMPILER && !NETSTANDARD2_0
    if VFilter.enabled && Simd.enabled () then VFilter.simpleFilter16 p i stride thresh
    else
#endif
    simpleFilter16 p i stride 1 thresh

/// Filters across a vertical edge (step = 1).
let private filterLoopH (scratch: byte[]) (strong: bool) (p: byte[]) (i: int) (stride: int) (size: int) (thresh: int) (it: int) (hevThresh: int) =
#if !FABLE_COMPILER && !NETSTANDARD2_0
    if VFilter.enabled && Simd.enabled () then VFilter.filterLoopH scratch strong p i stride size thresh it hevThresh
    else
#endif
    filterLoop strong p i 1 stride size thresh it hevThresh

let private simpleFilterH (scratch: byte[]) (p: byte[]) (i: int) (stride: int) (thresh: int) =
#if !FABLE_COMPILER && !NETSTANDARD2_0
    if VFilter.enabled && Simd.enabled () then VFilter.simpleFilterH scratch p i stride thresh
    else
#endif
    simpleFilter16 p i 1 stride thresh

/// Copy n (8 or 16) bytes; one vector move when the fast paths are on.
let inline private copyBytes (src: byte[]) (si: int) (dst: byte[]) (di: int) (n: int) =
#if !FABLE_COMPILER && !NETSTANDARD2_0
    if Simd.enabled () then
        if n = 16 then System.Runtime.Intrinsics.Vector128.CopyTo(System.Runtime.Intrinsics.Vector128.Create(src, si), dst, di)
        else System.Runtime.Intrinsics.Vector64.CopyTo(System.Runtime.Intrinsics.Vector64.Create(src, si), dst, di)
    else
#endif
    System.Array.Copy(src, si, dst, di, n)

// ---------------------------------------------------------------------------------
// The decoder.

/// Decoded lossy frame as straight 0xAARRGGBB.
type LossyImage =
    { Width: int
      Height: int
      Pixels: uint32[]
      /// Rows decoded (Height unless the data was truncated).
      Rows: int }

type private Segment =
    { mutable UseSegment: bool
      mutable UpdateMap: bool
      mutable AbsoluteDelta: bool
      Quantizer: int[]
      FilterStrength: int[] }

let inline private clipQ (v: int) (m: int) = if v < 0 then 0 elif v > m then m else v

#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
// GetCoeffs: returns the index after the last non-zero coefficient.
let private getCoeffs (proba: int[]) (bandOff: int[]) (tbr: BoolDecoder) (t: int) (ctxNz: int) (dqDc: int) (dqAc: int) (n0: int) (out: int[]) (outOff: int) =
    let bands = t * 17
    let mutable n = n0
    let mutable pp = bandOff.[bands + n] + ctxNz * 11
    let mutable result = -1
    while result < 0 && n < 16 do
        if tbr.GetBit proba.[pp] = 0 then result <- n
        else
            let mutable zeroRun = true
            while zeroRun && tbr.GetBit proba.[pp + 1] = 0 do
                n <- n + 1
                pp <- bandOff.[bands + n]
                if n = 16 then
                    zeroRun <- false
                    result <- 16
            if result < 0 then
                let pCtx = bandOff.[bands + n + 1]
                let mutable v = 0
                if tbr.GetBit proba.[pp + 2] = 0 then
                    v <- 1
                    pp <- pCtx + 11
                else
                    // GetLargeValue
                    if tbr.GetBit proba.[pp + 3] = 0 then
                        if tbr.GetBit proba.[pp + 4] = 0 then v <- 2
                        else v <- 3 + tbr.GetBit proba.[pp + 5]
                    else
                        if tbr.GetBit proba.[pp + 6] = 0 then
                            if tbr.GetBit proba.[pp + 7] = 0 then v <- 5 + tbr.GetBit 159
                            else
                                v <- 7 + 2 * tbr.GetBit 165
                                v <- v + tbr.GetBit 145
                        else
                            let mutable bit1 = tbr.GetBit proba.[pp + 8]
                            let mutable bit0 = tbr.GetBit proba.[pp + 9 + bit1]
                            let cat = 2 * bit1 + bit0
                            let tab = kCat3456.[cat]
                            let mutable vv = 0
                            for k in 0 .. tab.Length - 1 do
                                vv <- vv + vv + tbr.GetBit tab.[k]
                            v <- vv + 3 + (8 <<< cat)
                    pp <- pCtx + 22
                let q = if n > 0 then dqAc else dqDc
                out.[outOff + kZigzag.[n]] <- wrap16 (tbr.GetSigned v * q)
                n <- n + 1
    if result < 0 then 16 else result


/// Decode the planes of a VP8 key frame in data[start .. fin). Returns Y, U, V planes,
/// their strides, the size and the number of complete macroblock rows.
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private decodePlanes (data: byte[]) (start: int) (fin: int) (ctx: DecodeContext) =
    let size = fin - start
    if size < 4 then truncated ()
    let bits0 = int data.[start] ||| (int data.[start + 1] <<< 8) ||| (int data.[start + 2] <<< 16)
    if bits0 &&& 1 <> 0 then unsupported "webp: VP8 inter frame"
    if ((bits0 >>> 1) &&& 7) > 3 then invalid "webp: VP8 profile"
    if (bits0 >>> 4) &&& 1 = 0 then unsupported "webp: invisible VP8 frame"
    let partitionLength = bits0 >>> 5
    let mutable p = start + 3
    if fin - p < 7 then truncated ()
    if not (data.[p] = 0x9duy && data.[p + 1] = 0x01uy && data.[p + 2] = 0x2auy) then invalid "webp: VP8 signature"
    let width = ((int data.[p + 4] <<< 8) ||| int data.[p + 3]) &&& 0x3fff
    let height = ((int data.[p + 6] <<< 8) ||| int data.[p + 5]) &&& 0x3fff
    p <- p + 7
    ctx.CheckDimensions(width, height)
    if partitionLength > fin - p then truncated ()
    let br = boolDecoder data p partitionLength
    p <- p + partitionLength
    br.Get() |> ignore     // colour space
    br.Get() |> ignore     // clamping type
    // Segment header.
    let seg = { UseSegment = false; UpdateMap = false; AbsoluteDelta = true; Quantizer = Array.zeroCreate 4; FilterStrength = Array.zeroCreate 4 }
    let segProba = [| 255; 255; 255 |]
    seg.UseSegment <- br.Get() <> 0
    if seg.UseSegment then
        seg.UpdateMap <- br.Get() <> 0
        if br.Get() <> 0 then
            seg.AbsoluteDelta <- br.Get() <> 0
            for s in 0 .. 3 do
                seg.Quantizer.[s] <- if br.Get() <> 0 then br.GetSignedValue 7 else 0
            for s in 0 .. 3 do
                seg.FilterStrength.[s] <- if br.Get() <> 0 then br.GetSignedValue 6 else 0
        if seg.UpdateMap then
            for s in 0 .. 2 do
                segProba.[s] <- if br.Get() <> 0 then br.GetValue 8 else 255
    if br.Eof then invalid "webp: VP8 segment header"
    // Filter header.
    let mutable simple = br.Get() <> 0
    let mutable level = br.GetValue 6
    let mutable sharpness = br.GetValue 3
    let mutable useLfDelta = br.Get() <> 0
    let refLfDelta = Array.zeroCreate 4
    let modeLfDelta = Array.zeroCreate 4
    if useLfDelta then
        if br.Get() <> 0 then
            for i in 0 .. 3 do
                if br.Get() <> 0 then refLfDelta.[i] <- br.GetSignedValue 6
            for i in 0 .. 3 do
                if br.Get() <> 0 then modeLfDelta.[i] <- br.GetSignedValue 6
    let filterType = if level = 0 then 0 elif simple then 1 else 2
    if br.Eof then invalid "webp: VP8 filter header"
    // Partitions.
    let mutable numParts = 1 <<< br.GetValue 2
    let lastPart = numParts - 1
    let mutable sizeLeft = fin - p
    if sizeLeft < 3 * lastPart then truncated ()
    let parts : BoolDecoder[] = Array.zeroCreate numParts
    let mutable partStart = p + lastPart * 3
    sizeLeft <- sizeLeft - lastPart * 3
    for k in 0 .. lastPart - 1 do
        let sz = p + 3 * k
        let mutable psize = int data.[sz] ||| (int data.[sz + 1] <<< 8) ||| (int data.[sz + 2] <<< 16)
        if psize > sizeLeft then psize <- sizeLeft
        parts.[k] <- boolDecoder data partStart psize
        partStart <- partStart + psize
        sizeLeft <- sizeLeft - psize
    parts.[lastPart] <- boolDecoder data partStart sizeLeft
    if partStart >= fin then truncated ()
    // Quantizers.
    let mutable baseQ0 = br.GetValue 7
    let readDq () = if br.Get() <> 0 then br.GetSignedValue 4 else 0
    let mutable dqy1Dc = readDq ()
    let mutable dqy2Dc = readDq ()
    let mutable dqy2Ac = readDq ()
    let mutable dquvDc = readDq ()
    let mutable dquvAc = readDq ()
    // Per segment: y1 dc, y1 ac, y2 dc, y2 ac, uv dc, uv ac.
    let dqm = Array.zeroCreate (4 * 6)
    for i in 0 .. 3 do
        let q =
            if seg.UseSegment then seg.Quantizer.[i] + (if seg.AbsoluteDelta then 0 else baseQ0)
            else baseQ0
        let o = i * 6
        dqm.[o] <- kDcTable.[clipQ (q + dqy1Dc) 127]
        dqm.[o + 1] <- kAcTable.[clipQ q 127]
        dqm.[o + 2] <- kDcTable.[clipQ (q + dqy2Dc) 127] * 2
        let y2ac = (kAcTable.[clipQ (q + dqy2Ac) 127] * 101581) >>> 16
        dqm.[o + 3] <- if y2ac < 8 then 8 else y2ac
        dqm.[o + 4] <- kDcTable.[clipQ (q + dquvDc) 117]
        dqm.[o + 5] <- kAcTable.[clipQ (q + dquvAc) 127]
    br.Get() |> ignore    // update_proba
    // Coefficient probabilities: [t][b][c][p] flat.
    let proba = Array.zeroCreate 1056
    for i in 0 .. 1055 do
        proba.[i] <- if br.GetBit(int kCoeffsUpdateProba.[i]) <> 0 then br.GetValue 8 else int kCoeffsProba0.[i]
    // bandsPtr[t][n] = offset of proba[t][kBands[n]]
    let bandOff = Array.init (4 * 17) (fun k -> let t = k / 17 in let n = k % 17 in (t * 8 + kBands.[n]) * 33)
    let mutable useSkipProba = br.Get() <> 0
    let mutable skipP = if useSkipProba then br.GetValue 8 else 0
    // Filter strengths [segment][i4x4].
    let fstrengths = Array.create 8 noFilter
    if filterType > 0 then
        for s in 0 .. 3 do
            let baseLevel =
                if seg.UseSegment then seg.FilterStrength.[s] + (if seg.AbsoluteDelta then 0 else level)
                else level
            for i4x4 in 0 .. 1 do
                let mutable lvl = baseLevel
                if useLfDelta then
                    lvl <- lvl + refLfDelta.[0]
                    if i4x4 = 1 then lvl <- lvl + modeLfDelta.[0]
                lvl <- if lvl < 0 then 0 elif lvl > 63 then 63 else lvl
                if lvl > 0 then
                    let mutable ilevel = lvl
                    if sharpness > 0 then
                        ilevel <- if sharpness > 4 then ilevel >>> 2 else ilevel >>> 1
                        if ilevel > 9 - sharpness then ilevel <- 9 - sharpness
                    if ilevel < 1 then ilevel <- 1
                    fstrengths.[s * 2 + i4x4] <-
                        { Limit = 2 * lvl + ilevel; ILevel = ilevel; Inner = (i4x4 = 1)
                          HevThresh = if lvl >= 40 then 2 elif lvl >= 15 then 1 else 0 }
                else fstrengths.[s * 2 + i4x4] <- { noFilter with Inner = (i4x4 = 1) }

    let fstrengthsInner = fstrengths |> Array.map (fun f -> { f with Inner = true })
    // Frame buffers.
    let mbW = (width + 15) >>> 4
    let mbH = (height + 15) >>> 4
    let yStride = mbW * 16
    let uvStride = mbW * 8
    let yPlane = ctx.AllocBytes(int64 yStride * int64 (mbH * 16))
    let uPlane = ctx.AllocBytes(int64 uvStride * int64 (mbH * 8))
    let vPlane = ctx.AllocBytes(int64 uvStride * int64 (mbH * 8))
    let topY = ctx.AllocBytes(int64 yStride)
    let topU = ctx.AllocBytes(int64 uvStride)
    let topV = ctx.AllocBytes(int64 uvStride)
    let intraT = ctx.AllocBytes(int64 (4 * mbW))     // B_DC_PRED = 0
    let intraL = Array.zeroCreate 4
    let nzTop = ctx.AllocInt32(int64 mbW)
    let nzDcTop = ctx.AllocInt32(int64 mbW)
    let mutable nzLeft = 0
    let mutable nzDcLeft = 0
    // Per-MB data of the current row.
    let mbSegment = Array.zeroCreate mbW
    let mbSkip = Array.zeroCreate mbW
    let mbI4x4 = Array.zeroCreate mbW
    let mbModes = Array.zeroCreate (16 * mbW)
    let mbUvMode = Array.zeroCreate mbW
    let finfo = Array.create mbW noFilter
    let yuvB = Array.zeroCreate 832
    let scratch : byte[] = Array.zeroCreate 64
    let coeffs = Array.zeroCreate 384
    let dc = Array.zeroCreate 16
    let tmp = Array.zeroCreate 16

    let mutable rowsDone = 0
    let mutable stop = false
    let mutable mbY = 0
    while not stop && mbY < mbH do
        let tbr = parts.[mbY &&& lastPart]
        // Intra modes of the row (partition 0).
        for mbX in 0 .. mbW - 1 do
            mbSegment.[mbX] <-
                if seg.UpdateMap then
                    if br.GetBit segProba.[0] = 0 then br.GetBit segProba.[1]
                    else br.GetBit segProba.[2] + 2
                else 0
            mbSkip.[mbX] <- if useSkipProba then br.GetBit skipP else 0
            let mutable i4x4 = br.GetBit 145 = 0
            mbI4x4.[mbX] <- i4x4
            let t = 4 * mbX
            if not i4x4 then
                let ymode =
                    if br.GetBit 156 <> 0 then (if br.GetBit 128 <> 0 then 1 else 3)
                    else (if br.GetBit 163 <> 0 then 2 else 0)
                mbModes.[16 * mbX] <- ymode
                for k in 0 .. 3 do
                    intraT.[t + k] <- byte ymode
                    intraL.[k] <- ymode
            else
                for y in 0 .. 3 do
                    let mutable ymode = intraL.[y]
                    for x in 0 .. 3 do
                        let pr = (int intraT.[t + x] * 10 + ymode) * 9
                        let mutable i = kYModesIntra4.[br.GetBit(int kBModesProba.[pr])]
                        while i > 0 do
                            i <- kYModesIntra4.[2 * i + br.GetBit(int kBModesProba.[pr + i])]
                        ymode <- -i
                        intraT.[t + x] <- byte ymode
                    for x in 0 .. 3 do
                        mbModes.[16 * mbX + 4 * y + x] <- int intraT.[t + x]
                    intraL.[y] <- ymode
            mbUvMode.[mbX] <-
                if br.GetBit 142 = 0 then 0
                elif br.GetBit 114 = 0 then 2
                elif br.GetBit 183 <> 0 then 1
                else 3
        if br.Eof then stop <- true
        else
        // Reconstruction setup (ReconstructRow).
        for j in 0 .. 15 do
            yuvB.[YOff + j * BPS - 1] <- 129uy
        for j in 0 .. 7 do
            yuvB.[UOff + j * BPS - 1] <- 129uy
            yuvB.[VOff + j * BPS - 1] <- 129uy
        if mbY > 0 then
            yuvB.[YOff - 1 - BPS] <- 129uy
            yuvB.[UOff - 1 - BPS] <- 129uy
            yuvB.[VOff - 1 - BPS] <- 129uy
        else
            for k in 0 .. 20 do
                yuvB.[YOff - BPS - 1 + k] <- 127uy
            for k in 0 .. 8 do
                yuvB.[UOff - BPS - 1 + k] <- 127uy
                yuvB.[VOff - BPS - 1 + k] <- 127uy
        let mutable mbX = 0
        while not stop && mbX < mbW do
            // Residuals (VP8DecodeMB / ParseResiduals).
            let segment = mbSegment.[mbX]
            let i4x4 = mbI4x4.[mbX]
            let q = segment * 6
            let mutable nonZeroY = 0u
            let mutable nonZeroUv = 0u
            let mutable skip = if useSkipProba then mbSkip.[mbX] <> 0 else false
            if not skip then
                Array.fill coeffs 0 384 0
                let mutable first = 0
                let mutable acType = 3
                if not i4x4 then
                    Array.fill dc 0 16 0
                    let c = nzDcTop.[mbX] + nzDcLeft
                    let mutable nz = getCoeffs proba bandOff tbr 1 c dqm.[q + 2] dqm.[q + 3] 0 dc 0
                    let f = if nz > 0 then 1 else 0
                    nzDcTop.[mbX] <- f
                    nzDcLeft <- f
                    if nz > 1 then transformWHT dc 0 coeffs tmp
                    else
                        let dc0 = wrap16 ((dc.[0] + 3) >>> 3)
                        for i in 0 .. 15 do
                            coeffs.[i * 16] <- dc0
                    first <- 1
                    acType <- 0
                let mutable tnz = nzTop.[mbX] &&& 0x0f
                let mutable lnz = nzLeft &&& 0x0f
                let mutable dst = 0
                for _ in 0 .. 3 do
                    let mutable l = lnz &&& 1
                    let mutable nzCoeffs = 0u
                    for _ in 0 .. 3 do
                        let c = l + (tnz &&& 1)
                        let mutable nz = getCoeffs proba bandOff tbr acType c dqm.[q] dqm.[q + 1] first coeffs dst
                        l <- if nz > first then 1 else 0
                        tnz <- (tnz >>> 1) ||| (l <<< 7)
                        nzCoeffs <- (nzCoeffs <<< 2) ||| (if nz > 3 then 3u elif nz > 1 then 2u elif coeffs.[dst] <> 0 then 1u else 0u)
                        dst <- dst + 16
                    tnz <- tnz >>> 4
                    lnz <- (lnz >>> 1) ||| (l <<< 7)
                    nonZeroY <- (nonZeroY <<< 8) ||| nzCoeffs
                let mutable outTnz = tnz
                let mutable outLnz = lnz >>> 4
                for chi in 0 .. 1 do
                    let ch = 2 * chi
                    let mutable nzCoeffs = 0u
                    tnz <- nzTop.[mbX] >>> (4 + ch)
                    lnz <- nzLeft >>> (4 + ch)
                    for _ in 0 .. 1 do
                        let mutable l = lnz &&& 1
                        for _ in 0 .. 1 do
                            let c = l + (tnz &&& 1)
                            let mutable nz = getCoeffs proba bandOff tbr 2 c dqm.[q + 4] dqm.[q + 5] 0 coeffs dst
                            l <- if nz > 0 then 1 else 0
                            tnz <- (tnz >>> 1) ||| (l <<< 3)
                            nzCoeffs <- (nzCoeffs <<< 2) ||| (if nz > 3 then 3u elif nz > 1 then 2u elif coeffs.[dst] <> 0 then 1u else 0u)
                            dst <- dst + 16
                        tnz <- tnz >>> 2
                        lnz <- (lnz >>> 1) ||| (l <<< 5)
                    nonZeroUv <- nonZeroUv ||| (nzCoeffs <<< (4 * ch))
                    outTnz <- outTnz ||| ((tnz <<< 4) <<< ch)
                    outLnz <- outLnz ||| ((lnz &&& 0xf0) <<< ch)
                nzTop.[mbX] <- outTnz
                nzLeft <- outLnz
                skip <- (nonZeroY ||| nonZeroUv) = 0u
            else
                nzTop.[mbX] <- 0
                nzLeft <- 0
                if not i4x4 then
                    nzDcTop.[mbX] <- 0
                    nzDcLeft <- 0
            if filterType > 0 then
                let k = segment * 2 + (if i4x4 then 1 else 0)
                finfo.[mbX] <- if skip then fstrengths.[k] else fstrengthsInner.[k]
            if tbr.Eof then stop <- true
            else
            // Reconstruct this macroblock.
            if mbX > 0 then
                for j in -1 .. 15 do
                    let o = YOff + j * BPS
                    yuvB.[o - 4] <- yuvB.[o + 12]
                    yuvB.[o - 3] <- yuvB.[o + 13]
                    yuvB.[o - 2] <- yuvB.[o + 14]
                    yuvB.[o - 1] <- yuvB.[o + 15]
                for j in -1 .. 7 do
                    let o = UOff + j * BPS
                    yuvB.[o - 4] <- yuvB.[o + 4]
                    yuvB.[o - 3] <- yuvB.[o + 5]
                    yuvB.[o - 2] <- yuvB.[o + 6]
                    yuvB.[o - 1] <- yuvB.[o + 7]
                    let o = VOff + j * BPS
                    yuvB.[o - 4] <- yuvB.[o + 4]
                    yuvB.[o - 3] <- yuvB.[o + 5]
                    yuvB.[o - 2] <- yuvB.[o + 6]
                    yuvB.[o - 1] <- yuvB.[o + 7]
            if mbY > 0 then
                copyBytes topY (mbX * 16) yuvB (YOff - BPS) 16
                copyBytes topU (mbX * 8) yuvB (UOff - BPS) 8
                copyBytes topV (mbX * 8) yuvB (VOff - BPS) 8
            let mutable bitsY = nonZeroY
            if i4x4 then
                let tr = YOff - BPS + 16
                if mbY > 0 then
                    if mbX >= mbW - 1 then
                        let v = topY.[mbX * 16 + 15]
                        for k in 0 .. 3 do
                            yuvB.[tr + k] <- v
                    else
                        for k in 0 .. 3 do
                            yuvB.[tr + k] <- topY.[mbX * 16 + 16 + k]
                for r in 1 .. 3 do
                    for k in 0 .. 3 do
                        yuvB.[tr + r * 4 * BPS + k] <- yuvB.[tr + k]
                for n in 0 .. 15 do
                    let o = YOff + (n &&& 3) * 4 + (n >>> 2) * 4 * BPS
                    predLuma4 mbModes.[16 * mbX + n] yuvB o
                    match bitsY >>> 30 with
                    | 3u -> transformOne coeffs (n * 16) yuvB o tmp
                    | 2u -> transformAC3 coeffs (n * 16) yuvB o
                    | 1u -> transformDC coeffs (n * 16) yuvB o
                    | _ -> ()
                    bitsY <- bitsY <<< 2
            else
                let mode0 = mbModes.[16 * mbX]
                let mode =
                    if mode0 = 0 then
                        if mbX = 0 then (if mbY = 0 then 6 else 5) else (if mbY = 0 then 4 else 0)
                    else mode0
                predLuma16 mode yuvB YOff
                if bitsY <> 0u then
                    for n in 0 .. 15 do
                        let o = YOff + (n &&& 3) * 4 + (n >>> 2) * 4 * BPS
                        match bitsY >>> 30 with
                        | 3u -> transformOne coeffs (n * 16) yuvB o tmp
                        | 2u -> transformAC3 coeffs (n * 16) yuvB o
                        | 1u -> transformDC coeffs (n * 16) yuvB o
                        | _ -> ()
                        bitsY <- bitsY <<< 2
            let uvMode0 = mbUvMode.[mbX]
            let uvMode =
                if uvMode0 = 0 then
                    if mbX = 0 then (if mbY = 0 then 6 else 5) else (if mbY = 0 then 4 else 0)
                else uvMode0
            predChroma8 uvMode yuvB UOff
            predChroma8 uvMode yuvB VOff
            let doUv (bits: uint32) (src: int) (o: int) =
                if bits &&& 0xffu <> 0u then
                    if bits &&& 0xaau <> 0u then
                        transformOne coeffs src yuvB o tmp
                        transformOne coeffs (src + 16) yuvB (o + 4) tmp
                        transformOne coeffs (src + 32) yuvB (o + 4 * BPS) tmp
                        transformOne coeffs (src + 48) yuvB (o + 4 * BPS + 4) tmp
                    else
                        if coeffs.[src] <> 0 then transformDC coeffs src yuvB o
                        if coeffs.[src + 16] <> 0 then transformDC coeffs (src + 16) yuvB (o + 4)
                        if coeffs.[src + 32] <> 0 then transformDC coeffs (src + 32) yuvB (o + 4 * BPS)
                        if coeffs.[src + 48] <> 0 then transformDC coeffs (src + 48) yuvB (o + 4 * BPS + 4)
            doUv nonZeroUv 256 UOff
            doUv (nonZeroUv >>> 8) 320 VOff
            if mbY < mbH - 1 then
                copyBytes yuvB (YOff + 15 * BPS) topY (mbX * 16) 16
                copyBytes yuvB (UOff + 7 * BPS) topU (mbX * 8) 8
                copyBytes yuvB (VOff + 7 * BPS) topV (mbX * 8) 8
            // Store into the planes.
            let yo = mbY * 16 * yStride + mbX * 16
            for j in 0 .. 15 do
                copyBytes yuvB (YOff + j * BPS) yPlane (yo + j * yStride) 16
            let uo = mbY * 8 * uvStride + mbX * 8
            for j in 0 .. 7 do
                copyBytes yuvB (UOff + j * BPS) uPlane (uo + j * uvStride) 8
                copyBytes yuvB (VOff + j * BPS) vPlane (uo + j * uvStride) 8
            mbX <- mbX + 1
        if not stop then
            // Initialise the left context for the next row (VP8InitScanline).
            nzLeft <- 0
            nzDcLeft <- 0
            for k in 0 .. 3 do
                intraL.[k] <- 0
            // Loop filter of the row.
            if filterType > 0 then
                for mbX in 0 .. mbW - 1 do
                    let f = finfo.[mbX]
                    let limit = f.Limit
                    if limit > 0 then
                        let yo = mbY * 16 * yStride + mbX * 16
                        if filterType = 1 then
                            if mbX > 0 then simpleFilterH scratch yPlane yo yStride (limit + 4)
                            if f.Inner then
                                for k in 1 .. 3 do
                                    simpleFilterH scratch yPlane (yo + 4 * k) yStride limit
                            if mbY > 0 then simpleFilterV yPlane yo yStride (limit + 4)
                            if f.Inner then
                                for k in 1 .. 3 do
                                    simpleFilterV yPlane (yo + 4 * k * yStride) yStride limit
                        else
                            let uo = mbY * 8 * uvStride + mbX * 8
                            let il = f.ILevel
                            let ht = f.HevThresh
                            if mbX > 0 then
                                filterLoopH scratch true yPlane yo yStride 16 (limit + 4) il ht
                                filterLoopH scratch true uPlane uo uvStride 8 (limit + 4) il ht
                                filterLoopH scratch true vPlane uo uvStride 8 (limit + 4) il ht
                            if f.Inner then
                                for k in 1 .. 3 do
                                    filterLoopH scratch false yPlane (yo + 4 * k) yStride 16 limit il ht
                                filterLoopH scratch false uPlane (uo + 4) uvStride 8 limit il ht
                                filterLoopH scratch false vPlane (uo + 4) uvStride 8 limit il ht
                            if mbY > 0 then
                                filterLoopV true yPlane yo yStride 16 (limit + 4) il ht
                                filterLoopV true uPlane uo uvStride 8 (limit + 4) il ht
                                filterLoopV true vPlane uo uvStride 8 (limit + 4) il ht
                            if f.Inner then
                                for k in 1 .. 3 do
                                    filterLoopV false yPlane (yo + 4 * k * yStride) yStride 16 limit il ht
                                filterLoopV false uPlane (uo + 4 * uvStride) uvStride 8 limit il ht
                                filterLoopV false vPlane (uo + 4 * uvStride) uvStride 8 limit il ht
            rowsDone <- mbY + 1
            mbY <- mbY + 1
    yPlane, uPlane, vPlane, yStride, uvStride, width, height, rowsDone

// ---------------------------------------------------------------------------------
// YUV -> RGB with fancy upsampling (upsampling.c, yuv.h).

/// Chroma of one output row, upsampled to full width (UPSAMPLE_FUNC): `near` is the chroma
/// row weighted 3, `far` the one weighted 1.
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private upsampleChroma (plane: byte[]) (near: int) (far: int) (len: int) (out: int[]) =
    let lastPair = (len - 1) >>> 1
    let mutable tl = int plane.[far]
    let mutable l = int plane.[near]
    out.[0] <- (3 * l + tl + 2) >>> 2
    for x in 1 .. lastPair do
        let t = int plane.[far + x]
        let u = int plane.[near + x]
        let avg = tl + t + l + u + 8
        let d12 = (avg + 2 * (t + l)) >>> 3
        let d03 = (avg + 2 * (tl + u)) >>> 3
        out.[2 * x - 1] <- (d03 + l) >>> 1
        out.[2 * x] <- (d12 + u) >>> 1
        tl <- t
        l <- u
    if len &&& 1 = 0 then out.[len - 1] <- (3 * l + tl + 2) >>> 2

let inline private clip8yuv (v: int) = if v &&& ~~~16383 = 0 then v >>> 6 elif v < 0 then 0 else 255

/// VP8YUVToR/G/B for a row; alpha from `alpha` (or 0xff when null).
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let private convertRowScalar (yPlane: byte[]) (yOff: int) (u: int[]) (v: int[]) (alpha: byte[]) (aOff: int)
                             (out: uint32[]) (outOff: int) (x0: int) (len: int) =
    for x in x0 .. len - 1 do
        let yy = (int yPlane.[yOff + x] * 19077) >>> 8
        let uu = u.[x]
        let vv = v.[x]
        let r = clip8yuv (yy + ((vv * 26149) >>> 8) - 14234)
        let g = clip8yuv (yy - ((uu * 6419) >>> 8) - ((vv * 13320) >>> 8) + 8708)
        let b = clip8yuv (yy + ((uu * 33050) >>> 8) - 17685)
        let a = if isNull alpha then 0xFFu else uint32 alpha.[aOff + x]
        out.[outOff + x] <- (a <<< 24) ||| (uint32 r <<< 16) ||| (uint32 g <<< 8) ||| uint32 b

#if !FABLE_COMPILER && !NETSTANDARD2_0
module private YuvSimd =
    open System
    open System.Runtime.Intrinsics

    let enabled = Vector128.IsHardwareAccelerated

    let inline clip (v: Vector128<int>) =
        Vector128.Min(Vector128.Max(Vector128.ShiftRightArithmetic(v, 6), Vector128<int>.Zero), Vector128.Create 255)

    [<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
    let convertRow (yPlane: byte[]) (yOff: int) (u: int[]) (v: int[]) (alpha: byte[]) (aOff: int)
                   (out: uint32[]) (outOff: int) (len: int) =
        let n4 = len &&& ~~~3
        let alphaFF = Vector128.Create(0xFF000000u).AsInt32()
        let mutable x = 0
        while x < n4 do
            let yb = Vector128.CreateScalar(BitConverter.ToInt32(yPlane, yOff + x)).AsByte()
            let y4 = Vector128.WidenLower(Vector128.WidenLower(yb)).AsInt32()
            let yy = Vector128.ShiftRightArithmetic(y4 * Vector128.Create 19077, 8)
            let uu = Vector128.Create(u, x)
            let vv = Vector128.Create(v, x)
            let r = clip (yy + Vector128.ShiftRightArithmetic(vv * Vector128.Create 26149, 8) - Vector128.Create 14234)
            let g = clip (yy - Vector128.ShiftRightArithmetic(uu * Vector128.Create 6419, 8)
                          - Vector128.ShiftRightArithmetic(vv * Vector128.Create 13320, 8) + Vector128.Create 8708)
            let b = clip (yy + Vector128.ShiftRightArithmetic(uu * Vector128.Create 33050, 8) - Vector128.Create 17685)
            let a =
                if isNull alpha then alphaFF
                else
                    let ab = Vector128.CreateScalar(BitConverter.ToInt32(alpha, aOff + x)).AsByte()
                    Vector128.ShiftLeft(Vector128.WidenLower(Vector128.WidenLower(ab)).AsInt32(), 24)
            let px = a ||| Vector128.ShiftLeft(r, 16) ||| Vector128.ShiftLeft(g, 8) ||| b
            px.AsUInt32().CopyTo(out, outOff + x)
            x <- x + 4
        if n4 < len then
            convertRowScalar yPlane yOff u v alpha aOff out outOff n4 len
#endif

let private convertRow (yPlane: byte[]) (yOff: int) (u: int[]) (v: int[]) (alpha: byte[]) (aOff: int)
                       (out: uint32[]) (outOff: int) (len: int) =
#if !FABLE_COMPILER && !NETSTANDARD2_0
    if YuvSimd.enabled && Simd.enabled () then YuvSimd.convertRow yPlane yOff u v alpha aOff out outOff len
    else
#endif
    convertRowScalar yPlane yOff u v alpha aOff out outOff 0 len

/// Decode a VP8 key frame in data[start .. fin) to straight ARGB. `alpha` (width*height
/// bytes, or null for opaque) supplies the alpha channel.
#if !NETSTANDARD2_0
[<MethodImpl(MethodImplOptions.AggressiveOptimization)>]
#endif
let decode (data: byte[]) (start: int) (fin: int) (alpha: byte[]) (ctx: DecodeContext) : LossyImage =
    let yPlane, uPlane, vPlane, yStride, uvStride, width, height, mbRows = decodePlanes data start fin ctx
    let rows = min height (mbRows * 16)
    if rows = 0 then truncated ()
    let px = ctx.AllocPixels(int64 width * int64 height)
    let uRow = Array.zeroCreate width
    let vRow = Array.zeroCreate width
    for y in 0 .. rows - 1 do
        // Row 0 uses chroma row 0 alone; rows 2k-1 and 2k use chroma rows k-1 and k,
        // weighted 3 for the nearer one; a last odd row uses its chroma row alone.
        let cy = y >>> 1
        let near, far =
            if y = 0 then 0, 0
            elif y &&& 1 = 1 then cy, (if y + 1 < rows then cy + 1 else cy)
            else cy, cy - 1
        upsampleChroma uPlane (near * uvStride) (far * uvStride) width uRow
        upsampleChroma vPlane (near * uvStride) (far * uvStride) width vRow
        convertRow yPlane (y * yStride) uRow vRow alpha (y * width) px (y * width) width
    { Width = width; Height = height; Pixels = px; Rows = rows }
