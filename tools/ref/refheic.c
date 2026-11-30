/* HEIC reference decoder for the conformance gate. NOT part of the package.
 * libheif (pinned in build-heic.sh) with libde265 as the HEVC decoder.
 *
 *   refheic decode <in> <out.rimg>   primary image, straight RGBA 8-bit, transformations
 *                                    (clap, irot, imir) applied, like a viewer shows it
 *   refheic info <in> <out.txt>     "width height alpha bitdepth" of the primary image as libheif
 *                                    reports it (size after clap and irot, as displayed)
 *   refheic planes <in> <out.plns>   primary image as the HEVC decoder produced it: native
 *                                    chroma format and bit depth, no colour conversion, no
 *                                    transformations (grids are composed by libheif)
 *
 *   refheic bench <in> <iterations> median nanoseconds of decoding the primary image to RGBA (decode only, no output)
 *
 *   refheic encode <in.y4m> <out.heic> <quality> [thumb=N] [key=value...]
 *                                    corpus generator (tools/corpus/gen-heic.py): encodes a y4m file of any
 *                                    layout the writer there produces (C420/C422/C444/Cmono, 8 to 12 bit,
 *                                    optional "alpha" fourth plane) with libheif and x265; key=value pairs are
 *                                    encoder parameters (x265:tskip=1, lossless=1, ...)
 *
 * RIMG layout as refdecode.c (little-endian u32): "RIMG" width height frames loop, then per
 * frame delay_ms followed by width*height*4 bytes RGBA.
 * PLNS layout: "PLNS" width height chroma(0=400 1=420 2=422 3=444) bitdepth, then for each
 * plane (Y, and Cb Cr unless 400): plane_width plane_height, then the samples as u16 LE.
 */
#include <libheif/heif.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

static unsigned char *read_file(const char *path, size_t *len) {
    FILE *f = fopen(path, "rb");
    if (!f) return NULL;
    fseek(f, 0, SEEK_END);
    long n = ftell(f);
    fseek(f, 0, SEEK_SET);
    unsigned char *buf = (unsigned char *)malloc(n > 0 ? n : 1);
    if (fread(buf, 1, n, f) != (size_t)n) { fclose(f); free(buf); return NULL; }
    fclose(f);
    *len = n;
    return buf;
}

static void put32(FILE *f, unsigned v) { fwrite(&v, 4, 1, f); }

static int fail(const char *what, struct heif_error e) {
    fprintf(stderr, "%s: %s\n", what, e.message ? e.message : "error");
    return 1;
}

/* ---- encode ---------------------------------------------------------------------- */
static int encode_main(int argc, char **argv) {
    if (argc < 5) { fprintf(stderr, "usage: refheic encode <in.y4m> <out.heic> <quality> [key=value...]\n"); return 2; }
    size_t n;
    unsigned char *buf = read_file(argv[2], &n);
    if (!buf) { fprintf(stderr, "cannot read %s\n", argv[2]); return 2; }
    char header[256];
    size_t hl = 0;
    while (hl < n && hl < sizeof header - 1 && buf[hl] != '\n') { header[hl] = buf[hl]; hl++; }
    header[hl] = 0;
    int w = 0, h = 0, depth = 8, chroma = 420, mono = 0, alpha = 0;
    for (char *t = strtok(header, " "); t; t = strtok(NULL, " ")) {
        if (t[0] == 'W') w = atoi(t + 1);
        else if (t[0] == 'H') h = atoi(t + 1);
        else if (t[0] == 'C') {
            if (strstr(t, "mono")) mono = 1;
            else if (strstr(t, "444")) chroma = 444;
            else if (strstr(t, "422")) chroma = 422;
            char *p = strchr(t, 'p');
            if (p && p[1] >= '0' && p[1] <= '9') depth = atoi(p + 1);
            if (strstr(t, "alpha")) alpha = 1;
        }
    }
    size_t pos = hl + 1;
    while (pos < n && buf[pos] != '\n') pos++;   /* FRAME line */
    pos++;
    int cw = mono ? 0 : (chroma == 444 ? w : (w + 1) / 2);
    int ch = mono ? 0 : (chroma == 420 ? (h + 1) / 2 : h);
    struct heif_image *img;
    struct heif_error err = heif_image_create(w, h, mono ? heif_colorspace_monochrome : heif_colorspace_YCbCr,
        mono ? heif_chroma_monochrome : chroma == 444 ? heif_chroma_444 : chroma == 422 ? heif_chroma_422 : heif_chroma_420, &img);
    if (err.code) return fail("create", err);
    enum heif_channel chans[4] = { heif_channel_Y, heif_channel_Cb, heif_channel_Cr, heif_channel_Alpha };
    int pw[4] = { w, cw, cw, w }, ph[4] = { h, ch, ch, h };
    int planes = (mono ? 1 : 3) + alpha;
    int bytes = depth > 8 ? 2 : 1;
    for (int c = 0; c < planes; c++) {
        int idx = (mono || c < 3) ? c : 3;
        err = heif_image_add_plane(img, chans[idx], pw[idx], ph[idx], depth);
        if (err.code) return fail("add_plane", err);
        size_t stride;
        uint8_t *dst = heif_image_get_plane2(img, chans[idx], &stride);
        for (int y = 0; y < ph[idx]; y++) {
            if (pos + (size_t)pw[idx] * bytes > n) { fprintf(stderr, "short y4m\n"); return 2; }
            for (int x = 0; x < pw[idx]; x++) {
                unsigned v = buf[pos + x * bytes] | (bytes == 2 ? buf[pos + x * bytes + 1] << 8 : 0);
                if (bytes == 2) ((uint16_t *)(dst + y * stride))[x] = (uint16_t)v; else dst[y * stride + x] = (uint8_t)v;
            }
            pos += (size_t)pw[idx] * bytes;
        }
    }
    struct heif_context *ctx = heif_context_alloc();
    struct heif_encoder *enc;
    err = heif_context_get_encoder_for_format(ctx, heif_compression_HEVC, &enc);
    if (err.code) return fail("encoder", err);
    heif_encoder_set_lossy_quality(enc, atoi(argv[4]));
    int thumb = 0;
    for (int i = 5; i < argc; i++) {
        if (!strncmp(argv[i], "thumb=", 6)) { thumb = atoi(argv[i] + 6); continue; }
        char *eq = strchr(argv[i], '=');
        if (!eq) { fprintf(stderr, "bad parameter %s\n", argv[i]); return 2; }
        *eq = 0;
        err = heif_encoder_set_parameter(enc, argv[i], eq + 1);
        if (err.code) return fail(argv[i], err);
    }
    struct heif_encoding_options *eo = heif_encoding_options_alloc();
    struct heif_image_handle *handle;
    err = heif_context_encode_image(ctx, img, enc, eo, &handle);
    if (err.code) return fail("encode", err);
    if (thumb > 0) {
        struct heif_image_handle *th;
        err = heif_context_encode_thumbnail(ctx, img, handle, enc, eo, thumb, &th);
        if (err.code) return fail("thumbnail", err);
    }
    heif_context_set_primary_image(ctx, handle);
    err = heif_context_write_to_file(ctx, argv[3]);
    if (err.code) return fail("write", err);
    return 0;
}

static int cmp_double(const void *a, const void *b) {
    double x = *(const double *)a, y = *(const double *)b;
    return x < y ? -1 : x > y;
}

static int bench_main(int argc, char **argv) {
    if (argc < 4) { fprintf(stderr, "usage: refheic bench <in> <iterations>\n"); return 2; }
    size_t n;
    unsigned char *buf = read_file(argv[2], &n);
    if (!buf) { fprintf(stderr, "cannot read %s\n", argv[2]); return 2; }
    int iters = atoi(argv[3]);
    if (iters < 1) iters = 1;
    struct heif_context *ctx = heif_context_alloc();
    struct heif_error err = heif_context_read_from_memory_without_copy(ctx, buf, n, NULL);
    if (err.code) return fail("read", err);
    struct heif_image_handle *h;
    err = heif_context_get_primary_image_handle(ctx, &h);
    if (err.code) return fail("primary", err);
    struct heif_decoding_options *opt = heif_decoding_options_alloc();
    double *t = (double *)malloc(sizeof(double) * (iters + 1));
    for (int i = 0; i <= iters; i++) {
        struct timespec a, b;
        clock_gettime(CLOCK_MONOTONIC, &a);
        struct heif_image *img;
        err = heif_decode_image(h, &img, heif_colorspace_RGB, heif_chroma_interleaved_RGBA, opt);
        if (err.code) return fail("decode", err);
        clock_gettime(CLOCK_MONOTONIC, &b);
        heif_image_release(img);
        t[i] = (b.tv_sec - a.tv_sec) * 1e9 + (b.tv_nsec - a.tv_nsec);
    }
    qsort(t + 1, iters, sizeof(double), cmp_double); /* t[0] is the warm-up */
    printf("%.0f ns\n", t[1 + iters / 2]);
    return 0;
}

int main(int argc, char **argv) {
    if (argc > 1 && !strcmp(argv[1], "encode")) return encode_main(argc, argv);
    if (argc > 1 && !strcmp(argv[1], "bench")) return bench_main(argc, argv);
    if (argc < 4) { fprintf(stderr, "usage: refheic decode|planes|info <in> <out>\n"); return 2; }
    int planes = !strcmp(argv[1], "planes");
    size_t n;
    unsigned char *buf = read_file(argv[2], &n);
    if (!buf) { fprintf(stderr, "cannot read %s\n", argv[2]); return 2; }
    struct heif_context *ctx = heif_context_alloc();
    struct heif_error err = heif_context_read_from_memory_without_copy(ctx, buf, n, NULL);
    if (err.code) return fail("read", err);
    struct heif_image_handle *h;
    err = heif_context_get_primary_image_handle(ctx, &h);
    if (err.code) return fail("primary", err);
    if (!strcmp(argv[1], "info")) {
        FILE *t = fopen(argv[3], "w");
        fprintf(t, "%d %d %d %d\n", heif_image_handle_get_width(h), heif_image_handle_get_height(h),
                heif_image_handle_has_alpha_channel(h) ? 1 : 0, heif_image_handle_get_luma_bits_per_pixel(h));
        fclose(t);
        return 0;
    }
    struct heif_decoding_options *opt = heif_decoding_options_alloc();
    struct heif_image *img;
    FILE *f;
    if (planes) {
        opt->ignore_transformations = 1;
        opt->convert_hdr_to_8bit = 0;
        err = heif_decode_image(h, &img, heif_colorspace_undefined, heif_chroma_undefined, opt);
        if (err.code) return fail("decode", err);
        enum heif_chroma ch = heif_image_get_chroma_format(img);
        int mono = heif_image_get_colorspace(img) == heif_colorspace_monochrome;
        int chroma = mono ? 0 : ch == heif_chroma_420 ? 1 : ch == heif_chroma_422 ? 2 : 3;
        int depth = heif_image_get_bits_per_pixel_range(img, heif_channel_Y);
        f = fopen(argv[3], "wb");
        fwrite("PLNS", 4, 1, f);
        put32(f, heif_image_get_primary_width(img));
        put32(f, heif_image_get_primary_height(img));
        put32(f, chroma);
        put32(f, depth);
        enum heif_channel chans[3] = { heif_channel_Y, heif_channel_Cb, heif_channel_Cr };
        for (int c = 0; c < (mono ? 1 : 3); c++) {
            int w = heif_image_get_width(img, chans[c]), hh = heif_image_get_height(img, chans[c]);
            size_t stride;
            const uint8_t *p = heif_image_get_plane_readonly2(img, chans[c], &stride);
            put32(f, w);
            put32(f, hh);
            for (int y = 0; y < hh; y++)
                for (int x = 0; x < w; x++) {
                    unsigned v = depth > 8 ? ((const uint16_t *)(p + y * stride))[x] : p[y * stride + x];
                    fputc(v & 255, f);
                    fputc(v >> 8, f);
                }
        }
        fclose(f);
        return 0;
    }
    err = heif_decode_image(h, &img, heif_colorspace_RGB, heif_chroma_interleaved_RGBA, opt);
    if (err.code) return fail("decode", err);
    int w = heif_image_get_width(img, heif_channel_interleaved);
    int hh = heif_image_get_height(img, heif_channel_interleaved);
    size_t stride;
    const uint8_t *p = heif_image_get_plane_readonly2(img, heif_channel_interleaved, &stride);
    f = fopen(argv[3], "wb");
    fwrite("RIMG", 4, 1, f);
    put32(f, w);
    put32(f, hh);
    put32(f, 1);
    put32(f, 1);
    put32(f, 0);
    for (int y = 0; y < hh; y++) fwrite(p + y * stride, 1, (size_t)w * 4, f);
    fclose(f);
    return 0;
}
