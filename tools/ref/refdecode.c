/* Reference decoder for the conformance gate and the benchmark. NOT part of the package.
 * It decodes with the same libraries the browser's former native helper used:
 * stb_image 2.30 (PNG, JPEG, GIF, BMP) and libwebp (WebP, including the animation API).
 *
 *   refdecode decode <in> <out.rimg>   straight RGBA, all frames composited
 *   refdecode bench  <in> <iterations> prints "<ns per decode> <width> <height>"
 *
 * RIMG layout (little-endian u32): "RIMG" width height frames loop, then per frame
 * delay_ms followed by width*height*4 bytes RGBA.
 */
#define STB_IMAGE_IMPLEMENTATION
#define STBI_ONLY_JPEG
#define STBI_ONLY_PNG
#define STBI_ONLY_GIF
#define STBI_ONLY_BMP
#define STBI_NO_STDIO
#include "stb_image.h"
#include <webp/decode.h>
#include <webp/demux.h>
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
    unsigned char *buf = malloc(n > 0 ? n : 1);
    if (fread(buf, 1, n, f) != (size_t)n) { fclose(f); free(buf); return NULL; }
    fclose(f);
    *len = n;
    return buf;
}

typedef struct { int w, h, frames, loop; unsigned char *px; int *delays; int webp; } image_t;

static int is_webp(const unsigned char *d, size_t n) {
    return n >= 12 && !memcmp(d, "RIFF", 4) && !memcmp(d + 8, "WEBP", 4);
}
static int is_gif(const unsigned char *d, size_t n) { return n >= 6 && !memcmp(d, "GIF8", 4); }

/* all = 1: every frame (GIF / animated WebP); 0: first frame only. */
static int decode(const unsigned char *d, size_t n, int all, image_t *img) {
    memset(img, 0, sizeof *img);
    img->frames = 1; img->loop = 1;
    if (is_webp(d, n)) {
        img->webp = 1;
        WebPBitstreamFeatures feat;
        if (WebPGetFeatures(d, n, &feat) != VP8_STATUS_OK) return 0;
        if (feat.has_animation) {
            WebPData data = { d, n };
            WebPAnimDecoderOptions opt;
            WebPAnimDecoderOptionsInit(&opt);
            opt.color_mode = MODE_RGBA;
            opt.use_threads = 0;
            WebPAnimDecoder *dec = WebPAnimDecoderNew(&data, &opt);
            if (!dec) return 0;
            WebPAnimInfo info;
            WebPAnimDecoderGetInfo(dec, &info);
            img->w = info.canvas_width; img->h = info.canvas_height;
            img->loop = info.loop_count;
            int cap = all ? (int)info.frame_count : 1;
            size_t fs = (size_t)img->w * img->h * 4;
            img->px = malloc(fs * cap);
            img->delays = calloc(cap, sizeof(int));
            int k = 0, prev = 0;
            while (k < cap && WebPAnimDecoderHasMoreFrames(dec)) {
                uint8_t *buf; int ts;
                if (!WebPAnimDecoderGetNext(dec, &buf, &ts)) break;
                memcpy(img->px + fs * k, buf, fs);
                img->delays[k] = ts - prev; prev = ts;
                k++;
            }
            WebPAnimDecoderDelete(dec);
            img->frames = k;
            return k > 0;
        }
        img->px = WebPDecodeRGBA(d, n, &img->w, &img->h);
        img->delays = calloc(1, sizeof(int));
        return img->px != NULL;
    }
    if (is_gif(d, n) && all) {
        int *delays = NULL, z = 0, comp;
        img->px = stbi_load_gif_from_memory(d, (int)n, &delays, &img->w, &img->h, &z, &comp, 4);
        if (!img->px) return 0;
        img->frames = z; img->delays = delays; img->loop = 0;
        for (int i = 0; i < z; i++) img->delays[i] *= 1; /* stb already reports milliseconds */
        return 1;
    }
    int comp;
    img->px = stbi_load_from_memory(d, (int)n, &img->w, &img->h, &comp, 4);
    img->delays = calloc(1, sizeof(int));
    return img->px != NULL;
}

static void release(image_t *img) {
    if (img->webp) WebPFree(img->px); else free(img->px); /* stbi uses malloc; anim frames malloc */
    free(img->delays);
}

static void put32(FILE *f, unsigned v) { fwrite(&v, 4, 1, f); }

int main(int argc, char **argv) {
    if (argc < 4) { fprintf(stderr, "usage: refdecode decode|first|bench <in> <out|iterations>\n"); return 2; }
    size_t n;
    unsigned char *d = read_file(argv[2], &n);
    if (!d) { fprintf(stderr, "cannot read %s\n", argv[2]); return 2; }
    if (!strcmp(argv[1], "bench")) {
        int iters = atoi(argv[3]);
        image_t img;
        struct timespec a, b;
        if (!decode(d, n, 0, &img)) { fprintf(stderr, "decode failed: %s\n", stbi_failure_reason() ? stbi_failure_reason() : "webp"); return 1; }
        int w = img.w, h = img.h;
        if (img.webp && img.frames == 1 && img.delays) { /* still WebP: WebPFree */ }
        release(&img);
        clock_gettime(CLOCK_MONOTONIC, &a);
        for (int i = 0; i < iters; i++) { decode(d, n, 0, &img); release(&img); }
        clock_gettime(CLOCK_MONOTONIC, &b);
        double ns = ((b.tv_sec - a.tv_sec) * 1e9 + (b.tv_nsec - a.tv_nsec)) / iters;
        printf("%.0f %d %d\n", ns, w, h);
        return 0;
    }
    image_t img;
    int all = !strcmp(argv[1], "decode");
    if (!decode(d, n, all, &img)) {
        fprintf(stderr, "decode failed: %s\n", is_webp(d, n) ? "libwebp" : stbi_failure_reason());
        return 1;
    }
    FILE *f = fopen(argv[3], "wb");
    fwrite("RIMG", 4, 1, f);
    put32(f, img.w); put32(f, img.h); put32(f, img.frames); put32(f, img.loop);
    size_t fs = (size_t)img.w * img.h * 4;
    for (int i = 0; i < img.frames; i++) { put32(f, img.delays ? img.delays[i] : 0); fwrite(img.px + fs * i, 1, fs, f); }
    fclose(f);
    return 0;
}
