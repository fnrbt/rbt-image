/* Write a CMYK or YCCK JPEG (with the Adobe APP14 marker libjpeg adds) from a PPM.
 * The ink values are stored inverted, as Photoshop does: C' = 255 - C = R (with K
 * from the darkest channel), so a decoder that applies r = C' * K' / 255 recovers RGB.
 *   cmykjpeg <in.ppm> <out.jpg> cmyk|ycck [quality] [progressive]
 * Builds against IJG libjpeg; used only to generate the conformance corpus. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "jpeglib.h"

int main(int argc, char **argv) {
    if (argc < 4) return 2;
    FILE *in = fopen(argv[1], "rb");
    int w, h, maxv;
    if (fscanf(in, "P6 %d %d %d", &w, &h, &maxv) != 3) return 2;
    fgetc(in);
    unsigned char *rgb = malloc((size_t)w * h * 3);
    if (fread(rgb, 1, (size_t)w * h * 3, in) != (size_t)w * h * 3) return 2;
    fclose(in);
    struct jpeg_compress_struct c;
    struct jpeg_error_mgr err;
    c.err = jpeg_std_error(&err);
    jpeg_create_compress(&c);
    FILE *out = fopen(argv[2], "wb");
    jpeg_stdio_dest(&c, out);
    c.image_width = w; c.image_height = h; c.input_components = 4; c.in_color_space = JCS_CMYK;
    jpeg_set_defaults(&c);
    jpeg_set_colorspace(&c, strcmp(argv[3], "ycck") == 0 ? JCS_YCCK : JCS_CMYK);
    jpeg_set_quality(&c, argc > 4 ? atoi(argv[4]) : 90, TRUE);
    if (argc > 5 && atoi(argv[5])) jpeg_simple_progression(&c);
    jpeg_start_compress(&c, TRUE);
    unsigned char *row = malloc((size_t)w * 4);
    while (c.next_scanline < (unsigned)h) {
        unsigned char *s = rgb + (size_t)c.next_scanline * w * 3;
        for (int x = 0; x < w; x++) {
            int r = s[3 * x], g = s[3 * x + 1], b = s[3 * x + 2];
            int mx = r > g ? (r > b ? r : b) : (g > b ? g : b);   /* K' = 255 - K = max */
            if (mx == 0) { row[4*x] = row[4*x+1] = row[4*x+2] = 255; row[4*x+3] = 0; continue; }
            row[4 * x] = (unsigned char)(r * 255 / mx);
            row[4 * x + 1] = (unsigned char)(g * 255 / mx);
            row[4 * x + 2] = (unsigned char)(b * 255 / mx);
            row[4 * x + 3] = (unsigned char)mx;
        }
        JSAMPROW rp = row;
        jpeg_write_scanlines(&c, &rp, 1);
    }
    jpeg_finish_compress(&c);
    fclose(out);
    return 0;
}
