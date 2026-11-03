# Conformance corpus

| Directory | Source | Licence |
|---|---|---|
| png/pngsuite | PngSuite 2017-07-19, Willem van Schaik, http://www.schaik.com/pngsuite/ | free use (PngSuite.LICENSE) |
| bmp/bmpsuite | BMP Suite 2.8, Jason Summers, https://entropymine.com/jason/bmpsuite/ (ref/ holds its reference PNGs) | COPYING.txt |
| gif/suite | GIF test suite from https://github.com/robert-ancell/pygif (expected frames in .conf/.rgba/.png) | CC BY-SA 4.0 |
| webp/libwebp-test-data | https://chromium.googlesource.com/webm/libwebp-test-data (without lossless_big_random_alpha.webp, 14 MB) | BSD (libwebp) |
| jpeg/exif | EXIF orientation examples, https://github.com/recurser/exif-orientation-examples | MIT |
| jpeg/libjpeg | libjpeg-turbo testimages and IJG libjpeg 9f test images | IJG licence |
| jpeg/generated | tools/corpus/gen-jpeg.sh: IJG cjpeg/jpegtran 9f and tools/corpus/cmykjpeg.c | derived from the images above |
| real | tools/corpus/fetch-real.sh from tools/corpus/real-urls.txt (Wikimedia Commons, gstatic WebP gallery, site favicons, YouTube thumbnails) | per source |

The large benchmark files (tools/corpus/bench-urls.txt) are fetched into tests/.cache/bench and are not in git.
Reference outputs are produced by tools/conformance.sh into tests/.cache/refout.
