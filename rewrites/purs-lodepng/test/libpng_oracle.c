#include <png.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void die(const char *msg) {
    fprintf(stderr, "libpng_oracle error: %s\n", msg);
    exit(1);
}

/* Decode any PNG to raw RGBA8 (4 bytes/pixel) or RGBA16 big-endian (8 bytes/pixel). */
static void cmd_decode(const char *in_path, const char *out_path, int bits16) {
    FILE *fp = fopen(in_path, "rb");
    if (!fp) die("cannot open input png");

    png_structp png = png_create_read_struct(PNG_LIBPNG_VER_STRING, NULL, NULL, NULL);
    if (!png) die("png_create_read_struct failed");
    png_infop info = png_create_info_struct(png);
    if (!info) die("png_create_info_struct failed");
    if (setjmp(png_jmpbuf(png))) die("libpng decode error");

    png_init_io(png, fp);
    png_read_info(png, info);

    png_uint_32 width = png_get_image_width(png, info);
    png_uint_32 height = png_get_image_height(png, info);
    png_byte color_type = png_get_color_type(png, info);
    png_byte bit_depth = png_get_bit_depth(png, info);

    if (color_type == PNG_COLOR_TYPE_PALETTE)
        png_set_palette_to_rgb(png);
    if (color_type == PNG_COLOR_TYPE_GRAY && bit_depth < 8)
        png_set_expand_gray_1_2_4_to_8(png);
    if (png_get_valid(png, info, PNG_INFO_tRNS))
        png_set_tRNS_to_alpha(png);
    if (color_type == PNG_COLOR_TYPE_GRAY || color_type == PNG_COLOR_TYPE_GRAY_ALPHA)
        png_set_gray_to_rgb(png);
    if (color_type == PNG_COLOR_TYPE_RGB || color_type == PNG_COLOR_TYPE_GRAY || color_type == PNG_COLOR_TYPE_PALETTE)
        png_set_filler(png, 0xFFFF, PNG_FILLER_AFTER);

    if (bits16) {
        if (bit_depth < 16) png_set_expand_16(png);
    } else {
        if (bit_depth == 16) png_set_strip_16(png);
    }

    png_set_interlace_handling(png);
    png_read_update_info(png, info);

    size_t rowbytes = png_get_rowbytes(png, info);
    size_t expected_rowbytes = (size_t)width * (bits16 ? 8 : 4);
    if (rowbytes != expected_rowbytes) die("unexpected rowbytes");

    png_bytep data = (png_bytep)malloc(rowbytes * height);
    png_bytep *rows = (png_bytep *)malloc(sizeof(png_bytep) * height);
    if (!data || !rows) die("oom");
    for (png_uint_32 y = 0; y < height; y++) rows[y] = data + (size_t)y * rowbytes;

    png_read_image(png, rows);
    png_read_end(png, NULL);
    fclose(fp);

    FILE *out = fopen(out_path, "wb");
    if (!out) die("cannot open output file");
    if (fwrite(data, 1, rowbytes * height, out) != rowbytes * height) die("write failed");
    fclose(out);

    free(rows);
    free(data);
    png_destroy_read_struct(&png, &info, NULL);
}

/*
 * Generate a libpng-encoded fixture for exact (width, height, color_type, bit_depth,
 * interlace, filter_mask, use_trns) and also write its ground-truth RGBA16 raw bytes.
 */
static void cmd_gen(
    const char *out_png,
    int width, int height, int color_type, int bit_depth,
    int interlace, int filter_mask, int use_trns
) {
    FILE *fp = fopen(out_png, "wb");
    if (!fp) die("cannot open out_png");

    png_structp png = png_create_write_struct(PNG_LIBPNG_VER_STRING, NULL, NULL, NULL);
    if (!png) die("png_create_write_struct failed");
    png_infop info = png_create_info_struct(png);
    if (!info) die("png_create_info_struct failed");
    if (setjmp(png_jmpbuf(png))) die("libpng encode error");

    png_init_io(png, fp);
    png_set_IHDR(
        png, info, (png_uint_32)width, (png_uint_32)height,
        bit_depth, color_type,
        interlace ? PNG_INTERLACE_ADAM7 : PNG_INTERLACE_NONE,
        PNG_COMPRESSION_TYPE_DEFAULT, PNG_FILTER_TYPE_DEFAULT
    );
    png_set_filter(png, PNG_FILTER_TYPE_BASE, filter_mask);

    int num_palette = 0;
    png_color palette[256];
    png_byte trans_alpha[256];
    png_color_16 trans_color;
    memset(&trans_color, 0, sizeof(trans_color));

    if (color_type == PNG_COLOR_TYPE_PALETTE) {
        num_palette = (bit_depth == 1) ? 2 : (bit_depth == 2) ? 4 : (bit_depth == 4) ? 13 : 200;
        for (int i = 0; i < num_palette; i++) {
            palette[i].red = (png_byte)((i * 53 + 17) & 255);
            palette[i].green = (png_byte)((i * 97 + 41) & 255);
            palette[i].blue = (png_byte)((i * 193 + 83) & 255);
            trans_alpha[i] = (png_byte)((i * 37) & 255);
        }
        png_set_PLTE(png, info, palette, num_palette);
        if (use_trns) {
            int ntrns = (num_palette > 2) ? (num_palette - 1) : 1;
            png_set_tRNS(png, info, trans_alpha, ntrns, NULL);
        }
    } else if (use_trns && color_type == PNG_COLOR_TYPE_GRAY) {
        int maxv = (1 << bit_depth) - 1;
        trans_color.gray = (png_uint_16)((bit_depth == 16) ? 0x4567 : (maxv / 2));
        png_set_tRNS(png, info, NULL, 1, &trans_color);
    } else if (use_trns && color_type == PNG_COLOR_TYPE_RGB) {
        if (bit_depth == 16) {
            trans_color.red = 0x1234;
            trans_color.green = 0x5678;
            trans_color.blue = 0x9ABC;
        } else {
            trans_color.red = 10;
            trans_color.green = 20;
            trans_color.blue = 30;
        }
        png_set_tRNS(png, info, NULL, 1, &trans_color);
    }

    png_write_info(png, info);

    int channels = (color_type == PNG_COLOR_TYPE_GRAY || color_type == PNG_COLOR_TYPE_PALETTE) ? 1
                 : (color_type == PNG_COLOR_TYPE_GRAY_ALPHA) ? 2
                 : (color_type == PNG_COLOR_TYPE_RGB) ? 3 : 4;
    size_t rowbytes = ((size_t)width * (size_t)channels * (size_t)bit_depth + 7) / 8;
    png_bytep data = (png_bytep)calloc((size_t)height, rowbytes);
    png_bytep *rows = (png_bytep *)malloc(sizeof(png_bytep) * (size_t)height);
    if (!data || !rows) die("oom");

    for (int y = 0; y < height; y++) {
        png_bytep row = data + (size_t)y * rowbytes;
        rows[y] = row;
        for (int x = 0; x < width; x++) {
            if (color_type == PNG_COLOR_TYPE_GRAY) {
                if (bit_depth < 8) {
                    int maxv = (1 << bit_depth) - 1;
                    int val = (x * 3 + y * 5 + x * y) % (maxv + 1);
                    if (use_trns && x == 0 && y == 0) val = trans_color.gray;
                    int bitpos = x * bit_depth;
                    int shift = 8 - bit_depth - (bitpos & 7);
                    row[bitpos >> 3] |= (png_byte)(val << shift);
                } else if (bit_depth == 8) {
                    int val = (x * 11 + y * 17 + 7) & 255;
                    if (use_trns && ((x + y) % 5 == 0)) val = trans_color.gray;
                    row[x] = (png_byte)val;
                } else {
                    uint16_t val = (uint16_t)((x * 2311 + y * 4127 + 91) & 0xFFFF);
                    if (use_trns && x == 0 && y == 0) val = 0x4567;
                    if (use_trns && x == 1 && y == 0) val = 0x4568; /* near miss! */
                    row[x * 2] = (png_byte)(val >> 8);
                    row[x * 2 + 1] = (png_byte)(val & 255);
                }
            } else if (color_type == PNG_COLOR_TYPE_PALETTE) {
                int idx = (x * 7 + y * 13 + x * y) % num_palette;
                if (bit_depth < 8) {
                    int bitpos = x * bit_depth;
                    int shift = 8 - bit_depth - (bitpos & 7);
                    row[bitpos >> 3] |= (png_byte)(idx << shift);
                } else {
                    row[x] = (png_byte)idx;
                }
            } else if (color_type == PNG_COLOR_TYPE_GRAY_ALPHA) {
                if (bit_depth == 8) {
                    row[x * 2] = (png_byte)((x * 9 + y * 13) & 255);
                    row[x * 2 + 1] = (png_byte)((x * 5 + y * 23 + 11) & 255);
                } else {
                    uint16_t g = (uint16_t)((x * 1999 + y * 823) & 0xFFFF);
                    uint16_t a = (uint16_t)((x * 613 + y * 2411 + 1000) & 0xFFFF);
                    row[x * 4] = (png_byte)(g >> 8);
                    row[x * 4 + 1] = (png_byte)(g & 255);
                    row[x * 4 + 2] = (png_byte)(a >> 8);
                    row[x * 4 + 3] = (png_byte)(a & 255);
                }
            } else if (color_type == PNG_COLOR_TYPE_RGB) {
                if (bit_depth == 8) {
                    int r = (x * 13 + y * 5) & 255;
                    int g = (x * 3 + y * 17 + 31) & 255;
                    int b = (x * 7 + y * 11 + 97) & 255;
                    if (use_trns && ((x + y) % 7 == 0)) { r = 10; g = 20; b = 30; }
                    row[x * 3] = (png_byte)r;
                    row[x * 3 + 1] = (png_byte)g;
                    row[x * 3 + 2] = (png_byte)b;
                } else {
                    uint16_t r = (uint16_t)((x * 2573 + y * 1021) & 0xFFFF);
                    uint16_t g = (uint16_t)((x * 509 + y * 4093 + 1234) & 0xFFFF);
                    uint16_t b = (uint16_t)((x * 331 + y * 773 + 50000) & 0xFFFF);
                    if (use_trns && x == 0 && y == 0) { r = 0x1234; g = 0x5678; b = 0x9ABC; }
                    if (use_trns && x == 1 && y == 0) { r = 0x1234; g = 0x5678; b = 0x9ABD; }
                    row[x * 6] = (png_byte)(r >> 8); row[x * 6 + 1] = (png_byte)(r & 255);
                    row[x * 6 + 2] = (png_byte)(g >> 8); row[x * 6 + 3] = (png_byte)(g & 255);
                    row[x * 6 + 4] = (png_byte)(b >> 8); row[x * 6 + 5] = (png_byte)(b & 255);
                }
            } else { /* RGBA */
                if (bit_depth == 8) {
                    row[x * 4] = (png_byte)((x * 7 + y * 3) & 255);
                    row[x * 4 + 1] = (png_byte)((x * 2 + y * 11 + 17) & 255);
                    row[x * 4 + 2] = (png_byte)(((x * x + y * 5) >> 1) & 255);
                    row[x * 4 + 3] = (png_byte)(((x + y) % 7 == 0) ? 128 : 255);
                } else {
                    uint16_t r = (uint16_t)((x * 2011 + y * 997) & 0xFFFF);
                    uint16_t g = (uint16_t)((x * 701 + y * 3109) & 0xFFFF);
                    uint16_t b = (uint16_t)((x * 1301 + y * 521 + 9999) & 0xFFFF);
                    uint16_t a = (uint16_t)((x * 419 + y * 1613 + 32768) & 0xFFFF);
                    row[x * 8] = (png_byte)(r >> 8); row[x * 8 + 1] = (png_byte)(r & 255);
                    row[x * 8 + 2] = (png_byte)(g >> 8); row[x * 8 + 3] = (png_byte)(g & 255);
                    row[x * 8 + 4] = (png_byte)(b >> 8); row[x * 8 + 5] = (png_byte)(b & 255);
                    row[x * 8 + 6] = (png_byte)(a >> 8); row[x * 8 + 7] = (png_byte)(a & 255);
                }
            }
        }
    }

    png_write_image(png, rows);
    png_write_end(png, NULL);
    fclose(fp);
    free(rows);
    free(data);
    png_destroy_write_struct(&png, &info);
}

int main(int argc, char **argv) {
    if (argc < 2) die("usage: decode8|decode16|gen ...");
    if (strcmp(argv[1], "decode8") == 0 && argc == 4) {
        cmd_decode(argv[2], argv[3], 0);
    } else if (strcmp(argv[1], "decode16") == 0 && argc == 4) {
        cmd_decode(argv[2], argv[3], 1);
    } else if (strcmp(argv[1], "gen") == 0 && argc == 10) {
        cmd_gen(
            argv[2],
            atoi(argv[3]), atoi(argv[4]), atoi(argv[5]), atoi(argv[6]),
            atoi(argv[7]), atoi(argv[8]), atoi(argv[9])
        );
    } else {
        die("invalid arguments");
    }
    return 0;
}
