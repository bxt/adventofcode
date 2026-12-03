// Count squares of trees ('#') in a grid -- both puzzle parts.
//
// Build on a Mac:   clang -O3 -o main main.c
// Run:              ./main input.txt
//
// Layout: instead of one huge integer that we shift by arbitrary bit amounts,
// we precompute every horizontal shift of every row once. Each row is
// 4 x 64 = 256 bits (enough for grids up to 256 wide).
//
//   bit x of row_with_shift(shift, y)  ==  is there a tree at (x + shift, y)?
//
// Then, for one edge vector, the four corner masks are just four arrays we
// read in lockstep: no shifting in the hot loop, only AND + popcount on
// aligned words. That loop is what the vector unit speeds up.

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef __ARM_NEON
#include <arm_neon.h>
#endif

#define MAX_SIZE 256
#define WORDS_PER_ROW 4

static int width, height;
static char grid[MAX_SIZE][MAX_SIZE + 2];
static uint64_t (*shifted_rows)[WORDS_PER_ROW];

// All rows for one shift are stored back to back, so rows y, y+1, ... of the
// same shift form one contiguous run of words.
static const uint64_t *row_with_shift(int shift, int row) {
    return shifted_rows[(size_t)(shift + width - 1) * height + row];
}

static void build_shifted_rows(void) {
    int shift_count = 2 * width - 1;  // shifts from -(width-1) to +(width-1)
    shifted_rows = calloc((size_t)shift_count * height, sizeof *shifted_rows);
    for (int shift = -(width - 1); shift <= width - 1; shift++)
        for (int row = 0; row < height; row++) {
            uint64_t *bits = shifted_rows[(size_t)(shift + width - 1) * height + row];
            for (int x = 0; x < width; x++) {
                int source_x = x + shift;
                if (source_x >= 0 && source_x < width && grid[row][source_x] == '#')
                    bits[x / 64] |= 1ULL << (x % 64);
            }
        }
}

// popcount(start & corner2 & corner3 & corner4) over word_count words.
static uint64_t count_four_way_and(const uint64_t *restrict start,
                                   const uint64_t *restrict corner2,
                                   const uint64_t *restrict corner3,
                                   const uint64_t *restrict corner4,
                                   size_t word_count) {
    uint64_t total = 0;
    size_t i = 0;
#ifdef __ARM_NEON
    // Explicit NEON: 2 words (128 bits) per step.
    uint64x2_t sums = vdupq_n_u64(0);
    for (; i + 2 <= word_count; i += 2) {
        uint64x2_t both = vandq_u64(vandq_u64(vld1q_u64(start + i), vld1q_u64(corner2 + i)),
                                    vandq_u64(vld1q_u64(corner3 + i), vld1q_u64(corner4 + i)));
        uint8x16_t ones_per_byte = vcntq_u8(vreinterpretq_u8_u64(both));  // popcount of each byte
        // widen and add the 16 byte counts into the two 64-bit running sums
        sums = vpadalq_u32(sums, vpaddlq_u16(vpaddlq_u8(ones_per_byte)));
    }
    total = vaddvq_u64(sums);
#endif
    // Portable version (and NEON tail). clang -O3 auto-vectorizes this loop too.
    for (; i < word_count; i++)
        total += (uint64_t)__builtin_popcountll(start[i] & corner2[i] & corner3[i] & corner4[i]);
    return total;
}

static uint64_t count_squares(int allow_rotation) {
    uint64_t total = 0;
    // Edge vector (step_right, step_down) with step_right >= 1, step_down >= 0.
    // Corners relative to the start cell:
    //   corner 2 = start + edge               = (+step_right,             +step_down)
    //   corner 3 = start + edge + rotated     = (+step_right - step_down, +step_right + step_down)
    //   corner 4 = start + rotated edge       = (-step_down,              +step_right)
    for (int step_right = 1; step_right < width && step_right < height; step_right++)
        for (int step_down = 0; step_right + step_down < width && step_right + step_down < height;
             step_down++) {
            if (!allow_rotation && step_down > 0) break;
            int start_rows = height - (step_right + step_down);
            total += count_four_way_and(
                row_with_shift(0, 0),
                row_with_shift(step_right, step_down),
                row_with_shift(step_right - step_down, step_right + step_down),
                row_with_shift(-step_down, step_right),
                (size_t)start_rows * WORDS_PER_ROW);
        }
    return total;
}

int main(int argc, char **argv) {
    FILE *input = argc > 1 ? fopen(argv[1], "r") : stdin;
    if (!input) { perror("open"); return 1; }
    char line[1024];
    while (fgets(line, sizeof line, input)) {
        line[strcspn(line, "\r\n")] = 0;
        int length = (int)strlen(line);
        if (length == 0) continue;
        if (length > MAX_SIZE || height >= MAX_SIZE) { fprintf(stderr, "grid too large\n"); return 1; }
        memcpy(grid[height++], line, (size_t)length);
        if (length > width) width = length;
    }
    build_shifted_rows();
    printf("Part 1: %llu\n", (unsigned long long)count_squares(0));
    printf("Part 2: %llu\n", (unsigned long long)count_squares(1));
    return 0;
}