// Count squares of trees ('#') in a grid -- both puzzle parts.
//
// Build on a Mac:   clang -O3 -o main main.c
// Run:              ./main input.txt
//
// Layout: every horizontal shift of every row is precomputed once.
//
//   bit x of row_with_shift(shift, y)  ==  is there a tree at (x + shift, y)?
//
// For one edge vector, the four corner masks are then four arrays read in
// lockstep, and the hot loop is only loads, ANDs and popcounts.
//
// Version 2 changes:
//   - rows use ceil(width / 64) words (3 for a 140-wide grid), not a fixed 4
//   - shifted rows are built by shifting whole 64-bit words, not bit by bit
//   - the NEON loop keeps per-byte counts in two byte accumulators and only
//     widens them every 31 steps, so the loop isn't waiting on one running sum

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef __ARM_NEON
#include <arm_neon.h>
#endif

#define MAX_SIZE 256

static int width, height, words_per_row;
static char grid[MAX_SIZE][MAX_SIZE + 2];
static uint64_t *shifted_rows;  // [shift][row][word], shift from -(width-1) to +(width-1)

// All rows for one shift are stored back to back, so rows y, y+1, ... of the
// same shift form one contiguous run of words.
static const uint64_t *row_with_shift(int shift, int row) {
    return shifted_rows + ((size_t)(shift + width - 1) * height + row) * words_per_row;
}

static uint64_t word_or_zero(const uint64_t *row, int word_index) {
    return (word_index >= 0 && word_index < words_per_row) ? row[word_index] : 0;
}

// out = row shifted so that bit x of out is bit (x + shift) of row.
// Bits shifted in from outside the row are 0, and bits at x >= width are cleared.
static void shift_row(const uint64_t *row, int shift, uint64_t *out) {
    for (int word = 0; word < words_per_row; word++) {
        int source_bit = word * 64 + shift;  // where bit 0 of this output word comes from
        int source_word = source_bit >= 0 ? source_bit / 64 : -((-source_bit + 63) / 64);
        int bit_offset = source_bit - source_word * 64;  // 0..63
        uint64_t low = word_or_zero(row, source_word);
        uint64_t high = word_or_zero(row, source_word + 1);
        out[word] = bit_offset ? (low >> bit_offset) | (high << (64 - bit_offset)) : low;
    }
    if (width % 64) out[words_per_row - 1] &= (1ULL << (width % 64)) - 1;
}

static void build_shifted_rows(void) {
    words_per_row = (width + 63) / 64;
    uint64_t *plain_rows = calloc((size_t)height * words_per_row, sizeof *plain_rows);
    for (int row = 0; row < height; row++)
        for (int x = 0; x < width; x++)
            if (grid[row][x] == '#')
                plain_rows[row * words_per_row + x / 64] |= 1ULL << (x % 64);

    size_t shift_count = 2 * (size_t)width - 1;
    shifted_rows = malloc(shift_count * height * words_per_row * sizeof *shifted_rows);
    for (int shift = -(width - 1); shift <= width - 1; shift++)
        for (int row = 0; row < height; row++)
            shift_row(plain_rows + row * words_per_row, shift,
                      shifted_rows + ((size_t)(shift + width - 1) * height + row) * words_per_row);
    free(plain_rows);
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
#define ALL_FOUR(at) vandq_u64(vandq_u64(vld1q_u64(start + (at)), vld1q_u64(corner2 + (at))), \
                               vandq_u64(vld1q_u64(corner3 + (at)), vld1q_u64(corner4 + (at))))
    // Each step handles 4 words (two 128-bit vectors). The two byte
    // accumulators gain at most 8 per byte per step, so 31 steps fit in a byte
    // (31 * 8 = 248 <= 255) before they have to be widened.
    uint32x4_t wide_sums = vdupq_n_u32(0);
    while (i + 4 <= word_count) {
        uint8x16_t byte_sums_a = vdupq_n_u8(0), byte_sums_b = vdupq_n_u8(0);
        size_t block_end = i + 31 * 4;
        for (; i + 4 <= word_count && i < block_end; i += 4) {
            byte_sums_a = vaddq_u8(byte_sums_a, vcntq_u8(vreinterpretq_u8_u64(ALL_FOUR(i))));
            byte_sums_b = vaddq_u8(byte_sums_b, vcntq_u8(vreinterpretq_u8_u64(ALL_FOUR(i + 2))));
        }
        wide_sums = vpadalq_u16(wide_sums, vaddq_u16(vpaddlq_u8(byte_sums_a), vpaddlq_u8(byte_sums_b)));
    }
    total = vaddvq_u32(wide_sums);
#undef ALL_FOUR
#endif
    // Portable version, and the last 0-3 words on NEON.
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
                (size_t)start_rows * words_per_row);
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
    if (width == 0) { printf("Part 1: 0\nPart 2: 0\n"); return 0; }
    build_shifted_rows();
    printf("Part 1: %llu\n", (unsigned long long)count_squares(0));
    printf("Part 2: %llu\n", (unsigned long long)count_squares(1));
    return 0;
}