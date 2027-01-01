/*
 * Wheel-30 sieve of Eratosthenes.
 *
 * Storage holds one bit for each residue coprime to 30. Byte i, bit j
 * stands for n = 30*i + residue[j]. A set bit means composite.
 * Multiples of 2, 3 and 5 are never stored.
 *
 * The composites of 7, 11, 13 and 17 form a 17017-byte pattern. That
 * pattern is composed here, tiled across the buffer, and the remaining
 * primes are then found in the sieve from 19 upwards.
 */

#include "sieve.h"

#include <math.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>

static const uint8_t WHEEL30_RESIDUE[8] = {1, 7, 11, 13, 17, 19, 23, 29};

/* Bit index of residue r, or 0xFF when r shares a factor with 30. */
static const uint8_t WHEEL30_INDEX[30] = {
    0xFF, 0,    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 1,    0xFF, 0xFF,
    0xFF, 2,    0xFF, 3,    0xFF, 0xFF, 0xFF, 4,    0xFF, 5,
    0xFF, 0xFF, 0xFF, 6,    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 7};

/*
 * SMASKS_TABLE[residue_index][qi] is the bit for the qi-th wheel multiple
 * of a prime whose residue index is residue_index.
 */
static const uint8_t SMASKS_TABLE[8][8] = {
    {0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80},
    {0x02, 0x20, 0x10, 0x01, 0x80, 0x08, 0x04, 0x40},
    {0x04, 0x10, 0x01, 0x40, 0x02, 0x80, 0x08, 0x20},
    {0x08, 0x01, 0x40, 0x20, 0x04, 0x02, 0x80, 0x10},
    {0x10, 0x80, 0x02, 0x04, 0x20, 0x40, 0x01, 0x08},
    {0x20, 0x08, 0x80, 0x02, 0x40, 0x01, 0x10, 0x04},
    {0x40, 0x04, 0x08, 0x80, 0x01, 0x10, 0x20, 0x02},
    {0x80, 0x40, 0x20, 0x10, 0x08, 0x04, 0x02, 0x01},
};

enum { PRESIEVE_BYTES = 17017 };

static uint8_t PRESIEVE_PATTERN[PRESIEVE_BYTES];
static int PRESIEVE_READY = 0;

static int32_t storage_bytes(int64_t limit) {
    if (limit < 0) {
        return 0;
    }
    return (int32_t)(limit / 30 + 2);
}

static void tile_pattern(uint8_t *dst, const uint8_t *pattern, int32_t period, int32_t total) {
    int32_t i;

    if (dst == NULL || pattern == NULL || period <= 0 || total <= 0) {
        return;
    }
    for (i = 0; i < total; i++) {
        dst[i] = pattern[i % period];
    }
}

static void build_presieve(uint8_t *buf) {
    uint8_t base7[7];
    uint8_t base143[143];
    uint8_t base17[17];
    uint8_t temp[PRESIEVE_BYTES];
    int32_t j;

    memset(base7, 0, sizeof(base7));
    memset(base143, 0, sizeof(base143));
    memset(base17, 0, sizeof(base17));

    for (j = 0; j < 8; j++) {
        uint8_t mask = (uint8_t)(1u << j);
        int64_t n = WHEEL30_RESIDUE[j];
        int64_t pos;

        while (n % 7 != 0) {
            n += 30;
        }
        base7[(n / 30) % 7] |= mask;

        n = WHEEL30_RESIDUE[j];
        while (n % 11 != 0) {
            n += 30;
        }
        for (pos = (n / 30) % 143; pos < 143; pos += 11) {
            base143[pos] |= mask;
        }

        n = WHEEL30_RESIDUE[j];
        while (n % 13 != 0) {
            n += 30;
        }
        for (pos = (n / 30) % 143; pos < 143; pos += 13) {
            base143[pos] |= mask;
        }

        n = WHEEL30_RESIDUE[j];
        while (n % 17 != 0) {
            n += 30;
        }
        base17[(n / 30) % 17] |= mask;
    }

    tile_pattern(buf, base7, 7, PRESIEVE_BYTES);
    tile_pattern(temp, base143, 143, PRESIEVE_BYTES);
    for (j = 0; j < PRESIEVE_BYTES; j++) {
        buf[j] |= temp[j];
    }
    tile_pattern(temp, base17, 17, PRESIEVE_BYTES);
    for (j = 0; j < PRESIEVE_BYTES; j++) {
        buf[j] |= temp[j];
    }
}

static const uint8_t *presieve_pattern(void) {
    if (!PRESIEVE_READY) {
        build_presieve(PRESIEVE_PATTERN);
        PRESIEVE_READY = 1;
    }
    return PRESIEVE_PATTERN;
}

static void fill_from_presieve(uint8_t *arr, int32_t byte_count, const uint8_t *presieve) {
    int32_t pos = 0;
    while (pos + PRESIEVE_BYTES <= byte_count) {
        memcpy(arr + pos, presieve, PRESIEVE_BYTES);
        pos += PRESIEVE_BYTES;
    }
    if (pos < byte_count) {
        memcpy(arr + pos, presieve, (size_t)(byte_count - pos));
    }
    /*
     * Tiling marks 7, 11, 13 and 17 as composite so the pattern repeats.
     * Restore them as candidates; leave only n = 1 marked composite.
     */
    arr[0] = 0x01;
}

static void mark_small(uint8_t *arr, int32_t byte_count, int32_t p) {
    uint8_t wide_tile[143 * 32];
    int32_t stride = p;
    int32_t blk = stride * 32;
    int32_t p_mod30 = p % 30;
    const uint8_t *smask_row = SMASKS_TABLE[WHEEL30_INDEX[p_mod30]];
    int32_t qi;
    int32_t filled;
    int32_t pos;
    int32_t j;

    memset(wide_tile, 0, (size_t)stride);
    for (qi = 0; qi < 8; qi++) {
        int32_t tile_off = (int32_t)(((int64_t)p * WHEEL30_RESIDUE[qi]) / 30);
        wide_tile[tile_off] |= smask_row[qi];
    }
    for (filled = stride; filled < blk; filled *= 2) {
        memcpy(wide_tile + filled, wide_tile, (size_t)filled);
    }

    pos = 0;
    while (pos + blk <= byte_count) {
        for (j = 0; j < blk; j++) {
            arr[pos + j] |= wide_tile[j];
        }
        pos += blk;
    }
    j = 0;
    while (pos < byte_count) {
        arr[pos] |= wide_tile[j];
        pos++;
        j++;
    }

    /* The tiled mask also marks p itself. */
    arr[p / 30] &= (uint8_t)~(1u << WHEEL30_INDEX[p_mod30]);
}

static void mark_large(uint8_t *arr, int32_t byte_count, int32_t p) {
    int32_t p_mod30 = p % 30;
    const uint8_t *smask_row = SMASKS_TABLE[WHEEL30_INDEX[p_mod30]];
    int32_t qi;

    for (qi = 0; qi < 8; qi++) {
        int32_t r_q = WHEEL30_RESIDUE[qi];
        int64_t q_start;
        int64_t pos;
        uint8_t mask = smask_row[qi];

        if (r_q >= p_mod30) {
            q_start = (int64_t)p - p_mod30 + r_q;
        } else {
            q_start = (int64_t)p - p_mod30 + 30 + r_q;
        }
        pos = ((int64_t)p * q_start) / 30;
        while (pos < byte_count) {
            arr[pos] |= mask;
            pos += p;
        }
    }
}

SIEVE_EXPORT int32_t sieve_storage_bytes(int64_t limit) {
    return storage_bytes(limit);
}

SIEVE_EXPORT int sieve_run(int64_t limit, uint8_t *arr, int32_t byte_count) {
    int64_t q;
    int32_t byte_i;

    if (arr == NULL || byte_count != storage_bytes(limit) || limit < 0) {
        return -1;
    }
    if (byte_count <= 0) {
        return 0;
    }

    fill_from_presieve(arr, byte_count, presieve_pattern());

    if (limit < 19) {
        return 0;
    }

    q = (int64_t)sqrt((double)limit);
    for (byte_i = 0; byte_i <= (int32_t)(q / 30); byte_i++) {
        uint8_t primes = (uint8_t)(~arr[byte_i]);
        int32_t bit_j;
        for (bit_j = 0; bit_j < 8; bit_j++) {
            int64_t p;
            if ((primes & (uint8_t)(1u << bit_j)) == 0) {
                continue;
            }
            p = (int64_t)30 * byte_i + WHEEL30_RESIDUE[bit_j];
            if (p <= 17) {
                continue;
            }
            if (p > q) {
                return 0;
            }
            if (p <= 143) {
                mark_small(arr, byte_count, (int32_t)p);
            } else {
                mark_large(arr, byte_count, (int32_t)p);
            }
        }
    }
    return 0;
}

SIEVE_EXPORT int64_t sieve_count(int64_t limit, const uint8_t *arr, int32_t byte_count) {
    int64_t count;
    int32_t last_byte;
    int32_t i;

    if (limit < 2 || arr == NULL || byte_count != storage_bytes(limit)) {
        return 0;
    }

    count = (limit >= 2) + (limit >= 3) + (limit >= 5);
    last_byte = (int32_t)(limit / 30);
    if (last_byte >= byte_count) {
        last_byte = byte_count - 1;
    }
    for (i = 0; i < last_byte; i++) {
        uint8_t candidates = (uint8_t)(~arr[i]);
        int32_t bit_j;
        for (bit_j = 0; bit_j < 8; bit_j++) {
            count += (candidates >> bit_j) & 1;
        }
    }
    {
        uint8_t candidates = (uint8_t)(~arr[last_byte]);
        int32_t bit_j;
        for (bit_j = 0; bit_j < 8; bit_j++) {
            int64_t n = (int64_t)30 * last_byte + WHEEL30_RESIDUE[bit_j];
            if (n <= limit) {
                count += (candidates >> bit_j) & 1;
            }
        }
    }
    return count;
}

SIEVE_EXPORT int sieve_is_prime(int64_t limit, const uint8_t *arr, int32_t byte_count, int64_t n) {
    uint8_t bit_index;
    int32_t byte_i;

    if (n < 2 || n > limit || arr == NULL || byte_count != storage_bytes(limit)) {
        return 0;
    }
    if (n == 2 || n == 3 || n == 5) {
        return 1;
    }
    bit_index = WHEEL30_INDEX[n % 30];
    if (bit_index == 0xFF) {
        return 0;
    }
    byte_i = (int32_t)(n / 30);
    if (byte_i < 0 || byte_i >= byte_count) {
        return 0;
    }
    return (arr[byte_i] & (uint8_t)(1u << bit_index)) == 0;
}

SIEVE_EXPORT int32_t sieve_primes(
    int64_t limit,
    const uint8_t *arr,
    int32_t byte_count,
    int64_t *out,
    int32_t out_len
) {
    int32_t written = 0;
    int64_t n;

    if (out == NULL || out_len < 0) {
        return -1;
    }
    if (limit < 2) {
        return 0;
    }
    if (limit >= 2 && written < out_len) {
        out[written++] = 2;
    }
    if (limit >= 3 && written < out_len) {
        out[written++] = 3;
    }
    if (limit >= 5 && written < out_len) {
        out[written++] = 5;
    }
    for (n = 7; n <= limit; n++) {
        if (sieve_is_prime(limit, arr, byte_count, n)) {
            if (written >= out_len) {
                return -1;
            }
            out[written++] = n;
        }
    }
    return written;
}
