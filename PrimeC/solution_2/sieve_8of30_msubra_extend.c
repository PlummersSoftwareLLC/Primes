#include <stdint.h>
#include <stdbool.h>
#include <stdalign.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <math.h>
#include <time.h>
#include <pthread.h>
#include <ctype.h>
#include <unistd.h>

#if defined(_WIN32)
#  include <malloc.h>
#endif

// ---------------------------------------------------------------------------
// SIMD detection
// ---------------------------------------------------------------------------
#if defined(__aarch64__) || defined(_M_ARM64)
#  include <arm_neon.h>
#  define PRIMEC_VECTOR_NEON 1
#elif defined(__AVX512F__)
#  include <immintrin.h>
#  define PRIMEC_VECTOR_AVX2 1
#elif defined(__AVX2__)
#  include <immintrin.h>
#  define PRIMEC_VECTOR_AVX2 1
#endif

// ---------------------------------------------------------------------------
// Tuning / compiler hint macros
// ---------------------------------------------------------------------------
static const uint64_t DEFAULT_UPPER_LIMIT = 1000000ULL;

#ifndef USE_BRANCH_HINTS
#  define USE_BRANCH_HINTS 1
#endif
#if USE_BRANCH_HINTS && (defined(__GNUC__) || defined(__clang__))
#  define LIKELY(x)   (__builtin_expect(!!(x), 1))
#  define UNLIKELY(x) (__builtin_expect(!!(x), 0))
#else
#  define LIKELY(x)   (x)
#  define UNLIKELY(x) (x)
#endif

#if defined(__GNUC__) || defined(__clang__)
#  define ATTR_ALWAYS_INLINE __attribute__((always_inline))
#  define PRIMEC_RESTRICT    __restrict__
#else
#  define ATTR_ALWAYS_INLINE
#  define PRIMEC_RESTRICT
#endif

// Vectorization hint: tell the compiler loop iterations are independent.
#if defined(__clang__)
#  define VECTORIZE_HINT _Pragma("clang loop vectorize(enable)")
#elif defined(__GNUC__)
#  define VECTORIZE_HINT _Pragma("GCC ivdep")
#else
#  define VECTORIZE_HINT
#endif

// ---------------------------------------------------------------------------
// Wheel of 30: store only numbers coprime to 30.
// 8 residues per wheel period: {1, 7, 11, 13, 17, 19, 23, 29}.
// Bit j of byte i represents n = 30*i + WHEEL30_RESIDUE[j].
// Convention: 0 = prime candidate, 1 = composite.
//
// Array size for limit N: N/30 + 2 bytes (~33 KB for N=1,000,000 vs 62.5 KB
// for odd-only storage).  Composites of 2, 3, 5 are never stored.
// ---------------------------------------------------------------------------
static const uint8_t WHEEL30_RESIDUE[8] = {1, 7, 11, 13, 17, 19, 23, 29};
// WHEEL30_INDEX[r] = bit position for residue r; 0xFF if r not coprime to 30.
static const uint8_t WHEEL30_INDEX[30] = {
    0xFF, 0,    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 1,
    0xFF, 0xFF, 0xFF, 2,    0xFF, 3,    0xFF, 0xFF,
    0xFF, 4,    0xFF, 5,    0xFF, 0xFF, 0xFF, 6,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 7
};
// Flag of n within its byte, as a constant expression. n must be coprime to 30.
#define WHEEL30_FLAG(n) ((uint8_t)(1u << \
    ((n) % 30 ==  1 ? 0 : (n) % 30 ==  7 ? 1 : (n) % 30 == 11 ? 2 : (n) % 30 == 13 ? 3 : \
     (n) % 30 == 17 ? 4 : (n) % 30 == 19 ? 5 : (n) % 30 == 23 ? 6 : 7)))

// ---------------------------------------------------------------------------
// Presieve masks for the wheel primes 7 to 97.
//
// Divisibility by a set of primes repeats after product(primes) bytes. The 22
// primes are split over ten masks, each with a period below 3600 bytes, so that
// ORing ten vectors clears the multiples of all of them.
//
// Every byte below is an expression in the primes of its mask, which the
// compiler evaluates. Each mask continues for at least PRESIEVE_BLOCK bytes past
// its period, so a block can be read from any offset within the period.
// ---------------------------------------------------------------------------
#define PRESIEVE_BLOCK 256

// DIV2/DIV3: is n a multiple of one of the primes of the mask?
#define DIV2(n, p, q)    (!((n) % p) | !((n) % q))
#define DIV3(n, p, q, r) (!((n) % p) | !((n) % q) | !((n) % r))
#define MASK_BYTE(DIV, i, ...) (uint8_t)( \
    DIV(30*i+ 1, __VA_ARGS__) << 0 | DIV(30*i+ 7, __VA_ARGS__) << 1 | \
    DIV(30*i+11, __VA_ARGS__) << 2 | DIV(30*i+13, __VA_ARGS__) << 3 | \
    DIV(30*i+17, __VA_ARGS__) << 4 | DIV(30*i+19, __VA_ARGS__) << 5 | \
    DIV(30*i+23, __VA_ARGS__) << 6 | DIV(30*i+29, __VA_ARGS__) << 7),

// Repeat M for 16 and 256 consecutive indexes, by appending hex digits.
#define REPEAT16(M, h) \
    M(h##0) M(h##1) M(h##2) M(h##3) M(h##4) M(h##5) M(h##6) M(h##7) \
    M(h##8) M(h##9) M(h##A) M(h##B) M(h##C) M(h##D) M(h##E) M(h##F)
#define REPEAT256(M, h) \
    REPEAT16(M, h##0) REPEAT16(M, h##1) REPEAT16(M, h##2) REPEAT16(M, h##3) \
    REPEAT16(M, h##4) REPEAT16(M, h##5) REPEAT16(M, h##6) REPEAT16(M, h##7) \
    REPEAT16(M, h##8) REPEAT16(M, h##9) REPEAT16(M, h##A) REPEAT16(M, h##B) \
    REPEAT16(M, h##C) REPEAT16(M, h##D) REPEAT16(M, h##E) REPEAT16(M, h##F)
#define REPEAT2816(M) \
    REPEAT256(M, 0x0) REPEAT256(M, 0x1) REPEAT256(M, 0x2) REPEAT256(M, 0x3) \
    REPEAT256(M, 0x4) REPEAT256(M, 0x5) REPEAT256(M, 0x6) REPEAT256(M, 0x7) \
    REPEAT256(M, 0x8) REPEAT256(M, 0x9) REPEAT256(M, 0xA)
#define REPEAT3072(M) REPEAT2816(M) REPEAT256(M, 0xB)
#define REPEAT3328(M) REPEAT3072(M) REPEAT256(M, 0xC)
#define REPEAT3584(M) REPEAT3328(M) REPEAT256(M, 0xD)
#define REPEAT3840(M) REPEAT3584(M) REPEAT256(M, 0xE)
#define REPEAT4096(M) REPEAT3840(M) REPEAT256(M, 0xF)

#define MASK_A(i) MASK_BYTE(DIV3, i,  7, 17, 23)
#define MASK_B(i) MASK_BYTE(DIV3, i, 11, 13, 19)
#define MASK_C(i) MASK_BYTE(DIV2, i, 29, 97)
#define MASK_D(i) MASK_BYTE(DIV2, i, 31, 89)
#define MASK_E(i) MASK_BYTE(DIV2, i, 37, 83)
#define MASK_F(i) MASK_BYTE(DIV2, i, 41, 79)
#define MASK_G(i) MASK_BYTE(DIV2, i, 43, 73)
#define MASK_H(i) MASK_BYTE(DIV2, i, 47, 71)
#define MASK_I(i) MASK_BYTE(DIV2, i, 53, 67)
#define MASK_J(i) MASK_BYTE(DIV2, i, 59, 61)

static const struct {
    alignas(64) uint8_t a[3072], b[3072], c[3072], d[3072], e[3328],
                        f[3584], g[3584], h[3840], i[3840], j[4096];
} PRESIEVE = {
    { REPEAT3072(MASK_A) }, { REPEAT3072(MASK_B) }, { REPEAT3072(MASK_C) },
    { REPEAT3072(MASK_D) }, { REPEAT3328(MASK_E) }, { REPEAT3584(MASK_F) },
    { REPEAT3584(MASK_G) }, { REPEAT3840(MASK_H) }, { REPEAT3840(MASK_I) },
    { REPEAT4096(MASK_J) },
};

#define PRESIEVE_MASKS 10
static const struct { const uint8_t* mask; size_t period; } PRESIEVE_MASK[PRESIEVE_MASKS] = {
    { PRESIEVE.a,  7*17*23 }, { PRESIEVE.b, 11*13*19 }, { PRESIEVE.c, 29*97 }, { PRESIEVE.d, 31*89 },
    { PRESIEVE.e, 37*83 },    { PRESIEVE.f, 41*79 },    { PRESIEVE.g, 43*73 }, { PRESIEVE.h, 47*71 },
    { PRESIEVE.i, 53*67 },    { PRESIEVE.j, 59*61 },
};
#define CHECK_MASK(m, period) \
    _Static_assert(sizeof PRESIEVE.m >= (period) + PRESIEVE_BLOCK, "mask " #m " is too short")
CHECK_MASK(a,  7*17*23); CHECK_MASK(b, 11*13*19); CHECK_MASK(c, 29*97); CHECK_MASK(d, 31*89);
CHECK_MASK(e, 37*83);    CHECK_MASK(f, 41*79);    CHECK_MASK(g, 43*73); CHECK_MASK(h, 47*71);
CHECK_MASK(i, 53*67);    CHECK_MASK(j, 59*61);

// The presieve marks the multiples of all primes from 7 to PRESIEVE_MAX.
#ifndef __aarch64__
#define PRESIEVE_MAX 97
#else
// ---------------------------------------------------------------------------
// Run-time patterns for the primes from 101 to PRESIEVE_MAX (aarch64 only)
//
// Single writes cost the Arm Cortex-X925 more than they cost recent x86 cores,
// so there it pays to go on with patterns beyond the known primes. These primes
// are not known in advance: every pass finds them with the masks above, and
// builds their patterns again in its own memory.
//
// The multiples of p repeat every p bytes. Like the masks, a pattern continues
// for one block past its period. 227 gives 24 patterns, which is two full groups
// of PATTERN_GROUP. With this many patterns, longer blocks than those of the
// masks are faster. Both values were chosen by measurement on a Cortex-X925.
// ---------------------------------------------------------------------------
#define PRESIEVE_MAX  227
#define PATTERN_BLOCK 1024
#define PATTERN_GROUP 12
// Room for the patterns, in whole groups. Of 30 numbers, 8 can be primes.
#define MAX_PATTERNS  ((((PRESIEVE_MAX / 30 - 2) * 8) / PATTERN_GROUP + 1) * PATTERN_GROUP)

// The masks cover the primes below 101, so they find primes below 101 * 101.
_Static_assert(PRESIEVE_MAX > 97 && PRESIEVE_MAX < 101 * 101, "bad PRESIEVE_MAX");

typedef struct {
    int            count;
    uint32_t       prime[MAX_PATTERNS];
    const uint8_t* pos[MAX_PATTERNS];   // where the next block reads
    uint8_t        data[MAX_PATTERNS][PRESIEVE_MAX + PATTERN_BLOCK];
} RuntimePatterns;

// Find the primes from 101 to PRESIEVE_MAX that are at most root, and build a
// pattern for each of them.
static void patterns_init(RuntimePatterns* rp, size_t root)
{
    rp->count = 0;
    for (size_t i = 101 / 30; i <= PRESIEVE_MAX / 30; i++) {
        uint8_t marked = 0;
        for (int k = 0; k < PRESIEVE_MASKS; k++)
            marked |= PRESIEVE_MASK[k].mask[i];   // also marks 97 itself
        for (uint8_t c = (uint8_t)~marked; c; c &= (uint8_t)(c - 1)) {
            const size_t p = 30 * i + WHEEL30_RESIDUE[__builtin_ctz(c)];
            if (p > PRESIEVE_MAX || p > root) return;

            uint8_t* const data = rp->data[rp->count];
            memset(data, 0, p);
            for (int j = 0; j < 8; j++) {
                const size_t multiple = p * WHEEL30_RESIDUE[j];
                data[multiple / 30] |= WHEEL30_FLAG(multiple);
            }
            // Repeat the period until a whole extra block is covered.
            for (size_t have = p; have < p + PATTERN_BLOCK; ) {
                const size_t left = p + PATTERN_BLOCK - have;
                const size_t n    = have < left ? have : left;
                memcpy(data + have, data, n);
                have += n;
            }
            rp->prime[rp->count] = (uint32_t)p;
            rp->pos[rp->count++] = data;
        }
    }
}

// Add all patterns to one block of length bytes, and move each of them on.
static inline void ATTR_ALWAYS_INLINE patterns_block(uint8_t* PRIMEC_RESTRICT dst,
                                                     RuntimePatterns* rp, size_t length)
{
    int i = 0;
    for (; i + PATTERN_GROUP <= rp->count; i += PATTERN_GROUP) {
        const uint8_t* const* const m = rp->pos + i;
        const uint8_t *a = m[0], *b = m[1], *c = m[2], *d = m[3], *e = m[4],  *f = m[5],
                      *g = m[6], *h = m[7], *u = m[8], *v = m[9], *w = m[10], *x = m[11];
        VECTORIZE_HINT
        for (size_t k = 0; k < length; k++)
            dst[k] |= a[k] | b[k] | c[k] | d[k] | e[k] | f[k] |
                      g[k] | h[k] | u[k] | v[k] | w[k] | x[k];
    }
    // Only limits below PRESIEVE_MAX squared leave an incomplete group.
    for (; i < rp->count; i++) {
        const uint8_t* const m = rp->pos[i];
        VECTORIZE_HINT
        for (size_t k = 0; k < length; k++)
            dst[k] |= m[k];
    }
    for (i = 0; i < rp->count; i++) {
        const size_t at = (size_t)(rp->pos[i] - rp->data[i]) + PATTERN_BLOCK % rp->prime[i];
        rp->pos[i] = rp->data[i] + (at >= rp->prime[i] ? at - rp->prime[i] : at);
    }
}
#endif

// ---------------------------------------------------------------------------
// BitArray
// ---------------------------------------------------------------------------
typedef enum {
    ALLOC_NEW_ARRAY,
    ALLOC_POSIX_ALIGNED,
    ALLOC_WIN_ALIGNED
} AllocationKind;

typedef struct {
    uint8_t*       array;
    size_t         logicalSize;
    size_t         byteSize;
    AllocationKind allocationKind;
} BitArray;

// Wheel-30: 1 byte per 30 numbers.
static inline size_t ba_storage_size(size_t n) {
    return n / 30 + 1;
}

// Room after the flags. The last turn of mark_class for a factor p can write up
// to p bytes past them, and p is at most sqrt(n). Nothing reads these bytes.
static inline size_t ba_room(size_t n) {
    return (size_t)sqrt((double)n) + 1;
}

static void bitarray_init(BitArray* ba, size_t size)
{
    ba->logicalSize = size;
    ba->byteSize    = ba_storage_size(size);
    const size_t allocSize = ba->byteSize + ba_room(size);

#if defined(_WIN32)
    void* ptr = _aligned_malloc(allocSize, 64);
    if (ptr) {
        ba->array           = (uint8_t*)ptr;
        ba->allocationKind  = ALLOC_WIN_ALIGNED;
    } else {
        ba->array           = (uint8_t*)malloc(allocSize);
        ba->allocationKind  = ALLOC_NEW_ARRAY;
    }
#else
    void* ptr = NULL;
    if (posix_memalign(&ptr, 64, allocSize) == 0 && ptr) {
        ba->array           = (uint8_t*)ptr;
        ba->allocationKind  = ALLOC_POSIX_ALIGNED;
    } else {
        ba->array           = (uint8_t*)malloc(allocSize);
        ba->allocationKind  = ALLOC_NEW_ARRAY;
    }
#endif
    // No memset here: bitarray_presieve writes every byte that has flags.
}

// Write one block: the union of the ten masks, each from its current position.
static inline void ATTR_ALWAYS_INLINE presieve_block(uint8_t* PRIMEC_RESTRICT dst,
                                                     const uint8_t* const m[PRESIEVE_MASKS])
{
    const uint8_t *a = m[0], *b = m[1], *c = m[2], *d = m[3], *e = m[4],
                  *f = m[5], *g = m[6], *h = m[7], *i = m[8], *j = m[9];
    VECTORIZE_HINT
    for (size_t k = 0; k < PRESIEVE_BLOCK; k++)
        dst[k] = a[k] | b[k] | c[k] | d[k] | e[k] | f[k] | g[k] | h[k] | i[k] | j[k];
}

// Initialize the array with the multiples of 7 to PRESIEVE_MAX marked. Every
// pass does this again, for its own newly allocated array.
static void bitarray_presieve(BitArray* ba)
{
    uint8_t* const dst   = ba->array;
    const size_t   total = ba->byteSize;
    const uint8_t* m[PRESIEVE_MASKS];
    for (int k = 0; k < PRESIEVE_MASKS; k++)
        m[k] = PRESIEVE_MASK[k].mask;

    size_t pos = 0;
    for (; total - pos >= PRESIEVE_BLOCK; pos += PRESIEVE_BLOCK) {
        presieve_block(dst + pos, m);
        for (int k = 0; k < PRESIEVE_MASKS; k++) {
            m[k] += PRESIEVE_BLOCK;
            if (m[k] >= PRESIEVE_MASK[k].mask + PRESIEVE_MASK[k].period)
                m[k] -= PRESIEVE_MASK[k].period;
        }
    }
    if (pos < total) {
        uint8_t tail[PRESIEVE_BLOCK];
        presieve_block(tail, m);
        memcpy(dst + pos, tail, total - pos);
    }
#ifdef __aarch64__
    RuntimePatterns rp;
    patterns_init(&rp, (size_t)sqrt((double)ba->logicalSize));
    for (pos = 0; pos < total; pos += PATTERN_BLOCK)
        patterns_block(dst + pos, &rp, total - pos < PATTERN_BLOCK ? total - pos : PATTERN_BLOCK);
#endif

    // The masks also mark the primes 7 to 97 themselves: clear those flags.
    // n=1 (bit 0 of byte 0) is not a prime.
#define F(n) WHEEL30_FLAG(n)
    static const uint8_t own_flags[97 / 30 + 1] = {
        F(7)  | F(11) | F(13) | F(17) | F(19) | F(23) | F(29),
        F(31) | F(37) | F(41) | F(43) | F(47) | F(53) | F(59),
        F(61) | F(67) | F(71) | F(73) | F(79) | F(83) | F(89),
        F(97),
    };
    for (size_t k = 0; k < sizeof own_flags && k < total; k++)
        dst[k] &= (uint8_t)~own_flags[k];
    dst[0] |= F(1);
#undef F
#ifdef __aarch64__
    for (int k = 0; k < rp.count; k++)   // the same for the primes found above
        dst[rp.prime[k] / 30] &= (uint8_t)~WHEEL30_FLAG(rp.prime[k]);
#endif
}

static void bitarray_destroy(BitArray* ba)
{
    switch (ba->allocationKind) {
        case ALLOC_POSIX_ALIGNED: free(ba->array);           break;
#if defined(_WIN32)
        case ALLOC_WIN_ALIGNED:   _aligned_free(ba->array);  break;
#endif
        default:                  free(ba->array);           break;
    }
    ba->array = NULL;
}

// Returns true if n is prime.
// Handles 2, 3, 5 specially (not stored in array); multiples of 2/3/5 return false.
static inline bool ATTR_ALWAYS_INLINE bitarray_get(const BitArray* ba, size_t n)
{
    if (n == 2 || n == 3 || n == 5) return true;
    if (n < 7) return false;
    uint8_t bidx = WHEEL30_INDEX[n % 30];
    if (bidx == 0xFF) return false;          // divisible by 2, 3, or 5
    size_t byte_i = n / 30;
    if (byte_i >= ba->byteSize) return false;
    return !(ba->array[byte_i] & (uint8_t)(1u << bidx));
}

// ---------------------------------------------------------------------------
// mark_multiples_wheel30
//
// Marks the multiples p*m of p = 30*g + s, for every m from p's own group of 30
// on that is coprime to 2, 3, 5 and 7. With m = 30*t + r:
//
//   byte: floor(p*m / 30) = t*p + r*g + floor(r*s / 30)
//   flag: the one for r*s mod 30
//
// A "turn" is the group of multiples that share t. The next turn is p bytes
// further on. Four things keep a turn cheap:
//
//  - s is a compile-time constant, so each flag and the floor() are as well.
//  - r ascends, so the writes do too. Neighbouring ones are often in the same
//    cache line, and recent cores can complete two of those per cycle.
//  - Multiples of 7 are marked by the presieve. Which r they have repeats every
//    7 turns, so those writes are left out of a cycle of 7 unrolled turns.
//  - Only the start of a turn is compared with the end of the flags. The last
//    turn may run past it, into the room that bitarray_init allocates for that.
// ---------------------------------------------------------------------------
#define MARK(t, r) \
    if ((30 * (t) + (r)) % 7 != 0) \
        pos[g##r + (r) * s / 30] |= WHEEL30_FLAG((r) * s);
#define TURN(t) \
    case t: \
        if (UNLIKELY(pos >= end)) break; \
        MARK(t, 1) MARK(t, 7) MARK(t, 11) MARK(t, 13) \
        MARK(t, 17) MARK(t, 19) MARK(t, 23) MARK(t, 29) \
        pos += p;
#define NEXT __attribute__((fallthrough));

static inline void ATTR_ALWAYS_INLINE mark_class(uint8_t* PRIMEC_RESTRICT arr, size_t bytes,
                                                 size_t g, const unsigned s)
{
    const size_t p  = 30 * g + s;
    const size_t g1 = g, g7 = 7*g, g11 = 11*g, g13 = 13*g, g17 = 17*g, g19 = 19*g, g23 = 23*g, g29 = 29*g;
    uint8_t*             pos = arr + g * p;  // the turn that contains p*p
    const uint8_t* const end = arr + bytes;

    switch (g % 7) {
        for (;;) {
            TURN(0) NEXT TURN(1) NEXT TURN(2) NEXT TURN(3) NEXT TURN(4) NEXT TURN(5) NEXT TURN(6)
        }
    }
}

static inline void mark_multiples_wheel30(uint8_t* PRIMEC_RESTRICT arr, size_t bytes,
                                          size_t g, int residue_index)
{
    switch (residue_index) {
        case 0:  mark_class(arr, bytes, g,  1); break;
        case 1:  mark_class(arr, bytes, g,  7); break;
        case 2:  mark_class(arr, bytes, g, 11); break;
        case 3:  mark_class(arr, bytes, g, 13); break;
        case 4:  mark_class(arr, bytes, g, 17); break;
        case 5:  mark_class(arr, bytes, g, 19); break;
        case 6:  mark_class(arr, bytes, g, 23); break;
        default: mark_class(arr, bytes, g, 29); break;
    }
}

// ---------------------------------------------------------------------------
// prime_sieve
// ---------------------------------------------------------------------------
typedef struct {
    BitArray bits;
} prime_sieve;

static void prime_sieve_init(prime_sieve* ps, uint64_t n) {
    bitarray_init(&ps->bits, (size_t)n);
    bitarray_presieve(&ps->bits);
}
static void prime_sieve_destroy(prime_sieve* ps) {
    bitarray_destroy(&ps->bits);
}

static void prime_sieve_run(prime_sieve* ps)
{
    const uint64_t limit   = ps->bits.logicalSize;
    const uint64_t q       = (uint64_t)sqrt((double)limit);
    uint8_t* PRIMEC_RESTRICT arr = ps->bits.array;
    const size_t bytes     = ps->bits.byteSize;
    const size_t qByte     = (size_t)(q / 30);

    // The presieve covers the primes up to PRESIEVE_MAX. Find all others in the sieve.
    for (size_t byte_i = PRESIEVE_MAX / 30; byte_i <= qByte; byte_i++) {
        uint8_t primes = (uint8_t)(~arr[byte_i]);   // 1-bits = prime candidates
        if (byte_i == PRESIEVE_MAX / 30)         // keep the flags above PRESIEVE_MAX
            primes &= (uint8_t)~(2 * WHEEL30_FLAG(PRESIEVE_MAX) - 1);
        while (primes) {
            int bit_j  = __builtin_ctz((unsigned)primes);
            primes    &= (uint8_t)(primes - 1);      // clear lowest set bit

            uint64_t p = (uint64_t)30 * byte_i + WHEEL30_RESIDUE[bit_j];
            if (p > q) return;

            mark_multiples_wheel30(arr, bytes, byte_i, bit_j);
        }
    }
}

static size_t prime_sieve_count(const prime_sieve* ps)
{
    const uint8_t* arr       = ps->bits.array;
    const uint64_t limit     = ps->bits.logicalSize;
    size_t         count     = (limit >= 2) + (limit >= 3) + (limit >= 5); // not stored in array
    const size_t   last_byte = (size_t)(limit / 30);
    const uint32_t lim_mod   = (uint32_t)(limit % 30);
    const size_t   byte_limit = (last_byte < ps->bits.byteSize) ? last_byte : ps->bits.byteSize;

    size_t i = 0;
#if defined(PRIMEC_VECTOR_AVX2)
    const __m256i lo_mask  = _mm256_set1_epi8(0x0F);
    const __m256i lut      = _mm256_set_epi8(
        4,3,3,2, 3,2,2,1, 3,2,2,1, 2,1,1,0,
        4,3,3,2, 3,2,2,1, 3,2,2,1, 2,1,1,0);
    const __m256i zero     = _mm256_setzero_si256();
    const __m256i all_ones = _mm256_set1_epi8((char)-1);
    __m256i acc0 = zero, acc1 = zero;
    for (; i + 64 <= byte_limit; i += 64) {
        __m256i v0 = _mm256_xor_si256(_mm256_loadu_si256((const __m256i*)(arr + i     )), all_ones);
        __m256i v1 = _mm256_xor_si256(_mm256_loadu_si256((const __m256i*)(arr + i + 32)), all_ones);
        __m256i cnt0 = _mm256_add_epi8(_mm256_shuffle_epi8(lut, _mm256_and_si256(v0, lo_mask)),
                                       _mm256_shuffle_epi8(lut, _mm256_and_si256(_mm256_srli_epi16(v0, 4), lo_mask)));
        __m256i cnt1 = _mm256_add_epi8(_mm256_shuffle_epi8(lut, _mm256_and_si256(v1, lo_mask)),
                                       _mm256_shuffle_epi8(lut, _mm256_and_si256(_mm256_srli_epi16(v1, 4), lo_mask)));
        acc0 = _mm256_add_epi64(acc0, _mm256_sad_epu8(cnt0, zero));
        acc1 = _mm256_add_epi64(acc1, _mm256_sad_epu8(cnt1, zero));
    }
    for (; i + 32 <= byte_limit; i += 32) {
        __m256i v   = _mm256_xor_si256(_mm256_loadu_si256((const __m256i*)(arr + i)), all_ones);
        __m256i cnt = _mm256_add_epi8(_mm256_shuffle_epi8(lut, _mm256_and_si256(v, lo_mask)),
                                      _mm256_shuffle_epi8(lut, _mm256_and_si256(_mm256_srli_epi16(v, 4), lo_mask)));
        acc0 = _mm256_add_epi64(acc0, _mm256_sad_epu8(cnt, zero));
    }
    __m256i acc  = _mm256_add_epi64(acc0, acc1);
    __m128i lo128 = _mm256_castsi256_si128(acc);
    __m128i hi128 = _mm256_extracti128_si256(acc, 1);
    __m128i s128  = _mm_add_epi64(lo128, hi128);
    count += (size_t)_mm_cvtsi128_si64(s128) + (size_t)_mm_extract_epi64(s128, 1);
#endif
    for (; i < byte_limit; i++)
        count += (size_t)__builtin_popcount((uint32_t)(~arr[i] & 0xFFu));

    if (last_byte < ps->bits.byteSize) {
        uint8_t b = (uint8_t)(~arr[last_byte]);
        for (int j = 0; j < 8; j++)
            if (WHEEL30_RESIDUE[j] <= lim_mod && (b & (uint8_t)(1u << j)))
                count++;
    }

    return count;
}

static const struct { uint64_t limit; int count; } results_table[] = {
    {            10ULL,         4 },
    {           100ULL,        25 },
    {          1000ULL,       168 },
    {         10000ULL,      1229 },
    {        100000ULL,      9592 },
    {       1000000ULL,     78498 },
    {      10000000ULL,    664579 },
    {     100000000ULL,   5761455 },
    {    1000000000ULL,  50847534 },
    {   10000000000ULL, 455052511 },
};

static bool prime_sieve_validate(const prime_sieve* ps)
{
    size_t n = sizeof(results_table) / sizeof(results_table[0]);
    for (size_t i = 0; i < n; i++)
        if (results_table[i].limit == ps->bits.logicalSize)
            return results_table[i].count == (int)prime_sieve_count(ps);
    return false;
}

static void prime_sieve_print(const prime_sieve* ps,
                               bool   showResults,
                               double duration,
                               size_t passes,
                               size_t threads)
{
    if (showResults) fprintf(stderr, "2, ");

    size_t count = (ps->bits.logicalSize >= 2) ? 1 : 0;
    for (uint64_t n = 3; n <= ps->bits.logicalSize; n += 2)
        if (bitarray_get(&ps->bits, (size_t)n)) {
            if (showResults) fprintf(stderr, "%llu, ", (unsigned long long)n);
            count++;
        }
    if (showResults) fprintf(stderr, "\n");

    fprintf(stderr,
        "Passes: %zu, Threads: %zu, Time: %g, Average: %g, "
        "Limit: %zu, Counts: %zu/%zu, Valid: %s\n",
        passes, threads, duration, duration / passes,
        ps->bits.logicalSize, count, prime_sieve_count(ps),
        prime_sieve_validate(ps) ? "Pass" : "FAIL!");
    fprintf(stderr, "\n");
}

// ---------------------------------------------------------------------------
// custom_atoll - like atoll but accepts K/M/G/T magnitude suffixes
// Credit: adapted from PrimeCPP/solution_5
// ---------------------------------------------------------------------------
static long long custom_atoll(const char* value_str)
{
    char input[256];
    strncpy(input, value_str, sizeof(input) - 1);
    input[sizeof(input) - 1] = '\0';

    for (size_t i = 0; input[i]; i++)
        input[i] = (char)toupper((unsigned char)input[i]);

    size_t len = strlen(input);
    if (len == 0) return 0LL;

    char      last       = input[len - 1];
    long long multiplier = 1LL;
    if      (last == 'K') multiplier = 1000LL;
    else if (last == 'M') multiplier = 1000000LL;
    else if (last == 'G') multiplier = 1000000000LL;
    else if (last == 'T') multiplier = 1000000000000LL;

    if (multiplier != 1LL) {
        input[len - 1] = '\0';
        return (long long)(strtod(input, NULL) * multiplier);
    }
    return strtoll(input, NULL, 10);
}

// ---------------------------------------------------------------------------
// Threading
// ---------------------------------------------------------------------------
typedef struct {
    unsigned int   threadIndex;
    uint64_t*      passes;
    atomic_int*    keepRunning;
    uint64_t       upperLimit;
} ThreadArgs;

static void* thread_func(void* arg)
{
    ThreadArgs* a      = (ThreadArgs*)arg;
    uint64_t    passes = 0;
    while (atomic_load_explicit(a->keepRunning, memory_order_relaxed)) {
        prime_sieve sieve;
        prime_sieve_init(&sieve, a->upperLimit);
        prime_sieve_run(&sieve);
        prime_sieve_destroy(&sieve);
        passes++;
    }
    *a->passes = passes;
    return NULL;
}

// ---------------------------------------------------------------------------
// Timing helper
// ---------------------------------------------------------------------------
static double timespec_elapsed(const struct timespec* start, const struct timespec* end)
{
    return (double)(end->tv_sec - start->tv_sec)
         + (double)(end->tv_nsec - start->tv_nsec) * 1e-9;
}

// ---------------------------------------------------------------------------
// main
// Command-line interface adapted from PrimeCPP/solution_5.
// ---------------------------------------------------------------------------
int main(int argc, char** argv)
{
    uint64_t ullLimitRequested = 0;
    int      cThreadsRequested = 0;
    int      cSecondsRequested = 0;
    bool     bPrintPrimes      = false;
    bool     bOneshot          = false;
    bool     bQuiet            = false;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
            printf("Syntax: %s [-t,--threads N] [-s,--seconds N] [-l,--limit N] "
                   "[-1,--oneshot] [-p,--print] [-q,--quiet] [-h]\n", argv[0]);
            return 0;
        } else if (strcmp(argv[i], "-t") == 0 || strcmp(argv[i], "--threads") == 0) {
            if (++i < argc) cThreadsRequested = atoi(argv[i]);
            if (cThreadsRequested < 1) cThreadsRequested = 1;
        } else if (strcmp(argv[i], "-s") == 0 || strcmp(argv[i], "--seconds") == 0) {
            if (++i < argc) cSecondsRequested = atoi(argv[i]);
            if (cSecondsRequested < 1) cSecondsRequested = 1;
        } else if (strcmp(argv[i], "-l") == 0 || strcmp(argv[i], "--limit") == 0) {
            if (++i < argc) {
                long long v = custom_atoll(argv[i]);
                ullLimitRequested = (v >= 1) ? (uint64_t)v : 0;
            }
        } else if (strcmp(argv[i], "-1") == 0 || strcmp(argv[i], "--oneshot") == 0) {
            bOneshot          = true;
            cThreadsRequested = 1;
        } else if (strcmp(argv[i], "-p") == 0 || strcmp(argv[i], "--print") == 0) {
            bPrintPrimes = true;
        } else if (strcmp(argv[i], "-q") == 0 || strcmp(argv[i], "--quiet") == 0) {
            bQuiet = true;
        } else {
            fprintf(stderr, "Unknown argument: %s\n", argv[i]);
            return 0;
        }
    }

    if (!bQuiet) {
        fprintf(stderr, "Primes Benchmark (c) 2025 Dave's Garage - https://github.com/davepl/primes\n");
        fprintf(stderr, "--------------------------------------------------------------------------\n");
    }

    if (bOneshot)
        fprintf(stderr, "Oneshot is on. A single pass will be used to simulate a 5 second run.\n");

    if (bOneshot && (cSecondsRequested > 0 || cThreadsRequested > 1)) {
        fprintf(stderr, "Oneshot option cannot be mixed with second count or thread count.\n");
        return 0;
    }

    int      cPasses      = 0;
    int      cSeconds     = cSecondsRequested ? cSecondsRequested : 5;
    int      cThreads     = cThreadsRequested ? cThreadsRequested : (int)sysconf(_SC_NPROCESSORS_ONLN);
    uint64_t llUpperLimit = ullLimitRequested  ? ullLimitRequested  : DEFAULT_UPPER_LIMIT;

    if (!bQuiet) {
        fprintf(stderr, "Computing primes to %llu on %d thread%s for %d second%s.\n",
                (unsigned long long)llUpperLimit,
                cThreads, cThreads == 1 ? "" : "s",
                cSeconds, cSeconds == 1 ? "" : "s");
    }

    double         duration = 0.0;
    struct timespec tStart, tEnd;

    if (bOneshot) {
        clock_gettime(CLOCK_MONOTONIC, &tStart);
        prime_sieve sieve;
        prime_sieve_init(&sieve, llUpperLimit);
        prime_sieve_run(&sieve);
        prime_sieve_destroy(&sieve);
        clock_gettime(CLOCK_MONOTONIC, &tEnd);
        duration = timespec_elapsed(&tStart, &tEnd);
    } else {
        pthread_t*  threads  = (pthread_t*)  malloc((size_t)cThreads * sizeof(pthread_t));
        uint64_t*   l_passes = (uint64_t*)   calloc((size_t)cThreads,  sizeof(uint64_t));
        ThreadArgs* args     = (ThreadArgs*) malloc((size_t)cThreads * sizeof(ThreadArgs));

        atomic_int keepRunning;
        atomic_init(&keepRunning, 1);

        clock_gettime(CLOCK_MONOTONIC, &tStart);

        for (int i = 0; i < cThreads; i++) {
            args[i].threadIndex = (unsigned int)i;
            args[i].passes      = &l_passes[i];
            args[i].keepRunning = &keepRunning;
            args[i].upperLimit  = llUpperLimit;
            pthread_create(&threads[i], NULL, thread_func, &args[i]);
        }

        struct timespec tNow;
        clock_gettime(CLOCK_MONOTONIC, &tNow);
        long long elapsed_ns = (long long)(tNow.tv_sec  - tStart.tv_sec)  * 1000000000LL
                             + (long long)(tNow.tv_nsec - tStart.tv_nsec);
        long long remain_ns  = (long long)cSeconds * 1000000000LL - elapsed_ns;
        if (remain_ns > 0) {
            struct timespec rem = { remain_ns / 1000000000LL, remain_ns % 1000000000LL };
            nanosleep(&rem, NULL);
        }

        atomic_store(&keepRunning, 0);
        for (int i = 0; i < cThreads; i++) {
            pthread_join(threads[i], NULL);
            cPasses += (int)l_passes[i];
        }

        clock_gettime(CLOCK_MONOTONIC, &tEnd);
        duration = timespec_elapsed(&tStart, &tEnd);

        free(threads);
        free(l_passes);
        free(args);
    }

    if (bOneshot) {
        cPasses  = (int)(1.0 / duration * 5);
        duration = 5.0;
    }

    prime_sieve checkSieve;
    prime_sieve_init(&checkSieve, llUpperLimit);
    prime_sieve_run(&checkSieve);
    bool valid = prime_sieve_validate(&checkSieve);

    if (!bQuiet)
        prime_sieve_print(&checkSieve, bPrintPrimes, duration, (size_t)cPasses, (size_t)cThreads);
    else
        fprintf(stderr, "%d, %g\n", cPasses, duration / cPasses);

    prime_sieve_destroy(&checkSieve);

    // Result line is only written when the count is valid
    if (valid)
        printf("msubra_8of30_extend;%zu;%g;%zu;algorithm=wheel,faithful=yes,bits=1\n",
               (size_t)cPasses, duration, (size_t)cThreads);

    return valid ? 0 : 1;
}
