// Sieve of Eratosthenes on a wheel of 30, one bit per candidate.
//
// Only numbers coprime to 2, 3 and 5 are stored. There are 8 of them in every
// 30 numbers, so one byte covers 30 numbers: bit j of byte i stands for
// 30*i + RESIDUE[j]. A set bit means "composite". The primes up to 1,000,000
// take 33,334 bytes, which fits in the L1 data cache of many current CPUs.
//
// Multiples of a prime p are marked in one of two ways:
//
//   1. Patterns (p <= PATTERN_MAX). In this layout the multiples of p repeat
//      every p bytes, so a short pattern can be ORed over the bitmap. The
//      bitmap is handled one CHUNK at a time, and every pattern is applied to a
//      chunk before moving on, so the bitmap is walked once, not once per prime.
//      - For the primes known in advance, 7 to 97, macros below compose the
//        patterns from the primes, and the compiler evaluates them.
//      - For the primes from 101 to PATTERN_MAX, which are found in the sieve,
//        every pass builds the patterns again. Whether this pays depends on the
//        CPU; see the tuning values.
//   2. Scatter (larger p). Too few bits are hit for patterns to pay off, so
//      they are set one by one, for all 8 residues in a single loop. Multiples
//      of 7 are left out, as the patterns have marked them.
//
// Known in advance are the primes below 100 and nothing else. All other factors
// are found in the sieve while it runs. Apart from the constant patterns of the
// known primes, passes share nothing.
//
// Ideas taken from others in this repository:
// - Patterns for factors found at run time: msubra and bilbs84, PrimeC/solution_2.
// - Leaving out multiples of 7 in the scatter stage: CokieMiner,
//   PrimeRust/solution_8.
// - Compile-time patterns for all primes below 100, combined in one sweep:
//   ShortyCM in pull request #1129 and ssnozenoszka-code in #1135. The latter
//   also enters a 7-turn loop at the square of the prime, as we do.

#include <math.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#if defined(__AVX512F__) && defined(__AVX512BW__)
#include <immintrin.h>
#define USE_AVX512 1
#endif

// Tuning values, chosen by measurement on an Intel Core Ultra 7 155H and on the
// Arm Cortex-X925 of an NVIDIA DGX Spark. They change the speed, never the
// result. Scattered writes cost the Arm core more, so there it pays to go on
// with patterns beyond the known primes. 227 gives 24 more of them, which is two
// of the largest groups that or_patterns takes. On the Intel CPU patterns for the
// primes from 101 to 157 cost about 3%, so there none are built.
#ifdef __aarch64__
#define PATTERN_MAX 227   // largest prime that is marked with a pattern
#else
#define PATTERN_MAX 97
#endif
#define CHUNK       1024  // bytes of bitmap handled at a time

// Pattern primes above 97 are read from bytes sieved by 7..97 only. Those bytes
// are correct for numbers below 101 * 101.
_Static_assert(PATTERN_MAX >= 97 && PATTERN_MAX < 101 * 101, "bad PATTERN_MAX");

// Upper bounds used to size the scratch memory. There are never more than
// n/4 + 8 primes up to n (for the values allowed above).
#define MAX_PRIMES    (PATTERN_MAX / 4 + 8)
#define SCRATCH_BYTES (MAX_PRIMES * (PATTERN_MAX + CHUNK))

#define ALWAYS_INLINE static inline __attribute__((always_inline))

static const uint8_t RESIDUE[8] = {1, 7, 11, 13, 17, 19, 23, 29};

// Bit mask for a residue. A macro, so that it folds to a constant when the
// residue is known at compile time.
#define BIT(r) ((r) == 1 ? 1 : (r) == 7 ? 2 : (r) == 11 ? 4 : (r) == 13 ? 8 : \
                (r) == 17 ? 16 : (r) == 19 ? 32 : (r) == 23 ? 64 : 128)

typedef struct {
    size_t   limit;
    size_t   bytes;
    uint8_t *composite;
} Sieve;

// A repeating pattern and our current place in it. The stored data is CHUNK
// bytes longer than the period, so reading one chunk never has to wrap around.
typedef struct {
    const uint8_t *data;
    uint32_t period;
    uint32_t offset;   // place in the pattern for the next chunk
    uint32_t step;     // CHUNK % period: how far one chunk moves that place
} Pattern;

// ---------------------------------------------------------------------------
// Patterns of the known primes, composed at compile time
// ---------------------------------------------------------------------------

// Byte i of the pattern of prime p: bit j is set if p divides 30*i + RESIDUE[j].
#define HIT(p, i, j, r)  ((30 * (i) + (r)) % (p) == 0) << (j)
#define HITS(p, i) (HIT(p, i, 0, 1)  | HIT(p, i, 1, 7)  | HIT(p, i, 2, 11) | \
                    HIT(p, i, 3, 13) | HIT(p, i, 4, 17) | HIT(p, i, 5, 19) | \
                    HIT(p, i, 6, 23) | HIT(p, i, 7, 29))

// The same for two primes together. Such a pattern repeats after p*q bytes, and
// costs one read per vector where two single ones cost two.
#define PAIR(p, q, i) HITS(p, i) | HITS(q, i)

// C has no loops in initializers, so list the bytes with macros: x and y are the
// hexadecimal digits of the place. LINE gives 16 bytes, ROW 256, ROWS_n n * 256.
#define LINE(p, q, x, y) \
    PAIR(p, q, 0x##x##y##0), PAIR(p, q, 0x##x##y##1), \
    PAIR(p, q, 0x##x##y##2), PAIR(p, q, 0x##x##y##3), \
    PAIR(p, q, 0x##x##y##4), PAIR(p, q, 0x##x##y##5), \
    PAIR(p, q, 0x##x##y##6), PAIR(p, q, 0x##x##y##7), \
    PAIR(p, q, 0x##x##y##8), PAIR(p, q, 0x##x##y##9), \
    PAIR(p, q, 0x##x##y##A), PAIR(p, q, 0x##x##y##B), \
    PAIR(p, q, 0x##x##y##C), PAIR(p, q, 0x##x##y##D), \
    PAIR(p, q, 0x##x##y##E), PAIR(p, q, 0x##x##y##F)
#define ROW(p, q, x) \
    LINE(p, q, x, 0), LINE(p, q, x, 1), LINE(p, q, x, 2), LINE(p, q, x, 3), \
    LINE(p, q, x, 4), LINE(p, q, x, 5), LINE(p, q, x, 6), LINE(p, q, x, 7), \
    LINE(p, q, x, 8), LINE(p, q, x, 9), LINE(p, q, x, A), LINE(p, q, x, B), \
    LINE(p, q, x, C), LINE(p, q, x, D), LINE(p, q, x, E), LINE(p, q, x, F)
#define ROWS_1(p, q)  ROW(p, q, 0)
#define ROWS_2(p, q)  ROWS_1(p, q), ROW(p, q, 1)
#define ROWS_3(p, q)  ROWS_2(p, q), ROW(p, q, 2)
#define ROWS_4(p, q)  ROWS_3(p, q), ROW(p, q, 3)
#define ROWS_5(p, q)  ROWS_4(p, q), ROW(p, q, 4)
#define ROWS_6(p, q)  ROWS_5(p, q), ROW(p, q, 5)
#define ROWS_7(p, q)  ROWS_6(p, q), ROW(p, q, 6)
#define ROWS_8(p, q)  ROWS_7(p, q), ROW(p, q, 7)
#define ROWS_9(p, q)  ROWS_8(p, q), ROW(p, q, 8)
#define ROWS_10(p, q)  ROWS_9(p, q), ROW(p, q, 9)
#define ROWS_11(p, q)  ROWS_10(p, q), ROW(p, q, A)
#define ROWS_12(p, q)  ROWS_11(p, q), ROW(p, q, B)
#define ROWS_13(p, q)  ROWS_12(p, q), ROW(p, q, C)
#define ROWS_14(p, q)  ROWS_13(p, q), ROW(p, q, D)

// All primes from 7 to 97, smallest with largest, as that keeps the patterns
// short. The third value is the length in units of 256 bytes: one period plus one
// chunk, rounded up. In one struct they lie close together, which matters: spread
// out over pages they push each other out of the L1 cache.
#define KNOWN_PAIRS(T) \
    T(7, 97, 7) T(11, 89, 8) T(13, 83, 9) T(17, 79, 10) \
    T(19, 73, 10) T(23, 71, 11) T(29, 67, 12) T(31, 61, 12) \
    T(37, 59, 13) T(41, 53, 13) T(43, 47, 12)

#define DECLARE(p, q, n) uint8_t by_##p[256 * (n)];
#define COMPOSE(p, q, n) .by_##p = {ROWS_##n(p, q)},
#define DESCRIBE(p, q, n) {KNOWN_BITS.by_##p, (p) * (q), 0, CHUNK % ((p) * (q))},
#define CHECK(p, q, n) _Static_assert((p) * (q) + CHUNK <= 256 * (n), "too short");

KNOWN_PAIRS(CHECK)
static const _Alignas(64) struct { KNOWN_PAIRS(DECLARE) } KNOWN_BITS = {
    KNOWN_PAIRS(COMPOSE)
};
static const Pattern KNOWN[] = { KNOWN_PAIRS(DESCRIBE) };
#define KNOWN_COUNT 11
_Static_assert(sizeof KNOWN == KNOWN_COUNT * sizeof *KNOWN, "wrong KNOWN_COUNT");

// The bits of the known primes themselves in byte i of the bitmap.
#define OWN(p, i) ((p) / 30 == (i) ? BIT((p) % 30) : 0)
#define OWN_PAIR(p, q, n) | OWN(p, OWN_BYTE) | OWN(q, OWN_BYTE)
static const uint8_t KNOWN_PRIMES[4] = {
#define OWN_BYTE 0
    0 KNOWN_PAIRS(OWN_PAIR),
#undef OWN_BYTE
#define OWN_BYTE 1
    0 KNOWN_PAIRS(OWN_PAIR),
#undef OWN_BYTE
#define OWN_BYTE 2
    0 KNOWN_PAIRS(OWN_PAIR),
#undef OWN_BYTE
#define OWN_BYTE 3
    0 KNOWN_PAIRS(OWN_PAIR),
#undef OWN_BYTE
};

// ---------------------------------------------------------------------------
// Stage 1: patterns
// ---------------------------------------------------------------------------

// Combine `count` patterns (1, 2, 4, 8, 11 or 12) into `length` bytes at dst.
// With `fresh` set, dst is overwritten instead of combined. count and fresh are
// constants at every call, so inlining removes all the tests on them.
ALWAYS_INLINE void or_patterns(uint8_t *restrict dst, Pattern *pat, int count,
                               size_t length, int fresh)
{
    const uint8_t *src[12];
    for (int i = 0; i < count; i++)
        src[i] = pat[i].data + pat[i].offset;

#ifdef USE_AVX512
    // 64 bytes at a time. Ternary logic with table 0xFE computes a | b | c, so
    // one instruction adds two patterns. The byte mask limits the last, partial
    // vector: nothing beyond `length` is read or written.
#define LOAD(p) _mm512_maskz_loadu_epi8(mask, (p) + x)
#define OR2(i)  v = _mm512_ternarylogic_epi64(v, LOAD(src[i]), LOAD(src[i + 1]), 0xFE)
    for (size_t x = 0; x < length; x += 64) {
        const size_t left = length - x;
        const __mmask64 mask = left >= 64 ? ~0ULL : (1ULL << left) - 1;
        __m512i v = fresh ? _mm512_setzero_si512() : LOAD(dst);
        if (count == 1) v = _mm512_or_si512(v, LOAD(src[0]));
        if (count >= 2) OR2(0);
        if (count >= 4) OR2(2);
        if (count >= 8) { OR2(4); OR2(6); }
        if (count >= 11) OR2(8);
        if (count == 11) v = _mm512_or_si512(v, LOAD(src[10]));
        if (count == 12) OR2(10);
        _mm512_mask_storeu_epi8(dst + x, mask, v);
    }
#undef OR2
#undef LOAD
#else
    // Plain C that the compiler vectorizes (AVX2, NEON, ...).
#pragma GCC ivdep
    for (size_t x = 0; x < length; x++) {
        uint8_t v = fresh ? 0 : dst[x];
        v |= src[0][x];
        if (count >= 2) v |= src[1][x];
        if (count >= 4) v |= src[2][x] | src[3][x];
        if (count >= 8) v |= src[4][x] | src[5][x] | src[6][x] | src[7][x];
        if (count >= 11) v |= src[8][x] | src[9][x] | src[10][x];
        if (count >= 12) v |= src[11][x];
        dst[x] = v;
    }
#endif

    // Move every pattern on by one chunk, modulo its period.
    for (int i = 0; i < count; i++) {
        const uint32_t next = pat[i].offset + pat[i].step;
        pat[i].offset = next >= pat[i].period ? next - pat[i].period : next;
    }
}

// Write the combination of all n patterns to `bytes` bytes at dst. The first
// KNOWN_COUNT of them are always there.
static void apply_patterns(uint8_t *dst, size_t bytes, Pattern *pat, int n)
{
    for (size_t pos = 0; pos < bytes; pos += CHUNK) {
        const size_t length = bytes - pos < CHUNK ? bytes - pos : CHUNK;
        uint8_t *d = dst + pos;

        // The first group overwrites, so the memory needs no clearing first.
        or_patterns(d, pat, KNOWN_COUNT, length, 1);

        // Large groups are best: each group reads and writes the chunk again.
        int i = KNOWN_COUNT;
        for (; i + 12 <= n; i += 12) or_patterns(d, pat + i, 12, length, 0);
        if (i + 8 <= n) { or_patterns(d, pat + i, 8, length, 0); i += 8; }
        if (i + 4 <= n) { or_patterns(d, pat + i, 4, length, 0); i += 4; }
        if (i + 2 <= n) { or_patterns(d, pat + i, 2, length, 0); i += 2; }
        if (i < n)        or_patterns(d, pat + i, 1, length, 0);
    }
}

// Build the pattern of one prime at mem. Returns the next free scratch byte.
static uint8_t *make_pattern(uint8_t *mem, Pattern *out, uint32_t prime)
{
    // One period: the multiples prime * m for the 8 residues m.
    memset(mem, 0, prime);
    for (int j = 0; j < 8; j++) {
        const uint32_t multiple = prime * RESIDUE[j];
        mem[multiple / 30] |= BIT(multiple % 30);
    }
    // Repeat it, doubling each time, until a whole extra chunk is covered.
    const size_t total = prime + CHUNK;
    for (size_t have = prime; have < total; ) {
        const size_t n = have < total - have ? have : total - have;
        memcpy(mem + have, mem, n);
        have += n;
    }
    *out = (Pattern){mem, prime, 0, CHUNK % prime};
    return mem + total;
}

// Fill the bitmap with the multiples of every prime from 7 to PATTERN_MAX.
static void mark_small_primes(Sieve *s, size_t root)
{
    _Alignas(64) uint8_t scratch[SCRATCH_BYTES];
    uint8_t *mem = scratch;
    Pattern pat[KNOWN_COUNT + MAX_PRIMES];
    uint32_t found[MAX_PRIMES];
    int n = KNOWN_COUNT, primes = 0;
    memcpy(pat, KNOWN, sizeof KNOWN);

    // Find the next primes, from 101 on: sieve just the first bytes with the
    // known primes, and build a pattern for every number that is left.
    for (size_t i = 3; i <= PATTERN_MAX / 30; i++) {
        uint8_t composite = 0;
        for (int j = 0; j < KNOWN_COUNT; j++) composite |= KNOWN[j].data[i];
        for (uint8_t c = ~composite; c; c &= c - 1) {
            const uint32_t prime = 30 * i + RESIDUE[__builtin_ctz(c)];
            if (prime > PATTERN_MAX || prime > root) break;
            found[primes++] = prime;
            mem = make_pattern(mem, &pat[n++], prime);
        }
    }

    apply_patterns(s->composite, s->bytes, pat, n);

    // Each pattern also marked its own primes. Undo that. Bit 0 of byte 0 is the
    // number 1, which is not prime.
    for (size_t i = 0; i < 4 && i < s->bytes; i++)
        s->composite[i] &= ~KNOWN_PRIMES[i];
    s->composite[0] |= 1;
    for (int i = 0; i < primes; i++)
        s->composite[found[i] / 30] &= ~BIT(found[i] % 30);
}

// ---------------------------------------------------------------------------
// Stage 2: scatter
// ---------------------------------------------------------------------------

// Mark the multiples of a prime with prime % 30 == r.
//
// With prime = 30k + r, the multiple prime * (30t + q) is in byte
// prime*t + k*q + r*q/30, at the bit for residue r*q % 30. As r is a constant
// here, so are all 8 masks, and each turn, one step of t, sets one bit for each
// residue q.
//
// 30t + q is a multiple of 7 when (2t + q) % 7 == 0. Which q that is depends only
// on t % 7, so seven turns are written out, and each leaves those q out. That
// saves 1 write in 7. The switch enters at the right turn: the one that contains
// prime * prime (t = k). It may repeat a few multiples below the square, which is
// harmless.
ALWAYS_INLINE void scatter(uint8_t *composite, size_t bytes, size_t prime,
                           const unsigned r)
{
    const size_t k = prime / 30;

    // The 8 places within a turn. The empty asm makes the compiler keep each one
    // in a register. Without it GCC 15 works them out again in every turn, which
    // made the whole sieve 12 to 18% slower on x86.
#define PLACE(q) size_t at##q = k * (q) + r * (q) / 30; __asm__("" : "+r"(at##q))
    PLACE(1);  PLACE(7);  PLACE(11); PLACE(13);
    PLACE(17); PLACE(19); PLACE(23); PLACE(29);
#undef PLACE

    uint8_t *turn = composite + prime * k;
    const uint8_t *const end = composite + bytes;
    // From here on no whole turn fits.
    const uint8_t *const stop = bytes > at29 ? end - at29 : composite;
#define MARK(q) turn[at##q] |= BIT(r * (q) % 30)
#define MARK_UNLESS_7(t, q) if ((2 * (t) + (q)) % 7) MARK(q)
#define TURN(t)                                                          \
        MARK_UNLESS_7(t, 1);  MARK_UNLESS_7(t, 7);  MARK_UNLESS_7(t, 11); \
        MARK_UNLESS_7(t, 13); MARK_UNLESS_7(t, 17); MARK_UNLESS_7(t, 19); \
        MARK_UNLESS_7(t, 23); MARK_UNLESS_7(t, 29);                       \
        turn += prime;                                                    \
        if (turn >= stop) break
    if (turn < stop) {
        switch (k % 7) {
            for (;;) {
            case 0:  TURN(0);  __attribute__((fallthrough));
            case 1:  TURN(1);  __attribute__((fallthrough));
            case 2:  TURN(2);  __attribute__((fallthrough));
            case 3:  TURN(3);  __attribute__((fallthrough));
            case 4:  TURN(4);  __attribute__((fallthrough));
            case 5:  TURN(5);  __attribute__((fallthrough));
            default: TURN(6);
            }
        }
    }
#undef TURN
#undef MARK_UNLESS_7
    // The last, partial turn. The places grow with q, so stop at the first miss.
#define MARK_OR_STOP(q) if (turn + at##q >= end) return; MARK(q)
    MARK_OR_STOP(1);  MARK_OR_STOP(7);  MARK_OR_STOP(11); MARK_OR_STOP(13);
    MARK_OR_STOP(17); MARK_OR_STOP(19); MARK_OR_STOP(23);
#undef MARK_OR_STOP
#undef MARK
}

// Find every prime above PATTERN_MAX up to the root, and mark its multiples.
static void mark_large_primes(Sieve *s, size_t root)
{
    uint8_t *a = s->composite;
    const size_t n = s->bytes;

    for (size_t i = PATTERN_MAX / 30; i <= root / 30; i++) {
        for (uint8_t c = ~a[i]; c; c &= c - 1) {
            const size_t prime = 30 * i + RESIDUE[__builtin_ctz(c)];
            if (prime <= PATTERN_MAX) continue;
            if (prime > root) return;
            switch (prime % 30) {  // one specialized copy per residue
            case 1:  scatter(a, n, prime, 1);  break;
            case 7:  scatter(a, n, prime, 7);  break;
            case 11: scatter(a, n, prime, 11); break;
            case 13: scatter(a, n, prime, 13); break;
            case 17: scatter(a, n, prime, 17); break;
            case 19: scatter(a, n, prime, 19); break;
            case 23: scatter(a, n, prime, 23); break;
            case 29: scatter(a, n, prime, 29); break;
            }
        }
    }
}

// ---------------------------------------------------------------------------
// The sieve
// ---------------------------------------------------------------------------

// Allocate a sieve for all numbers up to and including limit, and run it.
static Sieve sieve_create(size_t limit)
{
    Sieve s = {.limit = limit, .bytes = limit / 30 + 1};
    if (posix_memalign((void **)&s.composite, 64, s.bytes) != 0) {
        fprintf(stderr, "out of memory\n");
        exit(1);
    }
    const size_t root = (size_t)sqrt((double)limit);

    mark_small_primes(&s, root);
    mark_large_primes(&s, root);

    // The last byte can hold numbers above the limit. Do not report those.
    for (int j = 0; j < 8; j++)
        if (RESIDUE[j] > limit % 30)
            s.composite[s.bytes - 1] |= 1u << j;
    return s;
}

static void sieve_destroy(Sieve *s)
{
    free(s->composite);
}

static int sieve_is_prime(const Sieve *s, size_t n)
{
    if (n > s->limit) return 0;
    if (n == 2 || n == 3 || n == 5) return 1;
    for (int j = 0; j < 8; j++)
        if (n % 30 == RESIDUE[j])
            return !(s->composite[n / 30] >> j & 1);
    return 0;
}

static size_t sieve_count(const Sieve *s)
{
    size_t count = (s->limit >= 2) + (s->limit >= 3) + (s->limit >= 5);
    for (size_t i = 0; i < s->bytes; i++)
        count += __builtin_popcount((uint8_t)~s->composite[i]);
    return count;
}

// ---------------------------------------------------------------------------
// Benchmark
// ---------------------------------------------------------------------------

#define LIMIT   1000000
#define PRIMES  78498   // number of primes up to LIMIT
#define SECONDS 5.0

static double now(void)
{
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return t.tv_sec + t.tv_nsec * 1e-9;
}

typedef struct {
    pthread_t thread;
    double    start;
    size_t    passes;
} Worker;

// Run whole passes until the time is up. Workers share nothing.
static void *worker_run(void *arg)
{
    Worker *w = arg;
    size_t passes = 0;
    do {
        Sieve s = sieve_create(LIMIT);
        // Keep the compiler from dropping a result that is never read.
        __asm__ volatile("" : : "r"(s.composite) : "memory");
        sieve_destroy(&s);
        passes++;
    } while (now() - w->start < SECONDS);
    w->passes = passes;
    return NULL;
}

static void benchmark(int threads)
{
    Worker *workers = calloc(threads, sizeof *workers);
    if (!workers) exit(1);
    const double start = now();
    for (int i = 0; i < threads; i++) {
        workers[i].start = start;
        if (pthread_create(&workers[i].thread, NULL, worker_run, &workers[i])) {
            fprintf(stderr, "could not start thread %d\n", i);
            exit(1);
        }
    }
    size_t passes = 0;
    for (int i = 0; i < threads; i++) {
        pthread_join(workers[i].thread, NULL);
        passes += workers[i].passes;
    }
    printf("ddtraveller_fused;%zu;%f;%d;algorithm=wheel,faithful=yes,bits=1\n",
           passes, now() - start, threads);
    fflush(stdout);
    free(workers);
}

// Compare every number with a plain sieve, for many limits. Returns 0 if fine.
static int self_test(void)
{
    size_t limits = 0;
    for (size_t limit = 0; limit <= 2000000;
         limit += limit < 3000 ? 1 : limit < 30000 ? 97 : 19937) {
        uint8_t *plain = calloc(limit + 1, 1);
        if (!plain) return 1;
        for (size_t i = 2; i * i <= limit; i++)
            if (!plain[i])
                for (size_t j = i * i; j <= limit; j += i) plain[j] = 1;
        Sieve s = sieve_create(limit);
        size_t count = 0;
        for (size_t n = 0; n <= limit; n++) {
            const int prime = n >= 2 && !plain[n];
            count += prime;
            if (sieve_is_prime(&s, n) != prime) {
                fprintf(stderr, "limit %zu: wrong at %zu\n", limit, n);
                return 1;
            }
        }
        if (sieve_count(&s) != count) {
            fprintf(stderr, "limit %zu: wrong count\n", limit);
            return 1;
        }
        sieve_destroy(&s);
        free(plain);
        limits++;
    }
    fprintf(stderr, "self-test passed for %zu limits\n", limits);
    return 0;
}

// Usage: sieve          benchmark with 1 thread, then with all CPUs
//        sieve --test   check the sieve instead
int main(int argc, char **argv)
{
    if (argc > 1 && strcmp(argv[1], "--test") == 0)
        return self_test();

    // Do not report a speed for a sieve that gives the wrong answer.
    Sieve s = sieve_create(LIMIT);
    const size_t count = sieve_count(&s);
    sieve_destroy(&s);
    if (count != PRIMES) {
        fprintf(stderr, "wrong number of primes: %zu\n", count);
        return 1;
    }

    benchmark(1);
    const long cpus = sysconf(_SC_NPROCESSORS_ONLN);
    if (cpus > 1) benchmark((int)cpus);
    return 0;
}
