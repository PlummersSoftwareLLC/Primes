// =============================================================================
// Dave's Garage Primes (PlummersSoftwareLLC/Primes) — L01Q + C++23 Submission
// =============================================================================
// Faithful (faithful=yes) Sieve of Eratosthenes implementations powered by
// L01Q consteval-compiled branchless, zero-idiv kernels:
//   1. l01q_base     : algorithm=base,faithful=yes,bits=1   (1-thread, odds-only 1-bit)
//   2. l01q_wheel    : algorithm=wheel,faithful=yes,bits=1  (1-thread, L1d mod-30 8-spoke wheel)
//   3. l01q_wheel_mt : algorithm=wheel,faithful=yes,bits=1  (multi-thread, pinned cores)
//
// Official output format:
//   <label>;<passes>;<duration_sec>;<threads>;algorithm=<alg>,faithful=yes,bits=1
// =============================================================================

#include <l01q/l01q.h>
#include <l01q/thread.h>

#include <algorithm>
#include <array>
#include <atomic>
#include <bit>
#include <chrono>
#include <cstdint>
#include <cstring>
#include <iomanip>
#include <iostream>
#include <memory>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

namespace {

// =============================================================================
// L01Q Consteval-Compiled Kernels (0 branches, 0 hardware integer divides)
// =============================================================================

// 1. Branchless 32-step integer square root
constexpr auto kIsqrt = l01q::compile<R"(
    fn isqrt_u64(n: u64) -> u64 {
        let mut rem: u64 = n;
        let mut res: u64 = 0;
        unroll for i in 0..32 {
            let bit = 1 << (62 - i * 2);
            let trial = res + bit;
            let ge = rem >= trial;
            rem = if ge { rem - trial } else { rem };
            res = (res >> 1) + if ge { bit } else { 0 };
        }
        return res;
    }
)">();
static_assert(l01q::audit(kIsqrt).branches == 0 && l01q::audit(kIsqrt).idivs == 0);
static_assert(kIsqrt(1000000ULL) == 1000ULL);

// 2. Branchless odd-integer -> (word_index, bit_mask) for algorithm=base
constexpr auto kOddBit = l01q::compile<R"(
    fn odd_bit(odd_val: u64) -> (u64, u64) {
        let idx = odd_val >> 1;
        let word = idx >> 6;
        let mask = 1 << (idx & 63);
        return (word, mask);
    }
)">();
static_assert(l01q::audit(kOddBit).branches == 0 && l01q::audit(kOddBit).idivs == 0);

// 3. Branchless mod-30 wheel bounds: (q_lim = isqrt(limit), max_blk = q_lim / 30)
constexpr auto kWheelBounds = l01q::compile<R"(
    fn wheel_bounds(limit: u64) -> (u64, u64) {
        let mut rem: u64 = limit;
        let mut q: u64 = 0;
        unroll for i in 0..32 {
            let bit = 1 << (62 - i * 2);
            let trial = q + bit;
            let ge = rem >= trial;
            rem = if ge { rem - trial } else { rem };
            q = (q >> 1) + if ge { bit } else { 0 };
        }
        return (q, q / 30);
    }
)">();
static_assert(l01q::audit(kWheelBounds).branches == 0 && l01q::audit(kWheelBounds).idivs == 0);

// 4. Branchless mod-30 decomposition (used at consteval to emit .rodata 8x8 wheel tables!)
constexpr auto kMod30Pos = l01q::compile<R"(
    fn mod30_pos(n: u64) -> (u64, u64) {
        let q = n / 30;
        let r = n % 30;
        let b = if r == 1  { 0 }
           else { if r == 7  { 1 }
           else { if r == 11 { 2 }
           else { if r == 13 { 3 }
           else { if r == 17 { 4 }
           else { if r == 19 { 5 }
           else { if r == 23 { 6 }
           else { 7 } } } } } } };
        return (q, 1 << b);
    }
)">();
static_assert(l01q::audit(kMod30Pos).branches == 0 && l01q::audit(kMod30Pos).idivs == 0);

// 5. Branchless mod-30 tail mask for countPrimes(): returns (full_bytes, valid_8bit_mask)
constexpr auto kWheelTailMask = l01q::compile<R"(
    fn wheel_tail_mask(limit: u64) -> (u64, u64) {
        let full = limit / 30;
        let rem  = limit % 30;
        let m0 = if 1  <= rem { 1   } else { 0 };
        let m1 = if 7  <= rem { 2   } else { 0 };
        let m2 = if 11 <= rem { 4   } else { 0 };
        let m3 = if 13 <= rem { 8   } else { 0 };
        let m4 = if 17 <= rem { 16  } else { 0 };
        let m5 = if 19 <= rem { 32  } else { 0 };
        let m6 = if 23 <= rem { 64  } else { 0 };
        let m7 = if 29 <= rem { 128 } else { 0 };
        return (full, m0 | m1 | m2 | m3 | m4 | m5 | m6 | m7);
    }
)">();
static_assert(l01q::audit(kWheelTailMask).branches == 0 && l01q::audit(kWheelTailMask).idivs == 0);

// Consteval-generated .rodata 8x8 mod-30 wheel tables (built directly by L01Q kMod30Pos):
// For p = 30*blk + r_a and f = 30*f_blk + r_b:
//   p * f = 30 * (p * f_blk + blk * r_b + carry[a][b]) + res(mask[a][b])
struct WheelTables {
    std::array<uint32_t, 8> res{1, 7, 11, 13, 17, 19, 23, 29};
    std::array<std::array<uint8_t, 8>, 8> carry{};
    std::array<std::array<uint8_t, 8>, 8> mask{};
};

consteval WheelTables build_wheel_tables() noexcept {
    WheelTables t{};
    for (unsigned a = 0; a < 8; ++a) {
        for (unsigned b = 0; b < 8; ++b) {
            auto [rq, rm] = kMod30Pos(static_cast<uint64_t>(t.res[a]) * t.res[b]);
            t.carry[a][b] = static_cast<uint8_t>(std::bit_cast<uint64_t>(rq));
            t.mask[a][b]  = static_cast<uint8_t>(std::bit_cast<uint64_t>(rm));
        }
    }
    return t;
}

constexpr WheelTables kWheel = build_wheel_tables();

// =============================================================================
// Dave's Garage Official Validation Table
// =============================================================================
uint64_t expected_prime_count(uint64_t limit) noexcept {
    switch (limit) {
        case 10ULL:          return 4ULL;
        case 100ULL:         return 25ULL;
        case 1000ULL:        return 168ULL;
        case 10000ULL:       return 1229ULL;
        case 100000ULL:      return 9592ULL;
        case 1000000ULL:     return 78498ULL;
        case 10000000ULL:    return 664579ULL;
        case 100000000ULL:   return 5761455ULL;
        default:             return 0ULL;
    }
}

// =============================================================================
// 1. Faithful Base Sieve (algorithm=base, faithful=yes, bits=1)
//    Odds-only 1-bit packed array (62.5 KB for N=1,000,000).
// =============================================================================
class PrimeSieveBase {
    uint64_t limit_;
    uint64_t odd_count_;
    uint64_t words_;
    std::unique_ptr<uint64_t[]> bits_;

public:
    explicit PrimeSieveBase(uint64_t limit)
        : limit_(limit),
          odd_count_(limit >= 1 ? ((limit - 1) >> 1) + 1 : 0),
          words_((odd_count_ + 63) >> 6),
          bits_(std::make_unique<uint64_t[]>(words_)) {}

    void runSieve() noexcept {
        if (limit_ < 3) return;
        const uint64_t q = kIsqrt(limit_);
        uint64_t* __restrict b = bits_.get();
        b[0] |= 1ULL; // 1 is not prime

        for (uint64_t p = 3; p <= q; p += 2) {
            auto [rw0, rm0] = kOddBit(p);
            if ((b[std::bit_cast<uint64_t>(rw0)] & std::bit_cast<uint64_t>(rm0)) == 0) {
                const uint64_t step = p << 1;
                for (uint64_t m = p * p; m <= limit_; m += step) {
                    auto [rw, rm] = kOddBit(m);
                    b[std::bit_cast<uint64_t>(rw)] |= std::bit_cast<uint64_t>(rm);
                }
            }
        }
    }

    [[nodiscard]] uint64_t countPrimes() const noexcept {
        if (limit_ < 2) return 0;
        const uint64_t* b = bits_.get();
        uint64_t cnt = 1; // prime 2
        const uint64_t full = odd_count_ >> 6;
        for (uint64_t w = 0; w < full; ++w) {
            cnt += static_cast<uint64_t>(std::popcount(~b[w]));
        }
        const uint64_t rem = odd_count_ & 63;
        if (rem > 0) {
            const uint64_t mask = (1ULL << rem) - 1ULL;
            cnt += static_cast<uint64_t>(std::popcount((~b[full]) & mask));
        }
        return cnt;
    }

    [[nodiscard]] bool validateResults() const noexcept {
        const uint64_t exp = expected_prime_count(limit_);
        return exp == 0 || countPrimes() == exp;
    }
};

// =============================================================================
// 2. Faithful Mod-30 Wheel Sieve (algorithm=wheel, faithful=yes, bits=1)
//    Packs the 8 coprime residues {1, 7, 11, 13, 17, 19, 23, 29} mod 30 into
//    1 byte per 30 integers: N=1,000,000 fits in 33.3 KB (L1d-resident!).
//    Uses L01Q magic-div mod-30 decomposition + 8-spoke unrolled inner marking.
// =============================================================================
class PrimeSieveWheel {
    uint64_t limit_;
    uint64_t nbytes_;
    std::unique_ptr<uint8_t[]> bits_;

public:
    explicit PrimeSieveWheel(uint64_t limit)
        : limit_(limit),
          nbytes_(limit / 30ULL + 1ULL),
          bits_(std::make_unique<uint8_t[]>(nbytes_ + 8ULL)) {}

    void runSieve() noexcept {
        if (limit_ < 7) return;
        uint8_t* __restrict b = bits_.get();
        b[0] |= 1U; // 30*0 + 1 = 1 is not prime

        auto [rq_lim, rmax_blk] = kWheelBounds(limit_);
        const uint64_t q_lim = std::bit_cast<uint64_t>(rq_lim);
        const uint64_t max_blk = std::bit_cast<uint64_t>(rmax_blk);
        const uint64_t nbytes = nbytes_;

        for (uint64_t blk = 0; blk <= max_blk; ++blk) {
            const uint8_t byte = b[blk];
            if (byte == 0xFFU) continue;

            for (unsigned spoke = 0; spoke < 8; ++spoke) {
                if ((byte & (1U << spoke)) != 0) continue;
                const uint64_t p = blk * 30ULL + kWheel.res[spoke];
                if (p > q_lim) break;

                // Zero-division spoke setup using L01Q consteval-generated .rodata tables:
                // j[s] = p * (blk + (s < spoke)) + blk * kWheel.res[s] + kWheel.carry[spoke][s]
                const uint64_t p_blk  = p * blk;
                const uint64_t p_blk1 = p_blk + p;
                const auto& carry = kWheel.carry[spoke];
                const auto& masks = kWheel.mask[spoke];

                uint64_t j0 = (0 < spoke ? p_blk1 : p_blk) + blk * 1ULL  + carry[0];
                uint64_t j1 = (1 < spoke ? p_blk1 : p_blk) + blk * 7ULL  + carry[1];
                uint64_t j2 = (2 < spoke ? p_blk1 : p_blk) + blk * 11ULL + carry[2];
                uint64_t j3 = (3 < spoke ? p_blk1 : p_blk) + blk * 13ULL + carry[3];
                uint64_t j4 = (4 < spoke ? p_blk1 : p_blk) + blk * 17ULL + carry[4];
                uint64_t j5 = (5 < spoke ? p_blk1 : p_blk) + blk * 19ULL + carry[5];
                uint64_t j6 = (6 < spoke ? p_blk1 : p_blk) + blk * 23ULL + carry[6];
                uint64_t j7 = (7 < spoke ? p_blk1 : p_blk) + blk * 29ULL + carry[7];
                const uint8_t m0 = masks[0], m1 = masks[1], m2 = masks[2], m3 = masks[3];
                const uint8_t m4 = masks[4], m5 = masks[5], m6 = masks[6], m7 = masks[7];

                uint64_t j_max = std::max({j0, j1, j2, j3, j4, j5, j6, j7});

                while (j_max < nbytes) {
                    b[j0] |= m0; j0 += p;
                    b[j1] |= m1; j1 += p;
                    b[j2] |= m2; j2 += p;
                    b[j3] |= m3; j3 += p;
                    b[j4] |= m4; j4 += p;
                    b[j5] |= m5; j5 += p;
                    b[j6] |= m6; j6 += p;
                    b[j7] |= m7; j7 += p;
                    j_max += p;
                }
                if (j0 < nbytes) b[j0] |= m0;
                if (j1 < nbytes) b[j1] |= m1;
                if (j2 < nbytes) b[j2] |= m2;
                if (j3 < nbytes) b[j3] |= m3;
                if (j4 < nbytes) b[j4] |= m4;
                if (j5 < nbytes) b[j5] |= m5;
                if (j6 < nbytes) b[j6] |= m6;
                if (j7 < nbytes) b[j7] |= m7;
            }
        }
    }

    [[nodiscard]] uint64_t countPrimes() const noexcept {
        if (limit_ < 2) return 0;
        if (limit_ < 3) return 1;
        if (limit_ < 5) return 2;
        if (limit_ < 7) return 3;

        uint64_t cnt = 3; // primes 2, 3, 5
        const uint8_t* b = bits_.get();
        auto [rfull, rmask] = kWheelTailMask(limit_);
        const uint64_t full_bytes = std::bit_cast<uint64_t>(rfull);
        const uint8_t tail_mask = static_cast<uint8_t>(std::bit_cast<uint64_t>(rmask));

        const uint64_t full_words = full_bytes >> 3;
        for (uint64_t w = 0; w < full_words; ++w) {
            uint64_t v = 0;
            std::memcpy(&v, b + (w << 3), 8);
            cnt += static_cast<uint64_t>(std::popcount(~v));
        }
        for (uint64_t i = full_words << 3; i < full_bytes; ++i) {
            cnt += static_cast<uint64_t>(std::popcount(static_cast<uint8_t>(~b[i])));
        }
        cnt += static_cast<uint64_t>(std::popcount(static_cast<uint8_t>((~b[full_bytes]) & tail_mask)));
        return cnt;
    }

    [[nodiscard]] bool validateResults() const noexcept {
        const uint64_t exp = expected_prime_count(limit_);
        return exp == 0 || countPrimes() == exp;
    }
};

// =============================================================================
// Official 5-Second Drag-Race Runner
// =============================================================================
template <typename SieveT>
void run_drag_race(std::string_view label, std::string_view alg,
                   uint64_t limit, double seconds, unsigned threads) {
    using clock = std::chrono::steady_clock;
    const auto t_start = clock::now();

    if (threads <= 1) {
        uint64_t passes = 0;
        std::unique_ptr<SieveT> sieve;
        while (true) {
            sieve = std::make_unique<SieveT>(limit);
            sieve->runSieve();
            ++passes;
            const double elapsed = std::chrono::duration<double>(clock::now() - t_start).count();
            if (elapsed >= seconds) {
                if (!sieve->validateResults()) {
                    std::cerr << "ERROR: validation failed for " << label
                              << " (got " << sieve->countPrimes() << ")\n";
                    std::exit(1);
                }
                std::cout << label << ";" << passes << ";"
                          << std::fixed << std::setprecision(3) << elapsed << ";1;"
                          << "algorithm=" << alg << ",faithful=yes,bits=1\n";
                return;
            }
        }
    } else {
        std::atomic<bool> stop{false};
        std::atomic<uint64_t> total_passes{0};
        std::atomic<bool> all_valid{true};
        std::vector<std::thread> workers;
        workers.reserve(threads);

        for (unsigned tid = 0; tid < threads; ++tid) {
            workers.emplace_back([&, tid] {
                l01q::thread::pin_current_thread(static_cast<int>(tid));
                uint64_t local_passes = 0;
                std::unique_ptr<SieveT> sieve;
                while (!stop.load(std::memory_order_relaxed)) {
                    sieve = std::make_unique<SieveT>(limit);
                    sieve->runSieve();
                    ++local_passes;
                }
                if (sieve && !sieve->validateResults()) all_valid.store(false, std::memory_order_relaxed);
                total_passes.fetch_add(local_passes, std::memory_order_relaxed);
            });
        }

        std::this_thread::sleep_for(std::chrono::duration<double>(seconds));
        stop.store(true, std::memory_order_relaxed);
        for (auto& w : workers) w.join();
        const double elapsed = std::chrono::duration<double>(clock::now() - t_start).count();

        if (!all_valid.load()) {
            std::cerr << "ERROR: validation failed for " << label << "\n";
            std::exit(1);
        }
        std::cout << label << ";" << total_passes.load() << ";"
                  << std::fixed << std::setprecision(3) << elapsed << ";" << threads << ";"
                  << "algorithm=" << alg << ",faithful=yes,bits=1\n";
    }
}

} // namespace

int main(int argc, char** argv) {
    uint64_t limit = 1000000ULL;
    double seconds = 5.0;
    unsigned hw_threads = std::max(1U, std::thread::hardware_concurrency());

    for (int i = 1; i < argc; ++i) {
        std::string_view arg = argv[i];
        if (arg == "--limit" && i + 1 < argc)        limit = std::stoull(argv[++i]);
        else if (arg == "--seconds" && i + 1 < argc) seconds = std::stod(argv[++i]);
        else if (arg == "--threads" && i + 1 < argc) hw_threads = static_cast<unsigned>(std::stoul(argv[++i]));
    }

    // 1. Official faithful base (1-thread)
    run_drag_race<PrimeSieveBase>("l01q_base", "base", limit, seconds, 1);
    // 2. Official faithful mod-30 wheel (1-thread)
    run_drag_race<PrimeSieveWheel>("l01q_wheel", "wheel", limit, seconds, 1);
    // 3. Official faithful mod-30 wheel (multi-thread, pinned cores)
    if (hw_threads > 1) {
        run_drag_race<PrimeSieveWheel>("l01q_wheel_mt", "wheel", limit, seconds, hw_threads);
    }

    return 0;
}
