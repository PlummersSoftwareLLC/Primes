// ---------------------------------------------------------------------------
// PrimeCPP.cpp : Davepl's updated version of Dave's Garage Prime Sieve
//                solution_5 with single-factor masks and sparse byte marking
//                Developed w/ assistance of ChatGPT-5 on Aug-31-2025
// ---------------------------------------------------------------------------

#include <algorithm>
#include <atomic>
#include <cctype>
#include <chrono>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <iostream>
#include <map>
#include <memory>
#include <memory_resource>
#include <sstream>
#include <stdexcept>
#include <string>
#include <thread>
#include <unordered_map>
#include <vector>
#include "performance_cores.h"

using namespace std;
using namespace std::chrono;

const uint64_t DEFAULT_UPPER_LIMIT = 1'000'000LLU;

// The optional grouped sweep defers some marks across factor searches.
// Keep it available for comparison, with its own algorithm tag.
#ifndef PRIMECPP_BASE
#define PRIMECPP_BASE 1
#endif

// Below this step, use a repeating mask. Larger factors touch too few bits
// in each block to justify loading and storing the whole block.
#ifndef BITSTEP_WORDWISE_THRESHOLD
#define BITSTEP_WORDWISE_THRESHOLD (PRIMECPP_BASE ? 80 : 128)
#endif

class BitArray
{
    static constexpr size_t blockBytes = 64;
    static constexpr size_t blockBits = blockBytes * 8;

    // Bit b represents 2*b + 1. A set bit means composite. Round storage
    // up to whole blocks, but count and report only through logicalSize.
    const size_t logicalSize;
    std::pmr::vector<uint8_t> array;

    // In the grouped build the first block must contain every small factor.
    static constexpr size_t cutoff = std::clamp<size_t>(BITSTEP_WORDWISE_THRESHOLD, 3, 2 * blockBits);

    static size_t markUntil(uint8_t* data, size_t bit, size_t end, size_t step)
    {
        for (; bit < end; bit += step)
            data[bit >> 3] |= uint8_t(1u << (bit & 7));
        return bit;
    }

#if PRIMECPP_BASE
    template <size_t step>
    static void markDense(uint8_t* data, size_t length)
    {
        // Start at p² and mark up to the next 16-byte boundary. The array
        // is padded to 64 bytes, so this prefix always fits.
        constexpr size_t width = 16;
        constexpr size_t start = step * step / 2;
        constexpr size_t base = (start + 8 * width - 1) / (8 * width) * width;
        markUntil(data, start, base * 8, step);

        // A step of p bits repeats after p bytes. Build 16 periods for
        // this factor alone so the OR loop can use full vector widths.
        constexpr size_t cycle = width * step;
        constexpr size_t offset = (step - (base * 8 - start) % step) % step;
        alignas(64) uint8_t mask[cycle]{};
#if defined(__clang__)
        #pragma clang loop unroll(full)
#endif
        for (size_t bit = offset; bit < cycle * 8; bit += step)
            mask[bit >> 3] |= uint8_t(1u << (bit & 7));

        size_t i = base;
        for (; i + cycle <= length; i += cycle)
            for (size_t j = 0; j < cycle; ++j)
                data[i + j] |= mask[j];
        for (size_t j = 0; i < length; ++i, ++j)
            data[i] |= mask[j];
    }

    // Unroll the odd candidate loop to give each mask a fixed size.
    // Test every candidate in the live sieve, finishing the entire sweep
    // for each prime before looking up the next candidate.
    template <size_t f = 3>
    void markSmallFactors(size_t root)
    {
        if constexpr (f < cutoff)
        {
            if (f > root)
                return;
            if (get(f))
                markDense<f>(array.data(), array.size());
            markSmallFactors<f + 2>(root);
        }
    }
#else
    static constexpr size_t groupSize = 5;

    struct Factor
    {
        size_t step;
        size_t nextBit;
    };

    template <size_t N>
    void markGroup(const Factor* factors)
    {
        // Start the common sweep at the first block boundary at or beyond
        // the largest square. Finish each factor's prefix separately.
        uint8_t* const data = array.data();
        const size_t length = array.size();
        const size_t last = factors[N - 1].step;
        const size_t firstBlock = (last * last / 2 + blockBits - 1) / blockBits;
        const size_t firstBit = firstBlock * blockBits;
        alignas(64) uint8_t masks[N][cutoff + blockBytes]{};
        size_t phase[N]{};
        size_t advance[N];

        for (size_t k = 0; k < N; ++k)
        {
            const size_t step = factors[k].step;
            const size_t next = markUntil(data, factors[k].nextBit, firstBit, step);

            // A period of 'step' bytes has eight hits spaced 'step' bits
            // apart. Extend it by one block so a read can cross the end
            // of the period without wrapping in the inner loop.
            for (size_t bit = next - firstBit; bit < (step + blockBytes) * 8; bit += step)
                masks[k][bit >> 3] |= uint8_t(1u << (bit & 7));
            advance[k] = blockBytes % step;
        }

        for (size_t i = firstBlock * blockBytes; i < length; i += blockBytes)
        {
            for (size_t k = 0; k < N; ++k)
            {
                const auto* row = masks[k] + phase[k];
                for (size_t j = 0; j < blockBytes; ++j)
                    data[i + j] |= row[j];
                phase[k] += advance[k];
                if (phase[k] >= factors[k].step)
                    phase[k] -= factors[k].step;
            }
        }
    }

    // Mark the first block immediately, so the next odd candidate is
    // always tested against all earlier primes. Only later blocks wait
    // for a group, which saves repeated loads and stores of the sieve.
    void markSmallFactors(size_t root)
    {
        Factor factors[groupSize];
        size_t count = 0;
        for (size_t f = 3; f <= root && f < cutoff; f += 2)
        {
            if (!get(f))
                continue;
            const size_t next = markUntil(array.data(), f * f / 2, blockBits, f);
            factors[count++] = {f, next};
            if (count == groupSize)
            {
                markGroup<groupSize>(factors);
                count = 0;
            }
        }
        for (size_t k = 0; k < count; ++k)
            markGroup<1>(factors + k);
    }
#endif

    static void markSparse(uint8_t* data, size_t length, size_t factor)
    {
        // A jump of 2 * factor advances 'factor' bits in the odd-only
        // array. After eight hits the same masks recur 'factor' bytes later.
        const size_t start = factor * factor / 2;
        size_t offsets[8];
        uint8_t masks[8];
        for (size_t j = 0; j < 8; ++j)
        {
            const size_t pos = start + j * factor;
            offsets[j] = pos >> 3;
            masks[j] = uint8_t(1u << (pos & 7));
        }

        // The eighth hit is the furthest. Check it once per group, then
        // handle any remaining hits individually.
        size_t base = 0;
        for (; base + offsets[7] < length; base += factor)
            for (size_t j = 0; j < 8; ++j)
                data[base + offsets[j]] |= masks[j];

        for (size_t j = 0; j < 8 && base + offsets[j] < length; ++j)
            data[base + offsets[j]] |= masks[j];
    }

public:
    static constexpr size_t byteCount(size_t limit)
    {
        const size_t bits = limit / 2 + (limit & 1);
        return (bits + blockBits - 1) / blockBits * blockBytes;
    }

    BitArray(size_t limit, std::pmr::memory_resource* memory)
        : logicalSize(limit), array(byteCount(limit), memory) {}

    size_t size() const { return logicalSize; }

    bool get(size_t n) const
    {
        return (n & 1) && !(array[n >> 4] & (1u << ((n >> 1) & 7)));
    }

    void markComposites()
    {
        const size_t root = size_t(std::sqrt(double(logicalSize)));
        markSmallFactors(root);
        constexpr size_t firstSparse = cutoff | 1;
        for (size_t factor = firstSparse; factor <= root; factor += 2)
            if (get(factor))
                markSparse(array.data(), array.size(), factor);
    }
};


class prime_sieve
{
      BitArray Bits; // 0 means a candidate, 1 means composite

   public:
      explicit prime_sieve(uint64_t n, std::pmr::memory_resource* memory = std::pmr::get_default_resource())
          : Bits(n, memory) {}

      void runSieve()
      {
          Bits.markComposites();
      }

      // countPrimes
      //
      // Can be called after runSieve to determine how many primes were found in total

      size_t countPrimes() const
      {
          size_t count = (Bits.size() >= 2); // Count 2 as prime if within range
          for (uint64_t num = 3; num <= Bits.size(); num += 2)
              if (Bits.get(num))
                  count++;
          return count;
      }

      // isPrime
      //
      // Can be called after runSieve to determine whether a given number is prime.

      bool isPrime(uint64_t n) const
      {
          if (n == 2)
              return true;
          if (n < 2 || n % 2 == 0)
              return false;
          return Bits.get(n);
      }

      // validateResults
      //
      // Checks to see if the number of primes found matches what we should expect. This data isn't used in the
      // sieve processing at all, only to sanity check that the results are right when done.

      bool validateResults() const
      {
          const std::map<const uint64_t, const int> resultsDictionary =
          {
                {             10LLU, 4         }, // Historical data for validating our results - the number of primes
                {            100LLU, 25        }, // to be found under some limit, such as 168 primes under 1000
                {          1'000LLU, 168       },
                {         10'000LLU, 1229      },
                {        100'000LLU, 9592      },
                {      1'000'000LLU, 78498     },
                {     10'000'000LLU, 664579    },
                {    100'000'000LLU, 5761455   },
                {  1'000'000'000LLU, 50847534  },
                { 10'000'000'000LLU, 455052511 },
          };
          if (resultsDictionary.end() == resultsDictionary.find(Bits.size()))
              return false;
          return resultsDictionary.find(Bits.size())->second == countPrimes();
      }

      // printResults
      //
      // Displays stats about what was found as well as (optionally) the primes themselves

      void printResults(bool showResults, double duration, size_t passes, size_t threads) const
      {
          if (showResults)
              cerr << "2, ";

          size_t count = (Bits.size() >= 2); // Count 2 as prime if in range
          for (uint64_t num = 3; num <= Bits.size(); num += 2)
          {
              if (Bits.get(num))
              {
                  if (showResults)
                      cerr << num << ", ";
                  count++;
              }
          }

          if (showResults)
              cerr << "\n";

          cerr << "Passes: "  << passes << ", "
               << "Threads: " << threads << ", "
               << "Time: "    << duration << ", "
               << "Average: " << duration/passes << ", "
               << "Limit: "   << Bits.size() << ", "
               << "Counts: "  << count << "/" << countPrimes() << ", "
               << "Valid: "   << (validateResults() ? "Pass" : "FAIL!")
               << "\n";

          // Following 2 lines added by rbergen to conform to drag race output format
          cerr << "\n";
          cout << "davepl_array_optimized;" << passes << ";" << duration << ";" << threads
               << ";algorithm=" << (PRIMECPP_BASE ? "base" : "other") << ",faithful=yes,bits=1\n";
      }

};

// custom_atoll
//
// Like atoll(), but accepts K, M, G, and T as magnitude suffixes.

long long custom_atoll(const std::string& value_str)
{
    static const std::unordered_map<char, long long> suffixes =
    {
        {'K', 1000LL},
        {'M', 1000000LL},
        {'G', 1000000000LL},
        {'T', 1000000000000LL}
    };

    std::string input_str = value_str;
    for (char& c : input_str)
        c = std::toupper(c);

    char last_char = input_str.back();
    if (suffixes.find(last_char) != suffixes.end())
    {
        long long multiplier = suffixes.at(last_char);
        std::string numeric_part = input_str.substr(0, input_str.size() - 1);
        std::istringstream iss(numeric_part);
        double numeric_value;
        if (!(iss >> numeric_value))
            throw std::invalid_argument("Invalid numeric part: " + numeric_part);
        return static_cast<long long>(numeric_value * multiplier);
    }

    std::istringstream iss(input_str);
    long long result;
    if (!(iss >> result))
        throw std::invalid_argument("Invalid input format");
    return result;
}

int main(int argc, char **argv)
{
    vector<string> args(argv + 1, argv + argc);         // From first to last argument in the argv array
    uint64_t ullLimitRequested = 0;
    auto cThreadsRequested = 0;
    auto cSecondsRequested = 0;
    auto bPrintPrimes      = false;
    auto bPerformance      = false;
    auto bOneshot          = false;
    auto bQuiet            = false;

    // Process command-line args

    for (auto i = args.begin(); i != args.end(); ++i)
    {
        if (*i == "-h" || *i == "--help")
        {
            cout << "Usage: " << argv[0] << " [options]\n"
                 << "  -P, --performance    Use one worker per fastest physical core\n"
                 << "  -t, --threads N      Use N workers, overriding --performance\n"
                 << "  -s, --seconds N      Run for N seconds (default 5)\n"
                 << "  -l, --limit N        Sieve through N (default 1000000)\n"
                 << "  -1, --oneshot        Time a single pass\n"
                 << "  -p, --print          Print primes\n"
                 << "  -q, --quiet          Print only passes and average time\n"
                 << "  -h, --help           Show this help\n";
            return 0;
        }
        else if (*i == "-P" || *i == "--performance")
        {
            bPerformance = true;
        }
        else if (*i == "-t" || *i == "--threads")
        {
            i++;
            cThreadsRequested = (i == args.end()) ? 0 : max(1, atoi(i->c_str()));
        }
        else if (*i == "-s" || *i == "--seconds")
        {
            i++;
            cSecondsRequested = (i == args.end()) ? 0 : max(1, atoi(i->c_str()));
        }
        else if (*i == "-l" || *i == "--limit")
        {
            i++;
            ullLimitRequested = (i == args.end()) ? 0LL : max((long long)1, custom_atoll(i->c_str()));
        }
        else if (*i == "-1" || *i == "--oneshot")
        {
            bOneshot = true;
            cThreadsRequested = 1;
        }
        else if (*i == "-p" || *i == "--print")
        {
             bPrintPrimes = true;
        }
        else if (*i == "-q" || *i == "--quiet")
        {
             bQuiet = true;
        }
        else
        {
            fprintf(stderr, "Unknown argument: %s", i->c_str());
            return 0;
        }
    }

    if (!bQuiet)
    {
        cerr << "Primes Benchmark (c) 2025 Dave's Garage - https://github.com/davepl/primes" << endl;
        cerr << "--------------------------------------------------------------------------" << endl;
    }

    if (bOneshot)
        cerr << "Oneshot is on. A single pass will be used to simulate a 5 second run." << endl;

    if (bOneshot && (cSecondsRequested > 0 || cThreadsRequested > 1))
    {
        cerr << "Oneshot option cannot be mixed with second count or thread count." << endl;
        return 0;
    }

    auto cPasses      = 0;
    auto cSeconds     = (cSecondsRequested ? cSecondsRequested : 5);
    unsigned cThreads = cThreadsRequested ? cThreadsRequested : max(1u, thread::hardware_concurrency());
    std::vector<performance::Target> targets;
    if (bPerformance && !cThreadsRequested)
    {
        targets = performance::targets();
        if (!targets.empty())
            cThreads = static_cast<unsigned>(targets.size());
        else if (!bQuiet)
            cerr << "Could not determine physical cores. Using all hardware threads.\n";
    }
    auto llUpperLimit = (ullLimitRequested ? ullLimitRequested : DEFAULT_UPPER_LIMIT);

    if (!bQuiet)
    {
        fprintf(stderr, "Computing primes to %llu on %d thread%s for %d second%s.\n",
            (unsigned long long)llUpperLimit,
            cThreads,
            cThreads == 1 ? "" : "s",
            cSeconds,
            cSeconds == 1 ? "" : "s"
        );
    }
    double duration;

    if (bOneshot)
    {
        auto tStart = steady_clock::now();
        prime_sieve(llUpperLimit).runSieve();
        auto tEnd = steady_clock::now() - tStart;
        duration = duration_cast<microseconds>(tEnd).count()/1000000.0;
    }
    else
    {
        auto tStart = steady_clock::now();
        std::vector<std::thread> threads(cThreads);
        std::vector<uint64_t> l_passes(cThreads);
        std::atomic<bool> keepRunning { true };
        std::atomic<bool> placementFailed { false };
        for (unsigned int i = 0; i < cThreads; i++)
        {
            threads[i] = std::thread([i, &l_passes, &keepRunning, &targets, &placementFailed](size_t llUpperLimit)
            {
                if (!targets.empty() && !performance::apply(targets[i]))
                    placementFailed.store(true, std::memory_order_relaxed);

                // Give each worker a private allocator. Every pass creates
                // a new zero-filled vector, destroys it, then returns the
                // space to the allocator before the next pass.
                const size_t bytes = BitArray::byteCount(llUpperLimit);
                std::unique_ptr<std::byte[]> storage(new std::byte[bytes]);
                std::pmr::monotonic_buffer_resource memory(storage.get(), bytes);
                uint64_t passes = 0;
                while (keepRunning.load(std::memory_order_relaxed)) {
                    prime_sieve(llUpperLimit, &memory).runSieve();
                    memory.release();
                    ++passes;
                }
                l_passes[i] = passes;
            }, llUpperLimit);
        }
        std::this_thread::sleep_until(tStart + seconds(cSeconds));
        keepRunning.store(false, std::memory_order_relaxed);
        for (unsigned int i = 0; i < cThreads; i++)
        {
            threads[i].join();
            cPasses += l_passes[i];
        }
        auto tEnd = steady_clock::now() - tStart;
        duration = duration_cast<microseconds>(tEnd).count()/1000000.0;
        if (!bQuiet && placementFailed.load(std::memory_order_relaxed))
            cerr << "Could not apply performance scheduling to every worker.\n";
    }

    if (bOneshot)
    {
        cPasses = 1.0 / duration * 5;
        duration = 5.0;
    }

    prime_sieve checkSieve(llUpperLimit);
    checkSieve.runSieve();
    auto result = checkSieve.validateResults() ? checkSieve.countPrimes() : 0;

    if (!bQuiet)
        checkSieve.printResults(bPrintPrimes, duration , cPasses, cThreads);
    else
        cerr << cPasses << ", " << duration / cPasses << endl;

    // On success return the count of primes found; on failure, return 0

    return (int) result;
}
