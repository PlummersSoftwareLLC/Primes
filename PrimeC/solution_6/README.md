# C solution by bilbs84 — PrimeChatGPTC

Version 1.0.0 submission candidate.

A C implementation of the sieve of Eratosthenes using a modulo-30 wheel, with eight candidate bits per byte. Each pass creates a new runtime-sized sieve structure and bitmap.

Presieve patterns for 7, 11 and 13 are constructed from their factors; subsequent primes are discovered from the bitmap. Small factors use repeated masks and GCC vector operations; larger factors use eight residue streams with unrolled marking. Workers independently calculate complete sieves using private storage and a common monotonic deadline.

## Development

The implementation was developed with ChatGPT generating code and bilbs84 benchmarking, testing and directing optimisation.

Development was conducted independently, without examining the source code of competing implementations during algorithm development and optimisation.

## Relationship to existing solutions

A subsequent comparative review conducted using Claude identified msubra's `sieve_8of30_msubra_extend.c` in `PrimeC/solution_2` as the closest existing implementation.

Both implementations independently employ similar optimisation techniques:

- Modulo-30 candidate packing.
- Presieve patterns.
- SIMD bulk marking for smaller prime factors.
- Eight unrolled residue streams for larger prime factors.
- Independent sieves using POSIX threads.

PrimeChatGPTC differs in its compact implementation, optional CPU affinity, synchronised worker start, population-count-based prime counting and separate bitmap verification suite.

A separate solution is proposed on the basis of its independent development and implementation differences, rather than a claim of mathematical novelty.

Integration into an existing solution would also be considered if preferred by the repository maintainers.

## Run instructions

From this directory:

```sh
docker build -t primechatgptc .
docker run --rm primechatgptc
```

The container compiles for the execution host, then runs five-second tests with one worker, eight workers if more than eight CPUs are available, and all available CPUs if more than one is available.

GCC and Linux pthreads are required for native execution.

### x86-64

```sh
gcc -O3 -march=native -mno-avx512f -funroll-loops -flto -pthread sieve.c -o sieve
./sieve 5 1
./sieve 5 16
./sieve --size 10000000 5 1
```

### AArch64

```sh
gcc -O3 -mcpu=native -funroll-loops -flto -pthread sieve.c -o sieve
./sieve 5 1
./sieve 5 "$(nproc)"
```

Native AArch64 compatibility has been verified on a Raspberry Pi 4 Model B Rev 1.5 (Cortex-A72, four cores at 1.8 GHz), running Raspberry Pi OS 12.11 (Bookworm) with GCC 12.2.0.

Full bitmap and prime count verification passed with AddressSanitizer and UndefinedBehaviorSanitizer enabled, without source modifications.

AArch64 Docker execution has also been successfully verified on the same Raspberry Pi 4 using the unmodified submission Dockerfile and the official GCC 14 container image. Both single-threaded and four-threaded execution returned the expected prime count of 78,498 on every worker.

## Verification

```sh
gcc -O2 -g -fsanitize=address,undefined -pthread verify.c -o verify
./verify
```

The verifier compares individual candidate flags and prime counts with a simple reference sieve over multiple runtime sizes.

The default sieve size of 1,000,000 produces the expected count of 78,498 primes.

The Dockerfile has also passed the repository's Hadolint check, executed from the repository root:

```sh
tools/hadolint.sh C 6
```

## Output

### x86-64 — Intel Core i9-11900KF

Benchmark results using the official Prime Drag Race benchmark runner on an Intel Core i9-11900KF (8 cores, 16 threads) running Arch Linux.

```text
bilbs84-PrimeChatGPTC;184423;5.00007;1;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTC;1217299;5.00009;8;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTC;1450559;5.00109;16;algorithm=wheel,faithful=yes,bits=1
```

| Threads | Aggregate passes/sec | Passes/sec/thread |
|--------:|---------------------:|------------------:|
| 1 | 36,884.05 | 36,884.05 |
| 8 | 243,455.42 | 30,431.93 |
| 16 | 290,048.51 | 18,128.03 |

Pass rates are based on the benchmark runner's reported results. Displayed durations are rounded. Aggregate pass rates are calculated by multiplying the reported per-thread pass rate by the thread count.

### AArch64 — Raspberry Pi 4

Native benchmark results using GCC 12.2.0.

```text
bilbs84-PrimeChatGPTC;17535;5.000207;1;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTC;49958;5.000239;4;algorithm=wheel,faithful=yes,bits=1
```

| Threads | Aggregate passes/sec | Passes/sec/thread |
|--------:|---------------------:|------------------:|
| 1 | 3,506.85 | 3,506.85 |
| 4 | 9,991.12 | 2,497.78 |

### AArch64 — Raspberry Pi 4 (Docker)

Benchmark results using the official GCC 14 container image.

```text
bilbs84-PrimeChatGPTC;18621;5.000340;1;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTC;44538;5.000329;4;algorithm=wheel,faithful=yes,bits=1
```

| Threads | Aggregate passes/sec | Passes/sec/thread |
|--------:|---------------------:|------------------:|
| 1 | 3,723.95 | 3,723.95 |
| 4 | 8,907.01 | 2,226.75 |

## Licence

BSD 3-Clause. See `LICENSE`.
