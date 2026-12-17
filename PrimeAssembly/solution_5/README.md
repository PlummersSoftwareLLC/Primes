# Assembly solution by bilbs84 — PrimeChatGPTASM

![Algorithm](https://img.shields.io/badge/Algorithm-wheel-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)

An independently developed x86-64 NASM wheel sieve by bilbs84, using AVX2 and POPCNT. Developed with ChatGPT generating assembly code and bilbs84 directing optimisation, benchmarking and testing. The sieve and benchmark controller are assembly; libc provides allocation, monotonic timing, POSIX threads and output. The C verifier is not part of the benchmark executable.

## Algorithm

A modulo-30 wheel stores eight candidate residues in each byte. Each pass allocates fresh private sieve state at a runtime-supplied limit, generates a periodic presieve for 7, 11 and 13, and discovers remaining primes at runtime. Smaller primes use grouped periodic masks combined with AVX2; larger primes use unrolled scalar marking streams. The default build uses three grouped masks, a SIMD threshold of 224 and vector unroll setting 4. No AVX-512 instructions are required.

Workers have private sieve state and counters, a shared start gate and monotonic deadline. The final sieve count from each worker is checked for agreement, and the standard limit of one million must yield 78,498 primes. Counts are reported on stderr and benchmark records on stdout.

## Run instructions

Requires Linux amd64 with AVX2 and POPCNT, NASM, a C compiler and make. The current implementation requires these CPU instruction sets in addition to the amd64 architecture.

```sh
make
make test
./sieve 5 1000000 1
./sieve 5 1000000 8
./sieve 5 1000000 16
```

The arguments are duration in whole seconds, inclusive sieve limit and thread count (1–256). The independent verifier compares candidate bits and counts against a reference sieve at 19 limits.

```sh
docker build -t primechatgptasm .
docker run --rm primechatgptasm
```

The container runs one thread, eight threads when more than eight CPUs are available, and the available CPU count (capped at 256). Each benchmark runs for at least five seconds. The container uses Debian trixie-slim with glibc in both build and runtime stages. Native and Docker measurements are not directly interchangeable.

### Base image selection

Both Alpine and Debian builds were tested with the same assembly implementation.
Five paired five-second runs on the i9-11900KF (Alpine followed by Debian in each
round) produced the following median total pass counts:

| Workers | Alpine (musl) | Debian (glibc) |
|--------:|--------------:|---------------:|
| 1       | 146,523       | 180,791        |
| 8       | 448,583       | 1,392,283      |
| 16      | 421,308       | 1,655,965      |

The figures are an observed image/runtime comparison, not an attribution of the
entire difference to any one libc function. Debian is proposed as an exception
to the preferred Alpine base because of the measured performance difference,
subject to maintainer approval.

## Output

Example output from the Debian container on an Intel Core i9-11900KF
(8 cores, 16 threads), Arch Linux:

```text
bilbs84-PrimeChatGPTASM;192502;5.000038567;1;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTASM;1441074;5.000080407;8;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTASM;1654330;5.000142973;16;algorithm=wheel,faithful=yes,bits=1
```

The prime count (78,498) for each run is printed to stderr.

Licensed under BSD-3-Clause.
