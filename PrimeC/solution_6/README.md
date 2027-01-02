# C solution by ddtraveller

![Algorithm](https://img.shields.io/badge/Algorithm-wheel-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

A sieve of Eratosthenes on a wheel of 30, with one bit per candidate. Only numbers that are not divisible by 2, 3 or 5 are stored, so 1,000,000 numbers take 33,334 bytes.

## How it works

1. **Patterns for small primes.** In this layout the multiples of a prime `p` repeat every `p` bytes. Patterns for the primes 7 to 97 are composed from those primes by macros that the compiler evaluates, in 11 pairs. They are all combined 1024 bytes at a time, so the bitmap is walked once instead of once per prime.
2. **Patterns for primes found at run time (aarch64 only).** On Arm this continues up to 227. The primes above 97 are found in the sieve, and their patterns are built again in every pass.
3. **Scatter for larger primes.** All 8 residues are marked in one loop, with constant masks. Multiples of 7 are left out, as stage 1 has marked them.

All primes known in advance are below 100, without gaps. Every pass allocates a new bitmap of exactly `limit / 30 + 1` bytes and computes the whole sieve in it. Passes share only the constant patterns of the known primes.

The tuning values differ by architecture because the measurements did: run-time patterns made the sieve faster on a Cortex-X925, and about 3% slower on an Intel Core Ultra 7 155H.

### Credits

- msubra and bilbs84 (`PrimeC/solution_2`): patterns for factors found at run time.
- CokieMiner (`PrimeRust/solution_8`): leaving out multiples of 7.
- ShortyCM (#1129) and ssnozenoszka-code (#1135): compile-time patterns for all primes below 100, combined in one sweep. #1135 also enters a 7-turn loop at the square of the prime.

### Background

The sources behind the design, with the effect of each change, are in a public NotebookLM notebook (needs a Google sign-in): [Fast prime sieves: the math and the programming](https://notebooklm.google.com/notebook/f18f24db-575b-40b6-bf37-7d3830974830).

## Run instructions

With Docker:

```bash
docker build -t primes-c-6 .
docker run --rm primes-c-6
```

Without Docker, with GCC on Linux:

```bash
gcc -O3 -march=native -std=gnu11 -o sieve sieve.c -lm -pthread
./sieve          # benchmark: 1 thread, then all CPUs
./sieve --test   # compare every number with a plain sieve, for 3,378 limits
```

`-march=native` builds for the CPU of the build machine, so build it where you run it.

## Testing

**The AVX-512 code has not been tested on real AVX-512 hardware.** It is compiled in when the CPU supports AVX-512F and AVX-512BW. It passes `--test` in Intel's SDE emulator, which shows that its results are right, but says nothing about its speed.

`--test` also passes with the AVX2 build, a generic x86-64 build, the aarch64 build, and builds with AddressSanitizer and UndefinedBehaviorSanitizer.

## Output

All output below is from the Docker image, three runs each.

Intel Core Ultra 7 155H (AVX2, 22 threads), Docker Desktop on Windows 11:

```text
ddtraveller_fused;248335;5.000196;1;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;1276887;5.001655;22;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;257110;5.000107;1;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;1266810;5.000701;22;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;260818;5.000278;1;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;1276939;5.000518;22;algorithm=wheel,faithful=yes,bits=1
```

NVIDIA DGX Spark (Cortex-X925 and Cortex-A725, 20 threads), Linux:

```text
ddtraveller_fused;192596;5.000279;1;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;2986175;5.000240;20;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;191176;5.000273;1;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;2988943;5.000298;20;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;192520;5.000166;1;algorithm=wheel,faithful=yes,bits=1
ddtraveller_fused;2988905;5.000294;20;algorithm=wheel,faithful=yes,bits=1
```

For comparison, `msubra_8of30_extend` from `PrimeC/solution_2` at commit 05bc9c9, one thread, medians:

| Machine | `msubra_8of30_extend` | This solution | Ratio |
| --- | ---: | ---: | ---: |
| Core Ultra 7 155H, `gcc:15` container, 5-second runs | 30,246 passes/s | 51,420 passes/s | 1.70 |
| Cortex-X925, `gcc:15` container pinned to one core, 2-second runs (this solution: 5 seconds) | 20,211 passes/s | 39,207 passes/s | 1.94 |
