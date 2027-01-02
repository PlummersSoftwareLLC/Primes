# C language solution by Daniel Spångberg and msubra

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Algorithm](https://img.shields.io/badge/Algorithm-wheel-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Faithfulness](https://img.shields.io/badge/Faithful-no-yellowgreen)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

All these implementations are written in C.
The state of the sieve is stored in a C struct (closest to a class in C). 

There are different optimizations:
1of2 - check only odd integers
8of30 - check only integers not divisible by 2, 3, or 5
48of210 - check only integers not divisible by 2, 3, 5, or 7
480of2310 - check only integers not divisible by 2, 3, 5, 7, or 11
5760of30030 - check only integers not divisible by 2, 3, 5, 7, 11, or 13

Only bits corresponding to odd integers are stored.
The inner loop masking is handled in three different ways:
(1) Write each bit corresponding to the multiple of the found prime
(2) Only write every multiple that will be read by the outer loop bit checking (i.e. only write bits corresponding to integers not divisible by 2, 3, or 5 for the 8of30 algorithm.
(3) Write each bit corresponding to the multiple of the found prime in parallel on each thread, taking care to never touch the same word in two different threads. The implementation uses OpenMP (This is the _par versions)

Also, running the sieves in parallel in different threads in an embarrassingly parallel style is tested, also using OpenMP (The _epar versions)


1of2 - Implementation close to the original implementation of Dave.

8of30 - Implementation writing bits in style (1) above

8of30_owrb - Implementation writing bits in style (2)

48of210 - Implementation writing bits in style (1)

48of210_owrb - Implementation writing bits in style (2)

480of2310_owrb - Implementation writing bits in style (2)

5760of30030_owrb - Implementation writing bits in style (2)

1of2_par - Implementation writing bits in style (3)

8of30_par - Implementation writing bits in style (3)

48of210_par - Implementation writing bits in style (3)

480of2310_par - Implementation writing bits in style (3)

5760of30030_par - Implementation writing bits in style (3)

1of2_epar - Implementation writing bits in style (1), embarrassingly parallel

8of30_epar - Implementation writing bits in style (2), embarrassingly parallel

48of210_epar - Implementation writing bits in style (2), embarrassingly parallel

480of2310_epar - Implementation writing bits in style (2), embarrassingly parallel

5760of30030_epar - Implementation writing bits in style (2), embarrassingly parallel

8of30_msubra_extend - Contributed by msubra. An 8-of-30 wheel implementation
with these additional optimizations over the standard 8-of-30 approach:

1. **Fused presieve**: the multiples of the wheel primes 7 to 97 are marked with
   ten periodic masks, each for two or three of those primes. Every mask byte is
   an expression in its primes, which the compiler evaluates. Each pass ORs the
   ten masks together in blocks of 256 bytes into its own newly allocated array,
   so that every byte is written once.

2. **Per-residue marking**: all primes above 97 are found in the sieve. Each has
   its multiples marked from p² on, by a loop that is specialized for p mod 30.
   That makes all bit masks constants, and puts the writes in ascending order,
   so that neighbouring writes often share a cache line. The loop is unrolled
   over 7 wheel turns, which allows it to leave out the multiples of 7 that the
   presieve has already marked. Only the start of a turn is compared with the end
   of the flags: the array has room after them, so the last turn needs no checks.

3. **Run-time patterns** (aarch64 only): the primes from 101 to 227 are marked
   with patterns as well. Every pass finds these primes with the presieve masks,
   builds their patterns in its own memory, and ORs them into the array in blocks
   of 1024 bytes. The per-residue marking then starts after 227. On x86 this did
   not pay off, so there it is left out.

The first two were contributed by ssnozenoszka-code, the third by ddtraveller.
The first two replace the earlier 17017-byte
template and the periodic tiles for primes up to 143, the aligned version of which
was contributed by bilbs84. Leaving out the
multiples of 7 was done before by CokieMiner in PrimeRust/solution_8. Combining
short masks for the primes up to 97 in one sweep was done before by ShortyCM, in
pull request #1129 for that same solution.

Compiled with GCC (uses `#pragma GCC ivdep` for auto-vectorization; Clang uses `#pragma clang loop vectorize(enable)` via the same `VECTORIZE_HINT` macro). Command-line
interface, `custom_atoll`, and oneshot mode adapted from PrimeCPP/solution_5.

## Run instructions
You can use the Dockerfile - but the code (especially the parallel implementations) runs (much) slower in docker.

First compile the code using the compile.sh script. Optimization parameters are at the beginning of the script. All entries including the msubra variant are compiled with gcc.

Then run the code using the run.sh script. (You can change the number of threads in the script, the default runs up to 4 threads on the parallel bit masking and the maximum number of cpus on the embarrassingly parallel implementation).

## Output

On i5-9400 (WSL2, no docker):
```
danielspaangberg_1of2;10000;5.000305;1;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30;15852;5.000120;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_8of30_owrb;17487;5.000032;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210;18425;5.000031;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_owrb;23344;5.000077;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_owrb;27994;5.000026;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_owrb;32872;5.000085;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_1of2_par;20197;5.000203;4;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30_par;24297;5.000176;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_par;27088;5.000170;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_par;28164;5.000065;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_par;29089;5.000059;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_1of2_epar;54939;5.000779;6;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30_epar;99934;5.000653;6;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_epar;132728;5.001278;6;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_epar;159456;5.000567;6;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_epar;187042;5.002346;6;algorithm=wheel,faithful=yes,bits=1
```

On i5-9400 (Docker / WSL2):
```
danielspaangberg_1of2;9692;5.000474;1;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30;14777;5.000164;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_8of30_owrb;9639;5.000136;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210;17084;5.000198;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_owrb;12707;5.000190;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_owrb;15219;5.000246;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_owrb;17836;5.000029;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_1of2_par;9024;5.000498;4;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30_par;10109;5.000448;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_par;10598;5.000019;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_par;10817;5.000096;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_par;11009;5.000264;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_1of2_epar;54120;5.002285;6;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30_epar;53375;5.002453;6;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_epar;69328;5.010508;6;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_epar;81199;5.003292;6;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_epar;90976;5.002068;6;algorithm=wheel,faithful=yes,bits=1
```

On Raspberry Pi 4b (2GHz, ARM64):
```
danielspaangberg_1of2;3150;5.000062;1;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30;4711;5.000430;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_8of30_owrb;6348;5.000481;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210;5550;5.000757;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_owrb;7761;5.000091;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_owrb;9065;5.000311;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_owrb;10191;5.000020;1;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_1of2_par;6907;5.000622;4;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30_par;7629;5.000126;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_par;8654;5.000219;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_par;9420;5.000243;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_par;9434;5.000104;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_1of2_epar;10524;5.002370;4;algorithm=base,faithful=yes,bits=1
danielspaangberg_8of30_epar;16896;5.001638;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_48of210_epar;19032;5.001211;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_480of2310_epar;19070;5.001330;4;algorithm=wheel,faithful=yes,bits=1
danielspaangberg_5760of30030_epar;19314;5.001127;4;algorithm=wheel,faithful=yes,bits=1
```

### msubra_8of30_extend — fused presieve and per-residue marking

Docker images built from this Dockerfile, before and after the change, on an
Intel Core i9-14900HX (Docker Engine under WSL 2, GCC 13.3). Medians of three
alternating five-second runs, in passes per second over all threads.

| Threads | Before | After | Improvement |
|--------:|-------:|------:|------------:|
| 1 | 36,484 | 69,855 | +91.5% |
| 32 | 360,031 | 751,825 | +108.8% |

```text
msubra_8of30_extend;349296;5.00027;1;algorithm=wheel,faithful=yes,bits=1
msubra_8of30_extend;3763230;5.00546;32;algorithm=wheel,faithful=yes,bits=1
```

The sections below precede this change.

#### Run-time patterns on aarch64

Docker images built from this Dockerfile (GCC 13.3), without and with the run-time
patterns, on an NVIDIA DGX Spark (10 Cortex-X925 and 10 Cortex-A725 cores). Medians
of three alternating five-second runs, in passes per second over all threads. The
single thread was pinned to a Cortex-X925 core.

| Threads | Without | With | Improvement |
|--------:|--------:|-----:|------------:|
| 1 | 31,800 | 38,640 | +21.5% |
| 20 | 515,236 | 575,496 | +11.7% |

The patterns are tuned for the Cortex-X925 and a limit of 1,000,000. On a single
Cortex-A725 core they are 3% slower than without. On the Cortex-X925 they are 15%
slower at a limit of 100,000, 12% faster at 10 million and 10% faster at 100 million.

```text
msubra_8of30_extend;193239;5.00108;1;algorithm=wheel,faithful=yes,bits=1
msubra_8of30_extend;2878538;5.00121;20;algorithm=wheel,faithful=yes,bits=1
```

### msubra_8of30_extend — aligned small-factor marking

Native Linux comparison on a shared Intel Xeon Platinum 8573C environment
(9 visible logical CPUs, GCC 14.2.0, the flags from `compile.sh`).
Three alternating five-second runs per build and thread count; median
aggregate passes per second (not divided by thread count).

| Threads | Original | Aligned tile | Improvement |
|--------:|---------:|-------------:|------------:|
| 1 | 17,324 | 19,116 | +10.3% |
| 8 | 81,937 | 89,744 | +9.5% |

These are native measurements from a shared environment, not Docker or
dedicated-hardware results. All benchmark runs validated the prime count.

### Aligned small-factor marking — Intel Core i9-11900KF

Native Arch Linux, 8 physical cores / 16 logical CPUs.
Both builds use the compiler flags from `compile.sh`.
Median aggregate passes per second over three alternating
five-second runs per configuration.

| Threads | Original | Optimised | Improvement |
|--------:|---------:|----------:|------------:|
| 1 | 34,277.49 | 36,718.29 | +7.12% |
| 8 | 271,871.69 | 289,481.30 | +6.48% |
| 16 | 274,787.02 | 307,957.60 | +12.07% |

Docker results on the same i9-11900KF, one run per configuration:

```text
msubra_8of30_extend;180062;5.00011;1;algorithm=wheel,faithful=yes,bits=1
msubra_8of30_extend;1419808;5.00018;8;algorithm=wheel,faithful=yes,bits=1
msubra_8of30_extend;1517501;5.00068;16;algorithm=wheel,faithful=yes,bits=1
```

### msubra_8of30_extend — original implementation (historical Docker results)

These results precede the aligned small-factor marking optimization.

Medians of three alternating rounds (forward / reversed / forward) run from the
Docker image. All entries compiled with gcc inside the image.

---

#### macOS — Intel i9-9980HK @ 2.40 GHz, Coffee Lake, AVX2, 16 logical / 8 physical cores (Docker Desktop Linux VM)

Multi-threaded runs use 16 threads.

| Entry | Threads | R1 (fwd) | R2 (rev) | R3 (fwd) | Median |
|---|---|---|---|---|---|
| `msubra_8of30_extend` | 1 | 66,969 | 66,073 | 64,962 | **66,073** |
| `danielspaangberg_8of30` | 1 | 10,651 | 10,208 | 10,424 | **10,424** |
| `danielspaangberg_8of30_owrb` | 1 | 12,234 | 11,868 | 12,040 | **12,040** |
| `danielspaangberg_480of2310_owrb` | 1 | 12,686 | 13,108 | 13,192 | **13,108** |
| `danielspaangberg_5760of30030_owrb` | 1 | 16,157 | 16,270 | 13,039 | **16,157** |
| `msubra_8of30_extend` | 16 | 425,391 | 360,352 | 428,091 | **425,391** |
| `danielspaangberg_8of30_epar` | 16 | 64,685 | 71,375 | 82,757 | **71,375** |
| `danielspaangberg_5760of30030_epar` | 16 | 111,228 | 126,629 | 132,209 | **126,629** |

Single-threaded: msubra_8of30_extend scores 66,073 passes vs 10,424 for
danielspaangberg_8of30 (**+534%**) and 12,040 for danielspaangberg_8of30_owrb (**+449%**).

Multi-threaded at 16 threads: msubra_8of30_extend scores 425,391 passes vs 71,375 for
danielspaangberg_8of30_epar (**+496%**) and 126,629 for danielspaangberg_5760of30030_epar (**+236%**).

---

#### Linux — Intel Xeon X5650 @ 2.67 GHz, Westmere, SSE4.2 only, 24 logical / 12 physical cores (Docker on bare metal)

Multi-threaded runs use 24 threads.

| Entry | Threads | R1 (fwd) | R2 (rev) | R3 (fwd) | Median |
|---|---|---|---|---|---|
| `msubra_8of30_extend` | 1 | 44,579 | 44,578 | 44,592 | **44,579** |
| `danielspaangberg_8of30` | 1 | 8,709 | 8,681 | 8,692 | **8,692** |
| `danielspaangberg_8of30_owrb` | 1 | 9,804 | 9,795 | 9,795 | **9,795** |
| `danielspaangberg_480of2310_owrb` | 1 | 15,662 | 15,650 | 15,649 | **15,650** |
| `danielspaangberg_5760of30030_owrb` | 1 | 18,414 | 18,484 | 18,430 | **18,430** |
| `msubra_8of30_extend` | 24 | 475,039 | 474,117 | 473,771 | **474,117** |
| `danielspaangberg_8of30_epar` | 24 | 86,675 | 86,321 | 86,361 | **86,361** |
| `danielspaangberg_5760of30030_epar` | 24 | 218,312 | 219,086 | 218,628 | **218,628** |

Single-threaded: msubra_8of30_extend scores 44,579 passes vs 8,692 for
danielspaangberg_8of30 (**+413%**) and 9,795 for danielspaangberg_8of30_owrb (**+355%**).

Multi-threaded at 24 threads: msubra_8of30_extend scores 474,117 passes vs 86,361 for
danielspaangberg_8of30_epar (**+449%**) and 218,628 for danielspaangberg_5760of30030_epar (**+117%**).

The smaller single-threaded gain on the Xeon X5650 vs the Coffee Lake is expected: Westmere (2010)
supports only SSE4.2 (128-bit SIMD). The wide-tile OR loop processes 256 bits per cycle on AVX2
vs 128 bits on SSE4.2, roughly halving the vectorization benefit. The algorithmic gain is consistent
across both platforms.
