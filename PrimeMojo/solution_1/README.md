# Mojo solution by Evan Lucas-Currie and Ashley Manraj

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Algorithm](https://img.shields.io/badge/Algorithm-wheel-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Faithfulness](https://img.shields.io/badge/Faithful-no-yellowgreen)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)
![Bit count](https://img.shields.io/badge/Bits-8-yellowgreen)

The solution follows the base algorithm and stays faithful with differing flag_storage approaches:
* 1bit - This is my attempt to make it 1:1 with the video that Dave has on youtube.
* 8bit - Here we use a boolean array which is 8bits per boolean and we simplify the logic by cutting back some calculations.
* Additionally we have two metaprogramming examples for the same solution which use statically sized arrays.

## `primesieve.mojo` by Evan Lucas-Currie

This file contains the four implementations described above.

## `primesieve_wheel.mojo` by Ashley Manraj

An 8-of-30 wheel with 1 bit for each candidate, single-threaded and multi-threaded, without dependencies other than the standard library.

1. **Presieve with SIMD.** The multiples of a prime p repeat every p bytes. At run time, each sieve composes the patterns for the primes 7 to 89 from the primes themselves, and combines them into patterns for 2 or 3 primes. One pass then ORs all patterns in registers and writes each 64-byte block once. Patterns for pairs of primes are an idea from `cokieminer-sieve` in Rust solution_8.
2. **Small factors with SIMD.** All other factors are found in the sieve. Up to 113 they are marked with the same kernel, one pattern for each factor.
3. **Larger factors, only useful multiples.** For a factor p, only the multiples p * q are marked where q has no prime factor below 90, from the byte of p upward. The presieve has already marked all others. The values of q are read from the sieve itself after the presieve. For a sieve size of 1,000,000 this is about 36,900 single writes, and about 63,100 if only the multiples of 2, 3, 5 and 7 are skipped.

The struct `WheelSieve` holds the full state. Each pass creates a new one and allocates its memory at run time. In the multi-threaded version, each thread makes complete sieves of its own. The threads are started with `pthread_create`, because `parallelize` is not in the Mojo standard library.

| | `primesieve.mojo` | `primesieve_wheel.mojo` |
|---|---|---|
| Algorithm | base | wheel (2, 3, 5), presieve (7 to 89) |
| Candidates stored | odd numbers | 8 of each 30 numbers |
| Memory for the flags | 62.5 KB (1 bit), 500 KB (8 bit) | 33 KB, plus 59 KB of working memory for patterns and lists |
| Marking | one flag at a time | SIMD for factors up to 113, then one flag at a time |
| Threads | 1 | 1, and one for each logical core |

`primesieve_wheel --validate` compares more than 70,000 sieve sizes and each flag up to 1,100,000 with a simple reference sieve, and checks the known counts for the powers of 10 up to 1,000,000,000. The Docker build runs it.

## Run instructions
```
docker build -f Dockerfile -t mojosieve .
docker run --rm -it mojosieve
```

## Output

### `primesieve.mojo` on an M2 Pro Mac, before the move to Mojo 1.3.0

```
ELucasCurrie_1bit_meta;2175;5.0;1;algorithm=base,faithful=no,bits=1
ELucasCurrie_8bit_meta;14225;5.0;1;algorithm=base,faithful=no,bits=8
ELucasCurrie_1bit;6681;5.0;1;algorithm=base,faithful=yes,bits=1
ELucasCurrie_8bit;15633;5.0;1;algorithm=base,faithful=yes,bits=8
```

### `primesieve_wheel.mojo` on an M1 Max Mac (8 performance and 2 efficiency cores), Mojo 1.3.0

```
a-manraj-infrastream_wheel_simd;234177;5.000017;1;algorithm=wheel,faithful=yes,bits=1
a-manraj-infrastream_wheel_simd_parallel;1715534;5.00009;10;algorithm=wheel,faithful=yes,bits=1
```

### `primesieve_wheel.mojo` in Docker on an AMD EPYC 9V74 (GitHub-hosted runner, 4 logical cores)

```
a-manraj-infrastream_wheel_simd;190150;5.000022725;1;algorithm=wheel,faithful=yes,bits=1
a-manraj-infrastream_wheel_simd_parallel;417550;5.000032927;4;algorithm=wheel,faithful=yes,bits=1
```
