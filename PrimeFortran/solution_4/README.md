# Fortran solution by Fanch84103

![Algorithm](https://img.shields.io/badge/Algorithm-other-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

A single-threaded, faithful, 1-bit **segmented** sieve in modern Fortran (2008/2018). It is
labelled `algorithm=other` because the buffer is processed block by block, and in each block
the search for factors restarts from 3 and every factor is applied to that block. All factors
are found in the first block; the later blocks are cleared after the search has ended.

My base-algorithm variants (`bittwiddle`, `stride8`, `stride8-block16k`, `extreme`,
`extreme-hybrid`) are entries of [solution 2](../solution_2/README.md). This one is the
segmented version of `extreme-hybrid`.

## Design

- A derived type `prime_sieve` holds the whole sieve state; a new instance is created for
  every pass (a local variable of a `block` inside the timing loop). The buffer is an
  `allocatable` array sized at run time from the sieve size.
- Odd numbers only: bit `i` stands for `2*i + 1`. Inverted logic: 0 = prime, 1 = composite.
  Each composite is set **individually** with an `ior` of a **single-bit** mask, starting at
  `p*p` (or at the first multiple of `p` in the block).
- The buffer is an `integer(int64)` array, processed in blocks of 32 KB (the L1d size). In
  each block:
  - factors `p <= 129` use "dense" word-wise kernels: 64 strikes cover exactly `p` words, so
    each chunk of `p` words is struck with literal single-bit `ior`s accumulated in a
    register. The first chunk of a factor is struck one bit at a time from `p*p` (that chunk
    also holds `p` itself and `p*(p-2)`, ...), the tail one bit at a time;
  - larger factors use "sparse" kernels on a byte view of the same memory (`c_loc` /
    `c_f_pointer`, no copy): 8 single-bit `ior`s per iteration with literal offsets and
    masks, one kernel per `(mod(p,8), mod(start,8))` pair.
- At start-up the sieve is validated (stderr): known prime counts from 10 to 10^7, and a
  bit-for-bit comparison against a naive `logical` sieve for irregular sizes (block and kernel
  boundaries, plus random sizes). If it fails, nothing is benchmarked. The sieve of the last
  pass is counted and checked against 78498.
- Timer read after every pass; the loop stops as soon as 5 seconds have elapsed.

## Generated code

The unrolled kernels in `src/kernels_generated.f90` were written by `tools/gen_kernels.f90`,
a Fortran program. The generated file is committed and compiled as is; the generator is not
part of the build. To regenerate it:

```
gfortran -o gen_kernels tools/gen_kernels.f90
./gen_kernels src/kernels_generated.f90 --all-starts
```

The generator contains **no prime numbers and no sieve result**. For the sparse kernels it
emits, for each pair `(m, r)`, the 8 strikes `bytes(o + k*a + c_k) = ior(..., ibset(0_int8, b_k))`
where `c_k` and `b_k` follow from `m = mod(p,8)` and `r = mod(start,8)`; a factor can start
at any bit of a block, so `--all-starts` generates all 32 pairs. For the dense kernels it
emits, for **every odd** `p` from 3 to 129 (composite `p` included, never called), the 64
single-bit strikes of one chunk. Every composite is still struck by its own single-bit `ior`
in the source; which factors are prime is only discovered at run time by the sieve itself.

## Run instructions

With Docker:

```
docker build -t primes-fortran-4 .
docker run --rm primes-fortran-4
```

Without Docker (gfortran with Fortran 2018 support, GNU make):

```
make
./primes
```

Compiler flags: `-O3 -march=native -funroll-loops`.

## Output

Intel Core i9-10885H, Windows 11, gfortran 16.1 (stdout only; validation messages go to stderr):

```
Fanch84103-extreme-hybrid-block32k;61239;5.00005080;1;algorithm=other,faithful=yes,bits=1
```

## License

BSD 3-Clause.
