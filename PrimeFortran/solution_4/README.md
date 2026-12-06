# Fortran solution by Fanch84103

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

A single-threaded, faithful, 1-bit implementation of the base algorithm in modern Fortran
(2008/2018), exploring the bit-setting techniques described by GordonBGood (Nim solution 3),
ItalyToast (C# solution 4) and mike-barber (Rust solution 1), written from scratch in Fortran.
It differs from solution 2 (tjol), which uses one plain clearing loop per variant.

## Common design

- A derived type `prime_sieve` holds the whole sieve state; a new instance is created for
  every pass (a local variable of a `block` inside the timing loop). The buffer is an
  `allocatable` array sized at run time from the sieve size.
- Odd numbers only: bit `i` stands for `2*i + 1`. Inverted logic: 0 = prime, 1 = composite.
  Each composite is set **individually** with an `ior` of a **single-bit** mask, starting at
  `p*p`; factors are found by scanning the odd numbers sequentially from 3, up to `sqrt(n)`.
- The buffer is an `integer(int64)` array; the variants that work byte-wise use a byte view
  of the same memory (`c_loc` / `c_f_pointer`, no copy).
- At start-up every variant is validated (stderr): known prime counts from 10 to 10^7, and a
  bit-for-bit comparison against a naive `logical` sieve for irregular sizes (block and kernel
  boundaries, plus random sizes). A variant that fails is not benchmarked. The sieve of the
  last pass is counted and checked against 78498.
- Timer read after every pass; the loop stops as soon as 5 seconds have elapsed.

## Variants

| Label | Technique |
|---|---|
| `bittwiddle` | plain loop over the bit indices, computed single-bit mask |
| `stride8` | byte view: 8 loops per factor, one per bit position, fixed mask, stride of `p` bytes |
| `stride8-block16k` | `stride8` applied block by block (16 KB); the base loop restarts from 3 in each block |
| `extreme` | the 8 loops fused: 8 single-bit `ior`s per iteration with literal offsets and masks (32 generated kernels, one per `(mod(p,8), mod(start,8))` pair) |
| `extreme-hybrid` | `extreme` for `p > 129`; for `p <= 129`, "dense" word-wise kernels: 64 strikes cover exactly `p` words, so each chunk of `p` words is struck with literal single-bit `ior`s accumulated in a register |
| `extreme-hybrid-block32k` | `extreme-hybrid` applied block by block (32 KB = L1d); in each block the base loop restarts from 3 (dense factors, then sparse ones) |

In the dense kernels, the first chunk of each factor is struck one bit at a time from `p*p`
(that chunk also holds `p` itself and `p*(p-2)`, ...), then whole chunks, then the tail.

### Generated code

The unrolled kernels are produced at build time by `tools/gen_kernels.f90` (a Fortran
program, run by the Makefile) into `src/kernels_generated.f90`. The generator contains **no
prime numbers and no sieve result**: for the sparse kernels it emits, for each pair
`(m, r)`, the 8 strikes `bytes(o + k*a + c_k) = ior(..., ibset(0_int8, b_k))` where `c_k` and
`b_k` follow from `m` and `r`; for the dense kernels it emits, for **every odd** `p` from 3 to
193 (composite `p` included, never called), the 64 single-bit strikes of one chunk. Every
composite is still struck by its own single-bit `ior` in the source; which factors are prime
is only discovered at run time by the sieve itself.

## Run instructions

With Docker:

```
docker build -t primes-fortran-4 .
docker run --rm primes-fortran-4
```

Without Docker (gfortran with Fortran 2018 support, GNU make):

```
make
./primes                      # all variants
./primes extreme-hybrid       # selected variants only
```

Compiler flags: `-O3 -march=native -funroll-loops`.

## Output

Intel Core i9-10885H, Windows 11, gfortran 16.1 (stdout only; validation messages go to stderr):

```
Fanch84103-bittwiddle;11099;5.00006080;1;algorithm=base,faithful=yes,bits=1
Fanch84103-stride8;15048;5.00028550;1;algorithm=base,faithful=yes,bits=1
Fanch84103-stride8-block16k;17849;5.00011900;1;algorithm=base,faithful=yes,bits=1
Fanch84103-extreme;21028;5.00005020;1;algorithm=base,faithful=yes,bits=1
Fanch84103-extreme-hybrid;50289;5.00006690;1;algorithm=base,faithful=yes,bits=1
Fanch84103-extreme-hybrid-block32k;61654;5.00000060;1;algorithm=base,faithful=yes,bits=1
```

For comparison, `tjol-8bit` (solution 2) makes about 8 800 passes on the same machine.

## License

BSD 3-Clause.
