# Fortran solution by tjol and Fanch84103

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Algorithm](https://img.shields.io/badge/Algorithm-other-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)
![Bit count](https://img.shields.io/badge/Bits-8-yellowgreen)
![Bit count](https://img.shields.io/badge/Bits-unknown-yellowgreen)

This Fortran solution uses a Fortran 2003 class, unlike solution 1 by johandweber.
There are three versions by tjol:

 * `prime-bitarray`, the most faithful with 1 bit per flag and manual bit
   manipulation. 
 * `prime-8bit`, the fastest with an 8 bit integer per flag. 
 * `prime-logical-array`, which uses an array of `logical`.

and one program by Fanch84103, `prime-fanch84103`, with six 1-bit variants
described below: five of the base algorithm and one segmented sieve (`algorithm=other`).

## Fanch84103's variants

Single-threaded, faithful, 1-bit implementations in modern Fortran (2008/2018), exploring the bit-setting techniques described by GordonBGood (Nim solution 3),
ItalyToast (C# solution 4) and mike-barber (Rust solution 1), written from scratch in Fortran.
The sources are in `fanch84103/`.

### Common design

- A derived type `prime_sieve` holds the whole sieve state; a new instance is created for
  every pass (a local variable of a `block` inside the timing loop). The buffer is an
  `allocatable` array sized at run time from the sieve size.
- Odd numbers only: bit `i` stands for `2*i + 1`. Inverted logic: 0 = prime, 1 = composite.
  Each composite is set **individually** with an `ior` of a **single-bit** mask, starting at
  `p*p`; factors are found by scanning the odd numbers sequentially from 3, up to `sqrt(n)`.
  In the five base variants, all multiples of a factor are struck before the next factor is
  sought (see `extreme-hybrid-block32k` for the exception).
- The buffer is an `integer(int64)` array; the variants that work byte-wise use a byte view
  of the same memory (`c_loc` / `c_f_pointer`, no copy).
- At start-up every variant is validated (stderr): known prime counts from 10 to 10^7, and a
  bit-for-bit comparison against a naive `logical` sieve for irregular sizes (block and kernel
  boundaries, plus random sizes). A variant that fails is not benchmarked. The sieve of the
  last pass is counted and checked against 78498.
- Timer read after every pass; the loop stops as soon as 5 seconds have elapsed.

### Variants

| Label | Technique |
|---|---|
| `bittwiddle` | plain loop over the bit indices, computed single-bit mask |
| `stride8` | byte view: 8 loops per factor, one per bit position, fixed mask, stride of `p` bytes |
| `stride8-block16k` | `stride8` with cache blocking, as GordonBGood's `stride8block-16K`: each factor's pass walks the buffer in 16 KB blocks, running its 8 stride loops inside each block before moving on to the next block |
| `extreme` | the 8 loops fused: 8 single-bit `ior`s per iteration with literal offsets and masks (one generated kernel per `(mod(p,8), mod(p*p/2,8))` pair) |
| `extreme-hybrid` | `extreme` for `p > 129`; for `p <= 129`, "dense" word-wise kernels: 64 strikes cover exactly `p` words, so each chunk of `p` words is struck with literal single-bit `ior`s accumulated in a register. The dense factors are all done first, then the sparse ones, in the same sequential base loop |
| `extreme-hybrid-block32k` | **`algorithm=other`**: the segmented version of `extreme-hybrid`. The buffer is processed in blocks of 32 KB (the L1d size), and in each block the search for factors restarts from 3 and every factor (dense, then sparse) is applied to that block, from `p*p` or from its first multiple in the block. All factors are found in the first block; the later blocks are cleared after the search has ended, so this is not the base algorithm |

In the dense kernels, the first chunk of each factor is struck one bit at a time from `p*p`
(that chunk also holds `p` itself and `p*(p-2)`, ...), then whole chunks, then the tail.

### Generated code

The unrolled kernels in `fanch84103/kernels_generated.f90` were written by
`tools/gen_kernels.f90`, a Fortran program. The generated file is committed and compiled as
is; the generator is not part of the build. To regenerate it:

```
gfortran -o gen_kernels tools/gen_kernels.f90
./gen_kernels fanch84103/kernels_generated.f90 --all-starts
```

The generator contains **no prime numbers and no sieve result**. For the sparse kernels it
emits, for each pair `(m, r)`, the 8 strikes `bytes(o + k*a + c_k) = ior(..., ibset(0_int8, b_k))`
where `c_k` and `b_k` follow from `m = mod(p,8)` and `r = mod(start,8)`. In the base
variants every factor starts at `p*p/2 = 2q(q+1)` (with `p = 2q+1`), so `r` is always 0 or 4
and only those 8 kernels are called. In `extreme-hybrid-block32k` a factor can start at any
bit of a block, so `--all-starts` generates all 32 pairs. For the dense kernels it emits, for
**every odd** `p` from 3 to 129 (the `extreme-hybrid` threshold; composite `p` included,
never called), the 64 single-bit strikes of one chunk. Every composite is still struck by its own single-bit `ior` in the source;
which factors are prime is only discovered at run time by the sieve itself.

Compiler flags for `prime-fanch84103`: `-O3 -march=native -funroll-loops`.

## Run instructions

    make run

`./prime-fanch84103 extreme-hybrid` runs selected variants only.

## Output

    tjol-bits;10847;5.00003624;1;algorithm=base,faithful=yes,bits=1
    tjol-8bit;15269;5.00031376;1;algorithm=base,faithful=yes,bits=8
    tjol-logical;10110;5.00005150;1;algorithm=base,faithful=yes,bits=unknown

`prime-fanch84103` on an Intel Core i9-10885H, Windows 11, gfortran 16.1 (stdout only;
validation messages go to stderr):

    Fanch84103-bittwiddle;10267;5.00024530;1;algorithm=base,faithful=yes,bits=1
    Fanch84103-stride8;14519;5.00025710;1;algorithm=base,faithful=yes,bits=1
    Fanch84103-stride8-block16k;14914;5.00025790;1;algorithm=base,faithful=yes,bits=1
    Fanch84103-extreme;20864;5.00000200;1;algorithm=base,faithful=yes,bits=1
    Fanch84103-extreme-hybrid;46579;5.00005690;1;algorithm=base,faithful=yes,bits=1
    Fanch84103-extreme-hybrid-block32k;61239;5.00005080;1;algorithm=other,faithful=yes,bits=1
