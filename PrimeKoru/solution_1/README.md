# Koru solution by denstad

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

[faithful.k](faithful.k) implements a single-threaded Sieve of Eratosthenes
in [Koru](https://korulang.org). The program reads the inclusive limit from
the command line. Docker supplies 1,000,000 by default.

## Run instructions

From this directory, run

```sh
docker build -t primekoru .
docker run --rm primekoru
```

For a small check, `docker run --rm primekoru 49` should report 15 primes.
Both runs take at least five seconds. The build compiles the pinned Koru
source with Zig 0.15.2 and copies the executable into the runtime image.

## Output

An example from a native Apple M2 Pro run of the same source with
`koruc build faithful.k -OReleaseFast` and `./a.out 1000000` follows.
The pass count and elapsed time vary.

Standard output

```text
denstad_koru;87965;5.000002459;1;algorithm=base,faithful=yes,bits=1
```

Standard error

```text
prime count: 78498
```

## What each pass does

The Koru loop reads the monotonic clock, creates a fresh heap-backed
`Field` sized from the argument, runs the sieve, frees the field and
increments the pass count. The field owns all candidate bits. Bit i
represents 2i + 1. We skip 1 and count 2 separately. After timing, a fresh
pass through the same sieve supplies the count printed on standard error.

The source tests successive odd candidates through the square root of the
limit. For each surviving p = 2i + 1, the bit index of p squared is
2i(i + 1). A step of p bits advances by 2p integers.

## How marking is compiled

Koru emits Zig. The standard library's
[mark-multiples transform](https://github.com/korulang/koru/blob/bca98d7beb6c356bbff3d38cb55957bfdac521c3/koru_std/field.kz#L554-L695)
[originated in sieve work](https://github.com/korulang/koru/commit/2c748da24d0fc9f263dc57dbdfae0528f5064a77).
It specializes the odds-only representation. The generated dispatch table
includes **every odd stride from 3 through 127**, including 9 and 27.
The sieve determines which strides are used at runtime.

For those strides, the marker ORs precomputed masks across the whole field
and restores the factor's own bit. It can revisit multiples below p squared.
Each such composite has a smaller prime factor and was already crossed out.
For larger strides the marker starts at the supplied bit index and uses
byte operations. When the field exceeds the reported L1 data cache size,
the library alternates sweep direction. No prime list or completed sieve
is supplied to the program.

To inspect the generated code in the build stage, run

```sh
docker build --target build -t primekoru-build .
docker run --rm primekoru-build grep -nE 'new_heap_event.handler|sieve_event.handler|free_event.handler|__mm_disp_|t\[27\]' /work/output_emitted.zig
```

For example, the generated call and one dispatch entry are

```zig
__mm_disp_23_5(__mf.data, 2 * i * (i + 1), 2 * i + 1, bits - 1, __mf.mm_rev);
t[27] = __mm_23_5_27;
```

The numeric suffixes identify the source location. The generated loop calls
the [heap constructor](https://github.com/korulang/koru/blob/bca98d7beb6c356bbff3d38cb55957bfdac521c3/koru_std/field.kz#L278-L299)
inside the timed branch on every pass.
