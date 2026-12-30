# Original C++ solution by davepl
# contributed to by Pol Marcet
# updated mark_multiples by davepl

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Optional grouped algorithm](https://img.shields.io/badge/Algorithm-other-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

## How it works

Each worker reserves storage for a C++17 memory resource. Each pass allocates
a fresh, zero-filled bit array from that resource and releases it when done.
The sieve stores one bit per odd number and discovers factors in order,
starting at 3.

The default build finishes marking every odd multiple of a prime from its square
onward before testing the next odd candidate. For each factor below 80,
it marks the prefix up to a 16-byte boundary, then builds a mask for that
factor by stepping one multiple at a time. The mask spans 16 periods so
the compiler can vectorize the sweep. Larger factors use eight individual
bit marks per iteration. Their bit positions repeat every eight hits.

## Run instructions

On macOS or Linux, run `./run.sh`. On Windows, run `.\run.cmd`.
These launchers and the Docker benchmark use `--performance` (`-P`) by
default. They run for five seconds with a limit of 1,000,000. Performance
mode aims to maximize passes per second **per thread**. Using all hardware
threads can give higher total throughput.

- On macOS, the worker count comes from the fastest physical core tier
  (`hw.perflevel0.physicalcpu`, falling back to `hw.physicalcpu`). The
  workers request user-initiated QoS. macOS decides where they run.
- On Linux, the benchmark chooses one allowed logical CPU per physical
  core, using the Intel hybrid P-core list or CPU capacity when available.
  On Windows it selects the highest available processor efficiency class.
  Both request affinity for each worker to avoid sharing SMT siblings.
- If core topology is unavailable, performance mode uses all hardware
  threads, just like a direct run without `-P`.

Use `./run.sh -t 16` to request a specific thread count. An explicit
`-t` or `--threads` overrides automatic selection and placement. Running
`./primes_array` directly with no arguments still uses all hardware
threads. Lowercase `-p` or `--print` prints the primes.

The program returns the prime count on success, which appears as status 162
in a Unix shell for the default limit.

### Optional grouped build

The default is `PRIMECPP_BASE=1` and reports `algorithm=base`. To compare
with the previous implementation, add `-DPRIMECPP_BASE=0` to the compiler
flags. On macOS or Linux you can build a separate executable with this command.

```sh
clang++ -O3 -march=native -mtune=native -pthread -ffast-math -flto -std=c++17 \
  -DPRIMECPP_BASE=0 PrimeCPP_array.cpp -o /tmp/primes_grouped
/tmp/primes_grouped
```

This build reports `algorithm=other`. For factors below 128 it marks the
first 64-byte block immediately, then sweeps the rest of the array in
groups of up to five factors. The launchers and Docker use the base build.

## Output

`./primes_array -P` on an Apple M5 Ultra with 36 physical cores selected 12 workers.

```text
Primes Benchmark (c) 2025 Dave's Garage - https://github.com/davepl/primes
--------------------------------------------------------------------------
Computing primes to 1000000 on 12 threads for 5 seconds.
Passes: 1581900, Threads: 12, Time: 5.00511, Average: 3.16399e-06, Limit: 1000000, Counts: 78498/78498, Valid: Pass

davepl_array_optimized;1581900;5.00511;12;algorithm=base,faithful=yes,bits=1
```

## Performance

### Passes per second per thread

On this Mac, Zig's `no-ht` entry halves the hardware thread count to 18.
C++ `-P` sizes the worker pool for the 12 cores in the fastest tier.
The `-t 18` run matches Zig's worker count.

| Implementation and command | Algorithm | Threads | Passes/s | Passes/s/thread |
| --- | --- | ---: | ---: | ---: |
| Zig solution_3, `./zig-out/bin/PrimeZig -l 91` (no-ht) | base | 18 | 361,291 | 20,072 |
| C++ `./primes_array -P` | base | 12 | 315,271 | 26,273 |
| C++ `./primes_array -t 18` | base | 18 | 441,203 | 24,511 |
| C++ `./primes_array` | base | 36 | 768,295 | 21,342 |
| C++ `/tmp/primes_grouped -P` | other | 12 | 362,816 | 30,235 |

Each row shows the median of five five-second runs at a limit of 1,000,000.
The five commands ran sequentially, rotating the starting command each
round. Rates use the reported passes, elapsed seconds and worker count.
Both C++ builds used Apple Clang 21 and the flags from `run.sh`. Zig used
`zig build -Doptimize=ReleaseFast` with Zig 0.16.0 in `PrimeZig/solution_3`.
Entry 91 selects the one-bit base sieve at revision `476c640`.
Entry numbers can change between revisions.

### All-thread throughput

These measurements compare the sieve implementations at `d55d50a`.
Apple Clang 21 built each version with the flags from `run.sh`. Each binary
ran without arguments on all 36 hardware threads of the same M5 Ultra.
The comparison used all six possible run orders. Each rate is the median
of six five-second runs through 1,000,000. Every run validated 78,498 primes.

| Build | Algorithm | Passes/s | Gain over original |
| --- | --- | ---: | ---: |
| Original at `0bb2aca` | base | 519,034 | — |
| Default, one factor per sweep | base | 767,806 | 47.9% |
| Optional, `-DPRIMECPP_BASE=0` | other | 863,720 | 66.4% |

Completing each factor before the next search cost 11.1% of the grouped
build's throughput on this machine. The best cutoff can vary by CPU.
