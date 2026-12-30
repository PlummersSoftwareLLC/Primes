# Original C++ solution by davepl
# contributed to by Pol Marcet
# updated mark_multiples by davepl

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

## How it works

Each worker reserves storage for a C++17 memory resource. Each pass allocates
a fresh, zero-filled bit array from that resource and releases it when done.
The sieve stores one bit per odd number and discovers factors in order,
starting at 3.

For factors below 128, the sieve marks the first 64-byte block immediately so
it can identify the next prime. It combines the marks for up to five factors
when processing later blocks. For larger factors, it marks eight multiples
at a time. Their bit positions repeat every eight hits.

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

## Output

`./run.sh` on an Apple M5 Ultra with 36 physical cores selected 12 workers.

```text
Primes Benchmark (c) 2025 Dave's Garage - https://github.com/davepl/primes
--------------------------------------------------------------------------
Computing primes to 1000000 on 12 threads for 5 seconds.
Passes: 1880106, Threads: 12, Time: 5.00511, Average: 2.66214e-06, Limit: 1000000, Counts: 78498/78498, Valid: Pass

davepl_array_optimized;1880106;5.00511;12;algorithm=base,faithful=yes,bits=1
```

## Performance

### Passes per second per thread

On this Mac, Zig's `no-ht` entry halves the hardware thread count to 18.
C++ `-P` uses the 12 cores in the fastest tier to size its worker pool.
The `-t 18` run matches Zig's worker count.

| Implementation and command | Threads | Passes/s | Passes/s/thread |
| --- | ---: | ---: | ---: |
| Zig solution_3, `./zig-out/bin/PrimeZig -l 91` (no-ht) | 18 | 369,744 | 20,541 |
| C++ solution_5, `./primes_array -P` | 12 | 375,638 | 31,303 |
| C++ solution_5, `./primes_array -t 18` | 18 | 514,811 | 28,601 |

Each row shows the median of six five-second runs at a limit of 1,000,000.
The three commands ran sequentially in all six possible orders. Each rate
uses the reported passes, elapsed seconds and worker count. C++ used Apple
Clang 21 with `run.sh`. Zig used `zig build -Doptimize=ReleaseFast` with
Zig 0.16.0 in `PrimeZig/solution_3`. Entry 91 selects the one-bit base
sieve at revision `476c640`. Entry numbers can change between revisions.

### All-thread throughput

On the same Mac, Apple Clang 21 built each version with the flags from
`run.sh`. The comparison used 20 interleaved runs per version without
arguments. Every run reported 78,498 primes. Rates below are medians of
passes divided by the reported elapsed seconds for each run.

| Cumulative change | Passes per second | Gain over original |
| --- | ---: | ---: |
| Original at `0bb2aca` | 528,470 | — |
| Allocate from worker-local storage | 639,400 | 21.0% |
| Combine small-factor marks in blocks | 773,502 | 46.4% |
| Check the eighth hit to bound each group of sparse writes | 913,248 | 72.8% |
| OR block masks directly into the sieve | 896,072 | 69.5% |

The last row comes from a separate tuning session on an idle machine and is
not comparable to the earlier rows: those runs averaged 36 threads, while
this one medians five interleaved rounds of five seconds each. Within that
session, ORing the mask rows straight into the sieve beat the copy through
a stack buffer by 1.3% in a head-to-head A/B run.

The 64-byte block size, five-factor groups and cutoff of 128 were tuned on
this machine. The best settings may differ on other processors.
