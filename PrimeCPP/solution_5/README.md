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
Both scripts build the program and run it without arguments. The default
benchmark uses all hardware threads for five seconds with a limit of 1,000,000.
The program returns the prime count on success, which appears as status 162
in a Unix shell for the default limit.

## Output

`./run.sh` on an Apple Silicon Mac with 36 hardware threads produced this run.

```text
Primes Benchmark (c) 2025 Dave's Garage - https://github.com/davepl/primes
--------------------------------------------------------------------------
Computing primes to 1000000 on 36 threads for 5 seconds.
Passes: 4585706, Threads: 36, Time: 5.01037, Average: 1.09261e-06, Limit: 1000000, Counts: 78498/78498, Valid: Pass

davepl_array_optimized;4585706;5.01037;36;algorithm=base,faithful=yes,bits=1
```

## Performance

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
