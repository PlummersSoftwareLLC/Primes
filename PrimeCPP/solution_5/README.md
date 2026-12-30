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
Both scripts build the program and run it without arguments. The default
benchmark uses all hardware threads for five seconds with a limit of 1,000,000.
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

`./primes_array` without arguments on an Apple M5 Ultra produced this run.

```text
Primes Benchmark (c) 2025 Dave's Garage - https://github.com/davepl/primes
--------------------------------------------------------------------------
Computing primes to 1000000 on 36 threads for 5 seconds.
Passes: 3855225, Threads: 36, Time: 5.00903, Average: 1.29928e-06, Limit: 1000000, Counts: 78498/78498, Valid: Pass

davepl_array_optimized;3855225;5.00903;36;algorithm=base,faithful=yes,bits=1
```

## Performance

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
