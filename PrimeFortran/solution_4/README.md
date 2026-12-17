# Fortran solution by bilbs84 — PrimeChatGPTFortran

A Fortran 2008 implementation of the sieve of Eratosthenes, using a
modulo-30 wheel, a one-bit candidate representation, periodic masks,
and independent OpenMP workers. Developed with ChatGPT generating code
and bilbs84 directing optimisation, benchmarking, verification and review.

This implementation was developed independently of the existing Fortran
entries. Its modulo-30 wheel and grouped periodic marking strategy differ
from the existing entries' reported base-algorithm characteristics.

## Algorithm

Each byte contains the eight candidate bits for residues 1, 7, 11, 13,
17, 19, 23 and 29 modulo 30. A set bit marks a composite. The bitmap size
at the standard inclusive limit is 33,334 bytes. Primes 2, 3 and 5 are
handled separately.

Every pass allocates a new runtime-sized sieve, constructs a 1,001-byte
periodic presieve for 7, 11 and 13 at runtime, tiles it into the bitmap,
and restores those primes. Subsequent factors are discovered from the
bitmap. Small factors have runtime-generated periodic masks; up to four
are combined into a single contiguous array-OR traversal, with segments
bounded by the respective mask wraps. A pending group is flushed before
testing any candidate at or above its earliest factor squared and before
switching to scalar marking. Larger factors mark eight residue streams
from p squared or later, using eight-way unrolling and bounded tails.
No precomputed composite bitmap or cached presieve is reused between passes.

Workers use independent private sieve objects and counters. OpenMP forms
the team before the common monotonic start tick. Each worker stops after
the first complete pass that reaches the shared deadline. The reported
duration uses the latest final-pass completion timestamp; validation and
team teardown are excluded. A barrier separates timed sieve work from
validation. The final prime count is checked for agreement across every
worker, and the standard result must be 78,498.

The sieve, timing loop, pass counts, validation and output are Fortran.
OpenMP and the normal GNU Fortran runtime provide threading and standard
runtime services. Metadata: algorithm=wheel,faithful=yes,bits=1.

## Run instructions

From this directory:

```sh
docker build -t primechatgptfortran .
docker run --rm primechatgptfortran
```

The Debian trixie-slim multi-stage build uses GNU Fortran and a small
glibc-based runtime image with the GNU Fortran and OpenMP libraries. The entrypoint runs five-second tests with one worker, eight
workers if more than eight logical CPUs are available, and all available
CPUs if more than one is available (capped at 256).

The binary is compiled for the build host's CPU, so rebuild the image on
the intended benchmark host. The Makefile selects native architecture
optimisation, link-time optimisation and loop unrolling; AVX-512F is
disabled on x86. No hand-coded architecture-specific instructions are
used. The source is intended for both amd64 and arm64. The container has been
tested on amd64 (Intel Core i9-11900KF); arm64 has not yet been tested.

### Container base image

Alpine 3.24 was tested first, in keeping with the repository's base-image
preference. Although it built and returned the correct prime count, it
showed a severe throughput regression, especially with multiple workers.
A Debian trixie-slim image using GNU Fortran and glibc restored performance
close to native execution.

The following results are aggregate completed passes per second, calculated
from the emitted pass counts and durations. All runs used the same
Intel Core i9-11900KF (8 physical cores, 16 logical CPUs), the same sieve
source and Makefile defaults, and the standard one-million limit. Native
results are from v0.8.0; the container comparison is from v0.9.0, which
changed the output label but not the sieve. Each value is from a single
five-second run per configuration, not a multi-run average.

| Workers | Native Arch Linux | Alpine 3.24 | Debian trixie-slim | Debian / Alpine |
|--------:|------------------:|------------:|-------------------:|----------------:|
| 1 | 34,981.65 | 21,674.85 | 33,484.69 | 1.54x |
| 8 | 277,867.66 | 10,181.66 | 267,748.97 | 26.30x |
| 16 | 328,884.51 | 10,529.97 | 311,580.63 | 29.59x |

Every configuration validated 78,498 primes on every worker. Debian
retained about 95–96% of native throughput and was about 30 times faster
than Alpine at 16 workers. These results motivate the choice of Debian
despite the preferred Alpine base image. The images include different
compiler and library versions, so the measurements establish an
environment-dependent regression, not proof that musl's allocator or
any specific component is responsible. The root cause remains to be
investigated.

### Native execution

Requires GNU Fortran with OpenMP support and make.

```sh
make -j
make test
make test-threads

./sieve 5 1000000 1
./sieve 5 1000000 8
./sieve 5 1000000 16
```

Optional positional arguments are duration in seconds (1–3600),
inclusive sieve limit (0–1,000,000,000) and workers (1–256).
The defaults are five seconds, one million and one worker.
Custom limits can be tested independently of the official benchmark.

The independent verifier compares every integer flag and count to a
full-range reference sieve across 2,049 consecutive limits, 18 period
and prime-square boundary limits, and the full standard-limit bitmap.
It also checks known prime counts through ten million.

For an additional bounds-checked build:

```sh
make clean
make -j FFLAGS="-O0 -g -Wall -Wextra -std=f2008 -fcheck=all -fbacktrace"
make test
make test-threads
make clean
make -j
```

Default algorithm tuning parameters: BULK_THRESHOLD=160, BULK_REPEAT=32,
SCALAR_UNROLL=8, GROUP_SIZE=4 and STREAM_SETUP=2. Rebuild from clean when
changing parameters. GROUP_SIZE=1 disables grouping; BULK_THRESHOLD=0
disables bulk marking; SCALAR_UNROLL=1 uses array slicing. STREAM_SETUP=0,
1 and 2 select progressively optimised stream setup calculations.

## Output

Historical native development results (v0.8.0, before the submission
label change), measured on an Intel Core i9-11900KF running Arch Linux:

```text
PrimeChatGPTFortran-v0.8.0;174909;5.000022057;1;algorithm=wheel,faithful=yes,bits=1
PrimeChatGPTFortran-v0.8.0;350131;5.000020532;2;algorithm=wheel,faithful=yes,bits=1
PrimeChatGPTFortran-v0.8.0;704032;5.000018613;4;algorithm=wheel,faithful=yes,bits=1
PrimeChatGPTFortran-v0.8.0;1389346;5.000027721;8;algorithm=wheel,faithful=yes,bits=1
PrimeChatGPTFortran-v0.8.0;1644445;5.000068192;16;algorithm=wheel,faithful=yes,bits=1
```

The submission output label is now `bilbs84_chatgpt`.
Debian container results on the same system, using the previous output label
and the same default configuration:

```text
bilbs84-PrimeChatGPTFortran;167424;5.000016232;1;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTFortran;1338752;5.000026690;8;algorithm=wheel,faithful=yes,bits=1
bilbs84-PrimeChatGPTFortran;1558192;5.000926971;16;algorithm=wheel,faithful=yes,bits=1
```

Validation is printed to stderr.

## Final submission benchmark

Debian Docker results on Intel Core i9-11900KF:

```text
bilbs84_chatgpt;168466;5.000005765;1;algorithm=wheel,faithful=yes,bits=1
bilbs84_chatgpt;1314706;5.000035625;8;algorithm=wheel,faithful=yes,bits=1
bilbs84_chatgpt;1567681;5.000040468;16;algorithm=wheel,faithful=yes,bits=1
```

Licensed under BSD-3-Clause.
