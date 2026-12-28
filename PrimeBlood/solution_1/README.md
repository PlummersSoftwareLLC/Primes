# Blood solution by alexziskind1

This single-threaded Sieve of Eratosthenes uses one byte per odd candidate.
Index `i` represents `2 * i + 1`. A set byte marks a composite or 1.
The count includes 2 separately.

Each pass allocates a new `Sieve` and a zero-filled vector sized from the
inclusive limit. At one million the vector holds 500,000 bytes. To keep
writes local, the sieve visits this vector in 64 KiB blocks. In each block
it scans odd factors from 3 while their squares fit below the block's upper
bound. The sieve itself identifies prime factors. Marking starts at the
factor's square or the first odd multiple in the block, whichever is later.
The inner loop marks eight successive odd multiples individually and finishes
the remainder one at a time.

Blood implements the sieve, monotonic timer, pass counting and reporting.
Each pass returns the complete sieve. The timer stops after the first pass
that reaches five seconds. Only then does the program count the primes in
the final sieve and check for 78,498. A mismatch returns a nonzero status.

Tags are `algorithm=base,faithful=yes,bits=8`.

## Run instructions

### Docker

From this directory, run

```sh
docker build -t primeblood .
docker run --rm primeblood
```

From the repository root, the standard runner is

```sh
make DIRECTORY=PrimeBlood/solution_1
```

The Ubuntu 24.04 build uses distribution Clang and the glibc required by
[Blood's Linux releases](https://github.com/anomalyco/blood/tree/v0.0.26#get-started).
For a cold build, allow 16 GiB of RAM for Docker. The compiler alone
reported peak resident memory of 10.9 GiB on arm64 and 11.4 GiB on
amd64 under Rosetta. An 8 GiB builder ran out of memory. Docker caches
the toolchain separately from changes to the sieve.

Blood is self-hosted. The Dockerfile checks the SHA-256 of the v0.0.26
source archive and uses its [seed manifest](https://github.com/anomalyco/blood/blob/v0.0.26/.github/release/seed.json)
and verification script to fetch the architecture-specific v0.0.25 compiler.
This prebuilt seed compiles only the v0.0.26 compiler, with optimization
disabled to reduce build time. Both compiler and standard library are built
from source with the seed's standard-library store disabled. A separate
stage receives only the rebuilt compiler and its new standard library,
runs the solution tests and builds the benchmark in release mode.
The runtime image adds only the benchmark executable to Ubuntu.

Blood is [early pre-alpha](https://github.com/anomalyco/blood/tree/v0.0.26).
The language's eligibility and the use of a binary bootstrap seed are subject
to maintainer review under the [contribution rules](../../CONTRIBUTING.md).

### Native

Install [Blood v0.0.26](https://github.com/anomalyco/blood/releases/tag/v0.0.26)
and Clang 16 or newer. From this directory, run

```sh
blood --version
blood test --engine native
blood check
blood lint
blood build --release -o primeblood
./primeblood
```

The tests include known prime counts, odd endpoints, a prime square, block
boundaries and an independent trial-division check of every number from
zero through one million.

## Output

Native release build on an Apple M5 Max, macOS 27.2.1 arm64, with Blood
v0.0.26 and Apple Clang 21.0.0. Standard output from one run was

```text
alexziskind1_blood;46784;5.000085209;1;algorithm=base,faithful=yes,bits=8
```

The Linux arm64 Docker image on the same Mac printed

```text
alexziskind1_blood;44644;5.000049789;1;algorithm=base,faithful=yes,bits=8
```

The arm64 and amd64 Docker builds each passed all four tests. The amd64 image was checked under Rosetta.
All runs wrote the same validation message to standard error.

```text
Primes: 78498 (valid)
```
