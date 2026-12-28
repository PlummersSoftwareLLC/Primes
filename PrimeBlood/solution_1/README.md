# Blood solution by alexziskind1

Both single-threaded implementations of the Sieve of Eratosthenes store
one bit per candidate in a byte vector. They use Blood v0.0.26 and its
standard SIMD operations. A set bit marks a composite or 1.

| Option | Candidates in each byte | Flag bytes at 1,000,000 | Algorithm tag |
| --- | --- | ---: | --- |
| `--odd` | Eight successive odd numbers | 62,500 | `other` |
| `--wheel` | Residues 1, 7, 11, 13, 17, 19, 23 and 29 modulo 30 | 33,334 | `wheel` |

Each pass creates a new `Sieve` and allocates its flag vector from the
inclusive limit. The odd sieve handles 2 separately. The wheel handles
2, 3 and 5 separately. Both search the current sieve for the remaining
factors up to the square root of the limit.

For a factor p below 64, the marking pattern repeats every p bytes.
The code builds one period from multiples of p, doubles it until there
are 64 periods, and applies it 64 bytes at a time with a bitwise OR.
The pattern includes p, so the code restores its bit before searching
for the next factor. No composite patterns or prime lists are stored
between passes.

For larger factors, marking starts at p squared. The code splits the
multiples into eight sequences, one per bit position. Within each sequence
the mask stays constant and the byte index advances by p. The odd sieve
reports `other` because it groups marks and visits multiples out of order.
The wheel reports `wheel` because it excludes multiples of 2, 3 and 5
using a 30-number cycle.

Both report `faithful=yes,bits=1`. Each timed pass returns the complete
sieve. Each timer stops after the first pass reaching five seconds. Only
then does the program count the primes through the inclusive limit,
ignoring padding in the final byte. A count other than 78,498 causes a
nonzero exit. The default invocation runs both variants sequentially.

## Run instructions

### Docker

From this directory, run

```sh
docker build -t primeblood .
docker run --rm primeblood
```

To time just one variant, append `--odd` or `--wheel` to the run command.
From the repository root, the standard runner is

```sh
make DIRECTORY=PrimeBlood/solution_1
```

The Ubuntu 24.04 build uses distribution Clang and the glibc required by
[Blood's Linux releases](https://github.com/anomalyco/blood/tree/v0.0.26#get-started).
For a cold build, allow 16 GiB of RAM for Docker. The compiler alone
used about 11 GiB on arm64 and on amd64 under Rosetta. An 8 GiB builder
ran out of memory. Docker caches the toolchain separately from changes
to the sieve.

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

The same options work with the native executable. The tests check
known counts, inclusive endpoints, vector and period boundaries, prime
squares, and both flag layouts against independent trial division for
every integer from zero through one million.

## Output

One Docker run on an Apple M5 Max with Linux arm64 and Clang 18
printed these two lines on standard output.

```text
alexziskind1_blood_odd;109375;5.000012586;1;algorithm=other,faithful=yes,bits=1
alexziskind1_blood_w30;186749;5.000004669;1;algorithm=wheel,faithful=yes,bits=1
```

Validation goes to standard error.

```text
alexziskind1_blood_odd primes: 78498 (valid)
alexziskind1_blood_w30 primes: 78498 (valid)
```

## License

This Blood solution is licensed under [BSD-3-Clause](LICENSE).
