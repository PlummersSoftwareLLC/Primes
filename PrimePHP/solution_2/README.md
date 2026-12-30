# PHP wheel sieve by LauJosefsen

Every timed pass constructs a new `WheelSieve` from the requested limit. It
allocates its own candidate buffer and builds its presieve patterns anew. The
fixed residue tables describe which numbers the wheel represents.

On 64-bit PHP, each word holds one composite flag for each of the 48 residues
coprime to 210. On 32-bit PHP, each word holds the eight residues coprime to 30.
A set bit marks a composite or a position outside the limit. The unused high
bits and PHP array storage add overhead.

The sieve first marks multiples of the small primes through 37. Each pattern
for a prime `p` repeats every `p` words. The sieve combines four pairs of
patterns, advancing the four indices together until one wraps.

The remaining prime factors come from the live sieve. For wheel size `W`,
if `p*r` falls in word `k` with remainder `t`, then `p*(W-r)` falls in word
`p-1-k` with remainder `W-t`. The marking loop uses two such pairs to cross
out four multiples at a time. All four word indices advance by `p`.
The cofactors start in the wheel block containing `p`, so some multiples
below `p*p` are marked again. The first block includes cofactor 1, so the
sieve restores the bit for `p` after marking.

The image runs the single-worker benchmark first, then the parallel benchmark
with one PHP worker per logical CPU reported by `nproc`. Both entries report
`algorithm=wheel,faithful=yes,bits=1`. The parallel entry sums the workers'
completed passes and includes their startup and final validation in its wall
time. Each worker checks that its last sieve contains 78,498 primes.

## Run

From this directory, build the official PHP 8.5.12 Alpine CLI image with
OPcache tracing JIT enabled, then run both benchmarks. The image sets
`opcache.file_update_protection=0` so OPcache can compile the bundled scripts
even when their modification times are less than two seconds old.

```sh
docker build -t primes-php-wheel .
docker run --rm primes-php-wheel
```

To run either benchmark individually, pass its script name and, for the
parallel benchmark, the desired worker count.

```sh
docker run --rm primes-php-wheel PrimePHP.php
docker run --rm primes-php-wheel parallel.php 16
```

## Verify

```sh
docker run --rm primes-php-wheel check.php
```

The check compares every flag and the count with an independent sieve on two
fresh passes per limit. Cases include every limit from 0 through 450, wheel
boundaries, prime squares, 41 cubed, one million, and ten million.

## Example output

A default container run on an AMD Ryzen 9 7950X with 32 logical CPUs under Linux amd64

```text
LauJosefsen-wheel;35396;5.000075452;1;algorithm=wheel,faithful=yes,bits=1
LauJosefsen-wheel-par;508374;5.041386000;32;algorithm=wheel,faithful=yes,bits=1
```
