# Racket solution by tboy1337

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

A single-threaded sieve of Eratosthenes using the base algorithm, with one bit
per odd number.

Each pass creates a new `sieve` struct and allocates its word buffer from the
limit at run time. Odd candidates are packed into 32-bit words. A set bit marks
a composite. The outer loop still walks every odd factor from 3 up to the square
root of the limit. Factors smaller than 32 are cleared by OR-ing a repeating
word mask; larger factors use an unrolled marking loop. The timed marking path
uses `racket/unsafe/ops`; the limit is checked when the struct is made, which
keeps every index in bounds.

## Run instructions

### Docker

From `PrimeRacket/solution_1`:

```sh
docker build -t primeracket .
docker run --rm primeracket
```

The `racket/racket` images are published for amd64 only, hence the `arch-amd64`
flag file.

### Native

With 64-bit Racket 8.10 or later, from `PrimeRacket/solution_1`:

```sh
racket primes.rkt
```

## Output

Measured on Windows with Docker, using the official `racket/racket:9.3` image.

```text
tboy1337;10165;5.000364;1;algorithm=base,faithful=yes,bits=1
```
