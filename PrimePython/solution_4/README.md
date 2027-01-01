# Python solution by tboy1337 (wheel-30, C sieve)

![Algorithm](https://img.shields.io/badge/Algorithm-wheel-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-no-yellowgreen)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

A single-threaded sieve of Eratosthenes. Python owns the contest timing loop
and result line. The timed sieve itself is a C wheel-30 implementation loaded
through `ctypes`.

Each candidate that is coprime to 30 is stored as one bit. The composites of
7, 11, 13 and 17 form a 17017-byte pattern; that pattern is composed in code,
copied across the sieve, and the remaining factors are then found in the
sieve from 19 upwards. Primes up to 143 are marked with a tiled mask. Larger
primes scatter their eight wheel multiples. The implementation is unfaithful
because it uses a modulo-30 wheel and a compiled inner loop.

## Run instructions

### Docker

From this directory:

```sh
docker build -t primepython .
docker run --rm primepython
```

The image starts from the official `python:3.14-alpine3.24` image, compiles
`sieve.c` with gcc, and runs the Python driver.

### Native

Python 3.14 and a C compiler on `PATH` (`gcc`) are required. From this
directory:

```sh
python3 PrimePY.py
```

If the shared library is missing, the driver compiles `sieve.c` on first
import. Options: `--limit`/`-l` (default 1000000), `--time`/`-t` (default 5
seconds), `--show`/`-s` (write the primes to stderr).

## Output

Measured on Windows with Docker, using the official
`python:3.14-alpine3.24` image.

```text
tboy1337_wheel;76817;5.000050;1;algorithm=wheel,faithful=no,bits=1
```
