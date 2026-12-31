# C++ solution by j6c-001 (L0 consteval mod-30 wheel)

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Algorithm](https://img.shields.io/badge/Algorithm-wheel-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

Faithful (`faithful=yes`) C++23 + [L0](https://github.com/j6c-001/L0) Sieve of Eratosthenes implementations powered by `consteval`-compiled, zero-branch, zero-`idiv` L0 kernels.

## Algorithms Included

1. **`l0_base`** (`algorithm=base,faithful=yes,bits=1`, 1 thread)
   - Odds-only 1-bit packed sieve (`62.5 KB` for $N = 1,000,000$) using L0's branchless `kIsqrt` and `kOddBit` kernels + `std::popcount`.
2. **`l0_wheel`** (`algorithm=wheel,faithful=yes,bits=1`, 1 thread)
   - Mod-30 (2-3-5) 8-spoke wheel packing `{1, 7, 11, 13, 17, 19, 23, 29}` into 1 byte per 30 integers (`33.3 KB` total — L1d-resident for $N = 1,000,000$).
   - L0's `kMod30Pos` kernel precomputes the 8×8 `.rodata` mod-30 carry & mask tables at `consteval` time (zero runtime divisions, zero branches), paired with an 8-spoke unrolled L1d marking loop and `kWheelBounds`/`kWheelTailMask`.
3. **`l0_wheel_mt`** (`algorithm=wheel,faithful=yes,bits=1`, multi-threaded)
   - Runs independent faithful `PrimeSieveWheel` instances across pinned cores via `l0::thread::pin_current_thread`.

## Run instructions

```bash
# Docker (PlummersSoftwareLLC/Primes runner)
docker build -t prime-cpp-l0 .
docker run --rm prime-cpp-l0

# Or via CMake from the L0 repo root
cmake --build build-release --target daves_garage_primes -j
./build-release/examples/daves_garage_primes/daves_garage_primes
```

## Output

Measured on Intel Core i7-8809G (4c/8t @ 3.10 GHz), Ubuntu, GCC 15.2.0 (`-O3 -march=native -std=c++23`):

```text
l0_base;8569;5.000;1;algorithm=base,faithful=yes,bits=1
l0_wheel;46189;5.000;1;algorithm=wheel,faithful=yes,bits=1
l0_wheel_mt;181141;5.002;8;algorithm=wheel,faithful=yes,bits=1
```
