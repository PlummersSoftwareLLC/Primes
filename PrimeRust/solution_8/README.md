# Rust solution by @bonnhatnguyen and @CokieMiner

![Algorithm](https://img.shields.io/badge/Algorithm-wheel-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

A collection of high-performance, 1-bit Wheel 8-of-30 (primes 2, 3, 5) Sieves of Eratosthenes written in pure Rust with zero external dependencies.

## Implementations

### `rust-wheel8-sieve` by @bonnhatnguyen

1. **Wheel 8-of-30 Factorization:** Only candidates coprime to 2, 3, and 5 (residues 1, 7, 11, 13, 17, 19, 23, 29) are tracked and visited. All multiples of 2, 3, and 5 are completely eliminated upfront.
2. **1-Bit Flag Storage:** Only odd numbers are addressed, packing 1 bit per candidate flag in 64-bit words (`u64`). For $N = 1,000,000$, the working set is exactly 7,813 `u64` words (~61.0 KiB / 62,504 bytes), reducing the memory footprint by 8x compared to byte-flag implementations (such as `solution_7` at ~500 KB) and fitting comfortably in modern CPU L2 cache for exceptional memory bandwidth throughput.
3. **8-Step Unrolled Cycle:** When sieving multiples of a prime, the algorithm unrolls a full 8-step wheel stride cycle (`factor * [3, 2, 1, 2, 1, 2, 3, 1]`, summing to $15 \times factor$ in halved coordinates). All inner loop branches and modulo checks are completely eliminated.
4. **Hardware Acceleration:** Native bit manipulation and automatic thread scaling via standard library `available_parallelism`.
5. **Faithful Compliance:** Sieve state is fully encapsulated in `PrimeSieve`, allocated dynamically at runtime on each pass, without precomputed prime tables.

### `cokieminer-sieve` by @CokieMiner

1. **Residue-Packed Bitmap Layout:** Only the eight residues coprime to 30 are given flags, packed exactly 8 bits per 30 numbers into one byte per group (33,334 bytes at limit 1,000,000). Multiples of 2, 3, and 5 have no flags.
2. Rust generates ten periodic divisibility masks from the wheel primes between 7 and 97 at compile time. Each pass allocates a fresh bitmap, combines the masks in 256-byte blocks, and restores the flags for the seed primes.
3. The sieve finds the remaining factors in the bitmap. For each factor, it selects a marking loop by the factor's residue modulo 30. This loop visits candidate multipliers in ascending order, starting with the turn containing the factor's square. Eight of every 56 positions in a seven-turn cycle are multiples of seven already covered by the presieve. The loop skips those writes and checks bounds once per full turn. The last partial turn checks each byte individually.
4. **Multithreaded Scaling:** Supports independent workers using `std::thread`, with private sieves and memory allocations per worker.

CokieMiner's original Rust implementation skipped multiples of seven in separate streams. The seven-turn loop draws on [ssnozenoszka-code's C implementation](https://github.com/PlummersSoftwareLLC/Primes/pull/1135) and [ddtraveller's C implementation](https://github.com/PlummersSoftwareLLC/Primes/pull/1136).

## Run instructions

### Native Rust (Cargo)

```bash
cargo test
cargo run --release --bin rust-wheel8-sieve
cargo run --release --bin cokieminer-sieve
cargo run --release --bin cokieminer-sieve -- --threads auto
```

Or run all implementations in sequence:

```bash
cargo build --release
./run.sh
```

### Docker

```bash
docker build -t rust-wheel8-sieve .
docker run --rm rust-wheel8-sieve
```

## Output

### `rust-wheel8-sieve` by @bonnhatnguyen
Executed on an Intel Core i7-12700H (14 cores, 20 logical threads) running Windows 11 / Rust 1.85:

```text
bonnhatnguyen-rust-wheel8;36798;5.000109;1;algorithm=wheel,faithful=yes,bits=1
bonnhatnguyen-rust-wheel8-par;225881;5.007622;20;algorithm=wheel,faithful=yes,bits=1
```

### `cokieminer-sieve` by @CokieMiner

The table shows median passes per second on an Intel Core i9-12900KS under WSL 2 (Docker, linux/amd64, Rust 1.99, Debian trixie). Each run used a limit of 1,000,000 and a five-second timer. For each thread count, the three builds ran in all six possible orders. The percentages compare unrounded medians. All 54 runs validated 78,498 primes.

| Threads | Upstream (05bc9c9) | First commit (553c45b) | Updated | Updated vs upstream | Updated vs first |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 42,613 | 58,515 | 69,646 | +63.44% | +19.02% |
| 8 | 332,405 | 460,665 | 529,375 | +59.26% | +14.92% |
| 24 | 383,510 | 604,932 | 638,468 | +66.48% | +5.54% |

The first commit combines the fused presieve with eight writes per turn. The updated version keeps that presieve and uses the seven-turn loop.

Sample output from the first round of the updated version follows.

```text
CokieMiner_rust_w30;312047;5.000004423;1;algorithm=wheel,faithful=yes,bits=1
CokieMiner_rust_w30;2615039;5.000197586;8;algorithm=wheel,faithful=yes,bits=1
CokieMiner_rust_w30;3202796;5.001020384;24;algorithm=wheel,faithful=yes,bits=1
```

## License

- The files in `cokieminer-sieve/` are licensed under the MIT License (see [`cokieminer-sieve/LICENSE`](cokieminer-sieve/LICENSE)).
- All other code in this solution is licensed under the repository's BSD-3-Clause license.
