# Rust solution by rob-p

![Algorithm](https://img.shields.io/badge/Algorithm-other-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

This sieve builds on [CokieMiner's one-bit Rust sieve](../solution_1/cokieminer-base-sieve)
and retains its [MIT license](LICENSE). It changes the order of marking to reduce
trips through the bitmap and keep scattered writes close together.

## Why `algorithm=other`

The [base algorithm](../../CONTRIBUTING.md#base-algorithm) finishes marking one
factor's multiples before looking for the next factor. This sieve finds factors
from the live bitmap but changes that order in two ways.

- **Small factors** immediately mark the leading words needed for factor discovery.
  The rest of the bitmap waits until up to four factors can share one sweep.
  The compiler builds a repeating mask for every odd stride through the cutoff,
  including composite strides. Only factors found during the pass select masks.
- **Large factors** mark one region at a time. Each region visits the applicable
  factors before moving on. A group of eight consecutive hits belongs to the
  region containing its first hit, even if the group crosses the boundary.

Native macOS arm64 builds use a cutoff of 127 and 64 KiB regions. The default
62,504-byte bitmap fits in one such region, but small factors still share sweeps.
Other targets, including Linux containers, use 181 and 16 KiB.

Each worker creates a fresh sieve for every pass, with one bit per odd candidate.
Workers run complete, independent passes. After timing, the runner checks each
worker's final prime count against the known count when available.

## Run instructions

From this directory, use Cargo for a native build. The local Cargo configuration
enables `target-cpu=native`.

```sh
cargo test --locked
cargo run --release --locked -- --check
cargo run --release --locked
cargo run --release --locked -- --threads auto
```

With Docker, the default run prints both single-worker and multi-worker results.
Passing arguments selects a single invocation.

```sh
docker build -t rust-batched .
docker run --rm rust-batched --check
docker run --rm rust-batched
```

## Output

The default limit is 1,000,000 and each timed run lasts five seconds.
`--check` reports `limit=1000000, count=78498`. Example Docker output on Linux x86-64 follows.

```text
rob-p_rust_batched;38721;5.000289492;1;algorithm=other,faithful=yes,bits=1
rob-p_rust_batched;83663;5.001449463;4;algorithm=other,faithful=yes,bits=1
```
