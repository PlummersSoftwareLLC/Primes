# C++ solution by blisspixel

This C++20 implementation uses a packed modulus-30 sieve, a small-prime partial sieve composed in source, and runtime residue-product marking. The aim is to reduce repeated composite strikes and address calculations while computing the complete sieve on every pass.

## Algorithm

Each byte represents eight candidate residues modulo 30. The wheel accounts for 2, 3 and 5; the compiler evaluates a small-prime partial sieve composed from the consecutive primes through 97. No completed sieve or larger-prime list is embedded.

At the benchmark limit, after those small factors have been struck, any remaining composite is a product `pq` of primes `101 ≤ p ≤ q`, because `101^3 > 1,000,000`. The smaller factor satisfies `p ≤ sqrt(n)`, and the larger factor satisfies `q ≤ n/101 < 101^2`. Thus surviving candidates in that cofactor range are prime. Both factors are discovered in the current pass's partial bitmap, and their products are struck in residue-specific byte lanes. A conventional wheel sieve handles limits at or above `101^3`.

For each pass, a new noncopyable sieve object owns its exact dynamically allocated bitmap and all mutable scratch. It stores one bit per represented candidate (33,334 bytes at the benchmark limit). The separately compiled observer reads the actual bitmap and does not influence prime membership. Each worker calculates the entire sieve independently; completed passes are counted only after construction. Timing begins before worker launch and ends after join. The actual last bitmap of every worker is validated against an independent ordinary sieve after the timed interval.

The proposed classification is `algorithm=other,faithful=yes,bits=1`: the implementation is an Eratosthenes-family composite-striking method, but the runtime product-tail organization differs from ordinary sequential wheel multiple projection. We welcome maintainer guidance on the algorithm classification. Faithfulness derives from fresh complete state and runtime exact allocation, not the choice of tag.

## Run instructions

Build on Linux with GCC supporting C++20. The build script selects target-specific flags for amd64 and arm64 (arm64 execution remains unverified); observer and sieve use separate translation units with LTO disabled.

```sh
sh build.sh
./PrimeProduct test
./PrimeProduct test-cli
./PrimeProduct
```

The default runs a five-second single-worker benchmark, followed by a five-second multi-worker benchmark if more than one CPU is available. Each invocation computes every prime up to 1,000,000 inclusive. Specify a cohort when comparing identical CPU configurations:

```sh
./PrimeProduct --threads 1
./PrimeProduct --threads 16
./PrimeProduct --threads all
./PrimeProduct --cpus 0,2
```

The allowed process affinity mask determines available CPUs; the program does not assume contiguous IDs. If reciprocal kernel topology is available, explicit smaller cohorts are selected physical-core first across NUMA nodes, then use SMT siblings. Missing or inconsistent topology falls back to deterministic allowed-ID order. The default all-CPU cohort uses all permitted logical CPUs up to the 256-worker safety bound, with conservative stack/memory estimates and process-limit checks; it does not assume that SMT always improves throughput. The result reports the actual worker count.

Use Docker CPU constraints to make matched runs, substituting CPU IDs available on the host:

```sh
docker build -t primeproduct .
docker run --rm --cpuset-cpus 0 primeproduct --threads 1
docker run --rm --cpuset-cpus 0,2 primeproduct
docker run --rm primeproduct --threads all
```

The Dockerfile uses an official GCC build image and a non-root Debian runtime. Only the source files are supplied; no GPU, network, external sieve dependency, prebuilt program or private service is required at runtime. Docker execution and portable architecture qualification remain pending on this exact draft.

### Correctness checks

The built-in test exercises 218 bounds with both initialization modes, comparing every prime flag against an independent ordinary sieve and checking exact bitmap sizing, padding, independent instances and a mutated flag. Optional independent Python 3 standard-library checks and the native fault-injection driver are supplied for reproduction:

```sh
python3 -B tests/validate.py ./PrimeProduct
g++ -std=c++20 -O3 -Wall -Wextra -Wpedantic -Werror -fno-lto \
    -fno-tree-vectorize -fconstexpr-ops-limit=300000000 -pthread -I. \
    tests/cancel-driver.cpp observer.o -o cancel-driver
./cancel-driver
```

This exact label revision passed strict native GCC 14.2 correctness checks; the preceding revision with identical computational sections also passed address/undefined-behavior sanitizer and failure controls: 78,285,594 internal flag comparisons, 16,245,450 independent external flag comparisons, malformed CLI refusals and fail-closed thread-creation/affinity/peer-failure and mutated-result checks. Leak, exact label-revision sanitizer rebuild and thread sanitizer checks are not claimed. The standalone process also completed its actual default run and a separate interruption emitted no partial benchmark line.

## Output

Actual native functional example, GCC 14.2.0 x86-64 Linux, AMD EPYC shared guest, process restricted to two guest CPUs. Both results were emitted after independent full verification of every retained final sieve. This example verifies the output protocol and five-second boundary only; the shared guest is not a controlled performance comparison.

```text
blisspixel_product_tail;92285;5.000369522;1;algorithm=other,faithful=yes,bits=1
blisspixel_product_tail;131708;5.000338733;2;algorithm=other,faithful=yes,bits=1
```

The proposed tags are not an official classification. Exact Docker/controlled comparative results are pending; no research-binary result or official record is attributed to this entry.
