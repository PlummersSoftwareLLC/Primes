"""Sieve of Eratosthenes on a wheel of 30, with SIMD and with threads.

Byte k of the sieve holds the numbers 30 * k + r that have no factor 2, 3 or 5,
one bit for each of the 8 residues r. A set bit marks a composite.

1. Presieve: the multiples of the primes 7 to 89 repeat, so they are composed
   as byte patterns and written over the whole sieve with SIMD.
2. All other primes are found in the sieve. The multiples of the smallest ones
   are also marked with a SIMD pattern.
3. Each larger prime p is multiplied only by the numbers that the presieve left
   over. The other multiples of p have a prime factor below 90, so they are
   marked already.
"""

from std.bit import pop_count
from std.ffi import c_int, external_call
from std.memory.alloc import unsafe_alloc
from std.sys import argv
from std.sys.info import num_logical_cores
from std.time import perf_counter_ns

comptime SIEVE_SIZE = 1_000_000
comptime RUN_NS = 5_000_000_000
comptime LABEL = "a-manraj-infrastream"

comptime Bytes = Pointer[UInt8, MutUntrackedOrigin]
comptime Row = SIMD[DType.uint32, 8]

comptime RESIDUES = [1, 7, 11, 13, 17, 19, 23, 29]

# The kernel works on blocks of this many bytes. The compiler splits a block
# into the registers of the processor: 1 for AVX-512, 2 for AVX2, 4 for NEON.
comptime BLOCK = 64

# The primes that are known in advance: 2, 3 and 5 are the wheel, and these are
# the presieve. All other primes are found in the sieve.
# fmt: off
comptime SEEDS = [
    7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79,
    83, 89
]
# fmt: on
comptime SEED_COUNT = len(SEEDS)
comptime LAST_SEED = SEEDS[SEED_COUNT - 1]

# The patterns of the presieve: 7 * 11 * 13, and the other primes in pairs.
comptime PRESIEVE_LAYERS = 1 + (SEED_COUNT - 3) // 2

# Found primes up to this are marked with SIMD, in groups of this many.
comptime DENSE_MAX = 113
comptime DENSE_LAYERS = 5

# Bytes of the sieve that one search for primes reads.
comptime CHUNK = 64


@inline(.always)
def bit_of(n: Int) -> UInt8:
    """The flag of n in its byte. n must have no factor 2, 3 or 5."""
    return UInt8(1) << UInt8(n % 30 * 4 // 15)


@inline(.always)
def padded(length: Int) -> Int:
    """The size of a pattern that the kernel reads and writes in blocks."""
    return (length + 2 * BLOCK - 1) & ~(BLOCK - 1)


def seed_pair(layer: Int) -> Int:
    """The index of the first prime of a pair, for each layer after 0."""
    return 2 * layer + 1


def pattern_bytes() -> Int:
    """The memory for all patterns of the presieve."""
    var seeds = materialize[SEEDS]()
    var total = padded(7 * 11 * 13)
    for p in seeds:
        total += padded(p)
    for layer in range(1, PRESIEVE_LAYERS):
        total += padded(seeds[seed_pair(layer)] * seeds[seed_pair(layer) + 1])
    return total


comptime PATTERN_BYTES = pattern_bytes()


struct Layer(ImplicitlyCopyable, Movable):
    """A pattern of composites that repeats every period bytes. BLOCK more
    bytes follow it, so that a read of one block can start at each byte."""

    var data: Bytes
    var period: Int

    def __init__(out self, data: Bytes, period: Int):
        self.data = data
        self.period = period


@inline(.always)
def combine[
    N: Int, //, first: Int, count: Int, keep: Bool
](dst: Bytes, length: Int, layers: Array[Layer, N]):
    """The SIMD kernel. ORs patterns in registers, and writes each block once.

    Parameters:
        N: The size of the array.
        first: The first layer to use.
        count: The number of layers to use.
        keep: If False, the old contents of dst are ignored.
    """
    var offsets = Array[Int, count](fill=0)
    for i in range(0, length, BLOCK):
        var block = SIMD[DType.uint8, BLOCK](0)
        comptime if keep:
            block = dst.unsafe_load[width=BLOCK](i)
        comptime for k in range(count):
            var period = layers[first + k].period
            block |= layers[first + k].data.unsafe_load[width=BLOCK](offsets[k])
            var next = offsets[k] + BLOCK % period
            offsets[k] = next - period if next >= period else next
        dst.unsafe_store(i, block)


@inline(.always)
def compose[small: Bool](dst: Bytes, p: Int) -> Layer:
    """Composes the pattern of one prime: p * (30 * k + r) for each residue r is
    p * k bytes after p * r, so the pattern repeats every p bytes."""
    for i in range(0, p, BLOCK):
        dst.unsafe_store(i, SIMD[DType.uint8, BLOCK](0))
    comptime for r in RESIDUES:
        dst[unsafe_offset=p * r // 30] |= bit_of(p * r)
    comptime if small:
        for i in range(p, p + BLOCK):
            dst[unsafe_offset=i] = dst[unsafe_offset=i - p]
    else:
        # p > 16, so each copy reads bytes that are complete.
        comptime for i in range(0, BLOCK, 16):
            dst.unsafe_store(p + i, dst.unsafe_load[width=16](i))
    return Layer(dst, p)


struct WheelSieve(Movable):
    var size: Int
    var length: Int
    """Bytes that hold flags for numbers up to size."""
    var flags: Bytes
    var patterns: Bytes
    """Working memory for the patterns."""
    var multipliers: Pointer[UInt32, MutUntrackedOrigin]
    """For each residue, the rows k of the numbers that the presieve left."""
    var found: Pointer[UInt32, MutUntrackedOrigin]
    """For each residue, the primes of one search."""
    var before: Pointer[Row, MutUntrackedOrigin]
    """For each row, the count of multipliers before it, for each residue."""

    def __init__(out self, size: Int):
        self.size = size
        self.length = size // 30 + 1
        # Whole blocks, so that the kernel needs no scalar tail.
        self.flags = unsafe_alloc[UInt8](
            (self.length + BLOCK - 1) & ~(BLOCK - 1), alignment=BLOCK
        )
        # One block of working memory: the patterns, then a Row and 8 multipliers
        # for each row, then the lists of found primes.
        var rows = self.length // LAST_SEED + 2
        self.patterns = unsafe_alloc[UInt8](
            PATTERN_BYTES + 64 * rows + 32 * (CHUNK + 1), alignment=BLOCK
        )
        var lists = self.patterns.unsafe_offset(PATTERN_BYTES)
        self.before = lists.unsafe_bitcast[Row]()
        self.multipliers = lists.unsafe_offset(32 * rows).unsafe_bitcast[
            UInt32
        ]()
        self.found = lists.unsafe_offset(64 * rows).unsafe_bitcast[UInt32]()

    def __deinit__(deinit self):
        self.flags.unsafe_free()
        self.patterns.unsafe_free()

    def run(mut self):
        self.presieve()
        self.list_multipliers()
        # All primes below 30 * k are done, so all flags below (30 * k) ** 2
        # are final. That is always more than the next CHUNK bytes.
        var k = (LAST_SEED + 1) // 30
        while 900 * k * k <= self.size:
            var end = min(k + CHUNK, self.length)
            self.mark_primes(k, end)
            k = end

    def presieve(mut self):
        """Writes the multiples of the seed primes over the whole sieve."""
        var next = self.patterns
        var seeds = Array[Layer, SEED_COUNT](fill=Layer(next, 1))
        comptime for s in range(SEED_COUNT):
            comptime p = SEEDS[s]
            seeds[s] = compose[p < 16](next, p)
            next = next.unsafe_offset(padded(p))

        # Patterns of 2 or 3 primes: the kernel reads fewer of them.
        var layers = Array[Layer, PRESIEVE_LAYERS](fill=seeds[SEED_COUNT - 1])
        comptime triple = 7 * 11 * 13
        combine[0, 3, False](next, triple + BLOCK, seeds)
        layers[0] = Layer(next, triple)
        next = next.unsafe_offset(padded(triple))
        comptime for layer in range(1, PRESIEVE_LAYERS):
            comptime s = seed_pair(layer)
            comptime period = SEEDS[s] * SEEDS[s + 1]
            combine[s, 2, False](next, period + BLOCK, seeds)
            layers[layer] = Layer(next, period)
            next = next.unsafe_offset(padded(period))
        combine[0, PRESIEVE_LAYERS, False](self.flags, self.length, layers)

        # The patterns also mark the seed primes. And 1 is not a prime.
        comptime for p in SEEDS:
            if p // 30 < self.length:
                self.flags[unsafe_offset=p // 30] &= ~bit_of(p)
        self.flags[] |= 1

    def list_multipliers(mut self):
        """Lists the numbers that the presieve left over, by residue."""
        comptime bits = Row(1, 2, 4, 8, 16, 32, 64, 128)
        var rows = self.length // LAST_SEED + 1
        var counts = Array[Int, 8](fill=0)
        var before = Row(0)
        for k in range(rows):
            self.before[unsafe_offset=k] = before
            var flags = ~self.flags[unsafe_offset=k]
            before += (Row(UInt32(flags)) & bits).ne(0).cast[DType.uint32]()
            # Writes each row, but keeps only the rows with the flag.
            comptime for j in range(8):
                self.multipliers[unsafe_offset=j * rows + counts[j]] = UInt32(k)
                counts[j] += Int((flags >> UInt8(j)) & 1)
        self.before[unsafe_offset=rows] = before

    def mark_primes(mut self, first: Int, end: Int):
        """Marks the multiples of the primes in the bytes first to end - 1."""
        # One list for each residue, filled without branches.
        var counts = Array[Int, 8](fill=0)
        for k in range(first, end):
            var flags = self.flags[unsafe_offset=k]
            comptime for j in range(8):
                comptime r = RESIDUES[j]
                var p = 30 * k + r
                self.found[unsafe_offset=j * (CHUNK + 1) + counts[j]] = UInt32(
                    p
                )
                counts[j] += Int(
                    (flags & bit_of(r) == 0)
                    & (p > LAST_SEED)
                    & (p * p <= self.size)
                )

        var dense = Array[Int, DENSE_LAYERS](fill=0)
        var dense_count = 0
        comptime for j in range(8):
            for i in range(counts[j]):
                var p = Int(self.found[unsafe_offset=j * (CHUNK + 1) + i])
                if p > DENSE_MAX:
                    self.mark_sparse[RESIDUES[j]](p)
                    continue
                dense[dense_count] = p
                dense_count += 1
                if dense_count == DENSE_LAYERS:
                    self.mark_dense[DENSE_LAYERS](dense)
                    dense_count = 0
        comptime for count in range(1, DENSE_LAYERS):
            if dense_count == count:
                self.mark_dense[count](dense)

    def mark_dense[count: Int](mut self, primes: Array[Int, DENSE_LAYERS]):
        """Marks the multiples of some small primes with SIMD."""
        var layers = Array[Layer, count](fill=Layer(self.patterns, 1))
        comptime for i in range(count):
            layers[i] = compose[False](
                self.patterns.unsafe_offset(i * padded(DENSE_MAX)), primes[i]
            )
        combine[0, count, True](self.flags, self.length, layers)
        comptime for i in range(count):
            self.flags[unsafe_offset=primes[i] // 30] &= ~bit_of(primes[i])

    @inline(.always)
    def mark_sparse[C: Int](mut self, p: Int):
        """Marks p * q for each listed multiplier q, one flag at a time. The
        first q is in the byte of p, because smaller factors marked the rest.
        C is p mod 30, so the flag is a constant for each residue of q."""
        var rows = self.length // LAST_SEED + 1
        var first = self.before[unsafe_offset=p // 30]
        var last_row = (self.length - 1) // p
        var rest = (self.length - 1) - last_row * p
        comptime for j in range(8):
            comptime r = RESIDUES[j]
            comptime flag = bit_of(C * r)
            # q = 30 * k + r, and p * q is p * k bytes after p * r.
            var at = self.flags.unsafe_offset(p * r // 30)
            var end = last_row + Int(p * r // 30 <= rest)
            var count = Int(self.before[unsafe_offset=end][j])
            var k = self.multipliers.unsafe_offset(j * rows)
            var i = Int(first[j])
            # Unrolled by hand: with the simple loop, a pass takes about 20% longer.
            while i + 4 <= count:
                comptime for u in range(4):
                    at[unsafe_offset=p * Int(k[unsafe_offset=i + u])] |= flag
                i += 4
            while i < count:
                at[unsafe_offset=p * Int(k[unsafe_offset=i])] |= flag
                i += 1

    def is_prime(self, n: Int) -> Bool:
        if n > self.size:
            return False
        if n % 2 == 0 or n % 3 == 0 or n % 5 == 0:
            return n == 2 or n == 3 or n == 5
        return n > 0 and self.flags[unsafe_offset=n // 30] & bit_of(n) == 0

    def count_primes(self) -> Int:
        var count = 0
        comptime for p in [2, 3, 5]:
            count += Int(p <= self.size)
        for k in range(self.length - 1):
            count += Int(pop_count(~self.flags[unsafe_offset=k]))
        # The last byte also has flags for numbers above size.
        for n in range(30 * (self.length - 1) + 1, self.size + 1):
            count += Int(n > 5 and self.is_prime(n))
        return count


struct Worker(ImplicitlyCopyable, Movable):
    """The work of one thread: complete sieves, until the time is over."""

    var start: Int
    var passes: Int
    var end: Int
    var count: Int

    def __init__(out self, start: Int):
        self.start = start
        self.passes = 0
        self.end = start
        self.count = 0

    def run(mut self):
        var passes = 0
        while True:
            var sieve = WheelSieve(SIEVE_SIZE)
            sieve.run()
            passes += 1
            var now = perf_counter_ns()
            if now - self.start >= RUN_NS:
                self.end = now
                self.passes = passes
                self.count = sieve.count_primes()
                return


def thread_main(arg: Pointer[Worker, MutUntrackedOrigin]) abi(.c) -> Int:
    arg[].run()
    return 0


def benchmark(name: String, threads: Int) raises:
    var workers = unsafe_alloc[Worker](threads)
    var handles = List[UInt](length=threads, fill=0)
    var start = perf_counter_ns()
    for t in range(threads):
        workers.unsafe_offset(t).unsafe_write(Worker(start))
    # This thread is the first worker.
    for t in range(1, threads):
        var error = external_call["pthread_create", c_int](
            Pointer(to=handles[t]), 0, thread_main, workers.unsafe_offset(t)
        )
        if error != 0:
            raise Error("pthread_create failed: ", error)
    workers[].run()
    for t in range(1, threads):
        _ = external_call["pthread_join", c_int](handles[t], 0)

    var passes = 0
    var end = start
    for t in range(threads):
        ref worker = workers[unsafe_offset=t]
        if worker.count != 78_498:
            raise Error("wrong number of primes: ", worker.count)
        passes += worker.passes
        end = max(end, worker.end)
    workers.unsafe_free()
    print(
        t"{LABEL}_{name};{passes};{Float64(end - start) / 1e9};{threads};"
        t"algorithm=wheel,faithful=yes,bits=1"
    )


def validate() raises:
    """Compares many sieves with a simple reference sieve."""
    comptime TOP = 1_100_000
    var reference = List[Bool](length=TOP + 1, fill=True)
    var counts = List[Int](length=TOP + 1, fill=0)
    for n in range(2, TOP + 1):
        counts[n] = counts[n - 1] + Int(reference[n])
        if reference[n] and n * n <= TOP:
            for multiple in range(n * n, TOP + 1, n):
                reference[multiple] = False
    reference[0] = False
    reference[1] = False

    var sizes = [s for s in range(0, 50_000)]
    sizes.extend([s for s in range(50_000, TOP, 101)])
    sizes.extend([s for s in range(995_000, 1_005_001)])
    for size in sizes:
        var sieve = WheelSieve(size)
        sieve.run()
        if sieve.count_primes() != counts[size]:
            raise Error("wrong number of primes up to ", size)
    print("counts are correct for", len(sizes), "sizes up to", TOP)

    # 1,000,003 is a prime, so the second size checks the upper limit.
    for size in [SIEVE_SIZE, 1_000_002, TOP]:
        var sieve = WheelSieve(size)
        sieve.run()
        for n in range(size + 1):
            if sieve.is_prime(n) != reference[n]:
                raise Error("wrong flag for ", n)
        for n in range(size + 1, size + 1_000):
            if sieve.is_prime(n):
                raise Error("flag above the sieve size for ", n)
    print("each flag is correct up to", TOP)

    var size = 10
    for expected in [
        4,
        25,
        168,
        1_229,
        9_592,
        78_498,
        664_579,
        5_761_455,
        50_847_534,
    ]:
        var sieve = WheelSieve(size)
        sieve.run()
        if sieve.count_primes() != expected:
            raise Error("wrong number of primes up to ", size)
        size *= 10
    print("counts are correct for the powers of 10 up to 1,000,000,000")


def main() raises:
    var args = argv()
    if len(args) > 1 and args[1] == "--validate":
        validate()
        return
    benchmark("wheel_simd", 1)
    benchmark("wheel_simd_parallel", num_logical_cores())
