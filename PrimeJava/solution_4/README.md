# Prime Sieve Algorithms

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Algorithm](https://img.shields.io/badge/Algorithm-other-yellow)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Parallelism](https://img.shields.io/badge/Parallel-yes-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

## Java solutions by @chrvanorle and @pbednarcik

This is a collection of prime sieve algorithms implemented in Java. All solutions only store odd prime candidates, and use inverted values to avoid initializing the array to ones. The implementations are:

* I8: Using bytes to store primes, 1 bit per prime
* I32: Using 32 bit integers to store primes, 1 bit per prime
* I32C: Using 32 bit integers to store primes, 1 bit per prime, precache masks
* I64: Using 64 bit integers to store primes, 1 bit per prime
* I64C: Using 64 bit integers to store primes, 1 bit per prime, precache masks
* I64PatternCalc: Using 64 bit integers to store primes, 1 bit per prime, using masks to mark multiple values per array write, making it an "other" algorithm
* I32CUnroll: Using 32 bit integers to store primes, 1 bit per prime, unrolling the loop by 4.
* Strided32Blocks: Using 32 bit integers to store primes, 1 bit per prime, unrolled, and using the repeating pattern of bitmasks (for `factor`, the mask will be repeat every `factor` bits in the dataSet) to go over the dataSet 32 times with 32 different bit patterns. This avoids calculating the mask per bit cleared. To alleviate the cache trashing that comes with this, the clearing is done in blocks of data that fit in most L1 caches. The mask always has a single bit set. We get better performance then I64PatternCalc, while now also being faithful base.
* Hybrid: by @pbednarcik, see [The Hybrid entries](#the-hybrid-entries) below.

## Building and running

To compile from the commandline, run `javac --add-modules jdk.incubator.vector -Xlint:-removal src/*.java`. Run by using one of the lines in `runSolution.sh`

## Options

Options you can set from the commandline:

* -parallel: Run multithreaded.
* -threads: How many threads to use when running multithreaded. Defaults to the number of processors on the system.
* -warmup: Runs the sieve a few seconds to warmup the JVM.

## Output

Results:

i7-8750H
```
chrvanorleI32;6088;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI32C;7252;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI32CUnroll;8295;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI64;5958;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI64C;7077;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI64PatternCalc;9227;5.000000;1;algorithm=other,faithful=yes,bits=1
chrvanorleI8;4926;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleStrided32Blocks16k;11505;5.000000;1;algorithm=base,faithful=yes,bits=1
```

r7-3700x (debian)
```
chrvanorleI32;4361;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI32C;4468;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI32CUnroll;10224;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI64;4398;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI64C;4379;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleI64PatternCalc;6571;5.000000;1;algorithm=other,faithful=yes,bits=1
chrvanorleI8;4420;5.000000;1;algorithm=base,faithful=yes,bits=1
chrvanorleStrided32Blocks16k;16466;5.000000;1;algorithm=base,faithful=yes,bits=1
```

## The Hybrid entries

Four entries by @pbednarcik from one class, `PrimeSieveHybrid.java`. All are single-threaded, 1-bit and faithful.

* `pbednarcik-hybrid` is the base algorithm: every factor marks the whole buffer before the next one is searched.
* `pbednarcik-hybrid-segmented` does the same marking one 32 KB segment at a time, so it stays in the L1 cache. Each factor stops at the end of a segment and continues in the next one. That makes it a segmented sieve, labelled `other`.
* `pbednarcik-hybrid-unsafe` and `pbednarcik-hybrid-unsafe-segmented` are the same two with `sun.misc.Unsafe` in one loop.

Most of the ideas are borrowed. The marking is @GordonBGood's "extreme-hybrid", and the run-time vector masks follow `PrimeCPP/solution_5`.

How the marking works:

* One bit per odd number in a `byte[]`. A set bit means composite.
* The next factor is found by testing the bits in order, up to the square root.
* Marking starts at `factor * factor`. Small factors use a vector pattern: the pattern of multiples repeats every `factor` vectors, so it is built and OR-ed in, one vector per store. It is built by marking 64 multiples and copying the rest. Only one pattern exists at a time; the segmented entries rebuild a factor's pattern in every segment, which is cheaper than allocating room for all of them in every pass.
* Larger factors use the "extreme" loop, single-bit ORs at fixed offsets: sixteen per round with plain arrays, eight with `Unsafe`.
* The segmented entries also combine the first factors they find, as `PrimeC/solution_5` does. While the product of those factors stays within 16384 bits, each one marks only a seed at the start of the buffer. The seed then holds their combined pattern, which repeats with that product as its period, and it is copied over the rest of the buffer before the next factor marks anything. The factors come from the sieve itself, no primes are written in the code, and on a sieve of 1,000,000 the group is the first five. The base entries do not do this.

Some things are specific to Java:

* **Vectors.** The small factors use the Vector API. It is still an incubator module, so `javac` and `java` need `--add-modules jdk.incubator.vector`. The vector width is the one the JVM prefers on the hardware (`ByteVector.SPECIES_PREFERRED`): 512 bits with AVX-512, 256 with AVX2, 128 with NEON. The pattern length follows it.
* **Bounds checks.** The "extreme" loop writes eight bytes per round, and Java checks every one of them. The `-unsafe` entries do those writes through `sun.misc.Unsafe` behind one range check per call. The JDK has deprecated that access for removal, which is why they are entries of their own.
* **Vector cutoff.** With the bounds checks the "extreme" loop costs more, so more factors are worth a vector pattern: up to 191 with plain arrays, up to 95 with `Unsafe`.
* **JVM settings.** The same as for the other entries. `runSolution.sh` only adds the module flag, and for the `-unsafe` entries `--sun-misc-unsafe-memory-access=allow`.

Options of `PrimeSieveHybrid`, next to the ones above: `-segmented` and `-unsafe`.

Output of these entries on a Ryzen 9 9950X, Windows 11, JDK 25, in Docker, with 512-bit vectors, the median of six runs:

```
pbednarcik-hybrid;85556;5.000000;1;algorithm=base,faithful=yes,bits=1
pbednarcik-hybrid-segmented;95632;5.000000;1;algorithm=other,faithful=yes,bits=1
pbednarcik-hybrid-unsafe;94157;5.000000;1;algorithm=base,faithful=yes,bits=1
pbednarcik-hybrid-unsafe-segmented;114032;5.000000;1;algorithm=other,faithful=yes,bits=1
```

Limited to 128-bit vectors (`-XX:MaxVectorSize=16`) the same four do 73120, 80907, 88952 and 108824 passes.

Credits for these entries:

* Mike Barber (@mike-barber), the original author of `PrimeRust/solution_1`, where the extreme-hybrid approach comes from.
* @GordonBGood for the extreme and extreme-hybrid marking, and @serg-gini for the D version of it.
* @davepl and Pol Marcet for the run-time vector masks in `PrimeCPP/solution_5`.
* Rogier van Dam (@rogiervandam) for copying the combined pattern of the first factors, from `PrimeC/solution_5`.
