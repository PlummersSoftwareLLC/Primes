# C# solution by ItalyToast and pbednarcik

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Algorithm](https://img.shields.io/badge/Algorithm-other-yellowgreen)
![Faithfulness](https://img.shields.io/badge/Faithful-yes-green)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

This solution aims to be one of the fastest C# solutions while maintaining faithfulness, the base algorithm and not recycling buffers.

Note: that holds for every entry except `pbednarcik-hybrid-segmented`, which is a segmented sieve and labelled
`other`. See [The pbednarcik-hybrid entries](#the-pbednarcik-hybrid-entries).

- [x] Unsafe
- [x] Compiler intrinsics
- [x] Fast
- [ ] Readable

TODO
- Reverse the whole sieve algorithm so we can dodge a SUB instrutions in every loop check

Contributors:
- @ItalyToast https://www.github.com/ItalyToast -- original author
- Michael Barber @mike-barber https://www.github.com/mike-barber -- fixed 8X over allocation, contributor
- Theodore Tsirpanis @teo-tsirpanis https://www.github.com/teo-tsirpanis -- contributor
- Peter Bednarcik @pbednarcik https://www.github.com/pbednarcik -- the `pbednarcik-hybrid` entries

## The pbednarcik-hybrid entries

Two entries from one class, `SieveHybrid.cs`. Both are single-threaded, 1-bit and faithful.

- `pbednarcik-hybrid` is the base algorithm: every factor marks the whole buffer before the next one is searched.
- `pbednarcik-hybrid-segmented` does the same marking one 32 KB segment at a time, so it stays in the L1 cache. Each
  factor stops at the end of a segment and continues in the next one. That makes it a segmented sieve, labelled
  `other`. The first factors it finds (3 to 13 for this sieve size) mark only the start of the buffer, and their
  combined pattern is then copied over the rest, as `PrimeC/solution_5` does. Which factors those are follows from
  the order they are found in and a size bound; no primes are written in the code.

Most of the ideas are borrowed. The marking is @GordonBGood's "extreme-hybrid" ported to C#, and the run-time vector
masks follow `PrimeCPP/solution_5`.

How the marking works:

- One bit per odd number in a `byte[]`. A set bit means composite.
- The next factor is found by testing the bits in order, up to the square root.
- Marking starts at `factor * factor`. Which loop does it depends on the factor:
  - **3 to 61, and up to 95 without AVX-512:** the pattern of multiples repeats every `factor` vectors and is OR-ed
    in, one vector per store. The pattern is built when the sieve finds the factor, in every pass, by marking 64
    multiples and copying the rest; nothing is kept between passes. The vectors are the widest the hardware
    accelerates: 512-bit with AVX-512, 256-bit with AVX2, 128-bit on arm64. With no vectors at all these factors
    use the word loop.
  - **67 to 173, with AVX-512:** also one vector per store, but no pattern is built. A 64-bit
    lane holds at most one multiple of such a factor, so each vector's mask is 1 shifted left, per lane, by the
    distance to the next multiple; a distance of 64 or more leaves the lane empty. From one vector to the next
    every distance drops by 512 modulo the factor. The segmented entry keeps the stored pattern for as many
    of these as its pattern buffer holds, which is up to 97, and computes the masks from 101 on.
  - **the rest up to 129:** 64-bit words. Each word is read once, gets its bits, and is written once. With AVX-512
    no factor is left for this loop.
  - **above that:** the "extreme" loop, single-bit ORs with fixed masks and offsets, sixteen per round.
- The word and "extreme" loops are 96 generated methods in `Markers.Generated.cs`, which is checked in.
  `tools/GenMarkers.cs` wrote it and is kept for reference. The build does not run it.
- The buffer and the patterns start on a cache line, so the marking splits no vector over two. .NET aligns an
  array to 8 bytes only, so the buffer is allocated 63 bytes larger and the sieve starts at the first line in it.
- The buffer is a whole number of 512-bit vectors long, so the last vector is OR-ed whole too. That can set bits
  above the limit, which are never read as numbers.
- The 512-bit loop was 10 to 15% faster than the 256-bit one for both entries on the machine below.

No `unsafe` and no pointers in these two entries. The 512-bit, word and "extreme" loops use `Unsafe.Add` behind one
range check per run, and the class is `[SkipLocalsInit]`: its stack buffers are written before they are read.
Little-endian only, and I only ran them on x64.

To build and run without Docker:

```
dotnet run -c Release
```

Only a change to the generator needs it run again, and the new file committed:

```
dotnet run --file tools/GenMarkers.cs -- Markers.Generated.cs
```

Output on a Ryzen 9 9950X, Windows 11, .NET 10, in Docker, one run:

```
italytoast-dense-and-sparse;23992;5.00013;1;algorithm=base,faithful=yes,bits=1
italytoast-stride8;28342;5.00009;1;algorithm=base,faithful=yes,bits=1
italytoast-stride8-blocks16k;46692;5.00007;1;algorithm=base,faithful=yes,bits=1
italytoast-stride8-blocks32k;47473;5.00001;1;algorithm=base,faithful=yes,bits=1
italytoast-stride8-blocks64k;42173;5.00011;1;algorithm=base,faithful=yes,bits=1
pbednarcik-hybrid;156681;5.00001;1;algorithm=base,faithful=yes,bits=1
pbednarcik-hybrid-segmented;189677;5.00002;1;algorithm=other,faithful=yes,bits=1
```

Credits for these entries:

- Mike Barber (@mike-barber), the original author of `PrimeRust/solution_1`, where the extreme-hybrid approach comes from.
- @GordonBGood for the extreme and extreme-hybrid marking, and @serg-gini for the D version of it.
- @davepl and Pol Marcet for the run-time vector masks in `PrimeCPP/solution_5`.
- Rogier van Dam (@rogiervandam) for copying the combined pattern of the first factors, from `PrimeC/solution_5`.
