# Go solution by ssovest and pbednarcik

Collection of single-threaded Go solutions.

## Run instructions

 - Install [Go](https://golang.org/)

 - Generate code
```
cd path/to/solution
go generate
```

 - (Optional) Run tests
```
go test
```

 - Build
```
go build -gcflags="-B"
```

 - Run
```
./primego [args]
```

### Command line args:

`-drag-race=X`: Run the solution in the drag-race mode. If `true`, it will run implementations from the preset defined in `configs/drag-race.json` and produce output in the "official" format. Other flags do nothing in the drag-race mode. Default is `true`.

`-limit=X`: Limit. Default is `1_000_000`.

`-time=X`: Duration, in [Go duration format](https://pkg.go.dev/time@go1.17#ParseDuration). Default is `"5s"`.

`-run=X`: Run only implementations that match a provided [Go regex](https://pkg.go.dev/regexp/syntax@go1.17). Default is `"."`.

`-block=X`: Block size for `blocks` and `segmented` versions, *in bits*. Default is `128_000`.

`-prof`: If set, running implementations will be profiled, profile data will be written to the `profile` folder to a file with a name corresponding to the implementation's label. Refer to https://go.dev/blog/pprof for some info on how to use Go profiling tools.

## Output

AMD A4-3305M 1.9 GHz, Windows 7 64 bit
```
ssovest-go-other-u64;16367;5.0028852;1;algorithm=other,bits=1,faithful=yes
ssovest-go-other-u32-seg-16k;12225;5.0142868;1;algorithm=other,bits=1,faithful=yes
ssovest-go-other-u32-block-16k;11817;5.0012861;1;algorithm=other,bits=1,faithful=yes
ssovest-go-other-u32-rblock-16k;11486;5.0022861;1;algorithm=other,bits=1,faithful=yes
ssovest-go-stride-u32;9644;5.0022861;1;algorithm=base,bits=1,faithful=yes
ssovest-go-stride-u32-block-16k;8194;5.0022861;1;algorithm=base,bits=1,faithful=yes
ssovest-go-stride-u32-rblock-16k;8259;5.0022861;1;algorithm=base,bits=1,faithful=yes
ssovest-go-simple-u32;3005;5.0018852;1;algorithm=base,bits=1,faithful=yes
```

## The pbednarcik-go-hybrid entries

Two entries by @pbednarcik in `hybrid.go`. Both are single-threaded, 1-bit and faithful. They bring their own buffer,
so their config entries have no `storage`.

- `pbednarcik-go-hybrid` is the base algorithm: every factor marks the whole buffer before the next one is searched.
- `pbednarcik-go-hybrid-seg-32k` does the same marking one 32 KB segment at a time, so it stays in the L1 cache. Each
  factor stops at the end of a segment and continues in the next one. That makes it a segmented sieve, labelled
  `other`.

Most of the ideas are borrowed. The marking is @GordonBGood's "extreme-hybrid", and the run-time vector masks follow
`PrimeCPP/solution_5`.

How the marking works:

- One bit per odd number in a `[]uint64`. A set bit means composite.
- The next factor is found by testing the bits in order, up to the square root.
- Marking starts at `factor * factor`. Which loop does it depends on the factor:
  - **up to 127:** the pattern of multiples repeats every `factor` 256-bit vectors, so it is built once and OR-ed
    in, one vector per store. It is built by marking 64 multiples and copying the rest. This needs amd64 with AVX2.
  - **up to 129, where there are no vectors:** the same with 64-bit words. Each word is read once, gets its bits,
    and is written once.
  - **above that:** the "extreme" loop, eight single-bit ORs per round with fixed masks and offsets.
- The word and "extreme" loops are 96 generated functions. `tools/hybridgen` writes them with `go generate`.
- The patterns start on a cache line, so no 32-byte load is split over two.

Two things in the build and the runner are there for these entries:

- The vector loop uses `simd/archsimd`, which is still experimental in Go 1.27, so the Dockerfile sets
  `GOEXPERIMENT=simd`. Without it the same source builds and uses the word loops. On arm64 it runs without vectors,
  and I did not test it there.
- A config entry can set `gc_percent`. The only garbage of these entries is one sieve per pass, and with the
  collector's target at 400% instead of 100% it runs less often. The runner sets it for that entry only and puts
  the old value back afterwards.

The "extreme" loop and the vector loop use `unsafe.Add` behind one range check per call. Little-endian only.

Output of all entries on a Ryzen 9 9950X, Windows 11, Go 1.27, in Docker, one run:

```
ssovest-go-other-u64;64068;5.000666111;1;algorithm=other,bits=1,faithful=yes
ssovest-go-other-u32-seg-16k;53786;5.001169287;1;algorithm=other,bits=1,faithful=yes
ssovest-go-other-u32-block-16k;53195;5.001011536;1;algorithm=other,bits=1,faithful=yes
ssovest-go-other-u32-rblock-16k;54164;5.000390001;1;algorithm=other,bits=1,faithful=yes
ssovest-go-stride-u32;32673;5.000637566;1;algorithm=base,bits=1,faithful=yes
ssovest-go-stride-u32-block-16k;31401;5.000319138;1;algorithm=base,bits=1,faithful=yes
ssovest-go-stride-u32-rblock-16k;33239;5.001139849;1;algorithm=base,bits=1,faithful=yes
ssovest-go-simple-u32;15457;5.000810253;1;algorithm=base,bits=1,faithful=yes
pbednarcik-go-hybrid;106673;5.000411963;1;algorithm=base,bits=1,faithful=yes
pbednarcik-go-hybrid-seg-32k;117175;5.001524924;1;algorithm=other,bits=1,faithful=yes
```

Credits for these entries:

- @GordonBGood for the extreme and extreme-hybrid marking, and @serg-gini for the D version of it.
- @davepl and Pol Marcet for the run-time vector masks in `PrimeCPP/solution_5`.
