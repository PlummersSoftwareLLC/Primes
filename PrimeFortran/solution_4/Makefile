.PHONY: all run clean

FC = gfortran
FFLAGS = -O3 -march=native -funroll-loops

all: primes

# Code generator (written in Fortran): unrolled sieve kernels, see README.md.
build/gen_kernels: tools/gen_kernels.f90
	mkdir -p build/gen
	$(FC) -O1 -J build/gen -o $@ $<

src/kernels_generated.f90: build/gen_kernels
	./build/gen_kernels $@

primes: src/kernels_generated.f90 src/prime_sieve_mod.f90 src/main.f90
	mkdir -p build
	$(FC) $(FFLAGS) -J build -o $@ $^

run: primes
	./primes

clean:
	rm -rf build primes src/kernels_generated.f90
