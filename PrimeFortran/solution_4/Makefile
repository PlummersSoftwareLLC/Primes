.PHONY: all run clean

FC = gfortran
FFLAGS = -O3 -march=native -funroll-loops

all: primes

# src/kernels_generated.f90 is committed; it was written by tools/gen_kernels.f90
# (see README.md), which is not part of the build.
primes: src/kernels_generated.f90 src/prime_sieve_mod.f90 src/main.f90
	mkdir -p build
	$(FC) $(FFLAGS) -J build -o $@ $^

run: primes
	./primes

clean:
	rm -rf build primes
