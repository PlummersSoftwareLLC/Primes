.PHONY: all run clean

ALL=prime-bitarray prime-8bit prime-logical-array prime-fanch84103

FORTRAN=gfortran
#  -march=native just slows it down (?!)
FORTRANFLAGS=-Ofast

# Fanch84103's entries: one program, five variants (see README.md).
# fanch84103/kernels_generated.f90 is committed; it was written by
# tools/gen_kernels.f90, which is not part of the build.
FANCH_SRC=fanch84103/kernels_generated.f90 fanch84103/prime_sieve_mod.f90 fanch84103/main.f90
FANCH_FLAGS=-O3 -march=native -funroll-loops

all: $(ALL)

%: %.f08
	$(FORTRAN) $(FORTRANFLAGS) -o $@ $<

prime-fanch84103: $(FANCH_SRC)
	mkdir -p build-fanch84103
	$(FORTRAN) $(FANCH_FLAGS) -J build-fanch84103 -o $@ $(FANCH_SRC)

run: all
	@for program in $(ALL); do ./$${program}; done

clean:
	rm -rf $(ALL) *.mod build-fanch84103
