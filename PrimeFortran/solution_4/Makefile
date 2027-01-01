FC = gfortran
HOST_ARCH := $(shell uname -m)
ifeq ($(HOST_ARCH),aarch64)
ARCHFLAGS ?= -mcpu=native
else
ARCHFLAGS ?= -march=native
endif
ifneq (,$(filter x86_64 i386 i686,$(HOST_ARCH)))
ARCHFLAGS += -mno-avx512f
endif
FFLAGS = -O3 $(ARCHFLAGS) -flto -funroll-loops -Wall -Wextra -std=f2008
OMPFLAGS = -fopenmp
LDFLAGS =
BULK_THRESHOLD ?= 160
BULK_REPEAT ?= 32
SCALAR_UNROLL ?= 8
GROUP_SIZE ?= 4
STREAM_SETUP ?= 2

.PHONY: all test test-threads clean
all: sieve verify

sieve.o: sieve.f90
	$(FC) $(FFLAGS) $(OMPFLAGS) -cpp -DBULK_THRESHOLD=$(BULK_THRESHOLD) -DBULK_REPEAT=$(BULK_REPEAT) -DSCALAR_UNROLL=$(SCALAR_UNROLL) -DGROUP_SIZE=$(GROUP_SIZE) -DSTREAM_SETUP=$(STREAM_SETUP) -c $< -o $@

main.o: main.f90 sieve.o
	$(FC) $(FFLAGS) $(OMPFLAGS) -c $< -o $@

verify.o: verify.f90 sieve.o
	$(FC) $(FFLAGS) $(OMPFLAGS) -c $< -o $@

sieve: sieve.o main.o
	$(FC) $(FFLAGS) $(OMPFLAGS) $(LDFLAGS) $^ -o $@

verify: sieve.o verify.o
	$(FC) $(FFLAGS) $(OMPFLAGS) $(LDFLAGS) $^ -o $@

test: verify
	./verify

test-threads: sieve
	./sieve 1 1000000 1
	./sieve 1 1000000 2

clean:
	rm -f *.o *.mod sieve verify
