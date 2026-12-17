NASM ?= nasm
CC ?= gcc
NASMFLAGS ?= -f elf64 -g -F dwarf
SIMD_THRESHOLD ?= 224
VUNROLL ?= 4
GROUP_MASKS ?= 3
.PHONY: all test bench clean
all: sieve verify
%.o: %.asm
	$(NASM) $(NASMFLAGS) -DSIMD_THRESHOLD=$(SIMD_THRESHOLD) -DVUNROLL=$(VUNROLL) -DGROUP_MASKS=$(GROUP_MASKS) $< -o $@
sieve: main.o sieve.o
	$(CC) -pthread $^ -o $@
verify: verify.c sieve.o
	$(CC) -O2 -Wall -Wextra $^ -o $@
test: verify
	./verify
bench: sieve
	./sieve 5
clean:
	rm -f *.o sieve verify
