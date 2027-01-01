# Xerox Alto microcode solution by DiegoGomezDeck

![Algorithm](https://img.shields.io/badge/Algorithm-base-green)
![Faithfulness](https://img.shields.io/badge/Faithful-no-yellowgreen)
![Parallelism](https://img.shields.io/badge/Parallel-no-green)
![Bit count](https://img.shields.io/badge/Bits-1-green)

This is the sieve in microcode of the [Xerox Alto](https://en.wikipedia.org/wiki/Xerox_Alto), the computer that Xerox PARC built in 1973. There is no operating system and no program in memory: the sieve is what the ROM of the processor has in it, and the Alto starts in it when it is turned on.

**It runs on a simulated Alto, and the time in the output is the time of the Alto, not of the computer that simulates it.** The simulator is [Interim](https://github.com/DiegoGomezDeck/Interim), by the same author. So the result says how fast an Alto is, and it is the same on every machine.

You can also [see it work in the browser](https://diegogomezdeck.github.io/Interim/prime-sieve/): the memory of the sieve is what the screen of the Alto shows.

## What is in each file

| File | What it does |
| - | - |
| [sieve.mu](sieve.mu) | The solution, in microcode: the sieve, the 5 seconds and the count of passes |
| [run-sieve.cpp](run-sieve.cpp) | Turns the simulated Alto on, waits until the microcode says that it has finished, and prints what it left in memory. It also counts the primes, to check them |
| [Dockerfile](Dockerfile) | Builds the simulator and the microassembler from source, and with them the ROM and the program |
| [verify](verify/README.md) | Checks of the microcode and of its ROM that do not use Interim |

## The implementation

- The sieve has one bit for each odd number: 500,000 bits, 31,250 of the 65,536 words of the memory. A bit at 1 says that the number is not prime.
- Each pass clears the sieve and takes the factors from the sieve itself, trying each odd number from 3 on. It marks the multiples of a factor one by one, from its square, each 2 * factor after the last, and stops when the square is past 1,000,000.
- A mark takes 10 cycles, the shortest time in which the Alto can fetch a word and store it. The multiples go through the bits of a word in an order that comes back every 16 marks, so the 16 masks and the words between them are computed once for each factor and kept in registers.
- The time is counted by the memory refresh task, that the hardware wakes every 224 cycles, about 38 microseconds. After each pass the microcode looks at it, and stops when 5 seconds have gone by.
- The screen is on. It takes many of the cycles of the memory, so the sieve would be faster with it off, but it shows the sieve itself, 606 by 808 dots, while it works.

It is unfaithful: the size of the sieve is fixed, and there is nothing like a class.

### What it leaves in memory

Addresses in octal.

| Address | What |
| - | - |
| 1000 | 0 while it works, 177777 when it has finished |
| 1001 | Whole passes made |
| 1002, 1003 | Times that the refresh task has run since the start, high word and low word |
| 2756 to 77777 | The sieve |

### The language

The microcode of the Alto was open to its users: machines with a writable control store ran the microcode that they loaded, and the [Alto Hardware Manual](http://www.bitsavers.org/pdf/xerox/alto/) describes it. `sieve.mu` was written from that manual and takes nothing from Xerox's own microcode.

The microassembler is new. It is part of Interim, its language is described in [Interim's reference](https://github.com/DiegoGomezDeck/Interim/blob/main/docs/reference.md#microcode-of-our-own), and it uses the names of the manual. It covers what this microcode needs, not yet all the functions of the Alto, but it has nothing about sieves in it: each line of code of `sieve.mu` is one microinstruction, and `.repeat` only copies lines. They are 662 in all, of the 1,024 that fit in the ROM.

### Checked without Interim

The microassembler and the simulator are both new, so the microcode was also checked with tools that are not:

- The ROM runs in [ContrAlto 2](https://github.com/jdersch/Contralto2), with no changes to it. It makes the same two passes and leaves the same sieve, with each of its 500,000 bits right.
- Mu, Xerox's own microassembler, assembles `sieve.mu` once it is spelled in its language. Its 662 microinstructions do the same as those of the ROM, one by one. The ROM that it makes runs in ContrAlto 2 too.
- A [listing](verify/listing.txt) has each microinstruction with its fields, to compare with the Alto Hardware Manual.

`verify/verify.sh` repeats all of it, or one check at a time. [Its README](verify/README.md) explains each check, and why ContrAlto 2 takes 0.9 % fewer cycles.

It has not been run on a real Alto.

## Run instructions

```bash
docker build -t alto-microcode-primes .
docker run --rm alto-microcode-primes
```

The build downloads only the files of Interim that it needs, less than 1 MB, at a fixed commit.

## Output

```log
Primes below 1,000,000: 78498, 38245000 cycles of a simulated Xerox Alto II
DiegoGomezDeck;2;6.503543;1;algorithm=base,faithful=no,bits=1
```

A pass takes 3.25 seconds, so the second one ends after 6.5. The first line goes to standard error.
