# Checks that do not use Interim

`sieve.mu` was written with a microassembler and a simulator that are both new. These checks leave both of them out, and use an emulator and a microassembler that existed before:

- [ContrAlto 2](https://github.com/jdersch/Contralto2), the Alto emulator by Josh Dersch that began at the Living Computers museum, with no changes.
- Mu, the microassembler that Xerox PARC wrote for the Alto. This is the version of March 6, 1979.

With Docker, each check is one command, and `./verify.sh` alone runs the three:

| Command | What it checks |
| - | - |
| `./verify.sh contralto` | The ROM of the solution runs in ContrAlto 2, and leaves the right sieve |
| `./verify.sh mu` | Xerox's Mu assembles `sieve.mu`, its microinstructions do the same as those of the ROM, and its ROM runs in ContrAlto 2 |
| `./verify.sh manual` | [listing.txt](listing.txt), which has the fields of each microinstruction as the Alto Hardware Manual defines them, is what the ROM has |

They build the image of the solution and take the ROM out of it. The output of the three:

```log
The ROM of the solution, in ContrAlto 2
ContrAlto 2: 2 passes, 37889732 cycles
2 passes, 78498 primes below 1,000,000, 0 of the 500,000 bits wrong
sieve.mu, assembled by Xerox's Mu on the Alto of ContrAlto 2
662 microinstructions of Mu, 662 compared with the ROM, 0 different
The ROM that Mu made, in ContrAlto 2
ContrAlto 2: 2 passes, 37889732 cycles
2 passes, 78498 primes below 1,000,000, 0 of the 500,000 bits wrong
The fields of the manual: listing.txt against the ROM of the solution
662 microinstructions, the same in both
```

The ROMs, the disk and the programs of Xerox are not in this repository. The build downloads them from where they are already published: the repository of ContrAlto 2, and a copy of the files of PARC that the Computer History Museum released.

## The ROM in ContrAlto 2

[RunInContrAlto.cs](RunInContrAlto.cs) turns on ContrAlto's Alto II with the ROM of the solution in the place of Xerox's, no disk, and no window. When the microcode says that it has finished, [verify.py](verify.py) reads the memory and compares each of the 500,000 bits of the sieve with a primality test by trial division.

ContrAlto 2 looks for some files that the solution does not have, and refuses to start without them: a second 1K of ROM and a PROM for the instructions of the Nova. They are written as zeros, and the sieve uses neither.

## Xerox's Mu

Mu cannot read `sieve.mu` as it is, because its language is another one. [sieve_for_mu.py](sieve_for_mu.py) writes it again for Mu, one microinstruction for each one and in the same order. What changes is the spelling:

| sieve.mu | Mu |
| - | - |
| `L<- ADDRESS + T, TASK` | `L_ADDRESS+T, TASK;` |
| `:TEST\|PASSED` | `:TEST;`, and before the code `!1,2,TEST,PASSED;` |
| `.repeat 16` to `.end` | the lines, 16 times |
| `.register ADDRESS 24B` | `$ADDRESS $R24;` |
| a constant, such as `15` | `K17`, after `$K17 $17;` |
| `MASK0<- M` | `MASK0_L;`, which is how Mu writes the load of an S register |

The definitions of `L`, `MAR`, `TASK` and the rest are Xerox's own, from `AltoConsts23.mu`. It does not have the seven functions of the display and the disk that the sieve uses, so `sieve_for_mu.py` defines them, in the same notation.

Mu then runs on the emulated Alto, under the Alto's operating system. It says `1226 (662) instructions, 0 errors, 0 warnings`: 1226 is 662 in octal.

Mu chooses other addresses than our microassembler, so the two ROMs are not equal byte by byte. The comparison starts at the 16 addresses where the tasks start, and follows both ROMs at once through every branch. At each step the two microinstructions must do the same: the same register, ALU function, bus source, F1, F2, loads, and value of the constant. What it lets pass is the address of a microinstruction or a constant, and the bus source of a microinstruction that does not use the bus.

Then the output of Mu goes into PROM images and runs in ContrAlto 2, as the ROM of the solution did. In this part there is nothing of Interim at all, neither the microassembler nor the simulator. It takes the same number of cycles.

## The fields of each microinstruction

[listing.txt](listing.txt) has the 662 microinstructions of the ROM, each with its address, its 32 bits, its fields, what they say, and the line of `sieve.mu` that it comes from. All but the line numbers are in octal. For example:

```log
addr  octal word     RSEL ALUF BS F1 F2 T L NEXT  what the fields say                line  source
0205  121600,002206  24   07   0  00 00 0 1 0206  L<- R24+T                            95  L<- ADDRESS + T
```

To read it with appendix A of the [Alto Hardware Manual](http://www.bitsavers.org/pdf/xerox/alto/), "Microinstruction summary": RSELECT 24 is the register `ADDRESS`, ALUF 7 is BUS+T, BS 0 reads the register, F1 and F2 are 0, and L is loaded. The next microinstruction is at 206.

| Bits | Field |
| - | - |
| 0-4 | RSELECT |
| 5-8 | ALUF |
| 9-11 | BS |
| 12-15 | F1 |
| 16-19 | F2 |
| 20, 21 | LOAD T, LOAD L |
| 22-31 | NEXT |

- A constant comes from the constant memory, at RSELECT and BS together, when F1 or F2 is 7. The listing gives its value.
- After a branch the address is NEXT, or NEXT + 1 when the condition holds.
- The word is the one of the manual's fields. In the PROMs, the high bits of F1 and F2 and the bit of LOAD L are complemented (section 8.3), and the address and data lines are inverted.

[alto_rom.py](alto_rom.py) reads the PROM images and has the tables of the manual. It takes nothing from Interim. Those tables were copied from the manual by hand, so they are what there is to check by eye: they are at the top of the file, and appendix A is one page. That the fields are also what each line of `sieve.mu` asks for is what the check with Mu shows, with the tables of Xerox. `./verify.sh listing` writes the listing again, from the ROM in the image.

## Why the cycles are not the same

Two passes take 37,889,732 cycles in ContrAlto 2 and 38,244,531 in Interim, 0.9 % more. Most of it comes from two differences in the display, which takes memory cycles from the sieve:

- **The length of a line of the screen.** The manual says that the refresh task runs once every 224 cycles, once a line (RCLK, section 3.1). In ContrAlto 2 a visible line takes about 234. It waits two words more than it needs at the start of a line, at a place that its source marks with "TODO". So in the same time it shows fewer lines, and the sieve has more of the memory.
- **The cursor task.** The sieve has no cursor, so its cursor task runs once and then executes BLOCK. In the schematics of the display controller, that stops the task until the next field. In ContrAlto 2 it runs again at the next line, about 5 cycles each time.

The two go in opposite directions. In a copy of ContrAlto 2 with only these two changed, the two passes take 38,119,279 cycles, and the difference is 0.3 %. Nearly all of that is the length of a field. That copy was only to find the cause: the checks use ContrAlto 2 as it is.
