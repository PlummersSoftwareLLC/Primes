#!/usr/bin/env python3
"""Checks sieve.mu and its ROM without Interim. verify.sh calls it; README.md says what each check is.

verify.py compare <PROM folder> <Mu's .MB file>     the ROM of the solution against the one that Xerox's Mu assembles
verify.py burn <Mu's .MB file> <folder>             Mu's output as PROM images, for ContrAlto 2
verify.py adapt <PROM folder> <folder>              the ROM of the solution as it is, in the folder that ContrAlto 2 reads
verify.py memory <dump of the memory>               the sieve that the Alto left, bit by bit
verify.py list <PROM folder> <sieve.mu>             each microinstruction: its fields, what they say, and its source
"""
import pathlib
import shutil
import struct
import sys

from alto_rom import CONSTANT_PROMS, CONSTANTS, MICROCODE_PROMS, ROM, SECOND_K_PROMS, WORDS, differences
from sieve_for_mu import Program

LIMIT = 1_000_000
SIEVE = 0o100000 - 31250
FINISHED, PASS_COUNT = 0o1000, 0o1001
COLUMNS = "addr  octal word     RSEL ALUF BS F1 F2 T L NEXT  {:<34} line  source"


def compare(proms, mu):
    ours, other = ROM.from_proms(proms), ROM.from_mu(mu)
    compared, different = differences(ours, other)
    for here, there, task in different:
        print("%04o: %s   Mu, %04o: %s" % (here, ours.symbols(here, task), there, other.symbols(there, task)))
    print("%d microinstructions of Mu, %d compared with the ROM, %d different" % (len(other.words), compared, len(different)))
    return not different and compared == len(other.words)


def burn(mu, folder):
    ROM.from_mu(mu).write_proms(folder)
    return True


def adapt(proms, folder):
    target = pathlib.Path(folder) / "AltoII"
    target.mkdir(parents=True, exist_ok=True)
    for name in MICROCODE_PROMS + CONSTANT_PROMS:
        shutil.copyfile(pathlib.Path(proms) / name, target / name)
    for name in SECOND_K_PROMS:
        (target / name).write_bytes(bytes(WORDS))
    (target.parent / "ACSOURCE.NEW").write_bytes(bytes(CONSTANTS))
    return True


def is_prime(number):
    return number > 1 and all(number % factor for factor in range(3, int(number ** 0.5) + 1, 2))


def memory(dump):
    data = pathlib.Path(dump).read_bytes()
    words = struct.unpack("<%dH" % (len(data) // 2), data)
    primes, wrong = 1, 0  # 2 is not in the sieve, which has only the odd numbers
    for number in range(1, LIMIT, 2):
        bit = number // 2
        marked = words[SIEVE + bit // 16] >> 15 - bit % 16 & 1
        primes += 1 - marked
        wrong += marked == is_prime(number)
    print("%d passes, %d primes below 1,000,000, %d of the 500,000 bits wrong" % (words[PASS_COUNT], primes, wrong))
    return words[FINISHED] == 0o177777 and wrong == 0


def addresses(rom, program):
    """{number of the step: (address, task)}: follows the source and the ROM together from the 16 tasks."""
    labels = {step.label: index for index, step in enumerate(program.steps) if step.label}
    found, pending = {}, [(labels[label], task, task) for task, label in program.starts.items()]
    while pending:
        index, address, task = pending.pop()
        if index in found:
            continue
        found[index] = address, task
        following = [labels[each] for each in program.steps[index].targets] or [index + 1]
        pending += [(each, rom.instruction(address).next | which, task) for which, each in enumerate(following)]
    return found


def list_rom(proms, source):
    rom, program = ROM.from_proms(proms), Program(pathlib.Path(source).read_text().splitlines())
    print(COLUMNS.format("what the fields say"))
    for index, (address, task) in sorted(addresses(rom, program).items()):
        each, step = rom.instruction(address), program.steps[index]
        word = rom.words[address]
        print("%04o  %06o,%06o  %02o   %02o   %o  %02o %02o %o %o %04o  %-34s %4d  %s" % (
            address, word >> 16, word & 0xFFFF, each.rselect, each.aluf, each.bs, each.f1, each.f2, each.load_t, each.load_l, each.next,
            rom.symbols(address, task), step.line, ("" if step.label in (None, "START%o" % task) else step.label + ": ") + step.text))
    return True


if __name__ == "__main__":
    COMMANDS = {"compare": compare, "burn": burn, "adapt": adapt, "memory": memory, "list": list_rom}
    if len(sys.argv) < 3 or sys.argv[1] not in COMMANDS:
        sys.exit(__doc__)
    sys.exit(0 if COMMANDS[sys.argv[1]](*sys.argv[2:]) else 1)
