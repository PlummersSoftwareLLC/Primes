"""The microcode ROM of an Alto II: its PROM images, Mu's output, and the microinstruction of the Alto Hardware Manual.

Nothing here comes from Interim. The fields and functions are those of the manual, section 2.1 and appendix A; the order
of the PROMs is the one in which ContrAlto 2 reads the images of a real Alto (UCodeMemory.cs, ConstantMemory.cs).
"""
import pathlib
import struct
from collections import namedtuple

WORDS = 1024
CONSTANTS = 256

MICROCODE_PROMS = ("U55", "U64", "U65", "U63", "U53", "U60", "U61", "U62")  # bits 0-3, 4-7 ... 28-31
CONSTANT_PROMS = ("C0", "C1", "C2", "C3")
CONSTANT_LINES = (7, 2, 1, 0, 3, 4, 5, 6)                                   # the PROM's line of each address bit
COMPLEMENTED = 0x00088400                                                   # the high bits of F1 and F2, and LOAD L (8.3)
SECOND_K_PROMS = ("U54", "U74", "U75", "U73", "U52", "U70", "U71", "U72")    # a second ROM, that ContrAlto 2 wants there

Instruction = namedtuple("Instruction", "rselect aluf bs f1 f2 load_t load_l next")

CONSTANT = 7
R_SOURCE, R_LOAD, NO_SOURCE, MD = 0, 1, 2, 5
BRANCHES = {1, 2, 3, 5}                     # F2 of every task that OR only 1 into NEXT
DVT, EVENFIELD = 0o14, 0o10
EMULATOR, KSEC, DWT, CURT, DHT = 0, 4, 0o11, 0o12, 0o13

ALU = ("BUS", "T", "BUS OR T", "BUS AND T", "BUS XOR T", "BUS+1", "BUS-1", "BUS+T", "BUS-T", "BUS-T-1", "BUS+T+1", "BUS+SKIP",
       "BUS.T", "BUS AND NOT T", "?", "?")
T_FROM_ALU = {0, 2, 5, 6, 0o12, 0o13, 0o14}
F1 = {0: "", 1: "MAR<-", 2: "TASK", 3: "BLOCK", 4: "L LSH 1", 5: "L RSH 1", 6: "L LCY 8", 7: "<-CONSTANT"}
F2 = {0: "", 1: "BUS=0", 2: "SH<0", 3: "SH=0", 4: "BUS", 5: "ALUCY", 6: "MD<-", 7: "<-CONSTANT"}
F1_OF_TASK = {(KSEC, 0o14): "CLRSTAT", (KSEC, 0o15): "KCOMM<-"}
F2_OF_TASK = {(DWT, 0o10): "DDR<-", (CURT, 0o10): "XPREG<-", (CURT, 0o11): "CSR<-", (DHT, 0o11): "SETMODE<-", (DVT, 0o10): "EVENFIELD"}


def decode(word):
    """The fields of appendix A, from a word whose complemented bits are already put right."""
    return Instruction(word >> 27, word >> 23 & 0xF, word >> 20 & 7, word >> 16 & 0xF, word >> 12 & 0xF, word >> 11 & 1, word >> 10 & 1, word & 0x3FF)


def reversed_bits(value, count):
    return int(format(value, "0%db" % count)[::-1], 2)


class ROM:
    def __init__(self, words, constants):
        self.words, self.constants = words, constants

    @classmethod
    def from_proms(cls, folder):
        images = {name: (pathlib.Path(folder) / name).read_bytes() for name in MICROCODE_PROMS + CONSTANT_PROMS}
        words, constants = {}, {}
        for address in range(WORDS):
            word = 0
            for name in MICROCODE_PROMS:
                word = word << 4 | images[name][address ^ WORDS - 1]
            words[address] = word ^ 0xFFFFFFFF ^ COMPLEMENTED
        for address in range(CONSTANTS):
            constant = 0
            for name in CONSTANT_PROMS:
                constant = constant << 4 | reversed_bits(images[name][constant_line(address)], 4)
            constants[address] = constant ^ 0xFFFF
        return cls(words, constants)

    @classmethod
    def from_mu(cls, path):
        """Mu's .MB file: blocks of 16-bit words, 0 end, 1 a word, 2 an address, 4 a memory, 5 a symbol."""
        data, position = pathlib.Path(path).read_bytes(), 0
        words, constants, memory, address = {}, {}, 0, 0

        def take():
            nonlocal position
            position += 2
            return struct.unpack_from(">H", data, position - 2)[0]

        def skip_name():
            nonlocal position
            position = (data.index(0, position) + 2) & ~1

        while (block := take()) != 0:
            if block == 1:
                take()
                if memory == 1:
                    constants[address] = take() ^ 0xFFFF
                else:
                    nibbles = format(take() << 16 | take(), "032b")
                    word = int("".join(nibbles[each:each + 4][::-1] for each in range(0, 32, 4)), 2)
                    words[address] = word ^ COMPLEMENTED
                address += 1
            elif block == 2:
                memory, place = take(), take()
                if memory == 1:
                    address = reversed_bits(place >> 1 & 0xF, 4) << 4 | place >> 4 & 0xE | place & 1
                else:
                    address = place & 0xFF00 | reversed_bits(~place & 0xFF, 8)
            elif block == 4:
                take(), take(), skip_name()
            elif block == 5:
                take(), take(), skip_name()
            else:
                raise ValueError("not a .MB file: block %d" % block)
        return cls(words, constants)

    def write_proms(self, folder):
        """The images that ContrAlto 2 loads, in its folder ROM: what is not in the ROM is written as zeros."""
        proms = pathlib.Path(folder) / "AltoII"
        proms.mkdir(parents=True, exist_ok=True)
        for index, name in enumerate(MICROCODE_PROMS):
            image = bytearray(WORDS)
            for address in range(WORDS):
                lines = self.words.get(address, 0) ^ 0xFFFFFFFF ^ COMPLEMENTED
                image[address ^ WORDS - 1] = lines >> 28 - 4 * index & 0xF
            (proms / name).write_bytes(image)
        for index, name in enumerate(CONSTANT_PROMS):
            image = bytearray(CONSTANTS)
            for address in range(CONSTANTS):
                lines = self.constants.get(address, 0xFFFF) ^ 0xFFFF
                image[constant_line(address)] = reversed_bits(lines >> 12 - 4 * index & 0xF, 4)
            (proms / name).write_bytes(image)
        for name in SECOND_K_PROMS:
            (proms / name).write_bytes(bytes(WORDS))
        (proms.parent / "ACSOURCE.NEW").write_bytes(bytes(CONSTANTS))

    def instruction(self, address):
        return decode(self.words[address])

    def constant(self, instruction):
        """The constant that the microinstruction puts on the bus, or None: F1 = 7, F2 = 7 or BS > 4 (2.2)."""
        if CONSTANT in (instruction.f1, instruction.f2) or instruction.bs > 4:
            return self.constants[instruction.rselect << 3 | instruction.bs]
        return None

    def tasks(self):
        """{address: task} of every microinstruction that can run, from the 16 where the tasks start."""
        return {address: task for (address, _), task in self.edges().items()}

    def edges(self):
        """{(address, whether the one before it branches): task}"""
        found, pending = {}, [(task, False, task) for task in range(16)]
        while pending:
            address, branched, task = pending.pop()
            if (address, branched) not in found:
                found[address, branched] = task
                instruction = self.instruction(address)
                for following in targets(instruction, branched):
                    pending.append((following, branches(instruction, task), task))
        return found

    def meaning(self, address, task):
        """What the microinstruction does, without what depends on the place of a constant or on a field it does not use."""
        each = self.instruction(address)
        by_constant = CONSTANT in (each.f1, each.f2)
        functions = tuple(0 if function == CONSTANT else function for function in (each.f1, each.f2))
        if each.bs in (R_SOURCE, NO_SOURCE) and not by_constant and not uses_bus(each, task):
            return (None, each.aluf, None, functions, each.load_t, each.load_l, None)
        uses_rselect = (not by_constant and each.bs in (R_SOURCE, R_LOAD, 3, 4)) or (each.f1 == 1 and each.rselect == 0o37)
        return (each.rselect if uses_rselect else None, each.aluf, None if by_constant else each.bs, functions, each.load_t, each.load_l,
                self.constant(each))

    def symbols(self, address, task):
        """The microinstruction with the names of the manual."""
        each, constant = self.instruction(address), self.constant(self.instruction(address))
        by_constant = CONSTANT in (each.f1, each.f2)
        registers = "S%o" if each.bs in (3, 4) else "R%o"
        source = "%oB" % constant if by_constant else {R_SOURCE: registers, 3: registers, MD: "MD"}.get(each.bs, "-1" if each.bs == NO_SOURCE else "0")
        source = source % each.rselect if "%" in source else source
        alu = ALU[each.aluf].replace("BUS", source)
        f1 = F1_OF_TASK.get((task, each.f1)) or F1[each.f1]
        f2 = F2_OF_TASK.get((task, each.f2)) or F2[each.f2]
        parts = []
        if each.f1 == 1:
            parts.append("MAR<- " + alu)
        if each.load_l:
            parts.append("L<- " + alu)
        if each.load_t:
            parts.append("T<- " + (alu if each.aluf in T_FROM_ALU else source))
        if each.bs in (R_LOAD, 4) and not by_constant:
            parts.append((registers % each.rselect) + "<- " + ("M" if each.bs == 4 else f1 if each.f1 in (4, 5, 6) else "L"))
        for name in (f1, f2):
            if name.endswith("<-") and name != "MAR<-":
                parts.append(name + " " + source)
            elif name and "<-" not in name and not name.startswith("L "):
                parts.append(name)
        return ", ".join(parts) or "NOP"


def constant_line(address):
    return sum((address >> bit & 1) << line for bit, line in enumerate(CONSTANT_LINES))


def uses_bus(instruction, task):
    return bool(instruction.load_t or instruction.load_l or instruction.f1 == 1 or instruction.f2 in (1, 4, 6)
                or F1_OF_TASK.get((task, instruction.f1), "").endswith("<-") or F2_OF_TASK.get((task, instruction.f2), "").endswith("<-"))


def branches(instruction, task):
    return instruction.f2 in BRANCHES or (task == DVT and instruction.f2 == EVENFIELD)


def targets(instruction, branched):
    """Where it can go: the branch of the microinstruction before it ORs 1 into its NEXT (2.1, 2.4)."""
    return (instruction.next, instruction.next | 1) if branched else (instruction.next,)


def differences(ours, other):
    """Walks both ROMs from the 16 tasks at once. Returns how many pairs of microinstructions it compared and those that differ."""
    pairs, different, pending = {}, [], [(task, task, False, task) for task in range(16)]
    seen = set()
    while pending:
        here, there, branched, task = pending.pop()
        if (here, there, branched) in seen:
            continue
        seen.add((here, there, branched))
        if pairs.setdefault(here, there) != there or ours.meaning(here, task) != other.meaning(there, task):
            different.append((here, there, task))
            continue
        follow = branches(ours.instruction(here), task)
        for one, two in zip(targets(ours.instruction(here), branched), targets(other.instruction(there), branched)):
            pending.append((one, two, follow, task))
    return len(pairs), different
