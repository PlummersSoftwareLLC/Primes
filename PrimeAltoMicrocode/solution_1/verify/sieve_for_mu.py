#!/usr/bin/env python3
"""Writes sieve.mu again in the language of Mu, Xerox's microassembler.

Usage: sieve_for_mu.py <sieve.mu> > <file for Mu>

Each microinstruction of sieve.mu gives one of Mu, in the same order. Only the spelling changes: .repeat is unrolled,
"<-" is "_", a number is octal, and the two targets of a branch are declared before with "!1,2,FALSE,TRUE;".
"""
import re
import sys
from collections import namedtuple

TASKS = {"EMULATOR": 0, "KSEC": 4, "ETHER": 7, "MRT": 0o10, "DWT": 0o11, "CURT": 0o12, "DHT": 0o13, "DVT": 0o14, "PART": 0o15, "KWD": 0o16}

# The functions that AltoConsts23.mu leaves to each program, in the notation that it has for the others.
FUNCTIONS = """\
$DDR		$L026010,000000,124000;	F2 = 10 of DWT
$XPREG		$L026010,000000,124000;	F2 = 10 of CURT
$CSR		$L026011,000000,124000;	F2 = 11 of CURT
$SETMODE	$L026011,000000,124000;	F2 = 11 of DHT
$EVENFIELD	$L024010,000000,000000;	F2 = 10 of DVT
$CLRSTAT	$L016014,000000,000000;	F1 = 14 of KSEC
$KCOMM		$L020015,000000,124000;	F1 = 15 of KSEC
"""

Step = namedtuple("Step", "line label text targets")  # one microinstruction, and its line in sieve.mu


def unrolled(lines):
    """(number of the line, its text) of each line with something in it, with the blocks of .repeat copied."""
    result, block, times = [], None, 0
    for number_of_line, line in enumerate(lines, 1):
        words = line.split("//")[0].split()
        if words[:1] == [".repeat"]:
            block, times = [], int(words[1])
        elif words == [".end"]:
            for copy in range(times):
                result += [(at, each.replace("##", str((copy + 1) % times)).replace("#", str(copy))) for at, each in block]
            block = None
        elif words:
            (result if block is None else block).append((number_of_line, " ".join(words)))
    return result


def number(text, names):
    total, sign = 0, 1
    for token in re.findall(r"[\w.]+|[-+]", text):
        if token in "+-":
            sign = 1 if token == "+" else -1
        else:
            total += sign * (names[token] if token in names else int(token[:-1], 8) if token.endswith("B") else int(token))
    return total


class Program:
    def __init__(self, source):
        self.constants, self.registers, self.used = {}, {}, {}
        self.pairs, self.starts, self.steps, self.lines = [], {}, [], []
        self.task = None
        for at, line in unrolled(source):
            self.read(at, line)

    def read(self, at, line):
        words = line.split(None, 2)
        if words[0] == ".constant":
            self.constants[words[1]] = number(words[2], self.constants)
        elif words[0] == ".register":
            self.registers[words[1]] = number(words[2], {})
        elif words[0] == ".task":
            self.task = TASKS[words[1]] if words[1] in TASKS else number(words[1], {})
        else:
            self.instruction(at, line)

    def instruction(self, at, line):
        label, rest = re.match(r"(?:([\w.]+):\s+)?(.*)", line).groups()
        if self.task is not None:
            label = label or "START%o" % self.task
            self.starts[self.task], self.task = label, None
        clauses = [self.clause(each.strip()) for each in rest.split(",")]
        targets = [each.strip()[1:].split("|") for each in rest.split(",") if each.strip().startswith(":")]
        self.steps.append(Step(at, label, rest, targets[0] if targets else []))
        self.lines.append(("%s:\t" % self.name(label) if label else "\t") + ", ".join(clauses) + ";")

    def clause(self, text):
        if text.startswith(":"):
            targets = [self.name(each) for each in text[1:].split("|")]
            if len(targets) == 2 and targets not in self.pairs:
                self.pairs.append(targets)
            return ":" + targets[0]
        parts = [each.strip() for each in text.split("<-")]
        if len(parts) == 1:
            return text
        if parts[-1] == "M" and parts[0] != "MD":
            parts[-1] = "L"  # Mu writes S_L: only M goes to an S register, and M has what L has
        return "_".join([self.name(each) for each in parts[:-1]] + [self.source(parts[-1])])

    def source(self, text):
        operand, *rest = text.split(None, 1)
        if operand in self.constants or operand[0].isdigit():
            value = number(operand, self.constants) & 0xFFFF
            operand = self.used.setdefault(value, "K%o" % value) if value else "0"  # AltoConsts23.mu: "0 is SUPER SPECIAL"
        rest = rest[0] if rest else ""
        if re.match(r"[-+]", rest):
            rest = rest.replace(" ", "")
        elif rest:
            rest = " " + rest
        return self.name(operand) + rest

    @staticmethod
    def name(text):
        return text.replace(".", "")

    def text(self):
        out = ["; sieve.mu in the language of Mu, written by sieve_for_mu.py", "", "#AltoConsts23.mu;", "", FUNCTIONS]
        out += ["$%s\t$R%o;" % (self.name(name), value) for name, value in self.registers.items()]
        out += [""] + ["$%s\t$%o;" % (name, value) for value, name in self.used.items()]
        out += ["", "!17,20," + ",".join(self.name(self.starts.get(task, "")) for task in range(16)) + ";"]
        out += ["!1,2,%s,%s;" % tuple(pair) for pair in self.pairs]
        return "\n".join(out + [""] + self.lines) + "\n"


if __name__ == "__main__":
    with open(sys.argv[1]) as source:
        sys.stdout.write(Program(source).text())
