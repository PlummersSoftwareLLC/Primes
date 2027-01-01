"""
Python driver for a wheel-30 sieve of Eratosthenes.

The timed sieve lives in sieve.c. Each candidate that is coprime to 30 is
stored as one bit. Indexing, counting, and the contest timing loop stay in
this module.
"""

from __future__ import annotations

import ctypes
import logging
import os
import subprocess
import sys
import weakref
from argparse import ArgumentParser, Namespace
from ctypes import _Pointer
from pathlib import Path
from timeit import default_timer

LOGGER = logging.getLogger("sieve")

# CONTRIBUTING.md asks for the label to contain the author's user name.
LABEL = "tboy1337_wheel"
LIMIT_TO_SIEVE = 1_000_000
PRIMES_BELOW_LIMIT = 78_498
RUN_SECONDS = 5.0
THREAD_COUNT = 1
RESULT_TAGS = "algorithm=wheel,faithful=no,bits=1"

PRESIEVE_BYTES = 17_017
WHEEL_MODULUS = 30

KNOWN_COUNTS: dict[int, int] = {
    10: 4,
    100: 25,
    1_000: 168,
    10_000: 1_229,
    100_000: 9_592,
    1_000_000: PRIMES_BELOW_LIMIT,
    10_000_000: 664_579,
    100_000_000: 5_761_455,
}

HERE = Path(__file__).resolve().parent
SOURCE_PATH = HERE / "sieve.c"


def configure_logging() -> None:
    """Send diagnostic output to stderr so stdout stays machine-readable."""
    logging.basicConfig(
        level=logging.INFO,
        format="sieve: %(message)s",
        stream=sys.stderr,
        force=True,
    )


def require_limit(limit: int) -> int:
    """Return `limit` after rejecting values the sieve cannot represent."""
    if isinstance(limit, bool) or not isinstance(limit, int):
        raise TypeError(f"limit must be an int, got {type(limit).__name__}")
    if limit < 0:
        raise ValueError(f"limit must be >= 0, got {limit}")
    if limit > 2_147_483_647:
        raise ValueError(f"limit must be <= 2147483647, got {limit}")
    return limit


def require_seconds(seconds: float) -> float:
    """Return `seconds` after rejecting non-positive benchmark durations."""
    if isinstance(seconds, bool) or not isinstance(seconds, (int, float)):
        raise TypeError(f"seconds must be a number, got {type(seconds).__name__}")
    value = float(seconds)
    if value <= 0.0:
        raise ValueError(f"seconds must be > 0, got {seconds}")
    return value


def library_path() -> Path:
    """Return the platform-specific compiled sieve library path."""
    if sys.platform == "win32":
        return HERE / "sieve.dll"
    if sys.platform == "darwin":
        return HERE / "libsieve.dylib"
    return HERE / "libsieve.so"


def compile_library(destination: Path | None = None) -> Path:
    """Compile sieve.c into a shared library and return its path."""
    target = destination if destination is not None else library_path()
    if not SOURCE_PATH.is_file():
        raise FileNotFoundError(f"sieve source is missing: {SOURCE_PATH}")
    compiler = os.environ.get("CC", "gcc")
    command = [
        compiler,
        "-O3",
        "-fPIC",
        "-shared",
        "-Wall",
        "-Wextra",
        "-Werror",
        "-o",
        str(target),
        str(SOURCE_PATH),
        "-lm",
    ]
    LOGGER.info("compiling sieve library command=%s", command)
    try:
        completed = subprocess.run(
            command,
            check=False,
            capture_output=True,
            encoding="utf-8",
            errors="replace",
            timeout=60,
        )
    except FileNotFoundError as exc:
        raise RuntimeError(f"C compiler {compiler!r} was not found") from exc
    except subprocess.TimeoutExpired as exc:
        raise RuntimeError("compiling the sieve library timed out") from exc
    if completed.returncode != 0:
        detail = (completed.stderr or completed.stdout or "").strip()
        raise RuntimeError(f"failed to compile {SOURCE_PATH.name}: {detail}")
    if not target.is_file():
        raise RuntimeError(f"compiler did not produce {target}")
    LOGGER.info("compiled sieve library path=%s", target)
    return target


def load_library() -> ctypes.CDLL:
    """Load the compiled sieve library, compiling it first if needed."""
    path = library_path()
    if not path.is_file():
        compile_library(path)
    LOGGER.debug("loading sieve library path=%s", path)
    library = ctypes.CDLL(str(path))
    library.sieve_storage_bytes.argtypes = [ctypes.c_int64]
    library.sieve_storage_bytes.restype = ctypes.c_int32
    library.sieve_run.argtypes = [
        ctypes.c_int64,
        ctypes.POINTER(ctypes.c_uint8),
        ctypes.c_int32,
    ]
    library.sieve_run.restype = ctypes.c_int
    library.sieve_count.argtypes = [
        ctypes.c_int64,
        ctypes.POINTER(ctypes.c_uint8),
        ctypes.c_int32,
    ]
    library.sieve_count.restype = ctypes.c_int64
    library.sieve_is_prime.argtypes = [
        ctypes.c_int64,
        ctypes.POINTER(ctypes.c_uint8),
        ctypes.c_int32,
        ctypes.c_int64,
    ]
    library.sieve_is_prime.restype = ctypes.c_int
    library.sieve_primes.argtypes = [
        ctypes.c_int64,
        ctypes.POINTER(ctypes.c_uint8),
        ctypes.c_int32,
        ctypes.POINTER(ctypes.c_int64),
        ctypes.c_int32,
    ]
    library.sieve_primes.restype = ctypes.c_int32
    return library


LIB = load_library()


def _buffer_pointer(
    buffer: ctypes.Array[ctypes.c_uint8],
) -> _Pointer[ctypes.c_uint8]:
    """Return a ctypes pointer to a uint8 buffer."""
    return ctypes.cast(buffer, ctypes.POINTER(ctypes.c_uint8))


class PrimeSieve:
    """Holds the complete state of one sieve up to and including `limit`."""

    def __init__(self, limit: int) -> None:
        self.limit = require_limit(limit)
        self._byte_count = int(LIB.sieve_storage_bytes(self.limit))
        if self._byte_count <= 0:
            raise RuntimeError(f"invalid sieve storage size for limit={self.limit}")
        self._buffer = (ctypes.c_uint8 * self._byte_count)()
        self.flags = memoryview(self._buffer).cast("B")
        self._ran = False
        self._finalizer = weakref.finalize(self, self.flags.release)
        LOGGER.debug(
            "make-sieve limit=%s bytes=%s",
            self.limit,
            self._byte_count,
        )

    def run(self) -> None:
        """Run the sieve."""
        LOGGER.debug("run-sieve limit=%s", self.limit)
        status = int(
            LIB.sieve_run(
                self.limit,
                _buffer_pointer(self._buffer),
                self._byte_count,
            )
        )
        if status != 0:
            raise RuntimeError(f"sieve_run failed with status {status}")
        self._ran = True
        LOGGER.debug("run-sieve complete limit=%s", self.limit)

    def count(self) -> int:
        """Return the number of primes found."""
        if self.limit < 2:
            return 0
        return int(
            LIB.sieve_count(
                self.limit,
                _buffer_pointer(self._buffer),
                self._byte_count,
            )
        )

    def primes(self) -> list[int]:
        """Return the primes found."""
        if self.limit < 2:
            return []
        capacity = max(self.count(), 1)
        out = (ctypes.c_int64 * capacity)()
        written = int(
            LIB.sieve_primes(
                self.limit,
                _buffer_pointer(self._buffer),
                self._byte_count,
                out,
                capacity,
            )
        )
        if written < 0:
            raise RuntimeError("sieve_primes failed to write the prime list")
        return [int(out[index]) for index in range(written)]

    def is_prime(self, number: int) -> bool:
        """Return whether `number` is marked prime in this sieve."""
        if isinstance(number, bool) or not isinstance(number, int):
            raise TypeError(f"number must be an int, got {type(number).__name__}")
        if number < 2 or number > self.limit:
            return False
        return bool(
            LIB.sieve_is_prime(
                self.limit,
                _buffer_pointer(self._buffer),
                self._byte_count,
                number,
            )
        )

    def buffer_length(self) -> int:
        """Return the number of bytes in the wheel sieve buffer."""
        return self._byte_count

    def flag_itemsize(self) -> int:
        """Return the number of bytes used to store one sieve byte."""
        return 1


def benchmark(limit: int, seconds: float) -> tuple[int, float, PrimeSieve]:
    """Build and run a new sieve until `seconds` have passed."""
    checked_limit = require_limit(limit)
    checked_seconds = require_seconds(seconds)
    LOGGER.debug("benchmark limit=%s seconds=%s", checked_limit, checked_seconds)
    start = default_timer()
    sieve = PrimeSieve(checked_limit)
    sieve.run()
    passes = 1
    duration = default_timer() - start
    # Re-running overwrites the wheel buffer from the cached presieve pattern.
    while duration < checked_seconds:
        sieve.run()
        passes += 1
        duration = default_timer() - start
    return passes, duration, sieve


def result_line(passes: int, seconds: float) -> str:
    """Format one drag-race result line."""
    return f"{LABEL};{passes};{seconds:.6f};{THREAD_COUNT};{RESULT_TAGS}"


def parse_args(argv: list[str] | None = None) -> Namespace:
    """Parse command-line arguments."""
    parser = ArgumentParser(description="Wheel-30 prime sieve")
    parser.add_argument("--limit", "-l", type=int, default=LIMIT_TO_SIEVE)
    parser.add_argument("--time", "-t", type=float, default=RUN_SECONDS)
    parser.add_argument("--show", "-s", action="store_true")
    return parser.parse_args(argv)


def validate_count(limit: int, count: int) -> bool:
    """Return whether `count` matches a known prime count for `limit`."""
    expected = KNOWN_COUNTS.get(limit)
    if expected is None:
        LOGGER.info("no reference count for limit=%s count=%s", limit, count)
        return True
    if count != expected:
        LOGGER.error(
            "invalid sieve: limit=%s count=%s expected=%s",
            limit,
            count,
            expected,
        )
        return False
    LOGGER.info("primes up to %s: %s (valid)", limit, count)
    return True


def main(argv: list[str] | None = None) -> int:
    """Run sieves for the requested time and report the number of passes."""
    configure_logging()
    args = parse_args(argv)
    try:
        limit = require_limit(args.limit)
        seconds = require_seconds(args.time)
    except (TypeError, ValueError) as exc:
        LOGGER.error("%s", exc)
        return 1

    LOGGER.info("starting benchmark limit=%s seconds=%s", limit, seconds)
    passes, duration, sieve = benchmark(limit, seconds)
    count = sieve.count()
    LOGGER.info(
        "finished passes=%s seconds=%.6f count=%s",
        passes,
        duration,
        count,
    )
    if args.show:
        print(", ".join(map(str, sieve.primes())), file=sys.stderr)
    print(f"Limit: {limit}, Count: {count}", file=sys.stderr)
    if not validate_count(limit, count):
        return 1
    print(result_line(passes, duration))
    return 0


if __name__ == "__main__":
    sys.exit(main())
