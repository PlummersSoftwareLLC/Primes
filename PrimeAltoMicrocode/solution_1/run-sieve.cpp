// Usage: run-sieve <folder of PROM images>
//
// Turns on a simulated Xerox Alto II whose ROM is the sieve, waits until the microcode says that it has finished, and
// prints what the microcode left in memory. The sieve, the timing and the count of passes are all in sieve.mu.

#include "cpu/OneKRAMConfiguration.hpp"
#include "files/PROMImageFiles.hpp"
#include "microcode/Task.hpp"
#include "system/Alto.hpp"
#include "system/AltoBoards.hpp"
#include "system/AltoHardware.hpp"
#include "system/AltoIIXMSystem.hpp"
#include "timing/AltoTiming.hpp"

#include <bitset>
#include <exception>
#include <iomanip>
#include <iostream>
#include <stdexcept>


static const int       FINISHED       = 01000;
static const int       PASS_COUNT     = 01001;
static const int       TICKS_HIGH     = 01002;
static const int       TICKS_LOW      = 01003;
static const int       SIEVE_END      = 0100000;
static const int       SIEVE_WORDS    = 31250;
static const int       WORD_BITS      = 16;
static const int       ALL_ONES       = 0177777;
static const int       PRIMES         = 78498;
static const int       CYCLES_PER_RUN = 1000;
static const long long MOST_CYCLES    = 10 * AltoTiming::CYCLES_PER_SECOND;

static int wordAt(const Alto& alto, int address) {
  return alto.mainMemory()->read(address, Task::EMULATOR, false);
}

static void runUntilFinished(Alto& alto) {
  while (wordAt(alto, FINISHED) != ALL_ONES) {
    if (alto.isHalted() || alto.cycles() > MOST_CYCLES) {
      throw std::runtime_error("the sieve does not finish");
    }
    alto.run(CYCLES_PER_RUN);
  }
}

static int primesIn(const Alto& alto) {
  int primes = 1;  // 2 is not in the sieve, which has only the odd numbers
  for (int word = SIEVE_END - SIEVE_WORDS; word < SIEVE_END; word++) {
    primes += WORD_BITS - (int) std::bitset<WORD_BITS>((unsigned long long) wordAt(alto, word)).count();
  }
  return primes;
}

static double secondsOn(const Alto& alto) {
  const long long ticks = ((long long) wordAt(alto, TICKS_HIGH) << WORD_BITS) + wordAt(alto, TICKS_LOW);
  return (double) (ticks * AltoTiming::MRT_WAKEUP_CYCLES) / (double) AltoTiming::CYCLES_PER_SECOND;
}

static void run(const PROMImageFiles& proms) {
  const AltoIIXMSystem       altoII;
  const OneKRAMConfiguration controlRAM;
  Alto                       alto(&proms, &altoII, &controlRAM, AltoHardware::DEFAULT_HOST_ADDRESS, AltoBoards::none());
  runUntilFinished(alto);
  const int primes = primesIn(alto);
  std::cerr << "Primes below 1,000,000: " << primes << ", " << alto.cycles() << " cycles of a simulated Xerox Alto II\n";
  if (primes != PRIMES) {
    throw std::runtime_error("wrong number of primes");
  }
  std::cout << "DiegoGomezDeck;" << wordAt(alto, PASS_COUNT) << ";" << std::fixed << std::setprecision(6) << secondsOn(alto)
            << ";1;algorithm=base,faithful=no,bits=1" << std::endl;
}

int main(int argc, char* argv[]) {
  if (argc != 2) {
    std::cerr << "Usage: run-sieve <folder of PROM images>\n";
    return 2;
  }
  try {
    run(PROMImageFiles(argv[1]));
    return 0;
  }
  catch (const std::exception& exception) {
    std::cerr << "run-sieve: " << exception.what() << "\n";
    return 1;
  }
}
