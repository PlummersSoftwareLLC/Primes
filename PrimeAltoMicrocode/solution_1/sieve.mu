// The sieve of Eratosthenes on an Alto II that has no disk, no operating system and no other microcode.
//
// It marks the odd numbers below 1,000,000 that are not prime, one bit each, in the memory that the screen shows, and it
// does so again and again until 5 seconds have gone by. Microcode of Interim, written from the Alto Hardware Manual:
// the numbers of sections below are the manual's.
//
// README.md, beside this file, has the memory it leaves, and docs/reference.md the language.

// The sieve: bit i, the most significant first, is the number 2i + 1. It ends where the addresses turn negative, so
// SH<0 of an address says that it is past the end.

.constant SIEVE.WORDS     31250
.constant SIEVE           100000B - SIEVE.WORDS

// What the sieve leaves in memory. TICKS is a double word.

.constant FINISHED        1000B
.constant PASS.COUNT      1001B
.constant TICKS           1002B

// The word of memory MASKS + n has only bit n.

.constant MASKS           1020B
.constant BIT.0           100000B
.constant BIT.1           40000B
.constant LAST.BIT        17B

// 5 seconds are 131,303 ticks of 38.08 microseconds: 2 * 65536 + 231.

.constant ENOUGH.HIGH     2
.constant ENOUGH.LOW      231

// A position in the sieve is an address and a bit from 0 to 17B. A distance between positions is the words and the bits
// to go on, these with the other 12 bits of their word at 1: the sum of both bits carries when it gets to the next word.

.constant THREE.BITS      177763B
.constant ONE.BIT         177761B

.repeat 16
.register INCREMENT#      #
.register MASK#           41B + #
.end

.register DISPLAYED       20B       // the last word that the display took
.register TICKS.LOW       21B
.register TICKS.HIGH      22B
.register PASSES          23B
.register ADDRESS         24B
.register FACTOR.WORDS    25B       // the factor, as a distance: from a multiple to the next odd one
.register FACTOR.BITS     26B
.register SQUARE.WORD     27B       // the position of the square of the factor
.register SQUARE.BIT      30B
.register CANDIDATE.WORD  31B       // the position of the factor
.register CANDIDATE.MASK  32B
.register BIT             33B
.register LINES           34B       // the lines that are left of a field
.register REFRESHED       37B       // RSELECT = 37B with MAR<- is a refresh (2.3)


.task EMULATOR
          L<- 0
          TICKS.LOW<- L
          TICKS.HIGH<- L
          PASSES<- L
          L<- SIEVE - 1
          DISPLAYED<- L
          MAR<- FINISHED
          NOP
          MD<- 0
          MD<- 0
          L<- BIT.0
          CANDIDATE.MASK<- L
          L<- MASKS
          ADDRESS<- L, TASK
          NOP

FILL:     MAR<- ADDRESS
          L<- ADDRESS + 1
          MD<- CANDIDATE.MASK
          ADDRESS<- L
          L<- CANDIDATE.MASK
          CANDIDATE.MASK<- L RSH 1, SH=0
          TASK, :UNFILLED|FILLED
UNFILLED: NOP, :FILL
FILLED:   NOP

// Clears the sieve two words at a time. Its first bit is 1, as the number 1 is not prime.

PASS:     L<- SIEVE
          ADDRESS<- L
CLEAR:    MAR<- ADDRESS
          T<- 2
          MD<- 0
          MD<- 0
          L<- ADDRESS + T
          ADDRESS<- L, SH<0
          TASK, :UNCLEAR|CLEARED
UNCLEAR:  NOP, :CLEAR
CLEARED:  NOP

          MAR<- SIEVE
          L<- 4                              // 9 = 2 * 4 + 1
          MD<- BIT.0
          SQUARE.BIT<- L
          L<- SIEVE
          SQUARE.WORD<- L
          CANDIDATE.WORD<- L
          L<- BIT.1
          CANDIDATE.MASK<- L
          L<- 0
          FACTOR.WORDS<- L
          L<- THREE.BITS
          FACTOR.BITS<- L, TASK
          NOP

// The next factor is the next number whose bit is 0. When its square is past the end, all the marks are made.

TRY:      L<- SQUARE.WORD
          MAR<- CANDIDATE.WORD, SH<0
          T<- CANDIDATE.MASK, :TEST|PASSED
TEST:     L<- MD AND T
          SH=0
          NOP, :NOTPRIME|PRIME

// From p to p + 2, the square moves (p + 2)(p + 2) / 2 - p * p / 2 = p + (p + 2) bits.

NOTPRIME: T<- FACTOR.BITS
.repeat 2
ADD#:     L<- SQUARE.BIT + T
          SQUARE.BIT<- L, ALUCY
          T<- FACTOR.WORDS, :WITHIN#|ACROSS#
WITHIN#:  L<- SQUARE.WORD + T
          SQUARE.WORD<- L
          T<- LAST.BIT
          L<- SQUARE.BIT AND T
          SQUARE.BIT<- L, TASK, :ADDED#
ACROSS#:  L<- SQUARE.WORD + T + 1
          SQUARE.WORD<- L, TASK, :ADDED#
.end

ADDED0:   NOP
          T<- 2
          L<- FACTOR.BITS + T
          FACTOR.BITS<- L, ALUCY
          NOP, :SAMEWORDS|MOREWORDS
SAMEWORDS: T<- FACTOR.BITS, :ADD1
MOREWORDS: L<- ONE.BIT                       // an odd factor carries from 17B to 1
          FACTOR.BITS<- L
          L<- FACTOR.WORDS + 1
          FACTOR.WORDS<- L
          T<- FACTOR.BITS, :ADD1

ADDED1:   NOP
          L<- CANDIDATE.MASK
          CANDIDATE.MASK<- L RSH 1, SH=0
          NOP, :TRY|NEXTWORD
NEXTWORD: L<- BIT.0
          CANDIDATE.MASK<- L
          L<- CANDIDATE.WORD + 1
          CANDIDATE.WORD<- L, :TRY

// The multiples go through the 16 bits of a word in an order that comes back every 16 marks, as the factor is odd. So
// the masks of 16 marks, and the words from each to the next, are computed once and kept in registers.

PRIME:    L<- SQUARE.WORD
          ADDRESS<- L
          L<- SQUARE.BIT
          BIT<- L, TASK
          NOP
.repeat 16
          T<- MASKS
          MAR<- BIT + T
          T<- FACTOR.BITS
          L<- BIT + T
          BIT<- L, ALUCY
          L<- MD, TASK, :STAYS#|CROSSES#
STAYS#:   MASK#<- M
          T<- LAST.BIT
          L<- BIT AND T
          BIT<- L
          L<- FACTOR.WORDS, :KEEP#
CROSSES#: MASK#<- M
          L<- FACTOR.WORDS + 1
KEEP#:    INCREMENT#<- L
.end

// Marks one multiple in each copy, in 10 cycles, the shortest time for a fetch and a store (2.3): the memory is never
// idle. Two of them are the wait for MD.

.repeat 16
MARK#:    MAR<- L<- ADDRESS
          T<- MASK#, SH<0
          L<- MD OR T, :STORE#|MARKED#
STORE#:   MAR<- ADDRESS
          T<- INCREMENT#
          MD<- M
          L<- ADDRESS + T, TASK
          ADDRESS<- L, :MARK##
MARKED#:  T<- FACTOR.BITS, :ADD0
.end

PASSED:   L<- PASSES + 1
          PASSES<- L
          MAR<- PASS.COUNT
          NOP
          MD<- PASSES
          NOP
          TASK
          NOP
          T<- ENOUGH.LOW
          L<- TICKS.LOW - T
          T<- ENOUGH.HIGH, ALUCY
          NOP, :BORROWS|ENOUGH
BORROWS:  L<- TICKS.HIGH - T - 1, :DECIDE
ENOUGH:   L<- TICKS.HIGH - T
DECIDE:   SH<0
          TASK, :STOP|AGAIN
AGAIN:    NOP, :PASS
STOP:     NOP
          MAR<- TICKS
          NOP
          MD<- TICKS.HIGH
          MD<- TICKS.LOW
          NOP
          MAR<- FINISHED
          NOP
          MD<- 177777B
          NOP
REST:     TASK
          NOP, :REST


// The memory refresh task, every 38.08 microseconds, counts the time. Memory chips of 16K bits forget in 2 milliseconds,
// 52 ticks, a row out of 128 that is not refreshed: three rows a tick are enough. The manual does not say which 7 bits of
// the address are the row, so 376B, 400B - 2, counts at once down in bits 8-14 and up in bits 1-7, the two halves of a
// chip's address. The borrow from bits 8-14 makes a row of bits 1-7 come twice, where the carry of 402B would skip one:
// in both halves a row comes back within 43 ticks.

.task MRT
TICK:     T<- 376B, BLOCK
          MAR<- L<- REFRESHED + T
          REFRESHED<- L
          L<- TICKS.LOW + 1
          TICKS.LOW<- L, ALUCY
          NOP, :SAMEHIGH|NEXTHIGH
NEXTHIGH: L<- TICKS.HIGH + 1
          TICKS.HIGH<- L
SAMEHIGH: MAR<- L<- REFRESHED + T
          REFRESHED<- L
          MAR<- L<- REFRESHED + T
          REFRESHED<- L
          NOP
          NOP
          TASK
          NOP, :TICK


// The screen is the sieve: 808 lines of 38 words, those of one field and of the other taking turns.

.constant LINE.WORDS      38
.constant FIELD.LINES     404
.constant BEFORE.ODD      SIEVE - 1
.constant BEFORE.EVEN     SIEVE - 1 - LINE.WORDS

// The display word task gives a line in 19 double words, as fast as the memory does. The copy that runs is the count.

.task DWT
.repeat 18
LINE#:    MAR<- L<- DISPLAYED + 1
          DISPLAYED<- L
          L<- DISPLAYED + 1
          DISPLAYED<- L
          DDR<- MD, TASK
          DDR<- MD
.end
          MAR<- L<- DISPLAYED + 1
          DISPLAYED<- L
          L<- DISPLAYED + 1
          DISPLAYED<- L, BLOCK
          DDR<- MD, TASK
          DDR<- MD, :LINE0

// The display horizontal task runs at the start of a field and after each line: it skips the line of the other field.
// The high bits of LINE.WORDS set the mode: high resolution, black on white. After the last line it blocks, or the word
// task would wake once more before the vertical retrace (4.2), and lose its place in the line. The Alto may be turned on
// in the middle of a field: whatever that field shows, the word task finds its place in the next.

.task DHT
SKIP:     L<- LINES - 1
          LINES<- L, SH=0
          T<- SETMODE<- LINE.WORDS, :MORE|LAST
MORE:     L<- DISPLAYED + T, TASK
          DISPLAYED<- L, :SKIP
LAST:     BLOCK
          TASK
          NOP, :SKIP

.task DVT
FIELD:    L<- FIELD.LINES + 1
          LINES<- L, EVENFIELD
          NOP, :ODD|EVEN
ODD:      L<- BEFORE.ODD, TASK, :TOP
EVEN:     L<- BEFORE.EVEN, TASK, :TOP
TOP:      DISPLAYED<- L, :FIELD

// A cursor with no dots, once in each field.

.task CURT
CURSOR:   CSR<- 0
          XPREG<- 0
          BLOCK
          TASK
          NOP, :CURSOR


// The disk sector task stops the disk word task, with WDINHIB and XFEROFF. With no pack in the drive it would wake again
// at once after its BLOCK, as the drive is not ready, but for CLRSTAT, which clears that for a while.

.task KSEC
SECTOR:   KCOMM<- 60000B
          CLRSTAT
          BLOCK
          TASK
          NOP, :SECTOR


// The tasks of the devices that the sieve does not use.

.task 1
QUIET:    BLOCK
ASLEEP:   TASK
          NOP, :QUIET
.task 2
          BLOCK, :ASLEEP
.task 3
          BLOCK, :ASLEEP
.task 5
          BLOCK, :ASLEEP
.task 6
          BLOCK, :ASLEEP
.task ETHER
          BLOCK, :ASLEEP
.task PART
          BLOCK, :ASLEEP
.task KWD
          BLOCK, :ASLEEP
.task 17B
          BLOCK, :ASLEEP
