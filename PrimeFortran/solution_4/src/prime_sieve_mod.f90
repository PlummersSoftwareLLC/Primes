!> Faithful, single-threaded, 1-bit segmented prime sieve (Primes drag race rules,
!> algorithm=other): the buffer is processed block by block, and in each block the
!> search for factors restarts from 3.
!>
!> Representation: odd numbers only, bit i <-> number 2*i + 1 (bit 0 = 1, never
!> struck, excluded from the count). Inverted logic: 0 = prime candidate,
!> 1 = composite; striking a composite is an ior with a single-bit mask.
!> Bit i lives in word shiftr(i, 6), bit position iand(i, 63).
module prime_sieve_mod
   use, intrinsic :: iso_fortran_env, only: int8, int64
   use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
   use kernels_generated, only: strike_sparse, dense_chunks, DENSE_MAX_P
   implicit none
   private

   public :: prime_sieve

   !> Block size in 64-bit words (32 KB = L1d; measured best of 8-48 KB).
   integer(int64), parameter :: BLOCK_WORDS = 4096

   !> Dense word kernels for p <= DENSE_THRESHOLD, sparse byte kernels above.
   integer(int64), parameter :: DENSE_THRESHOLD = DENSE_MAX_P   !< 129

   !> All state of one sieve. A fresh instance is created for every pass.
   type :: prime_sieve
      integer(int64) :: sieve_size = 0   !< primes are counted in [2, sieve_size)
      integer(int64) :: nbits = 0        !< number of odd numbers < sieve_size
      integer(int64) :: nwords = 0
      integer(int64), allocatable :: words(:)   !< words(0:nwords-1)
   contains
      procedure :: init => sieve_init
      procedure :: run => sieve_run
      procedure :: count_primes => sieve_count_primes
      procedure :: is_prime => sieve_is_prime
   end type prime_sieve

contains

   !> Allocate a zeroed buffer sized for sieve_size (allocated at run time).
   subroutine sieve_init(this, sieve_size)
      class(prime_sieve), intent(inout) :: this
      integer(int64), intent(in) :: sieve_size

      this%sieve_size = max(sieve_size, 0_int64)
      this%nbits = this%sieve_size / 2
      this%nwords = shiftr(this%nbits + 63, 6)
      allocate (this%words(0:this%nwords - 1))
      this%words = 0
   end subroutine sieve_init

   subroutine sieve_run(this)
      class(prime_sieve), intent(inout) :: this

      if (this%nwords > 0) call run_blocks(this%words, this%nbits)
   end subroutine sieve_run

   !> Block by block (L1 cache blocking); in each block the search for factors
   !> restarts from 3: dense factors on the word view, then sparse ones on a byte
   !> view of the same buffer (little-endian: bit i = bit mod(i,8) of byte i/8).
   !> Each callee sees a single view of the buffer.
   subroutine run_blocks(words, nbits)
      integer(int64), intent(inout), target, contiguous :: words(0:)
      integer(int64), intent(in) :: nbits
      integer(int8), pointer, contiguous :: bytes(:)
      integer(int64) :: nbytes(1), i_next, wlo, whi, nwords

      nwords = size(words, kind=int64)
      nbytes(1) = 8 * nwords
      call c_f_pointer(c_loc(words), bytes, nbytes)
      do wlo = 0, nwords - 1, BLOCK_WORDS
         whi = min(wlo + BLOCK_WORDS, nwords)
         call dense_phase_block(words, nbits, DENSE_THRESHOLD, wlo, whi, i_next)
         call sparse_phase_block(bytes, nbits, i_next, 8 * wlo, 8 * whi)
      end do
   end subroutine run_blocks

   !> Dense phase restricted to the block of words [wlo, whi).
   !> Chunks of factor p are assigned to the block holding their first word (a chunk
   !> may overrun the block end by less than p words: those strikes are correct and
   !> no later block repeats them). Chunk 0 is struck one at a time from s (the
   !> same residue class also holds p*(p-2), ..., p itself before s); the tail
   !> after the last full chunk is struck one at a time by the last block.
   subroutine dense_phase_block(words, nbits, threshold, wlo, whi, i_next)
      integer(int64), intent(inout), contiguous :: words(0:)
      integer(int64), intent(in) :: nbits, threshold, wlo, whi
      integer(int64), intent(out) :: i_next
      integer(int64) :: i, p, s, w0, j, end0, nchunks, nwords, k_lo, k_hi

      nwords = size(words, kind=int64)
      i = 1                                  ! number 3
      do
         p = 2 * i + 1
         s = shiftr(p * p, 1)
         if (s >= nbits .or. p > threshold) exit
         w0 = shiftr(s, 6)
         if (w0 >= whi) exit                 ! this and later factors start beyond the block
         if (.not. btest(words(shiftr(i, 6)), iand(i, 63_int64))) then
            end0 = min(shiftl(w0 + p, 6), nbits)
            if (end0 < nbits) then
               nchunks = (nwords - w0 - p) / p           ! full chunks k = 1..nchunks
            else
               nchunks = 0
            end if
            if (w0 >= wlo) then
               do j = s, end0 - 1, p
                  words(shiftr(j, 6)) = ior(words(shiftr(j, 6)), ibset(0_int64, iand(j, 63_int64)))
               end do
               k_lo = 1
            else
               k_lo = (wlo - w0 + p - 1) / p             ! first chunk starting >= wlo
            end if
            k_hi = min(nchunks, (whi - 1 - w0) / p)      ! last chunk starting < whi
            if (k_hi >= k_lo) call dense_chunks(words, p, w0 + k_lo * p, k_hi - k_lo + 1)
            if (whi == nwords .and. end0 < nbits) then
               do j = shiftl(w0 + (nchunks + 1) * p, 6) + mod(iand(s, 63_int64), p), nbits - 1, p
                  words(shiftr(j, 6)) = ior(words(shiftr(j, 6)), ibset(0_int64, iand(j, 63_int64)))
               end do
            end if
         end if
         i = i + 1
      end do
      i_next = i
   end subroutine dense_phase_block

   !> Sparse phase restricted to the block of bytes [lo, hi): base loop from factor
   !> candidate bit i_start, each factor's strikes in the block with the generated
   !> kernels (any start residue r, so all 32 kernels are used).
   subroutine sparse_phase_block(bytes, nbits, i_start, lo, hi)
      integer(int8), intent(inout), contiguous :: bytes(0:)
      integer(int64), intent(in) :: nbits, i_start, lo, hi
      integer(int64) :: i, p, s, j, lo_bit, end_bit

      lo_bit = 8 * lo
      end_bit = min(8 * hi, nbits)
      i = i_start
      do
         p = 2 * i + 1
         s = shiftr(p * p, 1)
         if (s >= end_bit) exit
         if (.not. btest(bytes(shiftr(i, 3)), iand(i, 7_int64))) then
            if (s >= lo_bit) then
               j = s
            else
               j = s + ((lo_bit - s + p - 1) / p) * p    ! first multiple >= p*p in the block
            end if
            if (j < end_bit) call strike_sparse(bytes, j, end_bit, p)
         end if
         i = i + 1
      end do
   end subroutine sparse_phase_block

   !> Number of primes < sieve_size (popcount, bits >= nbits masked out).
   function sieve_count_primes(this) result(count)
      class(prime_sieve), intent(in) :: this
      integer(int64) :: count
      integer(int64) :: w, composites, rem

      if (this%sieve_size <= 2) then
         count = 0
         return
      end if
      composites = 0
      do w = 0, this%nwords - 2
         composites = composites + popcnt(this%words(w))
      end do
      rem = this%nbits - 64 * (this%nwords - 1)          ! 1..64
      composites = composites + popcnt(iand(this%words(this%nwords - 1), maskr(int(rem), int64)))
      ! Zero bits = odd primes plus the number 1 (bit 0); 1 stands in for 2.
      count = this%nbits - composites
   end function sieve_count_primes

   logical function sieve_is_prime(this, num)
      class(prime_sieve), intent(in) :: this
      integer(int64), intent(in) :: num
      integer(int64) :: i

      if (num < 2 .or. num >= this%sieve_size) then
         sieve_is_prime = .false.
      else if (num == 2) then
         sieve_is_prime = .true.
      else if (iand(num, 1_int64) == 0) then
         sieve_is_prime = .false.
      else
         i = shiftr(num, 1)
         sieve_is_prime = .not. btest(this%words(shiftr(i, 6)), iand(i, 63_int64))
      end if
   end function sieve_is_prime

end module prime_sieve_mod
