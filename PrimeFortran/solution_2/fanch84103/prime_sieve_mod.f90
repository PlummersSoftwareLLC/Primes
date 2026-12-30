!> Faithful, single-threaded, 1-bit prime sieves (Primes drag race rules): five
!> variants of the base algorithm, and one segmented variant (algorithm=other).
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
   public :: NUM_VARIANTS, VAR_BITTWIDDLE, VAR_STRIDE8, VAR_STRIDE8_BLOCK16K, VAR_EXTREME, &
             VAR_EXTREME_HYBRID, VAR_EXTREME_HYBRID_BLOCK32K, variant_name, variant_algorithm

   integer, parameter :: VAR_BITTWIDDLE = 1
   integer, parameter :: VAR_STRIDE8 = 2
   integer, parameter :: VAR_STRIDE8_BLOCK16K = 3
   integer, parameter :: VAR_EXTREME = 4
   integer, parameter :: VAR_EXTREME_HYBRID = 5
   integer, parameter :: VAR_EXTREME_HYBRID_BLOCK32K = 6
   integer, parameter :: NUM_VARIANTS = 6

   !> extreme-hybrid(-block32k): dense word kernels for p <= DENSE_THRESHOLD, sparse above.
   integer(int64), parameter :: DENSE_THRESHOLD = DENSE_MAX_P   !< 129

   integer(int64), parameter :: BLOCK16K_BYTES = 16384   !< stride8-block16k: half of the 32 KB L1d

   !> extreme-hybrid-block32k: block size in 64-bit words (32 KB = L1d; measured best of 8-48 KB).
   integer(int64), parameter :: BLOCK32K_WORDS = 4096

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

   pure function variant_name(v) result(name)
      integer, intent(in) :: v
      character(len=:), allocatable :: name
      select case (v)
      case (VAR_BITTWIDDLE)
         name = 'bittwiddle'
      case (VAR_STRIDE8)
         name = 'stride8'
      case (VAR_STRIDE8_BLOCK16K)
         name = 'stride8-block16k'
      case (VAR_EXTREME)
         name = 'extreme'
      case (VAR_EXTREME_HYBRID)
         name = 'extreme-hybrid'
      case (VAR_EXTREME_HYBRID_BLOCK32K)
         name = 'extreme-hybrid-block32k'
      case default
         name = 'unknown'
      end select
   end function variant_name

   !> Value of the algorithm tag: the segmented variant is not the base algorithm.
   pure function variant_algorithm(v) result(tag)
      integer, intent(in) :: v
      character(len=:), allocatable :: tag
      if (v == VAR_EXTREME_HYBRID_BLOCK32K) then
         tag = 'other'
      else
         tag = 'base'
      end if
   end function variant_algorithm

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

   subroutine sieve_run(this, variant)
      class(prime_sieve), intent(inout) :: this
      integer, intent(in) :: variant

      select case (variant)
      case (VAR_BITTWIDDLE)
         call run_bittwiddle(this%words, this%nbits)
      case (VAR_STRIDE8, VAR_STRIDE8_BLOCK16K, VAR_EXTREME, VAR_EXTREME_HYBRID)
         if (this%nwords > 0) call run_bytes_view(this%words, this%nbits, variant)
      case (VAR_EXTREME_HYBRID_BLOCK32K)
         if (this%nwords > 0) call run_blocks(this%words, this%nbits)
      case default
         error stop 'prime_sieve%run: unknown variant'
      end select
   end subroutine sieve_run

   !> M1: plain loop, one ior per composite with a computed single-bit mask.
   subroutine run_bittwiddle(words, nbits)
      integer(int64), intent(inout), contiguous :: words(0:)
      integer(int64), intent(in) :: nbits
      integer(int64) :: i, j, p, s, w

      i = 1                                  ! number 3
      do
         p = 2 * i + 1
         s = shiftr(p * p, 1)                ! bit index of p*p
         if (s >= nbits) exit                ! p*p >= sieve_size
         if (.not. btest(words(shiftr(i, 6)), iand(i, 63_int64))) then
            do j = s, nbits - 1, p
               w = shiftr(j, 6)
               words(w) = ior(words(w), ibset(0_int64, iand(j, 63_int64)))
            end do
         end if
         i = i + 1
      end do
   end subroutine run_bittwiddle

   !> Byte view of the same buffer (little-endian: bit i = bit mod(i,8) of byte i/8).
   subroutine run_bytes_view(words, nbits, variant)
      integer(int64), intent(inout), target, contiguous :: words(0:)
      integer(int64), intent(in) :: nbits
      integer, intent(in) :: variant
      integer(int8), pointer, contiguous :: bytes(:)
      integer(int64) :: nbytes(1), i_next

      nbytes(1) = 8 * size(words, kind=int64)
      call c_f_pointer(c_loc(words), bytes, nbytes)
      select case (variant)
      case (VAR_STRIDE8)
         call run_stride8(bytes, nbits)
      case (VAR_STRIDE8_BLOCK16K)
         call run_stride8_block(bytes, nbits, BLOCK16K_BYTES)
      case (VAR_EXTREME)
         call run_sparse_phase(bytes, nbits, 1_int64)
      case (VAR_EXTREME_HYBRID)
         ! Same base loop split in two consecutive phases, each on a single view:
         ! factors p <= DENSE_THRESHOLD on words, then the following ones on bytes.
         call run_dense_phase(words, nbits, DENSE_THRESHOLD, i_next)
         call run_sparse_phase(bytes, nbits, i_next)
      end select
   end subroutine run_bytes_view

   !> M2: for each factor p, 8 loops (one per bit position of the first 8 strikes).
   !> 8 strikes advance exactly p bytes, so each loop uses a fixed single-bit mask
   !> and a stride of p bytes; every composite is still struck individually.
   subroutine run_stride8(bytes, nbits)
      integer(int8), intent(inout), contiguous :: bytes(0:)
      integer(int64), intent(in) :: nbits
      integer(int64) :: i, p, s, j0, b, k, byte_idx, last_byte
      integer(int8) :: mask

      i = 1                                  ! number 3
      do
         p = 2 * i + 1
         s = shiftr(p * p, 1)
         if (s >= nbits) exit
         if (.not. btest(bytes(shiftr(i, 3)), iand(i, 7_int64))) then
            do k = 0, 7
               j0 = s + k * p                ! bit index of the k-th strike
               if (j0 >= nbits) exit
               b = iand(j0, 7_int64)
               mask = ibset(0_int8, b)
               last_byte = shiftr(nbits - 1 - b, 3)   ! last byte where bit b is < nbits
               do byte_idx = shiftr(j0, 3), last_byte, p
                  bytes(byte_idx) = ior(bytes(byte_idx), mask)
               end do
            end do
         end if
         i = i + 1
      end do
   end subroutine run_stride8

   !> M3: stride8 with cache blocking, as in GordonBGood's stride8block-16K (Nim
   !> solution 3). The base loop is unchanged: search the next prime sequentially,
   !> then strike all its multiples before the next prime is sought. A factor's
   !> pass walks the buffer block by block (block_bytes bytes); inside each block
   !> it runs the 8 stride loops of stride8, so the 8 passes over a block stay in
   !> cache. Each loop resumes in the next block where it stopped.
   subroutine run_stride8_block(bytes, nbits, block_bytes)
      integer(int8), intent(inout), contiguous :: bytes(0:)
      integer(int64), intent(in) :: nbits, block_bytes
      integer(int64) :: i, p, s, jk, b, k, nk, lo, stop_byte, byte_idx, nbytes_used
      integer(int64) :: next_byte(0:7), last_byte(0:7)
      integer(int8) :: mask(0:7)

      nbytes_used = shiftr(nbits + 7, 3)
      i = 1                                  ! number 3
      do
         p = 2 * i + 1
         s = shiftr(p * p, 1)
         if (s >= nbits) exit
         if (.not. btest(bytes(shiftr(i, 3)), iand(i, 7_int64))) then
            ! the 8 stride loops of this factor: first byte, fixed mask, last byte
            nk = 0
            do k = 0, 7
               jk = s + k * p                ! bit index of the k-th strike
               if (jk >= nbits) exit
               b = iand(jk, 7_int64)
               mask(k) = ibset(0_int8, b)
               next_byte(k) = shiftr(jk, 3)
               last_byte(k) = shiftr(nbits - 1 - b, 3)   ! last byte where bit b is < nbits
               nk = k + 1
            end do
            ! this factor's pass, block by block from the block holding p*p
            do lo = (shiftr(s, 3) / block_bytes) * block_bytes, nbytes_used - 1, block_bytes
               do k = 0, nk - 1
                  stop_byte = min(lo + block_bytes - 1, last_byte(k))
                  do byte_idx = next_byte(k), stop_byte, p
                     bytes(byte_idx) = ior(bytes(byte_idx), mask(k))
                  end do
                  if (stop_byte >= next_byte(k)) &
                     next_byte(k) = next_byte(k) + ((stop_byte - next_byte(k)) / p + 1) * p
               end do
            end do
         end if
         i = i + 1
      end do
   end subroutine run_stride8_block

   !> M5 dense phase: base loop for factors p <= threshold, on the word view.
   !> For each prime p (s = p*p/2, w0 = s/64):
   !>   1. first chunk (words w0 .. w0+p-1) struck one strike at a time from s:
   !>      the same residue class also holds p*(p-2), ..., p itself before s;
   !>   2. full chunks k >= 1 of p words with the generated kernel;
   !>   3. tail struck one at a time.
   !> Returns in i_next the bit index of the next factor candidate to examine.
   subroutine run_dense_phase(words, nbits, threshold, i_next)
      integer(int64), intent(inout), contiguous :: words(0:)
      integer(int64), intent(in) :: nbits, threshold
      integer(int64), intent(out) :: i_next
      integer(int64) :: i, p, s, w0, j, end0, nchunks, nwords

      nwords = size(words, kind=int64)
      i = 1                                  ! number 3
      do
         p = 2 * i + 1
         s = shiftr(p * p, 1)
         if (s >= nbits .or. p > threshold) exit
         if (.not. btest(words(shiftr(i, 6)), iand(i, 63_int64))) then
            w0 = shiftr(s, 6)
            end0 = min(shiftl(w0 + p, 6), nbits)
            do j = s, end0 - 1, p
               words(shiftr(j, 6)) = ior(words(shiftr(j, 6)), ibset(0_int64, iand(j, 63_int64)))
            end do
            if (end0 < nbits) then
               nchunks = (nwords - w0 - p) / p           ! full chunks inside the buffer
               if (nchunks > 0) call dense_chunks(words, p, w0 + p, nchunks)
               ! tail: first bit of the class in chunk nchunks + 1, then one at a time
               do j = shiftl(w0 + (nchunks + 1) * p, 6) + mod(iand(s, 63_int64), p), nbits - 1, p
                  words(shiftr(j, 6)) = ior(words(shiftr(j, 6)), ibset(0_int64, iand(j, 63_int64)))
               end do
            end if
         end if
         i = i + 1
      end do
      i_next = i
   end subroutine run_dense_phase

   !> M4 (and M5 sparse phase): the 8 stride loops fused, 8 strikes per iteration
   !> with literal offsets and masks (generated kernels, one per
   !> (mod(p,8), mod(p*p/2,8)) pair). Base loop from factor candidate bit i_start.
   subroutine run_sparse_phase(bytes, nbits, i_start)
      integer(int8), intent(inout), contiguous :: bytes(0:)
      integer(int64), intent(in) :: nbits, i_start
      integer(int64) :: i, p, s

      i = i_start
      do
         p = 2 * i + 1
         s = shiftr(p * p, 1)
         if (s >= nbits) exit
         if (.not. btest(bytes(shiftr(i, 3)), iand(i, 7_int64))) then
            call strike_sparse(bytes, s, nbits, p)
         end if
         i = i + 1
      end do
   end subroutine run_sparse_phase

   !> M6, extreme-hybrid-block32k (algorithm=other): a segmented sieve. The buffer
   !> is processed block by block (L1 cache blocking), and in each block the search
   !> for factors restarts from 3: dense factors on the word view, then sparse ones
   !> on a byte view of the same buffer (little-endian: bit i = bit mod(i,8) of
   !> byte i/8). Each callee sees a single view of the buffer.
   subroutine run_blocks(words, nbits)
      integer(int64), intent(inout), target, contiguous :: words(0:)
      integer(int64), intent(in) :: nbits
      integer(int8), pointer, contiguous :: bytes(:)
      integer(int64) :: nbytes(1), i_next, wlo, whi, nwords

      nwords = size(words, kind=int64)
      nbytes(1) = 8 * nwords
      call c_f_pointer(c_loc(words), bytes, nbytes)
      do wlo = 0, nwords - 1, BLOCK32K_WORDS
         whi = min(wlo + BLOCK32K_WORDS, nwords)
         call dense_phase_block(words, nbits, DENSE_THRESHOLD, wlo, whi, i_next)
         call sparse_phase_block(bytes, nbits, i_next, 8 * wlo, 8 * whi)
      end do
   end subroutine run_blocks

   !> M6 dense phase restricted to the block of words [wlo, whi).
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

   !> M6 sparse phase restricted to the block of bytes [lo, hi): base loop from
   !> factor candidate bit i_start, each factor's strikes in the block with the
   !> generated kernels (any start residue r, so all 32 kernels are used).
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
