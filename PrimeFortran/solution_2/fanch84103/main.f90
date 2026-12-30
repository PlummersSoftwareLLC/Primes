!> Primes drag race, Fortran single-threaded: validation then a 5 s run per variant.
!> stdout: one line per variant; everything else on stderr.
!> Usage: primes [variant ...]   (default: all variants)
program primes
   use, intrinsic :: iso_fortran_env, only: int64, real64, error_unit, output_unit
   use prime_sieve_mod
   implicit none

   integer(int64), parameter :: SIEVE_SIZE = 1000000
   integer(int64), parameter :: EXPECTED_COUNT = 78498
   integer(int64), parameter :: BENCH_SECONDS = 5
   character(len=*), parameter :: LABEL_PREFIX = 'Fanch84103-'   !< GitHub user name

   logical :: selected(NUM_VARIANTS)
   integer :: v

   call parse_args(selected)

   do v = 1, NUM_VARIANTS
      if (.not. selected(v)) cycle
      if (.not. validate_variant(v)) then
         write (error_unit, '(3a)') 'FAILED validation: ', variant_name(v), ' -- not benchmarked'
         error stop 1
      end if
   end do

   do v = 1, NUM_VARIANTS
      if (selected(v)) call benchmark(v)
   end do

contains

   subroutine parse_args(selected)
      logical, intent(out) :: selected(:)
      integer :: k, nargs, len_arg, w
      character(len=64) :: arg
      logical :: found

      nargs = command_argument_count()
      selected = (nargs == 0)
      do k = 1, nargs
         call get_command_argument(k, arg, len_arg)
         found = .false.
         do w = 1, NUM_VARIANTS
            if (trim(arg) == variant_name(w)) then
               selected(w) = .true.
               found = .true.
            end if
         end do
         if (.not. found) then
            write (error_unit, '(2a)') 'unknown variant: ', trim(arg)
            error stop 2
         end if
      end do
   end subroutine parse_args

   !> 5 s loop: a new sieve instance every pass, clock read every pass.
   subroutine benchmark(v)
      integer, intent(in) :: v
      integer(int64) :: t0, t, rate, t_end, passes, count
      real(real64) :: duration

      passes = 0
      call system_clock(t0, rate)
      t_end = t0 + BENCH_SECONDS * rate
      do
         block
            type(prime_sieve) :: sieve
            call sieve%init(SIEVE_SIZE)
            call sieve%run(v)
            passes = passes + 1
            call system_clock(t)
            if (t >= t_end) then
               count = sieve%count_primes()    ! last sieve is counted and checked
               exit
            end if
         end block
      end do
      duration = real(t - t0, real64) / real(rate, real64)

      write (error_unit, '(a,a,a,i0,a,i0)') 'variant ', variant_name(v), ': passes=', passes, &
         ' last count=', count
      if (count /= EXPECTED_COUNT) then
         write (error_unit, '(3a)') 'FAILED final count check: ', variant_name(v), ' -- result discarded'
         error stop 3
      end if
      write (output_unit, '(a,a,a,i0,a,f0.8,3a)') LABEL_PREFIX, variant_name(v), ';', passes, ';', &
         duration, ';1;algorithm=', variant_algorithm(v), ',faithful=yes,bits=1'
      flush (output_unit)
   end subroutine benchmark

   !> Known counts, then bit-for-bit comparison with a naive logical sieve.
   logical function validate_variant(v) result(ok)
      integer, intent(in) :: v
      integer(int64), parameter :: known_sizes(7) = [10_int64, 100_int64, 1000_int64, &
                                                     10000_int64, 100000_int64, 1000000_int64, 10000000_int64]
      integer(int64), parameter :: known_counts(7) = [4_int64, 25_int64, 168_int64, &
                                                      1229_int64, 9592_int64, 78498_int64, 664579_int64]
      integer(int64), parameter :: fixed_sizes(*) = [0_int64, 1_int64, 2_int64, 3_int64, 4_int64, &
         5_int64, 127_int64, 128_int64, 129_int64, 130_int64, 999983_int64, 1000001_int64, &
         129_int64**2, 131_int64**2 + 2, 63_int64**2, 97_int64**2 + 1, 193_int64**2 - 1, &
         4096_int64, 4097_int64, 131072_int64, 131073_int64, 262143_int64, 262144_int64, &
         262145_int64, 262146_int64, 262161_int64, 524287_int64, 524289_int64, 786433_int64]
      integer, parameter :: NRANDOM = 12
      integer :: k
      integer(int64) :: n, c
      real(real64) :: r

      ok = .true.
      do k = 1, size(known_sizes)
         c = sieve_count(v, known_sizes(k))
         if (c /= known_counts(k)) then
            write (error_unit, '(a,a,a,i0,a,i0,a,i0)') '  [', variant_name(v), '] count(', &
               known_sizes(k), ') = ', c, ' expected ', known_counts(k)
            ok = .false.
         end if
      end do
      do k = 1, size(fixed_sizes)
         if (.not. compare_naive(v, fixed_sizes(k))) ok = .false.
      end do
      call random_init(repeatable=.false., image_distinct=.true.)
      do k = 1, NRANDOM
         call random_number(r)
         n = 1000_int64 + int(r * (2000000.0_real64 - 1000.0_real64), int64)
         if (.not. compare_naive(v, n)) ok = .false.
      end do
      write (error_unit, '(3a)') 'validation ', variant_name(v), merge(': OK    ', ': FAILED', ok)
   end function validate_variant

   integer(int64) function sieve_count(v, n) result(c)
      integer, intent(in) :: v
      integer(int64), intent(in) :: n
      type(prime_sieve) :: sieve
      call sieve%init(n)
      call sieve%run(v)
      c = sieve%count_primes()
   end function sieve_count

   logical function compare_naive(v, n) result(ok)
      integer, intent(in) :: v
      integer(int64), intent(in) :: n
      type(prime_sieve) :: sieve
      logical, allocatable :: naive(:)
      integer(int64) :: i, j, naive_count

      call sieve%init(n)
      call sieve%run(v)

      allocate (naive(0:max(n - 1, 0_int64)))
      naive = .true.
      naive(0:min(1_int64, n - 1)) = .false.
      i = 2
      do while (i * i < n)
         if (naive(i)) then
            do j = i * i, n - 1, i
               naive(j) = .false.
            end do
         end if
         i = i + 1
      end do

      ok = .true.
      naive_count = 0
      do i = 0, n - 1
         if (naive(i)) naive_count = naive_count + 1
         if (sieve%is_prime(i) .neqv. naive(i)) then
            write (error_unit, '(a,a,a,i0,a,i0,a,l1)') '  [', variant_name(v), '] n=', n, &
               ': mismatch at ', i, ', sieve says prime=', sieve%is_prime(i)
            ok = .false.
            return
         end if
      end do
      if (sieve%count_primes() /= naive_count) then
         write (error_unit, '(a,a,a,i0,a,i0,a,i0)') '  [', variant_name(v), '] n=', n, &
            ': count ', sieve%count_primes(), ' naive ', naive_count
         ok = .false.
      end if
   end function compare_naive

end program primes
