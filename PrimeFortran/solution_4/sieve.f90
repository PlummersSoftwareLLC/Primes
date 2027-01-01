#ifndef BULK_THRESHOLD
#define BULK_THRESHOLD 160
#endif
#ifndef BULK_REPEAT
#define BULK_REPEAT 32
#endif
#ifndef SCALAR_UNROLL
#define SCALAR_UNROLL 8
#endif
#ifndef GROUP_SIZE
#define GROUP_SIZE 4
#endif
#ifndef STREAM_SETUP
#define STREAM_SETUP 2
#endif
#if STREAM_SETUP < 0 || STREAM_SETUP > 2
#error STREAM_SETUP must be 0, 1 or 2
#endif
#if GROUP_SIZE < 1 || GROUP_SIZE > 4
#error GROUP_SIZE must be between 1 and 4
#endif
#if SCALAR_UNROLL != 1 && SCALAR_UNROLL != 2 && SCALAR_UNROLL != 4 && SCALAR_UNROLL != 8 && SCALAR_UNROLL != 16
#error SCALAR_UNROLL must be one of 1, 2, 4, 8, 16
#endif
#if BULK_THRESHOLD < 0 || BULK_THRESHOLD > 512
#error BULK_THRESHOLD must be between 0 and 512
#endif
#if BULK_REPEAT < 1 || BULK_REPEAT > 64
#error BULK_REPEAT must be between 1 and 64
#endif
module prime_sieve
    use iso_fortran_env, only: int8, int64
    implicit none
    private
    public :: sieve_t, run_sieve, prime_count, is_prime

    ! A byte represents eight residues coprime to 30. A set bit
    ! denotes a composite. Signed int8 is used only as a bit pattern.
    integer, parameter :: residues(8) = [1, 7, 11, 13, 17, 19, 23, 29]
    integer, parameter :: wheel_steps(8) = [6, 4, 2, 4, 2, 4, 6, 2]
    integer, parameter :: residue_bit(0:29) = [ &
        -1, 0,-1,-1,-1,-1,-1, 1,-1,-1, &
        -1, 2,-1, 3,-1,-1,-1, 4,-1, 5, &
        -1,-1,-1, 6,-1,-1,-1,-1,-1, 7 ]

    integer, parameter :: pre_factors(3) = [7, 11, 13]
    integer, parameter :: pre_period = 7*11*13

    integer, parameter :: bulk_threshold = BULK_THRESHOLD
    integer, parameter :: bulk_repeat = BULK_REPEAT
    integer, parameter :: scalar_unroll = SCALAR_UNROLL
    integer, parameter :: group_size = GROUP_SIZE

    type :: sieve_t
        integer :: limit = 0
        integer(int8), allocatable :: composite(:)
    end type sieve_t

contains

    recursive subroutine run_sieve(s, limit)
        type(sieve_t), intent(out) :: s
        integer, intent(in) :: limit
        integer :: p, step, r, pr, m, mr, first, last
#if STREAM_SETUP < 2
        integer :: q
#else
        integer :: qstep
#endif
#if STREAM_SETUP > 0
        integer :: last_block, last_residue
#endif
#if SCALAR_UNROLL > 1
        integer :: j, bulk_last, advance
#endif
#if GROUP_SIZE > 1
        integer :: pending(group_size), ng
#endif
        integer(int8) :: mask

        ! INTENT(OUT) releases the previous pass's bitmap.
        ! Byte b stores candidates 30*b + residues(:), inclusive
        ! of the partial final byte.
        s%limit = limit
        allocate(s%composite(0:limit/30))
        call presieve(s%composite)

        p = 17
        step = 5 ! the step from residue 17 to residue 19
#if GROUP_SIZE > 1
        ng = 0
#endif
#if STREAM_SETUP > 0
        ! Calculate the final byte/residue once per pass. A widened
        ! square avoids the variable divisor in the factor scan.
        last_block = limit/30
        last_residue = mod(limit,30)
        do while (int(p,int64)*int(p,int64) <= int(limit,int64))
#else
        do while (p <= limit/p)
#endif
#if GROUP_SIZE > 1
            ! Never test a candidate that could be composite because of
            ! a factor whose marking has been deferred.
            if (ng > 0) then
                if (p > bulk_threshold .or. p >= pending(1)*pending(1)) then
                    call bulk_group_mark(s%composite, pending, ng)
                    ng = 0
                end if
            end if
#endif
            pr = mod(p, 30)
            if (.not. btest(s%composite(p/30), residue_bit(pr))) then
                if (p <= bulk_threshold) then
#if GROUP_SIZE == 1
                    call bulk_mark(s%composite, p)
#else
                    ng = ng + 1
                    pending(ng) = p
                    if (ng == group_size) then
                        call bulk_group_mark(s%composite, pending, ng)
                        ng = 0
                    end if
#endif
                else
                    ! Eight streams of multipliers, each starting at its
                    ! first q >= p, so no product below p*p is marked.
#if STREAM_SETUP == 2
                    ! Enumerate the eight candidate multipliers in
                    ! ascending wheel order, starting at p itself.
                    ! The product advances by p times the wheel gap.
                    m = p*p
                    qstep = step
#endif
                    do r = 1, 8
#if STREAM_SETUP < 2
                        q = p + modulo(residues(r) - pr, 30)
                        m = p*q
                        if (m > limit) cycle
#else
                        ! Later products are necessarily larger.
                        if (m > limit) exit
#endif
                        first = m/30
#if STREAM_SETUP == 0
                        mr = mod(m, 30)
                        last = (limit-mr)/30
#else
                        mr = m-30*first
                        last = last_block
                        if (mr > last_residue) last = last-1
#endif
                        mask = ibset(0_int8, residue_bit(mr))

                        ! Increasing q by 30 increases the byte index
                        ! by p and leaves the product residue unchanged.
#if SCALAR_UNROLL == 1
                        s%composite(first:last:p) = ior(s%composite(first:last:p), mask)
#else
                        ! Each unrolled update addresses a distinct byte.
                        bulk_last = last - (scalar_unroll-1)*p
                        advance = scalar_unroll*p
                        j = first
                        do while (j <= bulk_last)
                            s%composite(j) = ior(s%composite(j), mask)
                            s%composite(j+p) = ior(s%composite(j+p), mask)
#if SCALAR_UNROLL >= 4
                            s%composite(j+2*p) = ior(s%composite(j+2*p), mask)
                            s%composite(j+3*p) = ior(s%composite(j+3*p), mask)
#endif
#if SCALAR_UNROLL >= 8
                            s%composite(j+4*p) = ior(s%composite(j+4*p), mask)
                            s%composite(j+5*p) = ior(s%composite(j+5*p), mask)
                            s%composite(j+6*p) = ior(s%composite(j+6*p), mask)
                            s%composite(j+7*p) = ior(s%composite(j+7*p), mask)
#endif
#if SCALAR_UNROLL >= 16
                            s%composite(j+8*p) = ior(s%composite(j+8*p), mask)
                            s%composite(j+9*p) = ior(s%composite(j+9*p), mask)
                            s%composite(j+10*p) = ior(s%composite(j+10*p), mask)
                            s%composite(j+11*p) = ior(s%composite(j+11*p), mask)
                            s%composite(j+12*p) = ior(s%composite(j+12*p), mask)
                            s%composite(j+13*p) = ior(s%composite(j+13*p), mask)
                            s%composite(j+14*p) = ior(s%composite(j+14*p), mask)
                            s%composite(j+15*p) = ior(s%composite(j+15*p), mask)
#endif
                            j = j + advance
                        end do
                        ! Bounded tail: fewer than scalar_unroll marks.
                        do while (j <= last)
                            s%composite(j) = ior(s%composite(j), mask)
                            j = j + p
                        end do
#endif
#if STREAM_SETUP == 2
                        m = m + p*wheel_steps(qstep)
                        qstep = iand(qstep,7)+1
#endif
                    end do
                end if
            end if
            p = p + wheel_steps(step)
            step = iand(step, 7) + 1 ! 1-based wraparound through eight steps
        end do
#if GROUP_SIZE > 1
        if (ng > 0) call bulk_group_mark(s%composite, pending, ng)
#endif
    end subroutine run_sieve

    recursive subroutine presieve(bitmap)
        integer(int8), intent(out) :: bitmap(0:)
        integer(int8) :: pattern(0:pre_period-1), mask
        integer :: k, r, p, m, first, n, last

        ! Generate the entire period from the actual small factors on
        ! EVERY pass. No static sieve bitmap or cross-pass cache.
        pattern = 0_int8
        do k = 1, size(pre_factors)
            p = pre_factors(k)
            do r = 1, 8
                ! Multipliers r + 30*t start at the first positive
                ! residue, marking p itself as well as its multiples.
                m = p*residues(r)
                first = m/30
                mask = ibset(0_int8, residue_bit(mod(m,30)))
                pattern(first:pre_period-1:p) = ior(pattern(first:pre_period-1:p), mask)
            end do
        end do

        ! Each presieve factor divides the period, so the same residue
        ! pattern repeats at every interval of pre_period bytes.
        last = ubound(bitmap,1)
        do first = 0, last, pre_period
            n = min(pre_period, last-first+1)
            bitmap(first:first+n-1) = pattern(0:n-1)
        end do

        ! Restore the small primes and mark 1. They are all in byte 0.
        do k = 1, size(pre_factors)
            bitmap(0) = ibclr(bitmap(0), residue_bit(pre_factors(k)))
        end do
        bitmap(0) = ibset(bitmap(0), 0)
    end subroutine presieve

    recursive subroutine bulk_mark(bitmap, p)
        integer(int8), contiguous, intent(inout) :: bitmap(0:)
        integer, intent(in) :: p
        integer(int8) :: pattern(0:max(1,bulk_threshold*bulk_repeat)-1)
        integer :: r, m, mr, span, filled, n, first, last

        ! A full period for p occupies exactly p bytes. All eight
        ! streams mark one residue bit in that period, potentially
        ! combining multiple bits in a byte.
        pattern(0:p-1) = 0_int8
        do r = 1, 8
            m = p*residues(r)
            mr = mod(m,30)
            pattern(m/30) = ibset(pattern(m/30), residue_bit(mr))
        end do

        ! Extend the pattern using disjoint contiguous copies; the
        ! final mask tiles contain bulk_repeat complete periods.
        span = p*bulk_repeat
        filled = p
        do while (filled < span)
            n = min(filled,span-filled)
            pattern(filled:filled+n-1) = pattern(0:n-1)
            filled = filled+n
        end do

        ! Start on a period boundary at or before p*p/30. The
        ! additional marked multiples before p*p are composites,
        ! except possibly p itself, restored below.
        last = ubound(bitmap,1)
        do first = (p/30)*p, last, span
            n = min(span,last-first+1)
            bitmap(first:first+n-1) = ior(bitmap(first:first+n-1), pattern(0:n-1))
        end do
        bitmap(p/30) = ibclr(bitmap(p/30), residue_bit(mod(p,30)))
    end subroutine bulk_mark

#if GROUP_SIZE > 1
    recursive subroutine bulk_group_mark(bitmap, primes, ng)
        integer(int8), contiguous, intent(inout) :: bitmap(0:)
        integer, intent(in) :: primes(group_size), ng
        integer(int8) :: patterns(0:max(1,bulk_threshold*bulk_repeat)-1,group_size)
        integer :: spans(group_size), phases(group_size)
        integer :: k, p, r, m, filled, n, first, last, a, b
#if GROUP_SIZE >= 3
        integer :: c
#endif
#if GROUP_SIZE >= 4
        integer :: d
#endif

        if (ng == 1) then
            call bulk_mark(bitmap, primes(1))
            return
        end if

        ! Generate a separate periodic mask for each newly discovered
        ! prime. Each column of patterns is contiguous in Fortran.
        first = (primes(1)/30)*primes(1)
        do k = 1, ng
            p = primes(k)
            patterns(0:p-1,k) = 0_int8
            do r = 1, 8
                m = p*residues(r)
                patterns(m/30,k) = ibset(patterns(m/30,k), residue_bit(mod(m,30)))
            end do
            spans(k) = p*bulk_repeat
            filled = p
            do while (filled < spans(k))
                n = min(filled,spans(k)-filled)
                patterns(filled:filled+n-1,k) = patterns(0:n-1,k)
                filled = filled+n
            end do
            phases(k) = mod(first,spans(k))
        end do

        ! Walk the bitmap once. Choose an interval that does not cross
        ! any mask's wrap boundary. All OR operands are contiguous.
        last = ubound(bitmap,1)
        do while (first <= last)
            n = min(last-first+1,minval(spans(1:ng)-phases(1:ng)))
            a = phases(1)
            b = phases(2)
            select case (ng)
            case (2)
                bitmap(first:first+n-1) = ior(bitmap(first:first+n-1), &
                    ior(patterns(a:a+n-1,1), patterns(b:b+n-1,2)))
#if GROUP_SIZE >= 3
            case (3)
                c = phases(3)
                bitmap(first:first+n-1) = ior(bitmap(first:first+n-1), &
                    ior(ior(patterns(a:a+n-1,1), patterns(b:b+n-1,2)), patterns(c:c+n-1,3)))
#endif
#if GROUP_SIZE >= 4
            case (4)
                c = phases(3)
                d = phases(4)
                bitmap(first:first+n-1) = ior(bitmap(first:first+n-1), &
                    ior(ior(patterns(a:a+n-1,1), patterns(b:b+n-1,2)), &
                        ior(patterns(c:c+n-1,3), patterns(d:d+n-1,4))))
#endif
            end select
            do k = 1, ng
                phases(k) = phases(k)+n
                if (phases(k) == spans(k)) phases(k) = 0
            end do
            first = first+n
        end do

        ! Any pending prime its own mask marked must remain prime.
        do k = 1, ng
            p = primes(k)
            bitmap(p/30) = ibclr(bitmap(p/30), residue_bit(mod(p,30)))
        end do
    end subroutine bulk_group_mark
#endif

    recursive integer function prime_count(s) result(total)
        type(sieve_t), intent(in) :: s
        integer :: last, r

        last = s%limit/30
        total = 0
        ! Count full bytes, including the marked non-prime candidate 1.
        if (last > 0) total = 8*last - sum(popcnt(s%composite(0:last-1)))
        ! Only count candidate bits within the inclusive runtime limit.
        do r = 1, 8
            if (residues(r) > mod(s%limit,30)) exit
            if (.not. btest(s%composite(last), r-1)) total = total + 1
        end do
        if (s%limit >= 2) total = total + 1
        if (s%limit >= 3) total = total + 1
        if (s%limit >= 5) total = total + 1
    end function prime_count

    logical function is_prime(s, n) result(prime)
        type(sieve_t), intent(in) :: s
        integer, intent(in) :: n
        integer :: bit

        prime = .false.
        if (n < 2 .or. n > s%limit) return
        if (n == 2 .or. n == 3 .or. n == 5) then
            prime = .true.
            return
        end if
        bit = residue_bit(mod(n,30))
        if (bit < 0) return
        prime = .not. btest(s%composite(n/30), bit)
    end function is_prime

end module prime_sieve
