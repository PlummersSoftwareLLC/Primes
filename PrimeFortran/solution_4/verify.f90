program verify_sieve
    use iso_fortran_env, only: error_unit
    use prime_sieve, only: sieve_t, run_sieve, prime_count, is_prime
    implicit none

    type(sieve_t) :: s
    integer :: n, limit
    integer, parameter :: boundary_limits(18) = [ &
        30029, 30030, 30031, 60059, 60060, 60061, &
        37248, 37249, 37250, 38808, 38809, 38810, &
        26568, 26569, 26570, 27888, 27889, 27890 ]
    integer, parameter :: big_limits(4) = [10000, 100000, 1000000, 10000000]
    integer, parameter :: big_counts(4) = [1229, 9592, 78498, 664579]

    ! Separate loops avoid the previous compiler false-positive warning.
    do limit = 0, 2048
        call verify_limit(limit)
    end do
    print '(a)', 'Every flag and count verified at 2,049 consecutive limits (0-2048).'

    do n = 1, size(boundary_limits)
        call verify_limit(boundary_limits(n))
    end do
    print '(a)', 'Every flag and count verified at 18 period and prime-square boundaries.'
    call verify_limit(1000000)
    print '(a)', 'Full bitmap verified at the standard 1,000,000 limit.'

    do n = 1, size(big_limits)
        call run_sieve(s, big_limits(n))
        if (prime_count(s) /= big_counts(n)) then
            write(error_unit,'(a,i0)') 'Known count mismatch at limit=', big_limits(n)
            stop 1
        end if
        print '(a,i0,a,i0,a)', 'limit=', big_limits(n), ' count=', prime_count(s), ' OK'
    end do
    print '(a)', 'All verification checks passed.'

contains

    subroutine verify_limit(limit)
        integer, intent(in) :: limit
        logical, allocatable :: reference(:)
        integer :: p, q, n, expected

        ! Independent reference stores every integer, not just wheel candidates.
        allocate(reference(0:limit))
        reference = .true.
        reference(0:min(1,limit)) = .false.
        do p = 2, limit
            if (p > limit/p) exit
            if (.not. reference(p)) cycle
            do q = p*p, limit, p
                reference(q) = .false.
            end do
        end do

        call run_sieve(s, limit)
        do n = 0, limit
            if (is_prime(s,n) .neqv. reference(n)) then
                write(error_unit,'(a,i0,a,i0)') 'Flag mismatch: limit=', limit, ', number=', n
                stop 1
            end if
        end do
        expected = count(reference)
        if (prime_count(s) /= expected) then
            write(error_unit,'(a,i0)') 'Count mismatch at limit=', limit
            stop 1
        end if
    end subroutine verify_limit

end program verify_sieve
