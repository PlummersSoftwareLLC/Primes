program prime_benchmark
    use iso_fortran_env, only: int64, real64, error_unit
    use prime_sieve, only: sieve_t, run_sieve, prime_count
    use omp_lib, only: omp_set_dynamic, omp_get_num_threads, omp_get_thread_num
    implicit none

    type(sieve_t) :: sieve
    integer :: seconds, limit, requested_threads, actual_threads, found, expected
    integer :: worker, argc
    integer(int64) :: start_tick, end_tick, tick_rate, duration_ticks, passes, local_passes
    integer(int64), allocatable :: worker_passes(:), worker_finish(:)
    integer, allocatable :: worker_counts(:)
    real(real64) :: elapsed

    seconds = 5
    limit = 1000000
    requested_threads = 1
    argc = command_argument_count()
    if (argc > 3) call usage()
    if (argc >= 1) call read_arg(1, seconds, 1, 3600)
    if (argc >= 2) call read_arg(2, limit, 0, 1000000000)
    if (argc >= 3) call read_arg(3, requested_threads, 1, 256)

    call system_clock(start_tick, tick_rate)
    if (tick_rate <= 0_int64 .or. start_tick < 0_int64) then
        error stop 'SYSTEM_CLOCK unavailable'
    end if

    ! Prepare result slots and form the team outside the measured interval.
    allocate(worker_passes(requested_threads), worker_finish(requested_threads))
    allocate(worker_counts(requested_threads))
    duration_ticks = int(seconds,int64)*tick_rate
    call omp_set_dynamic(.false.)

    !$omp parallel default(none) num_threads(requested_threads) &
    !$omp& shared(requested_threads, actual_threads, limit, start_tick, duration_ticks, &
    !$omp&        worker_passes, worker_finish, worker_counts) &
    !$omp& private(sieve, worker, end_tick, local_passes)

        worker = omp_get_thread_num()+1
        local_passes = 0_int64

        ! SINGLE has an implicit barrier, publishing the common
        ! start tick to the entire team before any timed pass begins.
        !$omp single
        actual_threads = omp_get_num_threads()
        call system_clock(start_tick)
        if (start_tick < 0_int64) error stop 'SYSTEM_CLOCK unavailable'
        !$omp end single

        do
            ! The derived type and its allocation belong to this worker.
            ! INTENT(OUT) in run_sieve releases the previous pass's bitmap.
            call run_sieve(sieve, limit)
            local_passes = local_passes + 1_int64
            call system_clock(end_tick)
            if (end_tick < start_tick) error stop 'SYSTEM_CLOCK wrapped or failed'
            if (end_tick - start_tick >= duration_ticks) exit
        end do

        worker_passes(worker) = local_passes
        worker_finish(worker) = end_tick

        ! No worker validates while another is still doing timed sieve work.
        !$omp barrier
        worker_counts(worker) = prime_count(sieve)
        if (allocated(sieve%composite)) deallocate(sieve%composite)

    !$omp end parallel

    ! Count actual workers and use the latest completed-pass timestamp.
    ! Team teardown and the final validation are outside the timed interval.
    if (actual_threads /= requested_threads) then
        write(error_unit,'(a,i0,a,i0)') 'Requested ', requested_threads, ' workers; actual team size ', actual_threads
    end if
    if (any(worker_passes(1:actual_threads) <= 0_int64)) error stop 'Worker completed no passes'
    passes = sum(worker_passes(1:actual_threads))
    end_tick = maxval(worker_finish(1:actual_threads))
    elapsed = real(end_tick-start_tick,real64)/real(tick_rate,real64)

    found = worker_counts(1)
    if (any(worker_counts(1:actual_threads) /= found)) error stop 'Workers disagree on prime count'
    expected = -1
    select case (limit)
    case (0, 1)
        expected = 0
    case (10)
        expected = 4
    case (100)
        expected = 25
    case (1000)
        expected = 168
    case (10000)
        expected = 1229
    case (100000)
        expected = 9592
    case (1000000)
        expected = 78498
    case (10000000)
        expected = 664579
    case (100000000)
        expected = 5761455
    case (1000000000)
        expected = 50847534
    end select

    if (expected >= 0 .and. found /= expected) then
        write(error_unit,'(a,i0,a,i0)') 'Invalid count: ', found, ', expected ', expected
        stop 1
    end if
    if (expected >= 0) then
        write(error_unit,'(a,i0,a)') 'Validated: ', found, ' primes on every worker'
    else
        write(error_unit,'(a,i0,a)') 'Count: ', found, ' primes on every worker (no reference count)'
    end if

    write(*,'(a,i0,a,f0.9,a,i0,a)') 'bilbs84_chatgpt;', passes, ';', elapsed, &
        ';', actual_threads, ';algorithm=wheel,faithful=yes,bits=1'

contains

    subroutine usage()
        write(error_unit,'(a)') 'Usage: ./sieve [seconds (1-3600)] [inclusive limit (0-1000000000)] [threads (1-256)]'
        stop 1
    end subroutine usage

    subroutine read_arg(position, value, minimum, maximum)
        integer, intent(in) :: position, minimum, maximum
        integer, intent(out) :: value
        character(len=64) :: arg
        integer :: ios

        call get_command_argument(position, arg, status=ios)
        if (ios /= 0) call usage()
        if (len_trim(arg) == 0) call usage()
        if (verify(trim(arg), '0123456789') /= 0) call usage()
        read(arg,*,iostat=ios) value
        if (ios /= 0) call usage()
        if (value < minimum .or. value > maximum) call usage()
    end subroutine read_arg

end program prime_benchmark
