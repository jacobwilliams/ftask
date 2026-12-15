!*******************************************************************************
!>
!  Task types used by the tests.
!
!  [[check_task]] verifies, when it starts, that every task it depends on has
!  already finished. This is an independent check of the scheduler: it does
!  not use the scheduler's own records.

    module test_tasks

    use ftask
    use iso_fortran_env, only: int64

    implicit none

    private

    integer(ip),dimension(:),allocatable,public :: finished    !! 1 once a task has finished
    integer(ip),dimension(:),allocatable,public :: run_count   !! times each task was executed
    integer(ip),public :: violations = 0  !! tasks that started before a dependency finished

    type,extends(ftask_task),public :: check_task
        integer(ip),dimension(:),allocatable :: deps
        real(wp) :: seconds = 0.0_wp   !! how long to spin
        logical :: fails = .false.
    contains
        procedure :: execute => check_task_execute
    end type check_task

    public :: reset_counters, spin

    contains

        subroutine reset_counters(n)
        integer(ip),intent(in) :: n
        if (allocated(finished))  deallocate(finished)
        if (allocated(run_count)) deallocate(run_count)
        allocate(finished(n), source=0_ip)
        allocate(run_count(n), source=0_ip)
        violations = 0_ip
        end subroutine reset_counters

        subroutine check_task_execute(me, ctx, istat)
        class(check_task),intent(inout) :: me
        type(task_context),intent(in)   :: ctx
        integer(ip),intent(inout)       :: istat
        integer(ip) :: k, v
        if (allocated(me%deps)) then
            do k = 1, size(me%deps)
                !$omp atomic read
                v = finished(me%deps(k))
                if (v == 0_ip) then
                    !$omp atomic update
                    violations = violations + 1_ip
                end if
            end do
        end if
        !$omp atomic update
        run_count(ctx%id) = run_count(ctx%id) + 1_ip
        if (me%seconds > 0.0_wp) call spin(me%seconds)
        if (me%fails) istat = 42_ip
        !$omp atomic write
        finished(ctx%id) = 1_ip
        end subroutine check_task_execute

        subroutine spin(seconds)
        !! busy-wait for `seconds`
        real(wp),intent(in) :: seconds
        integer(int64) :: c0, c, rate
        call system_clock(c0, rate)
        do
            call system_clock(c)
            if (real(c - c0, wp) / real(rate, wp) >= seconds) exit
        end do
        end subroutine spin

    end module test_tasks
!*******************************************************************************
