!*******************************************************************************
!>
!  A check of the OpenMP features that ftask's scheduler uses, without ftask:
!  tasks that create tasks, a graph shared by reference, and atomic
!  counters with memory orders. Used in CI to tell a problem in ftask from
!  a problem in the compiler or the OpenMP runtime.
!
!  Runs a random graph of `n` tasks with 4, 1 and 2 threads and checks that
!  each task ran once, after its dependencies.

    module omp_check_module

    use omp_lib
    use iso_fortran_env, only: int64

    implicit none

    type :: graph
        integer :: n = 0
        integer,dimension(:),allocatable :: pred_ptr, pred, succ_ptr, succ
        integer,dimension(:),allocatable :: remaining, runs, finished
        integer :: errors = 0
    end type graph

    contains

    subroutine build(g, n)
    !! task i depends on up to 3 tasks with lower numbers
    type(graph),intent(inout) :: g
    integer,intent(in) :: n
    integer :: i, k, m, d, state
    integer,dimension(:),allocatable :: npred, fill
    integer,dimension(:,:),allocatable :: deps
    g%n = n
    allocate(deps(3,n), npred(n), source=0)
    state = 12345
    do i = 2, n
        m = modulo(next(state), 4)
        do k = 1, m
            d = 1 + modulo(next(state), i - 1)
            if (.not. any(deps(1:npred(i),i) == d)) then
                npred(i) = npred(i) + 1
                deps(npred(i),i) = d
            end if
        end do
    end do
    allocate(g%pred_ptr(n+1), g%succ_ptr(n+1))
    g%pred_ptr(1) = 1
    do i = 1, n
        g%pred_ptr(i+1) = g%pred_ptr(i) + npred(i)
    end do
    allocate(g%pred(g%pred_ptr(n+1)-1))
    do i = 1, n
        g%pred(g%pred_ptr(i):g%pred_ptr(i+1)-1) = deps(1:npred(i),i)
    end do
    ! successors
    allocate(fill(n), source=0)
    do k = 1, size(g%pred)
        fill(g%pred(k)) = fill(g%pred(k)) + 1
    end do
    g%succ_ptr(1) = 1
    do i = 1, n
        g%succ_ptr(i+1) = g%succ_ptr(i) + fill(i)
    end do
    allocate(g%succ(size(g%pred)))
    fill = g%succ_ptr(1:n)
    do i = 1, n
        do k = g%pred_ptr(i), g%pred_ptr(i+1) - 1
            g%succ(fill(g%pred(k))) = i
            fill(g%pred(k)) = fill(g%pred(k)) + 1
        end do
    end do
    end subroutine build

    function next(state) result(r)
    !! Park-Miller random numbers (in 64 bits, so nothing overflows)
    integer,intent(inout) :: state
    integer :: r
    state = int(modulo(int(state, int64) * 16807_int64, 2147483647_int64))
    r = state
    end function next

    subroutine run(g, nt)
    type(graph),intent(inout) :: g
    integer,intent(in) :: nt
    integer :: i
    g%remaining = g%pred_ptr(2:g%n+1) - g%pred_ptr(1:g%n)
    g%runs = [(0, i=1,g%n)]
    g%finished = [(0, i=1,g%n)]
    g%errors = 0
    !$omp parallel num_threads(nt) default(none) shared(g) private(i)
    !$omp single
    do i = 1, g%n
        if (g%pred_ptr(i+1) == g%pred_ptr(i)) call schedule(g, i)
    end do
    !$omp end single
    !$omp end parallel
    end subroutine run

    recursive subroutine schedule(g, i)
    type(graph),intent(inout) :: g
    integer,intent(in) :: i
    integer :: j
    j = i
    !$omp task default(none) firstprivate(j) shared(g)
    call run_chain(g, j)
    !$omp end task
    end subroutine schedule

    recursive subroutine run_chain(g, first)
    type(graph),intent(inout) :: g
    integer,intent(in) :: first
    integer :: i, j, k, r, v, next_task
    i = first
    do
        ! the task: check its dependencies have finished, count the run
        do k = g%pred_ptr(i), g%pred_ptr(i+1) - 1
            !$omp atomic read acquire
            v = g%finished(g%pred(k))
            if (v == 0) then
                !$omp atomic update
                g%errors = g%errors + 1
            end if
        end do
        !$omp atomic update
        g%runs(i) = g%runs(i) + 1
        !$omp atomic write release
        g%finished(i) = 1
        ! successors
        next_task = 0
        do k = g%succ_ptr(i), g%succ_ptr(i+1) - 1
            j = g%succ(k)
            !$omp atomic capture acq_rel
            g%remaining(j) = g%remaining(j) - 1
            r = g%remaining(j)
            !$omp end atomic
            if (r == 0) then
                if (next_task /= 0) call schedule(g, next_task)
                next_task = j
            end if
        end do
        if (next_task == 0) exit
        i = next_task
    end do
    end subroutine run_chain

    end module omp_check_module

    program omp_check
    use omp_check_module
    use iso_fortran_env, only: output_unit
    implicit none
    type(graph) :: g
    integer :: k, nt, failures
    integer,dimension(*),parameter :: threads = [4, 1, 2, 4, 1]
    call build(g, 2000)
    write(output_unit,'(a,i0,a,i0,a)') 'graph: ', g%n, ' tasks, ', size(g%pred), ' dependencies'
    failures = 0
    do k = 1, size(threads)
        nt = threads(k)
        write(output_unit,'(a,i0,a)') 'running with ', nt, ' thread(s) ...'
        flush(output_unit)
        call run(g, nt)
        if (all(g%runs == 1) .and. g%errors == 0) then
            write(output_unit,'(a)') '  ok'
        else
            write(output_unit,'(a,i0,a,i0)') '  FAILED: tasks not run once: ', &
                count(g%runs /= 1), ', ran too early: ', g%errors
            failures = failures + 1
        end if
        flush(output_unit)
    end do
    if (failures > 0) error stop 1
    write(output_unit,'(a)') 'all ok'
    end program omp_check
