!*******************************************************************************
!>
!  Tests of running a task graph.

    module test_execute_suite

    use ftask
    use test_tasks
    use testdrive, only: new_unittest, unittest_type, error_type, check, skip_test
    use iso_fortran_env, only: int64
    !$ use omp_lib

    implicit none

    private

    integer(ip) :: counter = 0  !! incremented by `count_proc`

    public :: collect_execute_suite

    contains

    subroutine collect_execute_suite(testsuite)
    type(unittest_type),allocatable,intent(out) :: testsuite(:)
    testsuite = [ &
        new_unittest('diamond',                     test_diamond), &
        new_unittest('random graph, 10000 tasks',   test_random_graph), &
        new_unittest('random graph, 1 thread',      test_random_graph_one_thread), &
        new_unittest('chain of 100000 tasks',       test_long_chain), &
        new_unittest('fan-out and fan-in',          test_fan), &
        new_unittest('tasks run in parallel',       test_parallel), &
        new_unittest('failure skips dependents',    test_skip_dependents), &
        new_unittest('failure stops all',           test_stop_all), &
        new_unittest('invalid graph runs nothing',  test_invalid_graph), &
        new_unittest('invalid arguments',           test_invalid_arguments), &
        new_unittest('run twice',                   test_rerun), &
        new_unittest('empty graph',                 test_empty), &
        new_unittest('procedure task with data',    test_procedure_data), &
        new_unittest('procedure task without data', test_procedure_no_data), &
        new_unittest('nested graph',                test_nested), &
        new_unittest('report files',                test_reports) ]
    end subroutine collect_execute_suite

!*******************************************************************************
!  helpers

    subroutine random_graph(g, n, max_deps, seed)
    !! A random DAG. Ids are shuffled relative to the dependency order,
    !! so adding tasks in id order is not already a valid execution order.
    type(task_graph),intent(inout) :: g
    integer(ip),intent(in) :: n, max_deps, seed
    integer(ip),dimension(:),allocatable :: perm, deps
    integer(ip) :: i, k, r, tmp, id, nd
    integer(int64) :: state
    type(check_task),dimension(:),allocatable :: tasks
    state = int(seed, int64)
    perm = [(i, i=1_ip, n)]
    do i = n, 2, -1
        r = 1_ip + modulo(next_random(state), int(i, int64))
        tmp = perm(i); perm(i) = perm(r); perm(r) = tmp
    end do
    ! task perm(r) depends on tasks of lower rank
    allocate(tasks(n))
    do r = 2, n
        nd = int(modulo(next_random(state), int(max_deps + 1_ip, int64)), ip)
        allocate(deps(0))
        do k = 1, nd
            tmp = perm(1_ip + modulo(next_random(state), int(r - 1_ip, int64)))
            if (.not. any(deps == tmp)) deps = [deps, tmp]
        end do
        call move_alloc(deps, tasks(perm(r))%deps)
    end do
    do i = 1, n
        if (.not. allocated(tasks(i)%deps)) allocate(tasks(i)%deps(0))
        id = g%add_task(tasks(i), depends_on=tasks(i)%deps)
    end do
    call reset_counters(n)
    end subroutine random_graph

    function next_random(state) result(r)
    !! 64-bit linear congruential generator (the high bits, as a non-negative integer)
    integer(int64),intent(inout) :: state
    integer(int64) :: r
    state = state * 6364136223846793005_int64 + 1442695040888963407_int64
    r = ishft(state, -33)
    end function next_random

    subroutine check_run(error, g, expected_status)
    !! Check that every task ran once, after all of its dependencies,
    !! and ended with `expected_status`.
    type(error_type),allocatable,intent(out) :: error
    type(task_graph),intent(in) :: g
    integer(ip),intent(in) :: expected_status
    integer(ip) :: i, k
    integer(ip),dimension(:),allocatable :: deps
    type(task_record) :: r, rd
    call check(error, violations, 0_ip, 'a task started before one of its dependencies finished')
    if (allocated(error)) return
    call check(error, all(run_count == 1_ip), 'every task runs exactly once'); if (allocated(error)) return
    do i = 1, g%n_tasks()
        r = g%record(i)
        call check(error, r%status, expected_status, 'status of task '//integer_to_string(i))
        if (allocated(error)) return
        deps = g%dependencies(i)
        do k = 1, size(deps)
            rd = g%record(deps(k))
            call check(error, rd%seq_end < r%seq_start, &
                       'seq: task '//integer_to_string(i)//' started before dependency finished')
            if (allocated(error)) return
        end do
    end do
    end subroutine check_run

    subroutine count_proc(ctx, data, istat)
    type(task_context),intent(in)   :: ctx
    class(*),intent(inout),optional :: data
    integer(ip),intent(inout)       :: istat
    !$omp atomic update
    counter = counter + 1_ip
    if (present(data)) istat = -100_ip  ! no data was given
    end subroutine count_proc

    subroutine double_proc(ctx, data, istat)
    type(task_context),intent(in)   :: ctx
    class(*),intent(inout),optional :: data
    integer(ip),intent(inout)       :: istat
    if (.not. present(data)) then
        istat = -1_ip
        return
    end if
    select type (data)
    type is (integer(ip))
        data = 2_ip * data + ctx%id
    class default
        istat = -2_ip
    end select
    end subroutine double_proc

    subroutine nested_proc(ctx, data, istat)
    !! runs a graph of its own
    type(task_context),intent(in)   :: ctx
    class(*),intent(inout),optional :: data
    integer(ip),intent(inout)       :: istat
    type(task_graph) :: inner
    integer(ip) :: a, b, c
    a = inner%add_task(procedure_task(count_proc))
    b = inner%add_task(procedure_task(count_proc), depends_on=[a])
    c = inner%add_task(procedure_task(count_proc), depends_on=[a])
    call inner%execute(istat)
    end subroutine nested_proc

!*******************************************************************************
!  tests

    subroutine test_diamond(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, d, istat
    a = g%add_task(check_task())
    b = g%add_task(check_task(deps=[a]), depends_on=[a])
    c = g%add_task(check_task(deps=[a]), depends_on=[a])
    d = g%add_task(check_task(deps=[b, c]), depends_on=[b, c])
    call reset_counters(4_ip)
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check_run(error, g, FTASK_DONE)
    end subroutine test_diamond

    subroutine test_random_graph(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: istat
    call random_graph(g, 10000_ip, 4_ip, 12345_ip)
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check_run(error, g, FTASK_DONE)
    end subroutine test_random_graph

    subroutine test_random_graph_one_thread(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: i, istat
    type(task_record) :: r
    call random_graph(g, 2000_ip, 3_ip, 777_ip)
    call g%execute(istat, num_threads=1)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, g%threads_of_last_run(), 1); if (allocated(error)) return
    call check_run(error, g, FTASK_DONE); if (allocated(error)) return
    do i = 1, g%n_tasks()
        r = g%record(i)
        call check(error, r%thread, 0); if (allocated(error)) return
    end do
    end subroutine test_random_graph_one_thread

    subroutine test_long_chain(error)
    !! the scheduler continues a chain on the same thread, so the
    !! stack does not grow with the length of the chain
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip),parameter :: n = 100000
    integer(ip) :: i, id, istat
    id = g%add_task(check_task())
    do i = 2, n
        id = g%add_task(check_task(deps=[i-1_ip]), depends_on=[i-1_ip])
    end do
    call reset_counters(n)
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check_run(error, g, FTASK_DONE)
    end subroutine test_long_chain

    subroutine test_fan(error)
    !! one task, then 20000 tasks that depend on it, then one task that
    !! depends on all of them
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip),parameter :: n = 20000
    integer(ip),dimension(n) :: middle
    integer(ip) :: i, root, sink, istat
    root = g%add_task(check_task())
    do i = 1, n
        middle(i) = g%add_task(check_task(deps=[root]), depends_on=[root])
    end do
    sink = g%add_task(check_task(deps=middle), depends_on=middle)
    call reset_counters(n + 2_ip)
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check_run(error, g, FTASK_DONE)
    end subroutine test_fan

    subroutine test_parallel(error)
    !! independent tasks that each take a while run on more than one thread
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip),parameter :: n = 32
    integer(ip) :: i, j, id, istat
    logical,dimension(0:3) :: used
    logical :: overlap
    type(task_record) :: r, ri
    integer :: nprocs
    nprocs = 1
    !$ nprocs = omp_get_num_procs()
    if (nprocs < 2) then
        call skip_test(error, 'needs OpenMP and at least 2 processors')
        return
    end if
    do i = 1, n
        id = g%add_task(check_task(seconds=0.005_wp))
    end do
    call reset_counters(n)
    call g%execute(istat, num_threads=4)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, g%threads_of_last_run(), 4); if (allocated(error)) return
    used = .false.
    do i = 1, n
        r = g%record(i)
        used(r%thread) = .true.
    end do
    call check(error, count(used) > 1, 'tasks ran on only one thread'); if (allocated(error)) return
    ! some task started while another was running (a wall-time bound
    ! would fail on a busy machine)
    overlap = .false.
    do i = 1, n
        ri = g%record(i)
        do j = 1, n
            r = g%record(j)
            if (r%seq_start > ri%seq_start .and. r%seq_start < ri%seq_end) overlap = .true.
        end do
    end do
    call check(error, overlap, 'tasks did not overlap in time')
    end subroutine test_parallel

    subroutine test_skip_dependents(error)
    !!```
    !!  a -> b (fails) -> c -> d
    !!  a -> e -> f
    !!  b -> g
    !!  f + c -> h
    !!```
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, d, e, f, gg, h, istat
    type(task_record) :: r
    a  = g%add_task(check_task())
    b  = g%add_task(check_task(fails=.true.), depends_on=[a])
    c  = g%add_task(check_task(), depends_on=[b])
    d  = g%add_task(check_task(), depends_on=[c])
    e  = g%add_task(check_task(), depends_on=[a])
    f  = g%add_task(check_task(), depends_on=[e])
    gg = g%add_task(check_task(), depends_on=[b])
    h  = g%add_task(check_task(), depends_on=[f, c])
    call reset_counters(g%n_tasks())
    call g%execute(istat, on_error=FTASK_SKIP_DEPENDENTS)
    call check(error, istat, FTASK_ERR_TASK_FAILED); if (allocated(error)) return
    call check(error, g%status(a), FTASK_DONE); if (allocated(error)) return
    call check(error, g%status(b), FTASK_FAILED); if (allocated(error)) return
    r = g%record(b)
    call check(error, r%istat, 42_ip); if (allocated(error)) return
    call check(error, g%status(c), FTASK_SKIPPED); if (allocated(error)) return
    call check(error, g%status(d), FTASK_SKIPPED); if (allocated(error)) return
    call check(error, g%status(e), FTASK_DONE); if (allocated(error)) return
    call check(error, g%status(f), FTASK_DONE); if (allocated(error)) return
    call check(error, g%status(gg), FTASK_SKIPPED); if (allocated(error)) return
    call check(error, g%status(h), FTASK_SKIPPED); if (allocated(error)) return
    call check(error, all(run_count([c, d, gg, h]) == 0_ip), 'skipped tasks must not run')
    end subroutine test_skip_dependents

    subroutine test_stop_all(error)
    !! after the failure, no task starts; the ones already running finish
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: i, id, bad, waiter, after, istat, n_skipped
    type(task_record) :: r, rb
    ! `waiter` finishes only after `bad` has failed, so `after` must be
    ! skipped however the tasks are scheduled. `bad` is the last root,
    ! so the serial build (which runs the last ready task first) runs it first.
    waiter = g%add_task(check_task(wait_for_failure=.true.))
    after = g%add_task(check_task(), depends_on=[waiter])
    do i = 1, 200
        id = g%add_task(check_task(seconds=0.0002_wp))
    end do
    bad = g%add_task(check_task(fails=.true.))
    do i = 1, 200
        id = g%add_task(check_task(seconds=0.0002_wp), depends_on=[bad-i])
    end do
    call reset_counters(g%n_tasks())
    call g%execute(istat, num_threads=4, on_error=FTASK_STOP_ALL)
    call check(error, istat, FTASK_ERR_TASK_FAILED); if (allocated(error)) return
    rb = g%record(bad)
    call check(error, rb%status, FTASK_FAILED); if (allocated(error)) return
    n_skipped = 0_ip
    do i = 1, g%n_tasks()
        r = g%record(i)
        if (r%status == FTASK_SKIPPED) n_skipped = n_skipped + 1_ip
        call check(error, r%status /= FTASK_PENDING .and. r%status /= FTASK_RUNNING, &
                   'every task ends done, failed or skipped'); if (allocated(error)) return
        if (r%seq_start > rb%seq_end) then
            call check(error, r%status, FTASK_SKIPPED, &
                       'task '//integer_to_string(i)//' started after the failure but was not skipped')
            if (allocated(error)) return
        end if
        if (r%status == FTASK_SKIPPED) then
            call check(error, run_count(i), 0_ip); if (allocated(error)) return
        end if
    end do
    call check(error, n_skipped > 0_ip, 'some task should have been skipped'); if (allocated(error)) return
    r = g%record(after)
    call check(error, r%status, FTASK_SKIPPED, 'a task ready only after the failure must be skipped')
    end subroutine test_stop_all

    subroutine test_invalid_graph(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, istat
    a = g%add_task(check_task())
    b = g%add_task(check_task(), depends_on=[a])
    c = g%add_task(check_task(), depends_on=[b])
    call g%add_dependency(b, c)
    call reset_counters(3_ip)
    call g%execute(istat)
    call check(error, istat, FTASK_ERR_CYCLE); if (allocated(error)) return
    call check(error, all(run_count == 0_ip), 'no task runs'); if (allocated(error)) return
    call check(error, g%status(a), FTASK_PENDING)
    end subroutine test_invalid_graph

    subroutine test_invalid_arguments(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, istat
    a = g%add_task(check_task())
    call reset_counters(1_ip)
    call g%execute(istat, num_threads=0)
    call check(error, istat, FTASK_ERR_INVALID_ARGUMENT); if (allocated(error)) return
    call g%execute(istat, on_error=99_ip)
    call check(error, istat, FTASK_ERR_INVALID_ARGUMENT); if (allocated(error)) return
    call check(error, run_count(1), 0_ip)
    end subroutine test_invalid_arguments

    subroutine test_rerun(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: istat
    call random_graph(g, 500_ip, 3_ip, 99_ip)
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    finished = 0_ip
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, all(run_count == 2_ip), 'every task runs once per execute'); if (allocated(error)) return
    call check(error, violations, 0_ip); if (allocated(error)) return
    call g%reset()
    call check(error, g%status(1_ip), FTASK_PENDING)
    end subroutine test_rerun

    subroutine test_empty(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: istat
    call g%execute(istat)
    call check(error, istat, FTASK_OK)
    end subroutine test_empty

    subroutine test_procedure_data(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, istat
    class(ftask_task),allocatable :: t
    a = g%add_task(procedure_task(double_proc, 10_ip))
    b = g%add_task(procedure_task(double_proc, 20_ip), depends_on=[a])
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call g%get_task(b, t)
    call check(error, allocated(t)); if (allocated(error)) return
    select type (t)
    type is (procedure_task)
        select type (d => t%data)
        type is (integer(ip))
            call check(error, d, 2_ip*20_ip + b)
        class default
            call check(error, .false., 'wrong data type')
        end select
    class default
        call check(error, .false., 'wrong task type')
    end select
    end subroutine test_procedure_data

    subroutine test_procedure_no_data(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: i, id, istat
    counter = 0_ip
    do i = 1, 100
        id = g%add_task(procedure_task(count_proc))
    end do
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, counter, 100_ip)
    end subroutine test_procedure_no_data

    subroutine test_nested(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: i, id, istat
    counter = 0_ip
    do i = 1, 8
        id = g%add_task(procedure_task(nested_proc))
    end do
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, counter, 24_ip)
    end subroutine test_nested

    subroutine test_reports(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, istat
    integer :: iunit
    character(len=*),parameter :: svg_file = 'ftask_test_graph.svg'
    character(len=*),parameter :: dot_file = 'ftask_test_graph.dot'
    character(len=*),parameter :: trace_file = 'ftask_test_trace.json'
    character(len=:),allocatable :: text
    a = g%add_task(check_task(), label='say "hi"')
    b = g%add_task(check_task(fails=.true.), depends_on=[a], label='back\slash')
    call reset_counters(2_ip)
    call g%execute(istat)
    call check(error, istat, FTASK_ERR_TASK_FAILED); if (allocated(error)) return

    call g%save_svg(svg_file, istat=istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    text = read_file(svg_file)
    call check(error, index(text, '<svg') > 0, 'svg element'); if (allocated(error)) return
    call check(error, index(text, 'say &quot;hi&quot;') > 0, 'svg label escaping'); if (allocated(error)) return
    call check(error, index(text, '#c0392b') > 0, 'failed task colour'); if (allocated(error)) return
    call check(error, index(text, '#1d7a55') > 0, 'done task colour'); if (allocated(error)) return
    call check(error, index(text, 'fill="white" stroke="none"') > 0, &
               'labels must not inherit the stroke of edges (fixed in fdot 0.2.2)'); if (allocated(error)) return

    call g%save_dot(dot_file, istat=istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    text = read_file(dot_file)
    call check(error, index(text, 'label="say \"hi\""') > 0, 'dot label escaping'); if (allocated(error)) return
    call check(error, index(text, 'n1 -> n2') > 0, 'dot edge from dependency to task'); if (allocated(error)) return

    call g%save_svg(svg_file, direction='TB', istat=istat)
    call check(error, istat, FTASK_ERR_INVALID_ARGUMENT); if (allocated(error)) return

    call g%save_trace(trace_file, istat=istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    text = read_file(trace_file)
    call check(error, index(text, '"name": "say \"hi\""') > 0, 'json quote escaping'); if (allocated(error)) return
    call check(error, index(text, '"name": "back\\slash"') > 0, 'json backslash escaping'); if (allocated(error)) return
    call check(error, index(text, '"status": "failed"') > 0, 'json status'); if (allocated(error)) return
    call check(error, index(text, ': .') == 0, 'json numbers need a leading zero'); if (allocated(error)) return

    open(newunit=iunit, status='scratch')
    call g%print_report(iunit)
    close(iunit)

    contains

        function read_file(filename) result(str)
        !! whole file as one string (lines joined by spaces), then delete it
        character(len=*),intent(in) :: filename
        character(len=:),allocatable :: str
        character(len=1000) :: line
        integer :: u, ios
        str = ''
        open(newunit=u, file=filename, status='old', action='read')
        do
            read(u, '(A)', iostat=ios) line
            if (ios /= 0) exit
            str = str//trim(line)//' '
        end do
        close(u, status='delete')
        end function read_file

    end subroutine test_reports

    end module test_execute_suite
!*******************************************************************************
