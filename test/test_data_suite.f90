!*******************************************************************************
!>
!  Tests of data sent from tasks to the tasks that depend on them.

    module test_data_suite

    use ftask
    use iso_fortran_env, only: int64
    use testdrive, only: new_unittest, unittest_type, error_type, check

    implicit none

    private

    integer(int64),parameter :: modulus = 1000003_int64

    type,extends(ftask_data) :: int_data
        integer(int64) :: v = 0
    end type int_data

    type,extends(ftask_data) :: array_data
        real(wp),dimension(:),allocatable :: x
    end type array_data

    type,extends(ftask_task) :: sum_task
        !! Output: mod(id + sum of inputs, modulus). Records the value, and
        !! counts anything unexpected in `problems`.
        integer(ip),dimension(:),allocatable :: deps  !! expected input ids, in order
    contains
        procedure :: execute => sum_task_execute
    end type sum_task

    type,extends(ftask_task) :: scripted_task
        !! Does one of several things, for the tests of single cases.
        character(len=:),allocatable :: action
        integer(int64) :: value = 0
    contains
        procedure :: execute => scripted_task_execute
    end type scripted_task

    type,extends(ftask_task) :: probe_task
        !! Depends on a task that sends nothing, then on one that sends 7.
        !! Checks the edge cases of reading inputs.
    contains
        procedure :: execute => probe_task_execute
    end type probe_task

    integer(int64),dimension(:),allocatable :: results
    integer(ip) :: problems = 0
    integer(int64),dimension(10) :: seen = -1     !! values recorded by scripted tasks
    integer(ip),dimension(10) :: seen_ids = -1    !! input ids recorded by scripted tasks
    integer(ip),dimension(10) :: istats = -99     !! istat values recorded by scripted tasks

    public :: collect_data_suite

    contains

    subroutine collect_data_suite(testsuite)
    type(unittest_type),allocatable,intent(out) :: testsuite(:)
    testsuite = [ &
        new_unittest('chain',                         test_chain), &
        new_unittest('inputs in depends_on order',    test_input_order), &
        new_unittest('each consumer gets a copy',     test_copies), &
        new_unittest('missing and repeated inputs',   test_missing_inputs), &
        new_unittest('n_consumers and discarded output', test_consumers), &
        new_unittest('move_output',                   test_move_output), &
        new_unittest('failed task sends nothing',     test_failed_producer), &
        new_unittest('random graph, 10000 tasks',     test_random_graph), &
        new_unittest('run twice',                     test_rerun) ]
    end subroutine collect_data_suite

!*******************************************************************************
!  tasks

    subroutine sum_task_execute(me, ctx, istat)
    class(sum_task),intent(inout)  :: me
    type(task_context),intent(in)  :: ctx
    integer(ip),intent(inout)      :: istat
    class(ftask_data),allocatable :: d
    integer(int64) :: total
    integer(ip) :: k, st
    total = int(ctx%id, int64)
    if (ctx%n_inputs() /= size(me%deps)) call add_problem()
    do k = 1, ctx%n_inputs()
        if (ctx%input_id(k) /= me%deps(k)) call add_problem()
        call ctx%get_input(k, d, st)
        if (st /= FTASK_OK) then
            call add_problem()
            cycle
        end if
        select type (d)
        type is (int_data)
            total = modulo(total + d%v, modulus)
        class default
            call add_problem()
        end select
    end do
    results(ctx%id) = total
    call ctx%set_output(int_data(total))
    end subroutine sum_task_execute

    subroutine scripted_task_execute(me, ctx, istat)
    class(scripted_task),intent(inout) :: me
    type(task_context),intent(in)      :: ctx
    integer(ip),intent(inout)          :: istat
    class(ftask_data),allocatable :: d
    integer(ip) :: k
    select case (me%action)
    case ('send')       ! send `value`
        call ctx%set_output(int_data(me%value))
    case ('send array') ! send [1, 2, 3]
        call ctx%set_output(array_data([1.0_wp, 2.0_wp, 3.0_wp]))
    case ('send, fail') ! send `value`, then fail
        call ctx%set_output(int_data(me%value))
        istat = 1
    case ('move')       ! send `value` with move_output; d must be deallocated after
        allocate(d, source=int_data(me%value))
        call ctx%move_output(d)
        if (allocated(d)) call add_problem()
    case ('nothing')
    case ('read all')   ! record the value and id of each input, in order
        do k = 1, ctx%n_inputs()
            seen_ids(k) = ctx%input_id(k)
            call ctx%get_input(k, d, istats(k))
            if (allocated(d)) then
                select type (d)
                type is (int_data)
                    seen(k) = d%v
                end select
            end if
        end do
    case ('change copy') ! check the array input, then change this task's copy of it
        call ctx%get_input(1_ip, d, istat)
        if (istat /= FTASK_OK) return
        select type (d)
        type is (array_data)
            if (any(d%x /= [1.0_wp, 2.0_wp, 3.0_wp])) call add_problem()
            d%x = -real(ctx%id, wp)
        class default
            call add_problem()
        end select
    case ('consumers')  ! record n_consumers, and send something anyway
        seen(ctx%id) = ctx%n_consumers()
        call ctx%set_output(int_data(1_int64))
    case default
        istat = -1
    end select
    end subroutine scripted_task_execute

    subroutine probe_task_execute(me, ctx, istat)
    class(probe_task),intent(inout) :: me
    type(task_context),intent(in)   :: ctx
    integer(ip),intent(inout)       :: istat
    class(ftask_data),allocatable :: d
    integer(ip) :: st
    if (ctx%n_inputs() /= 2_ip) call add_problem()
    ! input 1: nothing was sent
    if (ctx%has_input(1_ip)) call add_problem()
    call ctx%get_input(1_ip, d, st)
    if (st /= FTASK_ERR_NO_INPUT .or. allocated(d)) call add_problem()
    ! input 2: 7, which can be taken only once
    if (.not. ctx%has_input(2_ip)) call add_problem()
    call ctx%get_input(2_ip, d, st)
    if (st /= FTASK_OK) then
        call add_problem()
    else
        select type (d)
        type is (int_data)
            if (d%v /= 7_int64) call add_problem()
        class default
            call add_problem()
        end select
    end if
    if (ctx%has_input(2_ip)) call add_problem()
    call ctx%get_input(2_ip, d, st)
    if (st /= FTASK_ERR_NO_INPUT) call add_problem()
    ! out of range
    call ctx%get_input(3_ip, d, st)
    if (st /= FTASK_ERR_INVALID_ARGUMENT) call add_problem()
    if (ctx%input_id(3_ip) /= 0_ip .or. ctx%input_id(0_ip) /= 0_ip) call add_problem()
    if (ctx%has_input(0_ip)) call add_problem()
    end subroutine probe_task_execute

    subroutine add_problem()
    !$omp atomic update
    problems = problems + 1_ip
    end subroutine add_problem

    subroutine reset_records()
    problems = 0_ip
    seen = -1
    seen_ids = -1
    istats = -99
    end subroutine reset_records

!*******************************************************************************
!  helpers

    subroutine random_sum_graph(g, n, max_deps, seed)
    !! A random DAG of sum tasks, with ids shuffled relative to the dependency order.
    type(task_graph),intent(inout) :: g
    integer(ip),intent(in) :: n, max_deps, seed
    integer(ip),dimension(:),allocatable :: perm, deps
    integer(ip) :: i, k, r, tmp, id, nd
    integer(int64) :: state
    type(sum_task),dimension(:),allocatable :: tasks
    state = int(seed, int64)
    perm = [(i, i=1_ip, n)]
    do i = n, 2, -1
        r = 1_ip + int(modulo(next_random(state), int(i, int64)), ip)
        tmp = perm(i); perm(i) = perm(r); perm(r) = tmp
    end do
    allocate(tasks(n))
    do r = 1, n
        allocate(deps(0))
        if (r > 1) then
            nd = int(modulo(next_random(state), int(max_deps + 1_ip, int64)), ip)
            do k = 1, nd
                tmp = perm(1_ip + int(modulo(next_random(state), int(r - 1_ip, int64)), ip))
                if (.not. any(deps == tmp)) deps = [deps, tmp]
            end do
        end if
        call move_alloc(deps, tasks(perm(r))%deps)
    end do
    do i = 1, n
        id = g%add_task(tasks(i), depends_on=tasks(i)%deps)
    end do
    end subroutine random_sum_graph

    function next_random(state) result(r)
    integer(int64),intent(inout) :: state
    integer(int64) :: r
    state = state * 6364136223846793005_int64 + 1442695040888963407_int64
    r = ishft(state, -33)
    end function next_random

    function expected_sums(g) result(expected)
    !! The values the sum tasks should compute, one task at a time in dependency order.
    type(task_graph),intent(inout) :: g
    integer(int64),dimension(:),allocatable :: expected
    integer(ip),dimension(:),allocatable :: order, deps
    integer(ip) :: k, i, istat
    call g%toposort(order, istat)
    allocate(expected(g%n_tasks()))
    do k = 1, size(order)
        i = order(k)
        deps = g%dependencies(i)
        expected(i) = modulo(int(i, int64) + sum(expected(deps)), modulus)
    end do
    end function expected_sums

    subroutine check_sums(error, g)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph),intent(inout) :: g
    integer(ip) :: istat
    allocate(results(g%n_tasks()), source=-1_int64)
    call reset_records()
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, problems, 0_ip, 'unexpected inputs'); if (allocated(error)) return
    call check(error, all(results == expected_sums(g)), 'a task computed the wrong value')
    end subroutine check_sums

!*******************************************************************************
!  tests

    subroutine test_chain(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: i, id
    id = g%add_task(sum_task(deps=[integer(ip) ::]))
    do i = 2, 100
        id = g%add_task(sum_task(deps=[i-1_ip]), depends_on=[i-1_ip])
    end do
    if (allocated(results)) deallocate(results)
    call check_sums(error, g); if (allocated(error)) return
    call check(error, results(100), int(100*101/2, int64))
    end subroutine test_chain

    subroutine test_input_order(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, d, istat
    a = g%add_task(scripted_task('send', 10_int64))
    b = g%add_task(scripted_task('send', 20_int64))
    c = g%add_task(scripted_task('send', 30_int64))
    d = g%add_task(scripted_task('read all'), depends_on=[c, a, b])
    call reset_records()
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, all(seen(1:3) == [30_int64, 10_int64, 20_int64]), 'input values'); if (allocated(error)) return
    call check(error, all(seen_ids(1:3) == [c, a, b]), 'input ids'); if (allocated(error)) return
    call check(error, all(istats(1:3) == FTASK_OK), 'get_input istat')
    end subroutine test_input_order

    subroutine test_copies(error)
    !! consumers change their copy at the same time; none may see another's change
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: i, a, id, istat
    integer :: run
    a = g%add_task(scripted_task('send array'))
    do i = 1, 64
        id = g%add_task(scripted_task('change copy'), depends_on=[a])
    end do
    call reset_records()
    do run = 1, 5
        call g%execute(istat, num_threads=4)
        call check(error, istat, FTASK_OK); if (allocated(error)) return
    end do
    call check(error, problems, 0_ip, 'a consumer saw changed data')
    end subroutine test_copies

    subroutine test_missing_inputs(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, istat
    a = g%add_task(scripted_task('nothing'))
    b = g%add_task(scripted_task('send', 7_int64))
    c = g%add_task(probe_task(), depends_on=[a, b])
    call reset_records()
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, problems, 0_ip, 'see probe_task for what failed')
    end subroutine test_missing_inputs

    subroutine test_consumers(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, istat
    a = g%add_task(scripted_task('consumers'))
    b = g%add_task(scripted_task('consumers'), depends_on=[a])
    c = g%add_task(scripted_task('consumers'), depends_on=[a])
    call reset_records()
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, seen(a), 2_int64, 'n_consumers of a'); if (allocated(error)) return
    call check(error, seen(b), 0_int64, 'n_consumers of b'); if (allocated(error)) return
    call check(error, seen(c), 0_int64, 'n_consumers of c')
    end subroutine test_consumers

    subroutine test_move_output(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, istat
    a = g%add_task(scripted_task('move', 99_int64))
    b = g%add_task(scripted_task('read all'), depends_on=[a])
    call reset_records()
    call g%execute(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, problems, 0_ip, 'move_output left d allocated'); if (allocated(error)) return
    call check(error, seen(1), 99_int64)
    end subroutine test_move_output

    subroutine test_failed_producer(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, istat
    a = g%add_task(scripted_task('send, fail', 5_int64))
    b = g%add_task(scripted_task('read all'), depends_on=[a])
    c = g%add_task(scripted_task('send', 6_int64))
    call reset_records()
    call g%execute(istat)
    call check(error, istat, FTASK_ERR_TASK_FAILED); if (allocated(error)) return
    call check(error, g%status(b), FTASK_SKIPPED); if (allocated(error)) return
    call check(error, seen(1), -1_int64, 'a skipped task must not read inputs'); if (allocated(error)) return
    call g%execute(istat, on_error=FTASK_STOP_ALL)
    call check(error, istat, FTASK_ERR_TASK_FAILED)
    end subroutine test_failed_producer

    subroutine test_random_graph(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    call random_sum_graph(g, 10000_ip, 4_ip, 2024_ip)
    if (allocated(results)) deallocate(results)
    call check_sums(error, g)
    end subroutine test_random_graph

    subroutine test_rerun(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    call random_sum_graph(g, 500_ip, 3_ip, 31_ip)
    if (allocated(results)) deallocate(results)
    call check_sums(error, g); if (allocated(error)) return
    deallocate(results)
    call check_sums(error, g)
    end subroutine test_rerun

    end module test_data_suite
!*******************************************************************************
