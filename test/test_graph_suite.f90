!*******************************************************************************
!>
!  Tests of building and validating a task graph (no execution).

    module test_graph_suite

    use ftask
    use test_tasks
    use testdrive, only: new_unittest, unittest_type, error_type, check

    implicit none

    private

    public :: collect_graph_suite

    contains

    subroutine collect_graph_suite(testsuite)
    type(unittest_type),allocatable,intent(out) :: testsuite(:)
    testsuite = [ &
        new_unittest('ids and labels',          test_ids_and_labels), &
        new_unittest('duplicate dependencies',  test_duplicates), &
        new_unittest('toposort order',          test_toposort), &
        new_unittest('cycle',                   test_cycle), &
        new_unittest('self dependency',         test_self_dependency), &
        new_unittest('bad dependency',          test_bad_dependency), &
        new_unittest('add_dependency errors',   test_add_dependency_errors), &
        new_unittest('empty graph',             test_empty), &
        new_unittest('grow past capacity',      test_grow), &
        new_unittest('destroy',                 test_destroy) ]
    end subroutine collect_graph_suite

    subroutine test_ids_and_labels(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b
    a = g%add_task(check_task(), label='first')
    b = g%add_task(check_task(), depends_on=[a])
    call check(error, a, 1_ip); if (allocated(error)) return
    call check(error, b, 2_ip); if (allocated(error)) return
    call check(error, g%n_tasks(), 2_ip); if (allocated(error)) return
    call check(error, g%label(a), 'first'); if (allocated(error)) return
    call check(error, g%label(b), '2', 'default label is the id'); if (allocated(error)) return
    call g%set_label(b, 'second')
    call check(error, g%label(b), 'second'); if (allocated(error)) return
    call check(error, g%label(99_ip), ''); if (allocated(error)) return
    call check(error, size(g%dependencies(b)), 1); if (allocated(error)) return
    call check(error, all(g%dependencies(b) == [a])); if (allocated(error)) return
    call check(error, g%status(a), FTASK_PENDING)
    end subroutine test_ids_and_labels

    subroutine test_duplicates(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b
    a = g%add_task(check_task())
    b = g%add_task(check_task(), depends_on=[a, a])
    call g%add_dependency(b, a)
    call check(error, size(g%dependencies(b)), 1)
    end subroutine test_duplicates

    subroutine test_toposort(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip),dimension(:),allocatable :: order, pos, deps
    integer(ip) :: i, k, istat, ids(6)
    ! ids are added in an order that is not a valid execution order
    do i = 1, 6
        ids(i) = g%add_task(check_task())
    end do
    call g%add_dependency(1_ip, 4_ip)
    call g%add_dependency(1_ip, 5_ip)
    call g%add_dependency(2_ip, 1_ip)
    call g%add_dependency(4_ip, 6_ip)
    call g%add_dependency(3_ip, 2_ip)
    call g%toposort(order, istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, size(order), 6); if (allocated(error)) return
    allocate(pos(6))
    pos(order) = [(k, k=1_ip,6_ip)]
    do i = 1, 6
        deps = g%dependencies(i)
        do k = 1, size(deps)
            call check(error, pos(deps(k)) < pos(i), 'dependency after dependent in toposort')
            if (allocated(error)) return
        end do
    end do
    end subroutine test_toposort

    subroutine test_cycle(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, b, c, istat
    a = g%add_task(check_task())
    b = g%add_task(check_task(), depends_on=[a])
    c = g%add_task(check_task(), depends_on=[b])
    call g%validate(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call g%add_dependency(a, c)
    call g%validate(istat)
    call check(error, istat, FTASK_ERR_CYCLE)
    end subroutine test_cycle

    subroutine test_self_dependency(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, istat
    a = g%add_task(check_task())
    call g%add_dependency(a, a)
    call g%validate(istat)
    call check(error, istat, FTASK_ERR_CYCLE)
    end subroutine test_self_dependency

    subroutine test_bad_dependency(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, istat
    a = g%add_task(check_task(), depends_on=[2_ip])   ! a forward reference...
    call g%validate(istat)
    call check(error, istat, FTASK_ERR_BAD_DEPENDENCY); if (allocated(error)) return
    a = g%add_task(check_task())                       ! ...that becomes valid
    call g%validate(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    a = g%add_task(check_task(), depends_on=[0_ip])
    call g%validate(istat)
    call check(error, istat, FTASK_ERR_BAD_DEPENDENCY)
    end subroutine test_bad_dependency

    subroutine test_add_dependency_errors(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a, istat
    a = g%add_task(check_task())
    call g%add_dependency(5_ip, a, istat)
    call check(error, istat, FTASK_ERR_INVALID_ARGUMENT); if (allocated(error)) return
    call g%add_dependency(0_ip, a, istat)
    call check(error, istat, FTASK_ERR_INVALID_ARGUMENT)
    end subroutine test_add_dependency_errors

    subroutine test_empty(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip),dimension(:),allocatable :: order
    integer(ip) :: istat
    call g%validate(istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call g%toposort(order, istat)
    call check(error, istat, FTASK_OK); if (allocated(error)) return
    call check(error, size(order), 0)
    end subroutine test_empty

    subroutine test_grow(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: i, id, istat
    id = g%add_task(check_task(), label='task 1')
    do i = 2, 1000
        id = g%add_task(check_task(), depends_on=[i-1_ip], label='task '//integer_to_string(i))
    end do
    call check(error, g%n_tasks(), 1000_ip); if (allocated(error)) return
    call check(error, g%label(1_ip), 'task 1'); if (allocated(error)) return
    call check(error, g%label(1000_ip), 'task 1000'); if (allocated(error)) return
    call check(error, all(g%dependencies(1000_ip) == [999_ip])); if (allocated(error)) return
    call g%validate(istat)
    call check(error, istat, FTASK_OK)
    end subroutine test_grow

    subroutine test_destroy(error)
    type(error_type),allocatable,intent(out) :: error
    type(task_graph) :: g
    integer(ip) :: a
    a = g%add_task(check_task())
    call g%destroy()
    call check(error, g%n_tasks(), 0_ip); if (allocated(error)) return
    a = g%add_task(check_task())
    call check(error, a, 1_ip)
    end subroutine test_destroy

    end module test_graph_suite
!*******************************************************************************
