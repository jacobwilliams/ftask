!*******************************************************************************
!>
!  Runs every ftask test suite.

    program test_ftask

    use, intrinsic :: iso_fortran_env, only: error_unit
    use testdrive, only: run_selected, new_testsuite, testsuite_type, unittest_type
    use test_graph_suite, only: collect_graph_suite
    use test_execute_suite, only: collect_execute_suite
    use test_data_suite, only: collect_data_suite
    !$ use omp_lib

    implicit none

    type(testsuite_type),allocatable :: testsuites(:)
    type(unittest_type),allocatable :: tests(:)
    integer :: i, j, stat

    !$ write(error_unit,'(A,I0,A)') 'OpenMP: ', omp_get_max_threads(), ' threads'

    stat = 0
    testsuites = [ &
        new_testsuite('graph',   collect_graph_suite), &
        new_testsuite('execute', collect_execute_suite), &
        new_testsuite('data',    collect_data_suite) ]

    ! The tests are run one at a time, with `run_selected`: the tests share
    ! counters, and `run_testsuite` runs them inside a parallel region (of one
    ! thread, with `parallel=.false.`), which makes each run of a graph a
    ! nested parallel region. On Windows, libgomp can then free a nested
    ! team's barrier while a worker thread is still using it (heap
    ! corruption: crashes and hangs).
    do i = 1, size(testsuites)
        write(error_unit,'(A)') 'Testing: '//testsuites(i)%name
        call testsuites(i)%collect(tests)
        do j = 1, size(tests)
            write(error_unit,'(2X,A,I0,A,I0,A)') 'Starting '//tests(j)%name//' ... (', &
                j, '/', size(tests), ')'
            call run_selected(testsuites(i)%collect, tests(j)%name, error_unit, stat)
        end do
    end do

    if (stat > 0) then
        write(error_unit,'(I0,A)') stat, ' test(s) failed'
        error stop 1
    end if

    end program test_ftask
!*******************************************************************************
