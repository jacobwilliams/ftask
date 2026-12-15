!*******************************************************************************
!>
!  Runs every ftask test suite.

    program test_ftask

    use, intrinsic :: iso_fortran_env, only: error_unit
    use testdrive, only: run_testsuite, new_testsuite, testsuite_type
    use test_graph_suite, only: collect_graph_suite
    use test_execute_suite, only: collect_execute_suite
    use test_data_suite, only: collect_data_suite
    !$ use omp_lib

    implicit none

    type(testsuite_type),allocatable :: testsuites(:)
    integer :: i, stat

    !$ write(error_unit,'(A,I0,A)') 'OpenMP: ', omp_get_max_threads(), ' threads'

    stat = 0
    testsuites = [ &
        new_testsuite('graph',   collect_graph_suite), &
        new_testsuite('execute', collect_execute_suite), &
        new_testsuite('data',    collect_data_suite) ]

    do i = 1, size(testsuites)
        write(error_unit,'(A)') 'Testing: '//testsuites(i)%name
        ! one test at a time: the tests share counters, and each run of a
        ! graph needs its own (non-nested) parallel region
        call run_testsuite(testsuites(i)%collect, error_unit, stat, parallel=.false.)
    end do

    if (stat > 0) then
        write(error_unit,'(I0,A)') stat, ' test(s) failed'
        error stop 1
    end if

    end program test_ftask
!*******************************************************************************
