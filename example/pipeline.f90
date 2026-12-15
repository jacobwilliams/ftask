!*******************************************************************************
!>
!  A build pipeline made of a custom task type, where one step fails.
!
!  With the default error policy (`FTASK_SKIP_DEPENDENTS`), the steps that
!  depend on the failed one are skipped, and the rest of the build continues.

    module pipeline_tasks

    use ftask
    use iso_fortran_env, only: int64

    implicit none

    private

    type,extends(ftask_task),public :: build_step
        character(len=:),allocatable :: name
        real(wp) :: seconds = 0.05_wp  !! how long the step takes
        logical :: fails = .false.     !! if the step fails
    contains
        procedure :: execute => build_step_execute
    end type build_step

    contains

        subroutine build_step_execute(me, ctx, istat)
        class(build_step),intent(inout) :: me
        type(task_context),intent(in)   :: ctx
        integer(ip),intent(inout)       :: istat
        integer(int64) :: c0, c, rate
        character(len=16) :: thread
        write(thread,'(I0)') ctx%thread
        call ftask_log('[thread '//trim(thread)//'] '//me%name)
        call system_clock(c0, rate)
        do  ! busy-wait to simulate work
            call system_clock(c)
            if (real(c - c0, wp) / real(rate, wp) >= me%seconds) exit
        end do
        if (me%fails) then
            call ftask_log('[thread '//trim(thread)//'] '//me%name//' FAILED')
            istat = 1
        end if
        end subroutine build_step_execute

    end module pipeline_tasks

    program pipeline

    use ftask
    use pipeline_tasks

    implicit none

    type(task_graph) :: g
    integer(ip) :: fetch, configure, cc_a, cc_b, cc_c, cc_d, lib, app, tests, docs, package, istat

    fetch     = g%add_task(build_step('fetch sources'), label='fetch')
    configure = g%add_task(build_step('configure'),     label='configure', depends_on=[fetch])
    cc_a      = g%add_task(build_step('compile a.f90'), label='a.o', depends_on=[configure])
    cc_b      = g%add_task(build_step('compile b.f90'), label='b.o', depends_on=[configure])
    cc_c      = g%add_task(build_step('compile c.f90', fails=.true.), label='c.o', depends_on=[configure])
    cc_d      = g%add_task(build_step('compile d.f90'), label='d.o', depends_on=[configure])
    lib       = g%add_task(build_step('link libfoo'),   label='libfoo', depends_on=[cc_a, cc_b])
    app       = g%add_task(build_step('link app'),      label='app', depends_on=[lib, cc_c, cc_d])
    tests     = g%add_task(build_step('run tests'),     label='tests', depends_on=[lib])
    docs      = g%add_task(build_step('build docs'),    label='docs', depends_on=[fetch])
    package   = g%add_task(build_step('package'),       label='package', depends_on=[app, docs])

    call g%execute(istat, num_threads=4)

    write(*,'(/,A,I0,A,/)') 'istat = ', istat, ' (1 = a task failed)'
    call g%print_report()
    call g%save_graphviz('pipeline.dot')
    call g%save_trace('pipeline.json')
    write(*,'(/,A)') 'wrote pipeline.dot (render with: dot -Tpng pipeline.dot -o pipeline.png)'
    write(*,'(A)')   'wrote pipeline.json (open in https://ui.perfetto.dev)'

    end program pipeline
!*******************************************************************************
