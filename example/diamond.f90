!*******************************************************************************
!>
!  A diamond graph made of procedure tasks:
!
!```
!        load
!       /    \
!   left      right
!       \    /
!       combine
!```

    program diamond

    use ftask
    use iso_fortran_env, only: int64

    implicit none

    type(task_graph) :: g
    integer(ip) :: load, left, right, combine, istat

    load    = g%add_task(procedure_task(work, 'load'),    label='load')
    left    = g%add_task(procedure_task(work, 'left'),    depends_on=[load], label='left')
    right   = g%add_task(procedure_task(work, 'right'),   depends_on=[load], label='right')
    combine = g%add_task(procedure_task(work, 'combine'), depends_on=[left, right], label='combine')

    call g%execute(istat, num_threads=2)
    write(*,'(/,A,I0,/)') 'istat = ', istat

    call g%print_report()
    call g%save_graphviz('diamond.dot')
    call g%save_trace('diamond.json')

    contains

        subroutine work(ctx, data, istat)
        type(task_context),intent(in)   :: ctx
        class(*),intent(inout),optional :: data
        integer(ip),intent(inout)       :: istat
        character(len=16) :: thread
        write(thread,'(I0)') ctx%thread
        select type (data)
        type is (character(len=*))
            call ftask_log('running '//data//' on thread '//trim(thread))
        end select
        call spin(0.1_wp)
        end subroutine work

        subroutine spin(seconds)
        !! busy-wait (Fortran has no portable sleep)
        real(wp),intent(in) :: seconds
        integer(int64) :: c0, c, rate
        call system_clock(c0, rate)
        do
            call system_clock(c)
            if (real(c - c0, wp) / real(rate, wp) >= seconds) exit
        end do
        end subroutine spin

    end program diamond
!*******************************************************************************
