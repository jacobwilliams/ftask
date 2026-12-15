!*******************************************************************************
!>
!  Passing data between tasks.
!
!  Four "load" tasks each make a noisy signal and send it to a "smooth" task,
!  which sends the smoothed signal to a "summary" task. The summary gets the
!  four smoothed signals as its inputs, in the order of its `depends_on` list.
!
!```
!  load 1 -> smooth 1 \
!  load 2 -> smooth 2  \
!  load 3 -> smooth 3  /  summary
!  load 4 -> smooth 4 /
!```
!
!  Each task gets its own copy of the data it receives, and deallocates it
!  when it finishes. After the run, the graph holds no data.

    module data_flow_tasks

    use ftask

    implicit none

    private

    integer,parameter :: n_samples = 100000

    type,extends(ftask_data),public :: signal
        !! the data sent between the tasks
        character(len=:),allocatable :: name
        real(wp),dimension(:),allocatable :: x
    end type signal

    type,extends(ftask_task),public :: load_task
        integer :: frequency = 1
    contains
        procedure :: execute => load_execute
    end type load_task

    type,extends(ftask_task),public :: smooth_task
        integer :: width = 101   !! samples in the moving average
    contains
        procedure :: execute => smooth_execute
    end type smooth_task

    type,extends(ftask_task),public :: summary_task
    contains
        procedure :: execute => summary_execute
    end type summary_task

    contains

        subroutine load_execute(me, ctx, istat)
        !! make a sine wave with noise, and send it on
        class(load_task),intent(inout) :: me
        type(task_context),intent(in)  :: ctx
        integer(ip),intent(inout)      :: istat
        type(signal) :: s
        real(wp),dimension(:),allocatable :: noise
        integer :: i
        allocate(noise(n_samples))
        call random_number(noise)   ! thread-safe in gfortran
        s%name = 'sine '//integer_to_string(int(me%frequency, ip))
        s%x = [(sin(2.0_wp * acos(-1.0_wp) * me%frequency * i / n_samples), i = 1, n_samples)] &
              + 0.5_wp * (noise - 0.5_wp)
        call ctx%set_output(s)
        end subroutine load_execute

        subroutine smooth_execute(me, ctx, istat)
        !! moving average of input 1, sent on
        class(smooth_task),intent(inout) :: me
        type(task_context),intent(in)    :: ctx
        integer(ip),intent(inout)        :: istat
        class(ftask_data),allocatable :: d
        real(wp),dimension(:),allocatable :: c
        integer :: i, h, n
        call ctx%get_input(1_ip, d, istat)   ! a missing input makes this task fail
        if (istat /= FTASK_OK) return
        select type (d)
        type is (signal)
            ! d is this task's own copy, so it can be changed in place
            n = size(d%x)
            h = me%width / 2
            c = [0.0_wp, d%x]
            do i = 2, n + 1
                c(i) = c(i) + c(i-1)        ! cumulative sum
            end do
            do i = 1, n
                d%x(i) = (c(min(n, i+h) + 1) - c(max(1, i-h))) / (min(n, i+h) - max(1, i-h) + 1)
            end do
            d%name = d%name//', smoothed'
        class default
            istat = 2
            return
        end select
        call ctx%move_output(d)   ! send it on without another copy
        end subroutine smooth_execute

        subroutine summary_execute(me, ctx, istat)
        !! print a line for each input
        class(summary_task),intent(inout) :: me
        type(task_context),intent(in)     :: ctx
        integer(ip),intent(inout)         :: istat
        class(ftask_data),allocatable :: d
        integer(ip) :: k
        character(len=100) :: line
        do k = 1, ctx%n_inputs()
            call ctx%get_input(k, d, istat)
            if (istat /= FTASK_OK) return
            select type (d)
            type is (signal)
                write(line,'(A,F7.4,A,F7.4)') 'input '//integer_to_string(k)// &
                    ' (from task '//integer_to_string(ctx%input_id(k))//'): '//d%name// &
                    '   min ', minval(d%x), '   max ', maxval(d%x)
                call ftask_log(trim(line))
            end select
        end do
        end subroutine summary_execute

    end module data_flow_tasks

    program data_flow

    use ftask
    use data_flow_tasks

    implicit none

    type(task_graph) :: g
    integer(ip),dimension(4) :: smoothed
    integer(ip) :: i, load, summary, istat

    do i = 1, 4
        load = g%add_task(load_task(frequency=int(i)), label='load '//integer_to_string(i))
        smoothed(i) = g%add_task(smooth_task(), depends_on=[load], label='smooth '//integer_to_string(i))
    end do
    summary = g%add_task(summary_task(), depends_on=smoothed, label='summary')

    call g%execute(istat)
    write(*,'(/,A,I0,/)') 'istat = ', istat
    call g%print_report()
    call g%save_svg('data_flow.svg')

    end program data_flow
!*******************************************************************************
