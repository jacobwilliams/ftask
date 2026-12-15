!*******************************************************************************
!>
!  Map-reduce: sum 1/k**2 for k = 1 to n in parallel chunks, then add the
!  partial sums. The result approaches pi**2/6.
!
!  The tasks share the `partial` array, but each map task writes only its own
!  element, and the reduce task reads them only after every map task has
!  finished, so no locking is needed.

    module map_reduce_tasks

    use ftask

    implicit none

    private

    integer(ip),parameter,public :: n_chunks = 16
    integer(ip),parameter,public :: chunk_size = 5000000
    real(wp),dimension(n_chunks),public :: partial = 0.0_wp
    real(wp),public :: total = 0.0_wp

    type,extends(ftask_task),public :: map_task
        integer(ip) :: chunk = 0
    contains
        procedure :: execute => map_execute
    end type map_task

    type,extends(ftask_task),public :: reduce_task
    contains
        procedure :: execute => reduce_execute
    end type reduce_task

    contains

        subroutine map_execute(me, ctx, istat)
        class(map_task),intent(inout)  :: me
        type(task_context),intent(in)  :: ctx
        integer(ip),intent(inout)      :: istat
        integer(ip) :: k
        real(wp) :: s
        s = 0.0_wp
        do k = (me%chunk-1)*chunk_size + 1, me%chunk*chunk_size
            s = s + 1.0_wp / real(k, wp)**2
        end do
        partial(me%chunk) = s
        end subroutine map_execute

        subroutine reduce_execute(me, ctx, istat)
        class(reduce_task),intent(inout) :: me
        type(task_context),intent(in)    :: ctx
        integer(ip),intent(inout)        :: istat
        total = sum(partial)
        end subroutine reduce_execute

    end module map_reduce_tasks

    program map_reduce

    use ftask
    use map_reduce_tasks

    implicit none

    type(task_graph) :: g
    integer(ip),dimension(n_chunks) :: maps
    integer(ip) :: i, reduce, istat
    real(wp) :: t1

    do i = 1, n_chunks
        maps(i) = g%add_task(map_task(chunk=i), label='map '//integer_to_string(i))
    end do
    reduce = g%add_task(reduce_task(), depends_on=maps, label='reduce')

    call g%execute(istat, num_threads=1)
    t1 = g%wall_time_of_last_run()
    write(*,'(A,F10.6,A,F8.4,A)') '1 thread:   sum = ', total, ' in ', t1, ' s'

    total = 0.0_wp
    call g%execute(istat)
    write(*,'(A,I3,A,F10.6,A,F8.4,A,F5.2,A)') 'threads:', g%threads_of_last_run(), &
        '  sum = ', total, ' in ', g%wall_time_of_last_run(), ' s (', &
        t1 / g%wall_time_of_last_run(), 'x faster)'
    write(*,'(A,F10.6)') 'pi**2/6        = ', acos(-1.0_wp)**2 / 6.0_wp

    if (istat /= FTASK_OK) error stop 'map_reduce failed'

    end program map_reduce
!*******************************************************************************
