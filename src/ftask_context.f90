!*******************************************************************************
!>
!  The context passed to a running task, and the data that tasks can send
!  to the tasks that depend on them.
!
!  A task sends data with [[task_context:set_output]] or
!  [[task_context:move_output]]. When the task succeeds, each task that
!  depends on it directly gets its own copy (the last one gets the original,
!  without copying). A task reads its inputs with [[task_context:get_input]].
!  Data is deallocated by the task that holds it when that task finishes, so
!  after a run the graph holds no data.
!
!  Data is anything that extends [[ftask_data]].

    module ftask_context_module

    use ftask_kinds
    use ftask_constants

    implicit none

    private

    type,abstract,public :: ftask_data
        !! Base type for data sent from a task to the tasks that depend on it.
        !! Extend it with whatever those tasks need; there is nothing to implement.
        !!
        !! Data is copied with `allocate(..., source=...)`: allocatable
        !! components are copied, but a pointer component is copied as an
        !! address. To share large data without copying it, put it behind a
        !! pointer and manage its lifetime yourself (and don't give the type a
        !! final procedure that frees it, since every copy would run it).
    end type ftask_data

    type,public :: data_slot
        !! Holds one piece of data (used internally).
        class(ftask_data),allocatable :: d
    end type data_slot

    type,public :: data_store
        !! The data of a run (used internally). Allocated by the graph for the
        !! duration of a run, through a pointer, so a context can reach it.
        type(data_slot),dimension(:),allocatable :: output !! per task: data set while it runs
        type(data_slot),dimension(:),allocatable :: inbox  !! per dependency edge: in the order of the
                                                           !! graph's predecessor array, so the inputs
                                                           !! of a task are contiguous
        integer(ip),dimension(:),allocatable :: pred       !! the graph's predecessor array (task ids)
    end type data_store

    type,public :: task_context
        !! Information passed to a task when it runs, and access to the data
        !! sent to it by the tasks it depends on.
        integer(ip) :: id = 0          !! id of the task in its graph
        integer     :: thread = 0      !! OpenMP thread number running the task (0 without OpenMP)
        integer     :: num_threads = 1 !! number of threads running the graph
        type(data_store),pointer,private :: store => null() !! data of the run
        integer(ip),private :: first = 1_ip    !! position of the first input in `store%inbox`
        integer(ip),private :: n_in = 0_ip     !! number of dependencies
        integer(ip),private :: n_out = 0_ip    !! number of tasks that depend on this one
    contains
        procedure,public :: n_inputs
        procedure,public :: input_id
        procedure,public :: has_input
        procedure,public :: get_input
        procedure,public :: n_consumers
        procedure,public :: set_output
        procedure,public :: move_output
    end type task_context

    public :: new_context

    contains
!*******************************************************************************

!*******************************************************************************
!>
!  The context of task `id` (used internally, by the scheduler).

    function new_context(id, thread, num_threads, store, first, n_in, n_out) result(ctx)

    integer(ip),intent(in) :: id
    integer,intent(in) :: thread
    integer,intent(in) :: num_threads
    type(data_store),pointer,intent(in) :: store
    integer(ip),intent(in) :: first  !! position of the task's first input in `store%inbox`
    integer(ip),intent(in) :: n_in   !! number of dependencies
    integer(ip),intent(in) :: n_out  !! number of successors
    type(task_context) :: ctx

    ctx%id = id
    ctx%thread = thread
    ctx%num_threads = num_threads
    ctx%store => store
    ctx%first = first
    ctx%n_in = n_in
    ctx%n_out = n_out

    end function new_context
!*******************************************************************************

!*******************************************************************************
!>
!  Number of inputs: the number of tasks this task depends on. Input `k`
!  comes from the `k`-th task in its `depends_on` list.

    pure function n_inputs(me) result(n)

    class(task_context),intent(in) :: me
    integer(ip) :: n

    n = me%n_in

    end function n_inputs
!*******************************************************************************

!*******************************************************************************
!>
!  The id of the task that input `k` comes from (0 if `k` is out of range).

    pure function input_id(me, k) result(id)

    class(task_context),intent(in) :: me
    integer(ip),intent(in) :: k
    integer(ip) :: id

    id = 0_ip
    if (associated(me%store) .and. k >= 1_ip .and. k <= me%n_in) id = me%store%pred(me%first + k - 1_ip)

    end function input_id
!*******************************************************************************

!*******************************************************************************
!>
!  Whether input `k` holds data: false if that dependency sent nothing, if
!  the data was already taken, or if `k` is out of range.

    pure function has_input(me, k) result(has)

    class(task_context),intent(in) :: me
    integer(ip),intent(in) :: k
    logical :: has

    has = .false.
    if (associated(me%store) .and. k >= 1_ip .and. k <= me%n_in) &
        has = allocated(me%store%inbox(me%first + k - 1_ip)%d)

    end function has_input
!*******************************************************************************

!*******************************************************************************
!>
!  Get input `k`: the data sent by the `k`-th task in this task's
!  `depends_on` list. This task's copy is moved into `d`, so `d` is yours
!  to change or keep, and a second call for the same `k` finds nothing.
!  Inputs that are not taken are deallocated when the task finishes.

    subroutine get_input(me, k, d, istat)

    class(task_context),intent(in) :: me
    integer(ip),intent(in) :: k
    class(ftask_data),allocatable,intent(out) :: d
    integer(ip),intent(out),optional :: istat !! `FTASK_OK`, `FTASK_ERR_NO_INPUT` (nothing was sent,
                                              !! or it was already taken; `d` is not allocated) or
                                              !! `FTASK_ERR_INVALID_ARGUMENT` (`k` is out of range)

    integer(ip) :: istat_

    if (k < 1_ip .or. k > me%n_in) then
        istat_ = FTASK_ERR_INVALID_ARGUMENT
    else if (.not. me%has_input(k)) then
        istat_ = FTASK_ERR_NO_INPUT
    else
        call move_alloc(me%store%inbox(me%first + k - 1_ip)%d, d)
        istat_ = FTASK_OK
    end if
    if (present(istat)) istat = istat_

    end subroutine get_input
!*******************************************************************************

!*******************************************************************************
!>
!  Number of tasks that will receive this task's output: the tasks that
!  depend on it directly. If it is 0, any output is discarded.

    pure function n_consumers(me) result(n)

    class(task_context),intent(in) :: me
    integer(ip) :: n

    n = me%n_out

    end function n_consumers
!*******************************************************************************

!*******************************************************************************
!>
!  Set this task's output to a copy of `d`. If the task succeeds, each task
!  that depends on it gets the data as an input. Calling it again replaces
!  the earlier output.

    subroutine set_output(me, d)

    class(task_context),intent(in) :: me
    class(ftask_data),intent(in) :: d

    if (.not. associated(me%store) .or. me%n_out == 0_ip) return  ! nowhere to send it
    associate (slot => me%store%output(me%id))
        if (allocated(slot%d)) deallocate(slot%d)
        allocate(slot%d, source=d)
    end associate

    end subroutine set_output
!*******************************************************************************

!*******************************************************************************
!>
!  Like [[task_context:set_output]], but `d` is moved instead of copied:
!  on return, `d` is not allocated.

    subroutine move_output(me, d)

    class(task_context),intent(in) :: me
    class(ftask_data),allocatable,intent(inout) :: d

    if (.not. allocated(d)) return
    if (.not. associated(me%store) .or. me%n_out == 0_ip) then
        deallocate(d)  ! nowhere to send it
        return
    end if
    associate (slot => me%store%output(me%id))
        if (allocated(slot%d)) deallocate(slot%d)
        call move_alloc(d, slot%d)
    end associate

    end subroutine move_output
!*******************************************************************************

    end module ftask_context_module
!*******************************************************************************
