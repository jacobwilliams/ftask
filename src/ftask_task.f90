!*******************************************************************************
!>
!  Task types, status codes and error codes for ftask.
!
!  A task is anything that extends [[ftask_task]] and implements `execute`.
!  For simple cases, [[procedure_task]] wraps a plain subroutine and optional
!  user data, so no new type has to be written.

    module ftask_task_module

    use ftask_kinds
    use iso_fortran_env, only: output_unit

    implicit none

    private

    ! node status
    integer(ip),parameter,public :: FTASK_PENDING = 0_ip  !! not started yet
    integer(ip),parameter,public :: FTASK_RUNNING = 1_ip  !! `execute` is running
    integer(ip),parameter,public :: FTASK_DONE    = 2_ip  !! finished with `istat = 0`
    integer(ip),parameter,public :: FTASK_FAILED  = 3_ip  !! finished with `istat /= 0`
    integer(ip),parameter,public :: FTASK_SKIPPED = 4_ip  !! not run, because of an earlier failure

    ! what to do when a task fails
    integer(ip),parameter,public :: FTASK_SKIP_DEPENDENTS = 1_ip  !! skip every task downstream of
                                                                  !! the failed one; independent
                                                                  !! branches keep running (default)
    integer(ip),parameter,public :: FTASK_STOP_ALL        = 2_ip  !! skip every task that has not
                                                                  !! started yet

    ! return codes
    integer(ip),parameter,public :: FTASK_OK                   =  0_ip  !! success
    integer(ip),parameter,public :: FTASK_ERR_TASK_FAILED      =  1_ip  !! at least one task failed
    integer(ip),parameter,public :: FTASK_ERR_CYCLE            = -1_ip  !! the graph has a cycle
    integer(ip),parameter,public :: FTASK_ERR_BAD_DEPENDENCY   = -2_ip  !! a dependency id is not a task
    integer(ip),parameter,public :: FTASK_ERR_INVALID_ARGUMENT = -3_ip  !! an argument is out of range
    integer(ip),parameter,public :: FTASK_ERR_BUSY             = -4_ip  !! the graph is already running
    integer(ip),parameter,public :: FTASK_ERR_IO               = -5_ip  !! a file could not be written
    integer(ip),parameter,public :: FTASK_ERR_LAYOUT           = -6_ip  !! the graph could not be laid out

    type,public :: task_context
        !! Information passed to a task when it runs.
        integer(ip) :: id = 0          !! id of the task in its graph
        integer     :: thread = 0      !! OpenMP thread number running the task (0 without OpenMP)
        integer     :: num_threads = 1 !! number of threads running the graph
    end type task_context

    type,abstract,public :: ftask_task
        !! Base type for a task. Extend it and implement `execute`.
        !!
        !! `execute` may run at the same time as other tasks, on other threads.
        !! It must not change data that another task can use at the same time.
    contains
        procedure(execute_interface),deferred :: execute
    end type ftask_task

    abstract interface
        subroutine execute_interface(me, ctx, istat)
            !! Run the task. `istat` is 0 on entry; set it to a nonzero
            !! value to report a failure.
            import :: ftask_task, task_context, ip
            implicit none
            class(ftask_task),intent(inout) :: me
            type(task_context),intent(in)   :: ctx
            integer(ip),intent(inout)       :: istat
        end subroutine execute_interface

        subroutine task_procedure(ctx, data, istat)
            !! Interface for the subroutine wrapped by a [[procedure_task]].
            !! `data` is present only if the task was given data.
            import :: task_context, ip
            implicit none
            type(task_context),intent(in)   :: ctx
            class(*),intent(inout),optional :: data
            integer(ip),intent(inout)       :: istat
        end subroutine task_procedure
    end interface
    public :: execute_interface, task_procedure

    type,extends(ftask_task),public :: procedure_task
        !! A task that calls a subroutine, with optional user data.
        procedure(task_procedure),pointer,nopass :: f => null()  !! the subroutine to call
        class(*),allocatable :: data  !! optional user data passed to `f`
    contains
        procedure :: execute => procedure_task_execute
    end type procedure_task

    interface procedure_task
        module procedure :: new_procedure_task
    end interface procedure_task

    public :: status_name
    public :: ftask_log

    contains
!*******************************************************************************

!*******************************************************************************
!>
!  Create a [[procedure_task]] from a subroutine and optional data.
!  The data is copied into the task.

    function new_procedure_task(f, data) result(t)

    procedure(task_procedure) :: f
    class(*),intent(in),optional :: data
    type(procedure_task) :: t

    t%f => f
    if (present(data)) allocate(t%data, source=data)

    end function new_procedure_task
!*******************************************************************************

!*******************************************************************************
!>
!  Run a [[procedure_task]]: call its subroutine.

    subroutine procedure_task_execute(me, ctx, istat)

    class(procedure_task),intent(inout) :: me
    type(task_context),intent(in)       :: ctx
    integer(ip),intent(inout)           :: istat

    if (.not. associated(me%f)) then
        istat = FTASK_ERR_INVALID_ARGUMENT
    else if (allocated(me%data)) then
        call me%f(ctx, me%data, istat)
    else
        call me%f(ctx, istat=istat)
    end if

    end subroutine procedure_task_execute
!*******************************************************************************

!*******************************************************************************
!>
!  The name of a status code, such as `'done'`.

    pure function status_name(status) result(name)

    integer(ip),intent(in) :: status
    character(len=:),allocatable :: name

    select case (status)
    case (FTASK_PENDING); name = 'pending'
    case (FTASK_RUNNING); name = 'running'
    case (FTASK_DONE);    name = 'done'
    case (FTASK_FAILED);  name = 'failed'
    case (FTASK_SKIPPED); name = 'skipped'
    case default;         name = 'unknown'
    end select

    end function status_name
!*******************************************************************************

!*******************************************************************************
!>
!  Write a line to standard output (or `unit`) from any thread,
!  without interleaving with lines written by other threads.

    subroutine ftask_log(msg, unit)

    character(len=*),intent(in) :: msg
    integer,intent(in),optional :: unit

    integer :: iunit

    iunit = output_unit
    if (present(unit)) iunit = unit

    !$omp critical (ftask_io)
    write(iunit,'(A)') msg
    flush(iunit)
    !$omp end critical (ftask_io)

    end subroutine ftask_log
!*******************************************************************************

    end module ftask_task_module
!*******************************************************************************
