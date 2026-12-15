!*******************************************************************************
!>
!  Task types for ftask.
!
!  A task is anything that extends [[ftask_task]] and implements `execute`.
!  For simple cases, [[procedure_task]] wraps a plain subroutine and optional
!  user data, so no new type has to be written.

    module ftask_task_module

    use ftask_kinds
    use ftask_constants
    use ftask_context_module, only: task_context
    use iso_fortran_env, only: output_unit

    implicit none

    private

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
