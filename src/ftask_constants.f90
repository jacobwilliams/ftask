!*******************************************************************************
!>
!  Status codes, error policies and return codes of ftask.

    module ftask_constants

    use ftask_kinds

    implicit none

    private

    ! task status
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
    integer(ip),parameter,public :: FTASK_ERR_NO_INPUT         = -7_ip  !! the dependency sent no data
                                                                        !! (or it was already taken)

    end module ftask_constants
!*******************************************************************************
