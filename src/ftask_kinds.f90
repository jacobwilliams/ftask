!*******************************************************************************
!>
!  Numeric kinds used by ftask.

    module ftask_kinds

    use dag_module,      only: daglib_ip
    use iso_fortran_env, only: real64

    implicit none

    private

    integer,parameter,public :: ip = daglib_ip  !! integer kind for task ids and status codes
                                                !! (the same kind as daglib's vertex numbers)
    integer,parameter,public :: wp = real64     !! real kind for times

    end module ftask_kinds
!*******************************************************************************
