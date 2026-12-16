!*******************************************************************************
!>
!  Numeric kinds used by ftask.

    module ftask_kinds

    use iso_fortran_env, only: int32, real64

    implicit none

    private

    integer,parameter,public :: ip = int32   !! integer kind for task ids and status codes
    integer,parameter,public :: wp = real64  !! real kind for times

    end module ftask_kinds
!*******************************************************************************
