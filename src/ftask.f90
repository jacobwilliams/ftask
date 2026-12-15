!*******************************************************************************
!>
!  ftask: run tasks asynchronously, in parallel with OpenMP, in the order
!  given by a directed acyclic graph of dependencies.
!
!  This module re-exports the whole public API:
!
!  * [[task_graph]]: add tasks and dependencies, execute, report
!  * [[ftask_task]]: base type for a task; [[procedure_task]] wraps a subroutine
!  * [[task_context]], [[task_record]], the `FTASK_*` constants,
!    [[status_name]] and [[ftask_log]]

    module ftask

    use ftask_kinds
    use ftask_task_module
    use ftask_graph_module

    implicit none

    public

    end module ftask
!*******************************************************************************
