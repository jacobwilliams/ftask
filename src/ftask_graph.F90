!*******************************************************************************
!>
!  The task graph and its scheduler.
!
!  Tasks are added to a [[task_graph]] together with the ids of the tasks they
!  depend on. [[task_graph:execute]] runs every task after all of its
!  dependencies have finished. With OpenMP, a task starts as soon as its last
!  dependency finishes and a thread is free. Without OpenMP, tasks run one at
!  a time in dependency order.
!
!### Scheduler
!
!  Before a run, the graph is copied into plain arrays: the predecessors and
!  successors of each task (compressed sparse row layout) and a counter of
!  unfinished dependencies per task. When a task finishes, it decrements the
!  counter of each successor with an atomic capture. Whichever task brings a
!  counter to zero schedules that successor. If several successors become
!  ready, all but one are scheduled as new OpenMP tasks and the last one runs
!  next on the same thread, which keeps the stack shallow on long chains.

    module ftask_graph_module

    use ftask_kinds
    use ftask_constants
    use ftask_context_module, only: task_context, data_store, new_context
    use ftask_task_module
    use iso_fortran_env, only: int64, output_unit
    !$ use omp_lib

    implicit none

    private

    integer(ip),parameter :: initial_capacity = 16_ip !! initial size of the task array

    type,public :: task_record
        !! What happened to a task during the last run.
        integer(ip) :: status = FTASK_PENDING !! one of the `FTASK_*` status codes
        integer(ip) :: istat = 0_ip           !! `istat` returned by the task
        integer     :: thread = -1            !! OpenMP thread that ran the task (-1 if it never started)
        real(wp)    :: t_start = 0.0_wp       !! start time, in seconds since the start of the run
        real(wp)    :: t_end = 0.0_wp         !! end time, in seconds since the start of the run
        integer(ip) :: seq_start = 0_ip       !! position of the task's start among all start and end
                                              !! events of the run (1, 2, 3, ...)
        integer(ip) :: seq_end = 0_ip         !! position of the task's end among all start and end events
    end type task_record

    type :: task_node
        !! A task and its dependencies.
        class(ftask_task),allocatable :: task
        character(len=:),allocatable :: label
        integer(ip),dimension(:),allocatable :: deps !! ids of the tasks this one depends on
    end type task_node

    type,public :: task_graph
        !! A directed acyclic graph of tasks.
        private
        integer(ip) :: n = 0_ip  !! number of tasks
        type(task_node),dimension(:),allocatable :: nodes      !! the tasks (capacity >= n)
        type(task_record),dimension(:),allocatable :: records  !! results of the last run

        ! arrays built by `prepare`:
        logical :: prepared = .false. !! if the arrays below match the current graph
        integer(ip),dimension(:),allocatable :: pred_ptr  !! predecessors of task i are
                                                          !! pred(pred_ptr(i):pred_ptr(i+1)-1)
        integer(ip),dimension(:),allocatable :: pred
        integer(ip),dimension(:),allocatable :: succ_ptr  !! successors (tasks that depend on task i) are
                                                          !! succ(succ_ptr(i):succ_ptr(i+1)-1)
        integer(ip),dimension(:),allocatable :: succ
        integer(ip),dimension(:),allocatable :: succ_slot !! for successor edge k, the position of the
                                                          !! edge in the successor's part of `pred`
                                                          !! (where its inbox slot is)

        ! state of a run:
        logical :: running = .false.
        integer(ip) :: on_error = FTASK_SKIP_DEPENDENTS
        integer(ip),dimension(:),allocatable :: remaining  !! unfinished dependencies of each task
        integer :: abort = 0          !! set to 1 by a failed task when `on_error = FTASK_STOP_ALL`
        integer(ip) :: seq = 0_ip     !! counter of start and end events
        integer :: num_threads = 1    !! number of threads in the run
        type(data_store),pointer :: store => null() !! data sent between tasks (only during a run)
        integer(int64) :: clock_start = 0_int64
        integer(int64) :: clock_rate = 1_int64
        real(wp) :: wall_time = 0.0_wp !! duration of the last run, in seconds
        integer(ip),dimension(:),allocatable :: stack !! ready tasks (only used without OpenMP)
        integer(ip) :: top = 0_ip

    contains

        procedure,public :: add_task
        procedure,public :: add_dependency
        procedure,public :: n_tasks
        procedure,public :: dependencies
        procedure,public :: label
        procedure,public :: set_label
        procedure,public :: get_task
        procedure,public :: validate
        procedure,public :: toposort
        procedure,public :: execute
        procedure,public :: reset
        procedure,public :: destroy
        procedure,public :: status
        procedure,public :: record
        procedure,public :: wall_time_of_last_run
        procedure,public :: threads_of_last_run

        ! implemented in the ftask_report submodule:
        procedure,public :: print_report
        procedure,public :: save_svg
        procedure,public :: save_dot
        procedure,public :: save_trace

        procedure :: prepare

    end type task_graph

    interface
        module subroutine print_report(me, unit)
            !! Write a table of the last run: one row per task, then a summary.
            class(task_graph),intent(in) :: me
            integer,intent(in),optional :: unit  !! output unit (default: standard output)
        end subroutine print_report

        module subroutine save_svg(me, filename, direction, istat)
            !! Draw the graph as an SVG image, with tasks colored by their
            !! status in the last run. The layout is computed by fdot (the
            !! layout algorithm of Graphviz dot, in Fortran), so Graphviz
            !! does not need to be installed.
            class(task_graph),intent(in) :: me
            character(len=*),intent(in) :: filename
            character(len=*),intent(in),optional :: direction !! 'LR' (default): tasks with no dependencies
                                                              !! on the left; or 'RL'
            integer(ip),intent(out),optional :: istat         !! `FTASK_OK`, `FTASK_ERR_INVALID_ARGUMENT`,
                                                              !! `FTASK_ERR_LAYOUT` or `FTASK_ERR_IO`
        end subroutine save_svg

        module subroutine save_dot(me, filename, direction, istat)
            !! Write the graph in the DOT language of Graphviz, with tasks
            !! colored by their status in the last run.
            class(task_graph),intent(in) :: me
            character(len=*),intent(in) :: filename
            character(len=*),intent(in),optional :: direction !! 'LR' (default) or 'RL'
            integer(ip),intent(out),optional :: istat         !! `FTASK_OK`, `FTASK_ERR_INVALID_ARGUMENT`
                                                              !! or `FTASK_ERR_IO`
        end subroutine save_dot

        module subroutine save_trace(me, filename, istat)
            !! Write the last run in Chrome trace event format (JSON),
            !! which can be viewed in Perfetto (https://ui.perfetto.dev)
            !! or chrome://tracing. Each thread is shown as a row.
            class(task_graph),intent(in) :: me
            character(len=*),intent(in) :: filename
            integer(ip),intent(out),optional :: istat  !! 0 if the file was written
        end subroutine save_trace
    end interface

    public :: integer_to_string

    contains
!*******************************************************************************

!*******************************************************************************
!>
!  Add a task to the graph and return its id. Ids are 1, 2, 3, ... in the
!  order tasks are added. The task is copied into the graph.
!
!  `depends_on` may name tasks that have not been added yet: dependencies
!  are checked when the graph is validated or executed.
!
!  Returns 0 (and adds nothing) if the graph is running.

    function add_task(me, task, depends_on, label) result(id)

    class(task_graph),intent(inout) :: me
    class(ftask_task),intent(in) :: task
    integer(ip),dimension(:),intent(in),optional :: depends_on !! ids of the tasks this task depends on
    character(len=*),intent(in),optional :: label              !! name used in reports (default: the id)
    integer(ip) :: id

    integer(ip) :: k

    id = 0_ip
    if (me%running) return

    call grow(me)
    me%n = me%n + 1_ip
    id = me%n

    allocate(me%nodes(id)%task, source=task)
    if (present(label)) then
        me%nodes(id)%label = label
    else
        me%nodes(id)%label = integer_to_string(id)
    end if
    allocate(me%nodes(id)%deps(0))
    if (present(depends_on)) then
        do k = 1, size(depends_on)
            call me%add_dependency(id, depends_on(k))
        end do
    end if
    me%prepared = .false.

    end function add_task
!*******************************************************************************

!*******************************************************************************
!>
!  Make task `id` depend on task `depends_on`: `id` will not start until
!  `depends_on` has finished. Adding the same dependency twice has no effect.

    subroutine add_dependency(me, id, depends_on, istat)

    class(task_graph),intent(inout) :: me
    integer(ip),intent(in) :: id
    integer(ip),intent(in) :: depends_on
    integer(ip),intent(out),optional :: istat !! `FTASK_OK`, `FTASK_ERR_INVALID_ARGUMENT` if `id`
                                              !! is not a task, or `FTASK_ERR_BUSY`

    integer(ip) :: istat_

    if (me%running) then
        istat_ = FTASK_ERR_BUSY
    else if (id < 1_ip .or. id > me%n) then
        istat_ = FTASK_ERR_INVALID_ARGUMENT
    else
        istat_ = FTASK_OK
        if (.not. any(me%nodes(id)%deps == depends_on)) then
            me%nodes(id)%deps = [me%nodes(id)%deps, depends_on]
            me%prepared = .false.
        end if
    end if
    if (present(istat)) istat = istat_

    end subroutine add_dependency
!*******************************************************************************

!*******************************************************************************
!>
!  Make room for one more task.

    subroutine grow(me)

    class(task_graph),intent(inout) :: me

    type(task_node),dimension(:),allocatable :: tmp
    integer(ip) :: i

    if (.not. allocated(me%nodes)) then
        allocate(me%nodes(initial_capacity))
    else if (me%n >= size(me%nodes, kind=ip)) then
        allocate(tmp(2_ip*size(me%nodes, kind=ip)))
        do i = 1, me%n
            call move_alloc(me%nodes(i)%task,  tmp(i)%task)
            call move_alloc(me%nodes(i)%label, tmp(i)%label)
            call move_alloc(me%nodes(i)%deps,  tmp(i)%deps)
        end do
        call move_alloc(tmp, me%nodes)
    end if

    end subroutine grow
!*******************************************************************************

!*******************************************************************************
!>
!  Number of tasks in the graph.

    pure function n_tasks(me) result(n)

    class(task_graph),intent(in) :: me
    integer(ip) :: n

    n = me%n

    end function n_tasks
!*******************************************************************************

!*******************************************************************************
!>
!  The ids of the tasks that task `id` depends on.

    pure function dependencies(me, id) result(deps)

    class(task_graph),intent(in) :: me
    integer(ip),intent(in) :: id
    integer(ip),dimension(:),allocatable :: deps

    if (id >= 1_ip .and. id <= me%n) then
        deps = me%nodes(id)%deps
    else
        allocate(deps(0))
    end if

    end function dependencies
!*******************************************************************************

!*******************************************************************************
!>
!  The label of task `id` (an empty string if `id` is not a task).

    pure function label(me, id) result(name)

    class(task_graph),intent(in) :: me
    integer(ip),intent(in) :: id
    character(len=:),allocatable :: name

    if (id >= 1_ip .and. id <= me%n) then
        name = me%nodes(id)%label
    else
        name = ''
    end if

    end function label
!*******************************************************************************

!*******************************************************************************
!>
!  Change the label of task `id`.

    subroutine set_label(me, id, name)

    class(task_graph),intent(inout) :: me
    integer(ip),intent(in) :: id
    character(len=*),intent(in) :: name

    if (id >= 1_ip .and. id <= me%n) me%nodes(id)%label = name

    end subroutine set_label
!*******************************************************************************

!*******************************************************************************
!>
!  Get a copy of task `id`, for example to read results it stored during the
!  run. `task` is not allocated if `id` is not a task.

    subroutine get_task(me, id, task)

    class(task_graph),intent(in) :: me
    integer(ip),intent(in) :: id
    class(ftask_task),allocatable,intent(out) :: task

    if (id >= 1_ip .and. id <= me%n) allocate(task, source=me%nodes(id)%task)

    end subroutine get_task
!*******************************************************************************

!*******************************************************************************
!>
!  Status of task `id` in the last run (one of the `FTASK_*` status codes).

    pure function status(me, id) result(s)

    class(task_graph),intent(in) :: me
    integer(ip),intent(in) :: id
    integer(ip) :: s

    s = FTASK_PENDING
    if (allocated(me%records)) then
        if (id >= 1_ip .and. id <= size(me%records, kind=ip)) s = me%records(id)%status
    end if

    end function status
!*******************************************************************************

!*******************************************************************************
!>
!  Everything recorded about task `id` in the last run.

    pure function record(me, id) result(r)

    class(task_graph),intent(in) :: me
    integer(ip),intent(in) :: id
    type(task_record) :: r

    if (allocated(me%records)) then
        if (id >= 1_ip .and. id <= size(me%records, kind=ip)) r = me%records(id)
    end if

    end function record
!*******************************************************************************

!*******************************************************************************
!>
!  Duration of the last run, in seconds.

    pure function wall_time_of_last_run(me) result(t)

    class(task_graph),intent(in) :: me
    real(wp) :: t

    t = me%wall_time

    end function wall_time_of_last_run
!*******************************************************************************

!*******************************************************************************
!>
!  Number of threads used by the last run.

    pure function threads_of_last_run(me) result(n)

    class(task_graph),intent(in) :: me
    integer :: n

    n = me%num_threads

    end function threads_of_last_run
!*******************************************************************************

!*******************************************************************************
!>
!  Check the graph: every dependency must be a task in the graph, and there
!  must be no cycles (including a task that depends on itself).

    subroutine validate(me, istat)

    class(task_graph),intent(inout) :: me
    integer(ip),intent(out) :: istat !! `FTASK_OK`, `FTASK_ERR_BAD_DEPENDENCY` or `FTASK_ERR_CYCLE`

    integer(ip),dimension(:),allocatable :: order

    call me%toposort(order, istat)

    end subroutine validate
!*******************************************************************************

!*******************************************************************************
!>
!  Sort the tasks so that every task comes after all of its dependencies.
!
!  Uses Kahn's algorithm, which does not recurse, so the depth of the graph
!  is not limited by the stack size. Among tasks that are ready at the same
!  time, the lower id comes first.

    subroutine toposort(me, order, istat)

    class(task_graph),intent(inout) :: me
    integer(ip),dimension(:),allocatable,intent(out) :: order !! task ids in dependency order
                                                              !! (not allocated if there is an error)
    integer(ip),intent(out) :: istat !! `FTASK_OK`, `FTASK_ERR_BAD_DEPENDENCY` or `FTASK_ERR_CYCLE`

    integer(ip),dimension(:),allocatable :: indegree
    integer(ip) :: i, j, k, head, tail

    call me%prepare(istat)
    if (istat /= FTASK_OK) return

    allocate(order(me%n))
    indegree = me%pred_ptr(2:me%n+1) - me%pred_ptr(1:me%n)
    tail = 0_ip
    do i = 1, me%n
        if (indegree(i) == 0_ip) then
            tail = tail + 1_ip
            order(tail) = i
        end if
    end do
    head = 1_ip
    do while (head <= tail)
        i = order(head)
        head = head + 1_ip
        do k = me%succ_ptr(i), me%succ_ptr(i+1) - 1_ip
            j = me%succ(k)
            indegree(j) = indegree(j) - 1_ip
            if (indegree(j) == 0_ip) then
                tail = tail + 1_ip
                order(tail) = j
            end if
        end do
    end do

    if (tail /= me%n) then
        istat = FTASK_ERR_CYCLE   ! the tasks on a cycle never become ready
        deallocate(order)
    end if

    end subroutine toposort
!*******************************************************************************

!*******************************************************************************
!>
!  Build the predecessor and successor arrays from the task list.

    subroutine prepare(me, istat)

    class(task_graph),intent(inout) :: me
    integer(ip),intent(out) :: istat !! `FTASK_OK` or `FTASK_ERR_BAD_DEPENDENCY`

    integer(ip) :: i, k, d
    integer(ip),dimension(:),allocatable :: fill

    istat = FTASK_OK

    do i = 1, me%n
        if (any(me%nodes(i)%deps < 1_ip .or. me%nodes(i)%deps > me%n)) then
            istat = FTASK_ERR_BAD_DEPENDENCY
            me%prepared = .false.
            return
        end if
    end do
    if (me%prepared) return

    ! predecessors: the dependency lists, concatenated
    if (allocated(me%pred_ptr)) deallocate(me%pred_ptr)
    allocate(me%pred_ptr(me%n+1))
    me%pred_ptr(1) = 1_ip
    do i = 1, me%n
        me%pred_ptr(i+1) = me%pred_ptr(i) + size(me%nodes(i)%deps, kind=ip)
    end do
    if (allocated(me%pred)) deallocate(me%pred)
    allocate(me%pred(me%pred_ptr(me%n+1) - 1_ip))
    do i = 1, me%n
        me%pred(me%pred_ptr(i):me%pred_ptr(i+1)-1_ip) = me%nodes(i)%deps
    end do

    ! successors: the same edges, reversed
    if (allocated(me%succ_ptr)) deallocate(me%succ_ptr)
    allocate(me%succ_ptr(me%n+1), source=0_ip)
    do k = 1, size(me%pred, kind=ip)
        d = me%pred(k)
        me%succ_ptr(d+1) = me%succ_ptr(d+1) + 1_ip
    end do
    me%succ_ptr(1) = 1_ip
    do i = 1, me%n
        me%succ_ptr(i+1) = me%succ_ptr(i+1) + me%succ_ptr(i)
    end do
    if (allocated(me%succ)) deallocate(me%succ)
    allocate(me%succ(size(me%pred)))
    if (allocated(me%succ_slot)) deallocate(me%succ_slot)
    allocate(me%succ_slot(size(me%pred)))
    fill = me%succ_ptr(1:me%n)
    do i = 1, me%n
        do k = me%pred_ptr(i), me%pred_ptr(i+1) - 1_ip
            d = me%pred(k)
            me%succ(fill(d)) = i
            me%succ_slot(fill(d)) = k
            fill(d) = fill(d) + 1_ip
        end do
    end do

    me%prepared = .true.

    end subroutine prepare
!*******************************************************************************

!*******************************************************************************
!>
!  Clear the results of the last run. The tasks and dependencies are kept,
!  so the graph can be run again. [[task_graph:execute]] calls this itself.

    subroutine reset(me)

    class(task_graph),intent(inout) :: me

    if (me%running) return
    if (allocated(me%records)) deallocate(me%records)
    allocate(me%records(me%n))
    me%wall_time = 0.0_wp
    me%num_threads = 1

    end subroutine reset
!*******************************************************************************

!*******************************************************************************
!>
!  Remove all tasks.

    subroutine destroy(me)

    class(task_graph),intent(inout) :: me

    if (me%running) return
    if (allocated(me%nodes))     deallocate(me%nodes)
    if (allocated(me%records))   deallocate(me%records)
    if (allocated(me%pred_ptr))  deallocate(me%pred_ptr)
    if (allocated(me%pred))      deallocate(me%pred)
    if (allocated(me%succ_ptr))  deallocate(me%succ_ptr)
    if (allocated(me%succ))      deallocate(me%succ)
    if (allocated(me%succ_slot)) deallocate(me%succ_slot)
    if (allocated(me%remaining)) deallocate(me%remaining)
    if (allocated(me%stack))     deallocate(me%stack)
    me%n = 0_ip
    me%prepared = .false.
    me%wall_time = 0.0_wp

    end subroutine destroy
!*******************************************************************************

!*******************************************************************************
!>
!  Run every task in the graph, each one after all of its dependencies.
!
!  With OpenMP, tasks run in parallel on `num_threads` threads (default: the
!  OpenMP default, e.g. `OMP_NUM_THREADS`). Without OpenMP, they run one at
!  a time.
!
!  The graph is validated first; if it is invalid, no task runs. After the
!  run, [[task_graph:status]], [[task_graph:record]] and the report routines
!  describe what happened.
!
!  `execute` can be called from inside a task of another graph. The inner
!  graph then gets a nested parallel region, which by default runs on one
!  thread.

    subroutine execute(me, istat, num_threads, on_error)

    class(task_graph),intent(inout) :: me
    integer(ip),intent(out) :: istat  !! * `FTASK_OK` if every task finished with `istat = 0`
                                      !! * `FTASK_ERR_TASK_FAILED` if a task failed
                                      !! * `FTASK_ERR_CYCLE` or `FTASK_ERR_BAD_DEPENDENCY` if the
                                      !!   graph is invalid (no task runs)
                                      !! * `FTASK_ERR_INVALID_ARGUMENT` or `FTASK_ERR_BUSY`
    integer,intent(in),optional :: num_threads  !! number of threads (ignored without OpenMP)
    integer(ip),intent(in),optional :: on_error !! `FTASK_SKIP_DEPENDENTS` (default) or `FTASK_STOP_ALL`

    integer(ip),dimension(:),allocatable :: roots
    integer(ip) :: i
    integer :: nt
    integer(int64) :: clock_end

    if (me%running) then
        istat = FTASK_ERR_BUSY
        return
    end if

    me%on_error = FTASK_SKIP_DEPENDENTS
    if (present(on_error)) then
        if (on_error /= FTASK_SKIP_DEPENDENTS .and. on_error /= FTASK_STOP_ALL) then
            istat = FTASK_ERR_INVALID_ARGUMENT
            return
        end if
        me%on_error = on_error
    end if

    nt = 1
    !$ nt = omp_get_max_threads()
    if (present(num_threads)) then
        if (num_threads < 1) then
            istat = FTASK_ERR_INVALID_ARGUMENT
            return
        end if
        !$ nt = num_threads
    end if

    call me%validate(istat)
    if (istat /= FTASK_OK) return
    call me%reset()
    if (me%n == 0_ip) return

    me%remaining = me%pred_ptr(2:me%n+1) - me%pred_ptr(1:me%n)
    ! the starting tasks are found before any task runs: once tasks are
    ! running, other counters can reach zero too, and those tasks are
    ! scheduled by the task that finished last.
    roots = pack([(i, i=1_ip, me%n)], me%remaining == 0_ip)

    me%abort = 0
    me%seq = 0_ip
    ! slots for the data sent between tasks: one output per task, and
    ! one inbox slot per dependency edge (all empty)
    allocate(me%store)
    allocate(me%store%output(me%n), me%store%inbox(size(me%pred)))
    me%store%pred = me%pred

    me%running = .true.
    call system_clock(me%clock_start, me%clock_rate)

    call run_graph(me, roots, nt)

    call system_clock(clock_end)
    me%wall_time = real(clock_end - me%clock_start, wp) / real(me%clock_rate, wp)
    me%running = .false.
    deallocate(me%store)  ! normally empty by now: each task deallocates the data it holds

    if (any(me%records%status == FTASK_FAILED)) then
        istat = FTASK_ERR_TASK_FAILED
    else
        istat = FTASK_OK
    end if

    end subroutine execute
!*******************************************************************************

!*******************************************************************************
!>
!  Run the graph, starting from `roots` (the tasks with no dependencies).
!
!  The internal routines take `type(task_graph)` rather than
!  `class(task_graph)`, so that OpenMP tasks share a plain reference
!  to the graph.

    subroutine run_graph(g, roots, nt)

    type(task_graph),intent(inout) :: g
    integer(ip),dimension(:),intent(in) :: roots
    integer,intent(in) :: nt  !! number of threads

    integer(ip) :: k

#ifdef _OPENMP

    !$omp parallel num_threads(nt) default(none) shared(g, roots) private(k)
    !$omp single
    g%num_threads = omp_get_num_threads()
    do k = 1, size(roots, kind=ip)
        call schedule(g, roots(k))
    end do
    !$omp end single
    ! the barrier at the end of the parallel region waits for every task,
    ! including tasks created by other tasks.
    !$omp end parallel

#else

    integer(ip) :: i
    g%num_threads = nt
    if (allocated(g%stack)) deallocate(g%stack)
    allocate(g%stack(g%n))
    g%top = 0_ip
    do k = 1, size(roots, kind=ip)
        call schedule(g, roots(k))
    end do
    do while (g%top > 0_ip)
        i = g%stack(g%top)
        g%top = g%top - 1_ip
        call run_chain(g, i)
    end do

#endif

    end subroutine run_graph
!*******************************************************************************

!*******************************************************************************
!>
!  Schedule task `i`, whose dependencies have all finished.
!  With OpenMP, this creates an OpenMP task; without, it pushes
!  `i` onto the stack of ready tasks.

    recursive subroutine schedule(g, i)

    type(task_graph),intent(inout) :: g
    integer(ip),intent(in) :: i

    integer(ip) :: j

    j = i

#ifdef _OPENMP
    ! `shared(g)` is required: by default, an OpenMP task copies dummy
    ! arguments of the enclosing subroutine (firstprivate).
    !$omp task default(none) firstprivate(j) shared(g)
    call run_chain(g, j)
    !$omp end task
#else
    g%top = g%top + 1_ip
    g%stack(g%top) = j
#endif

    end subroutine schedule
!*******************************************************************************

!*******************************************************************************
!>
!  Run task `first`, then keep going on this thread with a successor that
!  became ready, while there is one. Other successors that became ready are
!  scheduled.

    recursive subroutine run_chain(g, first)

    type(task_graph),intent(inout) :: g
    integer(ip),intent(in) :: first

    integer(ip) :: i, j, k, r, next

    i = first
    do
        call run_task(g, i)
        next = 0_ip
        do k = g%succ_ptr(i), g%succ_ptr(i+1) - 1_ip
            j = g%succ(k)
            ! acq_rel: the status written by every predecessor of `j`
            ! is visible to the thread that brings the counter to zero.
            !$omp atomic capture acq_rel
            g%remaining(j) = g%remaining(j) - 1_ip
            r = g%remaining(j)
            !$omp end atomic
            if (r == 0_ip) then
                if (next /= 0_ip) call schedule(g, next)
                next = j
            end if
        end do
        if (next == 0_ip) exit
        i = next
    end do

    end subroutine run_chain
!*******************************************************************************

!*******************************************************************************
!>
!  Run one task, or mark it skipped, and record what happened.

    subroutine run_task(g, i)

    type(task_graph),intent(inout) :: g
    integer(ip),intent(in) :: i

    type(task_context) :: ctx
    integer(ip) :: k, s, istat
    integer :: abort, thread
    logical :: skip

    skip = .false.
    if (g%on_error == FTASK_STOP_ALL) then
        !$omp atomic read acquire
        abort = g%abort
        skip = abort /= 0
    end if
    if (.not. skip) then
        do k = g%pred_ptr(i), g%pred_ptr(i+1) - 1_ip
            s = g%records(g%pred(k))%status
            if (s == FTASK_FAILED .or. s == FTASK_SKIPPED) then
                skip = .true.
                exit
            end if
        end do
    end if

    thread = 0
    !$ thread = omp_get_thread_num()
    ctx = new_context(i, thread, g%num_threads, g%store, &
                      first = g%pred_ptr(i), &
                      n_in  = g%pred_ptr(i+1) - g%pred_ptr(i), &
                      n_out = g%succ_ptr(i+1) - g%succ_ptr(i))

    g%records(i)%thread = ctx%thread
    g%records(i)%t_start = elapsed(g)
    g%records(i)%seq_start = next_seq(g)

    if (skip) then
        g%records(i)%status = FTASK_SKIPPED
    else
        g%records(i)%status = FTASK_RUNNING
        istat = FTASK_OK
        call g%nodes(i)%task%execute(ctx, istat)
        g%records(i)%istat = istat
        if (istat == FTASK_OK) then
            g%records(i)%status = FTASK_DONE
        else
            g%records(i)%status = FTASK_FAILED
            if (g%on_error == FTASK_STOP_ALL) then
                !$omp atomic write release
                g%abort = 1
            end if
        end if
    end if

    ! the data is sent before the successors' counters are decremented
    ! (in run_chain), so a successor always sees it when it starts.
    if (g%records(i)%status == FTASK_DONE) call send_output(g, i)
    call discard_data(g, i)

    g%records(i)%t_end = elapsed(g)
    g%records(i)%seq_end = next_seq(g)

    end subroutine run_task
!*******************************************************************************

!*******************************************************************************
!>
!  Send the output of task `i` to the inbox of each task that depends on it:
!  a copy to each, except the last one, which gets the original.

    subroutine send_output(g, i)

    type(task_graph),intent(inout) :: g
    integer(ip),intent(in) :: i

    integer(ip) :: k, last

    if (.not. allocated(g%store%output(i)%d)) return
    last = g%succ_ptr(i+1) - 1_ip
    do k = g%succ_ptr(i), last
        if (k < last) then
            allocate(g%store%inbox(g%succ_slot(k))%d, source=g%store%output(i)%d)
        else
            call move_alloc(g%store%output(i)%d, g%store%inbox(g%succ_slot(k))%d)
        end if
    end do

    end subroutine send_output
!*******************************************************************************

!*******************************************************************************
!>
!  Deallocate the data that task `i` still holds: an output that was not
!  sent (the task failed or has no successors) and inputs it did not take.

    subroutine discard_data(g, i)

    type(task_graph),intent(inout) :: g
    integer(ip),intent(in) :: i

    integer(ip) :: k

    if (allocated(g%store%output(i)%d)) deallocate(g%store%output(i)%d)
    do k = g%pred_ptr(i), g%pred_ptr(i+1) - 1_ip
        if (allocated(g%store%inbox(k)%d)) deallocate(g%store%inbox(k)%d)
    end do

    end subroutine discard_data
!*******************************************************************************

!*******************************************************************************
!>
!  The next number in the sequence of start and end events.

    function next_seq(g) result(v)

    type(task_graph),intent(inout) :: g
    integer(ip) :: v

    !$omp atomic capture
    g%seq = g%seq + 1_ip
    v = g%seq
    !$omp end atomic

    end function next_seq
!*******************************************************************************

!*******************************************************************************
!>
!  Seconds since the start of the run.

    function elapsed(g) result(t)

    type(task_graph),intent(in) :: g
    real(wp) :: t

    integer(int64) :: c

    call system_clock(c)
    t = real(c - g%clock_start, wp) / real(g%clock_rate, wp)

    end function elapsed
!*******************************************************************************

!*******************************************************************************
!>
!  Integer to string, without padding.

    pure function integer_to_string(i) result(s)

    integer(ip),intent(in) :: i
    character(len=:),allocatable :: s

    character(len=64) :: buffer

    write(buffer,'(I0)') i
    s = trim(buffer)

    end function integer_to_string
!*******************************************************************************

    end module ftask_graph_module
!*******************************************************************************
