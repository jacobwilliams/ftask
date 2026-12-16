<p align="center">
  <img src="media/ftask-logo.svg" alt="ftask logo" width="400">
</p>

# ftask

[![Language](https://img.shields.io/badge/-Fortran-734f96?logo=fortran&logoColor=white)](https://github.com/topics/fortran)
[![Docs](https://img.shields.io/badge/docs-API%20reference-blue.svg)](https://jacobwilliams.github.io/ftask/)
[![CI](https://github.com/jacobwilliams/ftask/actions/workflows/ci.yml/badge.svg)](https://github.com/jacobwilliams/ftask/actions/workflows/ci.yml)
[![codecov](https://codecov.io/gh/jacobwilliams/ftask/branch/master/graph/badge.svg)](https://codecov.io/gh/jacobwilliams/ftask)

**ftask** is a Modern Fortran library for running tasks asynchronously. Tasks and the dependencies between
them form a directed acyclic graph (DAG). With OpenMP, a task starts as soon as all of its dependencies have
finished and a thread is free, so independent branches of the graph run in parallel.

* Tasks are objects that extend `ftask_task`, or plain subroutines wrapped in a `procedure_task`.
* A task can send data to the tasks that depend on it; each of them gets its own copy.
* Before a run, the graph is checked for cycles and for dependencies on tasks that don't exist.
* When a task fails, either everything downstream of it is skipped while the rest of the graph keeps
  running, or every task that hasn't started yet is skipped.
* Each task's status, thread, and start and end times are recorded, and can be written as a text report, an
  SVG drawing of the graph colored by status, or a Chrome trace that shows when each task ran on each thread.
* The library also builds without OpenMP. Tasks then run one at a time in dependency order.
* The graph is drawn with [fdot](https://github.com/jacobwilliams/fdot), the layout algorithm of Graphviz `dot`
  ported to Fortran, so Graphviz does not need to be installed.

## Example

```fortran
program diamond

    use ftask

    implicit none

    type(task_graph) :: g
    integer(ip) :: load, left, right, combine, istat

    load    = g%add_task(procedure_task(work, 'load'),    label='load')
    left    = g%add_task(procedure_task(work, 'left'),    depends_on=[load],        label='left')
    right   = g%add_task(procedure_task(work, 'right'),   depends_on=[load],        label='right')
    combine = g%add_task(procedure_task(work, 'combine'), depends_on=[left, right], label='combine')

    call g%execute(istat, num_threads=2)   ! left and right run at the same time

    call g%print_report()
    call g%save_svg('diamond.svg')        ! open in a web browser
    call g%save_trace('diamond.json')      ! open in https://ui.perfetto.dev

contains

    subroutine work(ctx, data, istat)
        type(task_context),intent(in)   :: ctx    ! task id, thread number, number of threads
        class(*),intent(inout),optional :: data   ! the data given to procedure_task
        integer(ip),intent(inout)       :: istat  ! set to nonzero to report a failure
        select type (data)
        type is (character(len=*))
            call ftask_log('running '//data)      ! a whole line, even with other threads writing
        end select
    end subroutine work

end program diamond
```

Output of `print_report`:

```
    id label                      status thread    start (s)      end (s) duration (s)  istat
     1 load                         done      0     0.000037     0.100061     0.100024      0
     2 left                         done      1     0.100062     0.200088     0.100026      0
     3 right                        done      0     0.100062     0.200084     0.100022      0
     4 combine                      done      1     0.200088     0.300094     0.100006      0

tasks: 4 (done 4, failed 0, skipped 0, not run 0)
threads:          2
wall time:         0.300262 s
time in tasks:     0.400069 s
parallelism:          1.332
```

The [example](example) folder also has:

* [pipeline.f90](example/pipeline.f90): a build pipeline written with a custom task type, in which one step
  fails and the steps that depend on it are skipped
* [map_reduce.f90](example/map_reduce.f90): partial sums computed in parallel, then added together
* [data_flow.f90](example/data_flow.f90): signals made, smoothed and summarized, passed from task to task

This is the drawing the pipeline example writes with `save_svg`. Step `c.o` failed (red), so `app` and
`package`, which depend on it, were skipped (grey). Every other step finished (green).

![Task graph of the pipeline example, colored by status](media/pipeline.svg)

## Writing a task

Extend `ftask_task` and implement `execute`:

```fortran
type, extends(ftask_task) :: my_task
    integer :: chunk
contains
    procedure :: execute => my_task_execute
end type

subroutine my_task_execute(me, ctx, istat)
    class(my_task),intent(inout)  :: me
    type(task_context),intent(in) :: ctx
    integer(ip),intent(inout)     :: istat   ! 0 on entry; set it to nonzero to report a failure
    ! ... do the work ...
end subroutine
```

The graph stores its own copy of each task. To read results back from a task object after the run, use
`g%get_task(id, task)`, or have the task write its results somewhere you own.

**Thread safety.** Tasks with no dependency path between them can run at the same time. A task must not
write data that another task could be reading or writing at the same time. A task can safely read anything
its dependencies wrote: ftask makes all of a task's dependencies' writes visible to it before it starts.

## Passing data between tasks

A task can send data to the tasks that depend on it directly. This is for what those tasks need to run, not
for the results of the run: after a run, the graph holds no data.

Data is any type that extends `ftask_data`, which has nothing to implement:

```fortran
type, extends(ftask_data) :: signal
    real(wp), allocatable :: x(:)
end type
```

A task sends data through its context, and the tasks that depend on it read it as inputs, numbered in the
order of their `depends_on` list:

```fortran
! sender
call ctx%set_output(signal(x))           ! a copy of the data; ctx%move_output(d) avoids the copy

! receiver
class(ftask_data), allocatable :: d
call ctx%get_input(1, d, istat)          ! input 1: from the first task in depends_on
if (istat /= FTASK_OK) return            ! nothing was sent: this task fails
select type (d)
type is (signal)
    ! d is this task's own copy: read it, change it, or send it on with ctx%move_output
end select
```

What happens to the data:

1. While a task runs, it can call `set_output` (or `move_output`). Calling it again replaces the data.
2. If the task succeeds, each task that depends on it gets a copy, made with `allocate(..., source=...)`.
   The last one gets the original, so a chain of tasks copies nothing. If the task fails, or no task depends
   on it (`ctx%n_consumers()` is 0), the data is discarded.
3. When a task finishes, whatever it didn't take with `get_input` is deallocated.

Each copy has one owner and is deallocated once, with no reference counting. Sending data doesn't start a
task early: a task still starts only when all of its dependencies have finished and a thread is free.

**Large data sent to many tasks.** A copy exists from when the sender finishes until the receiver finishes,
so a sender with many receivers creates all the copies at once. To share large data without copying it, put
it behind a pointer in your type: copying a derived type copies only the address in a pointer component.
You then manage the target yourself. Make sure it outlives every reader, that nobody changes it while others
can read it, and don't give the type a final procedure that frees it, because every copy would run it.

| Procedure (`ctx` is the task's `task_context`) | Purpose |
|---|---|
| `call ctx%set_output(d)` / `call ctx%move_output(d)` | Data for the tasks that depend on this one (copied / moved) |
| `ctx%n_consumers()` | How many tasks will receive it |
| `ctx%n_inputs()`, `ctx%input_id(k)`, `ctx%has_input(k)` | Number of inputs, the task input `k` comes from, whether it holds data |
| `call ctx%get_input(k, d, istat)` | Take input `k`. `istat` is `FTASK_OK`, `FTASK_ERR_NO_INPUT` (nothing sent, or already taken) or `FTASK_ERR_INVALID_ARGUMENT` |

## API

| Procedure | Purpose |
|---|---|
| `id = g%add_task(task, depends_on, label)` | Add a task (copied into the graph). Ids are 1, 2, 3, … |
| `call g%add_dependency(id, depends_on, istat)` | Task `id` will not start until task `depends_on` has finished |
| `call g%execute(istat, num_threads, on_error)` | Validate the graph, then run every task |
| `call g%validate(istat)` / `call g%toposort(order, istat)` | Check for cycles and missing tasks / get an order that respects every dependency |
| `g%status(id)`, `g%record(id)` | What happened to a task in the last run |
| `g%wall_time_of_last_run()`, `g%threads_of_last_run()` | Totals for the last run |
| `call g%print_report(unit)` | Table of the last run |
| `call g%save_svg(file, direction, istat)` | Drawing of the graph (SVG), colored by status; `direction` is `'LR'` (default) or `'RL'` |
| `call g%save_dot(file, direction, istat)` | The same graph in the DOT language, for Graphviz |
| `call g%save_trace(file, istat)` | Chrome trace JSON (Perfetto, chrome://tracing) |
| `call g%reset()` / `call g%destroy()` | Clear the results of the last run / remove all tasks |

`execute` returns `istat`:

| Value | Meaning |
|---|---|
| `FTASK_OK` | Every task finished with `istat = 0` |
| `FTASK_ERR_TASK_FAILED` | At least one task failed |
| `FTASK_ERR_CYCLE`, `FTASK_ERR_BAD_DEPENDENCY` | The graph is invalid; no task ran |
| `FTASK_ERR_INVALID_ARGUMENT`, `FTASK_ERR_BUSY` | Bad `num_threads` or `on_error` value, or the graph is already running |

The `save_*` routines return `FTASK_OK`, `FTASK_ERR_IO` if the file can't be written,
`FTASK_ERR_INVALID_ARGUMENT` for a bad `direction`, or `FTASK_ERR_LAYOUT` if fdot can't lay out the graph.

`on_error` can be:

* `FTASK_SKIP_DEPENDENTS` (default): skip every task downstream of a failed one. Tasks that don't depend on
  it keep running.
* `FTASK_STOP_ALL`: skip every task that hasn't started yet. Tasks that are already running finish.

Each task ends with a status of `FTASK_DONE`, `FTASK_FAILED` or `FTASK_SKIPPED` (`FTASK_PENDING` if it never ran).

## How it works

Before a run, the graph is copied into plain arrays: each task's predecessors and successors, and a counter
of each task's unfinished dependencies. The tasks with no dependencies become OpenMP tasks. When a task
finishes, it decrements its successors' counters atomically. A successor whose counter reaches zero is
ready: one ready successor runs next on the same thread, and the others become new OpenMP tasks. Running one
on the same thread keeps the stack shallow on long chains of tasks.

The check for cycles uses Kahn's algorithm, which doesn't recurse, so graph depth is not limited by stack
size. See [plan.md](plan.md) for the design.

## Using ftask in your project

With [fpm](https://fpm.fortran-lang.org):

```toml
[dependencies]
ftask = { git = "https://github.com/jacobwilliams/ftask.git" }
```

ftask depends on fpm's `openmp` package, so your build gets the OpenMP compiler flags automatically.

## Building and testing

The toolchain (gfortran and fpm, from conda-forge) is managed with [pixi](https://pixi.sh). It works on
Linux (x86-64, ARM64), macOS (Intel, Apple Silicon) and Windows (x86-64).

```sh
pixi run build                  # build the library (release)
pixi run test                   # run the tests with OpenMP
pixi run test-debug             # run the tests with runtime checks and warnings turned on
pixi run test-serial            # run the tests without OpenMP (see ci/serial/fpm.toml)
pixi run examples               # run the examples
pixi run -e docs docs           # build the API documentation with FORD into build/doc/
pixi run -e coverage coverage   # line coverage of src/ into build/coverage.xml
```

## Known issues

* **Windows: don't call `execute` inside another OpenMP parallel region.** With gfortran's OpenMP runtime
  (libgomp) on Windows, a parallel region nested in another one, even one with a single thread, can corrupt
  the heap when it ends: the program crashes or hangs. `execute` opens a parallel region, so call it outside
  of any. This includes test frameworks that wrap tests in a parallel region (test-drive's `run_testsuite`
  does; ftask's own tests use `run_selected` instead). A graph run from inside a task is fine with the
  default settings, because OpenMP runs that inner region on a single thread. Linux and macOS are not
  affected.

## License

ftask is BSD-3-Clause; see [LICENSE](LICENSE). It depends on [fdot](https://github.com/jacobwilliams/fdot),
which is under the Eclipse Public License 2.0 because it is derived from Graphviz.

## See also

* [daglib](https://github.com/jacobwilliams/daglib) -- Directed Acyclic Graphs With Modern Fortran
* [FEATS](https://github.com/sourceryinstitute/FEATS) -- Framework for Extensible Asynchronous Task Scheduling
