# ftask implementation plan

ftask is a modern Fortran library for running tasks asynchronously. Tasks and their dependencies form a
directed acyclic graph (DAG). The graph is traversed in parallel with OpenMP: a node starts as soon as all
of its dependencies have finished and a worker thread is free.

Toolchain: gfortran + fpm, managed with pixi. Supported platforms: linux-64, linux-aarch64, osx-64,
osx-arm64, win-64. conda-forge has gfortran 16.2.0 and fpm 0.14.0 for all five.

## Decisions

| Topic | Decision |
|---|---|
| License | BSD-3 |
| Graph drawing | [fdot](https://github.com/jacobwilliams/fdot) (fpm dependency, tag `0.2.2`): SVG and DOT output, no Graphviz needed. daglib was used at first and then removed |
| Task API | Both an abstract type (`ftask_task`) and a procedure-pointer wrapper (`procedure_task`) |
| Scheduler | OpenMP tasks created as nodes become ready, with atomic dependency counters |
| Build without OpenMP | Supported; nodes run one at a time in dependency order. Tested through a second manifest, `ci/serial/fpm.toml` |
| Tests | test-drive (dev dependency) |
| Docs | FORD |
| CI | GitHub Actions with `setup-pixi` on ubuntu, macOS and Windows |

## Design

### Drawing the graph

fdot is the layout algorithm of Graphviz `dot`, ported to Fortran. It returns an SVG drawing as a string,
with no external process, and is safe to use from several threads on different graphs. ftask builds an fdot
graph from the task list (node `i` is task `i`, with an edge from each dependency to the task that depends on
it) and writes it as SVG (`save_svg`) or as DOT (`save_dot`). fdot draws left to right (`'LR'`) or right to
left (`'RL'`) only, and its node text is white, so the status colors are dark.

daglib was the first choice for this, and for the graph itself. It was dropped because:

* Its `toposort` is a recursive depth-first search, so its recursion depth equals the length of the longest
  chain. On Windows, where a thread's stack is 1 MB by default, a long chain can overflow the stack. ftask
  sorts and checks for cycles itself, with Kahn's algorithm, which does not recurse.
* It has no index of the nodes that depend on a given node (`get_dependencies` scans the whole graph), so
  ftask builds its own successor lists anyway.
* Once ftask had its own graph arrays, daglib was used only to write DOT text, which fdot also does.

### Scheduler

Before a run, ftask builds plain arrays from the task list:

* `succ_ptr(n+1)` and `succ(:)`: the successors of each node (compressed sparse row layout)
* `pred_ptr(n+1)` and `pred(:)`: the predecessors of each node
* `remaining(n)`: the number of unfinished dependencies of each node

The run works like this:

```
!$omp parallel num_threads(nt)
!$omp single
   do i = 1, n
      if (remaining(i) == 0) spawn(i)
   end do
!$omp end single          ! implicit barrier: waits for every task, including tasks created by tasks
!$omp end parallel

spawn(i):  !$omp task  -> run_chain(i)

run_chain(i):
   do
      run_node(i)                     ! execute the node, or mark it skipped
      next = 0
      for each successor j of i:
         atomic capture (acq_rel): remaining(j) -= 1 ; r = remaining(j)
         if (r == 0):
            if (next /= 0) spawn(next)
            next = j
      if (next == 0) exit
      i = next                         ! continue on this thread instead of creating a task
   end do
```

* **Why tasks are created as nodes become ready instead of using `depend` clauses:** a node can have any
  number of dependencies. `depend` clauses would need OpenMP 5.0 iterators for that, and gfortran's
  support for them is weaker. This approach needs only OpenMP 3.0 tasks.
* **Continuing on the same thread** keeps the stack shallow on long chains, even when libgomp runs a new task
  immediately instead of queuing it. It also means fewer tasks are created.
* **Memory ordering:** the counter update uses `acq_rel`, so a successor always sees the final status of
  each of its predecessors.
* **Data sharing:** every task construct uses `default(none)` and lists each variable explicitly. A task
  created inside a subroutine copies by-reference dummy arguments by default. Without explicit `shared`,
  that would copy the whole graph into every task.
* **Without OpenMP:** all OpenMP code sits behind `!$` sentinels. Without OpenMP, `spawn` pushes the node
  onto a ready stack, and a loop pops and runs nodes one at a time using the same counter logic.

### Error handling

* Before running, the graph is checked for missing dependency ids and for cycles. Either one returns an error
  and no task runs.
* When a task returns `istat /= 0`, its status becomes `failed`.
* `FTASK_SKIP_DEPENDENTS` (the default): every node downstream of a failed node is marked `skipped`. Its
  `execute` is not called, but its successors are still released, so the skip spreads down the graph.
  Branches that don't depend on the failed node keep running.
* `FTASK_STOP_ALL`: a shared flag is set, and every node that has not started yet is marked `skipped`.
* `!$omp cancel` is not used: it only works if the user sets the `OMP_CANCELLATION` environment variable.

### Public API

```fortran
use ftask
type(task_graph) :: g
integer(ip) :: a, b, c, d, istat

a = g%add_task(load_task('input.dat'))
b = g%add_task(proc_task(), depends_on=[a])
c = g%add_task(proc_task(), depends_on=[a])
d = g%add_task(reduce_task(), depends_on=[b, c])
call g%add_dependency(d, a)                   ! d also depends on a (duplicates are ignored)

call g%execute(istat, num_threads=4, on_error=FTASK_SKIP_DEPENDENTS)
call g%print_report()                          ! per task: status, thread, start/end, duration
call g%save_svg('run.svg')                     ! drawing, nodes colored by final status
call g%save_dot('run.dot')                     ! the same graph for Graphviz
call g%save_trace('run.json')                  ! Chrome trace format (chrome://tracing, Perfetto)
call g%reset()                                 ! allows running the graph again
```

Tasks:

```fortran
type, abstract :: ftask_task
contains
   procedure(execute_iface), deferred :: execute
end type

abstract interface
   subroutine execute_iface(me, ctx, istat)
      class(ftask_task), intent(inout) :: me
      type(task_context), intent(in)   :: ctx    ! task id, thread id, number of threads
      integer(ip), intent(out)         :: istat  ! 0 means success
   end subroutine
end interface
```

`procedure_task` wraps a procedure pointer, `subroutine f(ctx, data, istat)`, together with optional
`class(*)` user data.

The user's `execute` must be thread-safe with respect to other tasks that can run at the same time. ftask
provides `ftask_log(msg)`, which writes from inside an OpenMP critical section so output from different
threads doesn't interleave.

Each node's status is one of `FTASK_PENDING`, `FTASK_RUNNING`, `FTASK_DONE`, `FTASK_FAILED` or `FTASK_SKIPPED`.

### Passing data between tasks

A task can send data to the tasks that depend on it directly. This data is only the information those tasks
need to run; it is not the results of the run. Results stay in the user's own data structures or task
objects, as before. Tasks that don't use data are unaffected, and their only cost is one empty slot per task
and one per dependency.

**Data type.** Data is any type that extends `ftask_data`, an abstract type with nothing to implement:

```fortran
type, abstract :: ftask_data
end type

type, extends(ftask_data) :: samples   ! user code
    real(wp), allocatable :: x(:)
end type
```

Extending a type works for arrays of any rank, several fields and nested types. A scalar `class(*)` can't
hold an array, so it would need a separate getter for each type and rank.

**Lifecycle.** Data has one owner at a time, and the owner deallocates it. Nothing is reference-counted.

```
task runs      → may call ctx%set_output(d) (a copy) or ctx%move_output(d) (no copy)
task succeeds  → each successor's inbox gets a copy (allocate(..., source=...)),
                 except the last one, which gets the original (move_alloc);
                 a task with no successors has nowhere to send it, so it is discarded
task fails     → its output is discarded
task finishes  → whatever is left in its own inbox is deallocated (done, failed or skipped)
```

After a run, the graph holds no data.

**Only direct dependencies send data**, because data is pushed only to direct successors. To get data from a
more distant ancestor, add a direct dependency on it.

**Thread safety.** Each inbox slot is written by exactly one producer: slot `k` of task `j` belongs to the
`k`-th entry of `j`'s dependency list. The producer writes it before the `acq_rel` counter update that lets
`j` start, so `j` sees it. Only task `i` writes its own output.

**Pushing data does not start tasks.** A successor still starts only when its last dependency has finished
and a thread is free. But a copy exists from when the producer finishes until the consumer finishes. A task
that sends large data to many consumers creates all the copies at once. For that case, put a pointer in the
data type: copying a derived type copies only the address in a pointer component, and the user manages the
target's lifetime. Such a type must not have a final procedure that frees the target, because every copy
would run it.

**API** (methods of `task_context`):

| Procedure | Behavior |
|---|---|
| `call ctx%set_output(d)` / `call ctx%move_output(d)` | Data for this task's successors (copied in / moved in); replaces earlier output |
| `ctx%n_consumers()` | Number of tasks that will receive it (0: anything set is discarded) |
| `ctx%n_inputs()`, `ctx%input_id(k)`, `ctx%has_input(k)` | Inputs are numbered by position in `depends_on`; `has_input` is false if that dependency sent nothing |
| `call ctx%get_input(k, d, istat)` | Hands over this task's copy of input `k` (a move, so a second call finds nothing). `istat`: `FTASK_OK`, `FTASK_ERR_NO_INPUT` or `FTASK_ERR_INVALID_ARGUMENT` |

**Implementation.**
* The graph allocates its slots (one output per task, one inbox slot per edge) through a pointer for the
  duration of a run, so that `ctx` can reach them. Users never see a pointer.
* `task_context` gets private components: the pointer to the slots, and where the task's inputs start.
* `task_context` and `ftask_data` live in a module of their own, `ftask_context_module`, because the graph
  module and the task module both use them. The status and error constants move to `ftask_constants`, so
  `ftask_context_module` can use them.
* `prepare` also records, for each successor edge, the matching position in the successor's dependency list
  (`succ_slot`), so a producer knows which inbox slot to fill.

## Source layout

| File | Contents |
|---|---|
| `src/ftask_kinds.f90` | Integer and real kinds |
| `src/ftask_constants.f90` | Status, error-policy and error codes |
| `src/ftask_context.f90` | `task_context` and its methods for passing data; `ftask_data` |
| `src/ftask_task.f90` | `ftask_task`, `procedure_task`, `status_name`, `ftask_log` |
| `src/ftask_graph.F90` | `task_graph`: adds tasks and dependencies, checks the graph, builds the plain arrays, runs the scheduler (with and without OpenMP), keeps run records |
| `src/ftask_report.f90` | Text report, SVG and DOT drawings with status colors (fdot), Chrome trace JSON |
| `src/ftask.f90` | Single module that re-exports the public API |
| `example/` | A diamond graph, a build-pipeline-style graph, a parallel map-reduce, data passed between tasks |
| `test/` | test-drive suites |

The scheduler lives in the same module as `task_graph` because it needs the graph's private arrays.

## Phases

- [x] **Phase 0: toolchain and project setup.** Add the `openmp` dependency to `fpm.toml`, pin the dependencies,
  set the license to BSD-3, turn off implicit typing, add all five platforms and the pixi tasks (`build`,
  `test`, `test-serial`, `examples`, `docs`), and add a `LICENSE` file.
- [x] **Phase 1: graph and task types.** Kinds, task types, `task_graph`, checks for missing dependencies and
  cycles, building the successor and predecessor arrays.
- [x] **Phase 2: scheduler without OpenMP.** The ready-stack loop, statuses, error policies and timing. This
  is the reference the parallel version must match.
- [x] **Phase 3: OpenMP scheduler.** Tasks created as nodes become ready, continuing on the same thread,
  `acq_rel` counters, the `FTASK_STOP_ALL` flag, a `num_threads` argument, and the thread id of each node.
- [x] **Phase 4: reporting.** Text report, SVG and DOT drawings colored by status (fdot), Chrome trace
  JSON, `ftask_log`.
- [x] **Phase 5: tests.**
  - Every node starts only after all its dependencies finish, checked with a global atomic sequence counter
    on random graphs of 10,000 nodes.
  - Edge cases: an empty graph, a single node, disconnected nodes, a 100,000-node chain (stack depth).
  - A cycle or a missing dependency id returns an error, and no node runs.
  - With `FTASK_SKIP_DEPENDENTS`, a failed node skips exactly the nodes downstream of it, and independent
    branches still finish. `FTASK_STOP_ALL` is tested too.
  - A run with 1 thread gives the same results as a build without OpenMP. `reset()` followed by a second run
    works.
  - On a wide graph whose tasks spin for a short time, more than one thread id shows up. CI runners may have
    only one core, so this test is skipped when only one thread is available.
- [x] **Phase 6: examples, docs and CI.** Examples, FORD documentation, README, and GitHub Actions on
  ubuntu, macOS and Windows running `pixi run test` and `pixi run test-serial`.
- [x] **Phase 7: passing data between tasks.** `ftask_data`, the `task_context` methods, the push of outputs
  in the scheduler, and an example. Tests:
  - Data passes along a chain.
  - With fan-out, each consumer gets its own copy.
  - Inputs come in `depends_on` order.
  - Missing inputs and bad input numbers return the right codes, and `get_input` twice finds nothing the
    second time.
  - Output of a task with no successors, or of a failed task, is discarded.
  - On a random graph of 10,000 tasks, each task computes from its inputs, and every result matches a
    sequential calculation, with and without OpenMP.

## Changes during implementation

* **daglib replaced by fdot:** the cycle check is done in ftask with Kahn's algorithm
  (`task_graph%toposort`), and the graph is drawn with fdot. `save_graphviz` became `save_svg` and
  `save_dot`. File errors return the new `FTASK_ERR_IO`, and layout errors return `FTASK_ERR_LAYOUT`. See
  "Drawing the graph".
* **fdot's license is EPL-2.0** (it is derived from Graphviz). ftask stays BSD-3. A program that links
  ftask also contains fdot, and must meet the EPL-2.0 terms for fdot's part.
* **Build without OpenMP:** fpm features and profiles were tried first: an `openmp` feature turned on by a
  `default` profile. But a project that depends on ftask does not get the features of ftask's `default`
  profile, even if its dependency entry lists `features = ["openmp"]` (tested with fpm 0.14.0). Its tasks
  would run one at a time without warning. So `openmp = "*"` stays in the main `[dependencies]`, and
  `ci/serial/fpm.toml` builds the same `src/` and `test/` folders without it (`pixi run test-serial`).
* **test-drive** runs the tests of a suite in parallel with OpenMP by default. The tests share counters,
  so they must run one at a time. `parallel=.false.` is not enough: `run_testsuite` still runs the tests
  inside a parallel region (of one thread), so every run of a graph is a nested parallel region. On
  Windows (gfortran 16.2, libgomp on winpthreads), ending a nested team can free the team's barrier while
  a worker thread is still unlocking its mutex: heap corruption, seen as crashes (access violation) and
  hangs, only on Windows and only in the tests (found with a gdb backtrace in CI). `test/main.f90` now runs
  each test with `run_selected`, which uses no parallel region. The same problem would hit a program that
  calls `execute` inside a parallel region of its own on Windows; on Linux and macOS it does not occur.
* **Windows CI diagnostics:** `pixi run omp-check` (`ci/omp_check/omp_check.f90`) runs the scheduler's
  OpenMP pattern without ftask. After a failed step on Windows, CI installs gdb (MSYS2) and runs the
  release tests under it (`ci/backtrace.gdb`) to print a backtrace of every thread.
* **Chrome trace numbers:** gfortran writes 0.5 with `F0.3` as `.500`, which is not valid JSON, so the trace
  writer adds the leading zero.
* **Graphviz in the docs environment:** pixi does not run conda post-link scripts, so the `docs` task runs
  `dot -c` to register the Graphviz plugins before running FORD.
* **CI** runs on ubuntu-latest, macos-latest (Apple Silicon) and windows-latest. linux-aarch64 and osx-64
  stay in `pixi.toml` but are not tested in CI. It runs the tests with OpenMP, with runtime checks and without
  OpenMP, then the examples. Set up like zarr-fortran's CI:
  * On ubuntu, the tests also run instrumented (`pixi run -e coverage coverage-test`). gcovr reports line
    coverage of `src/` to `build/coverage.xml`, which is uploaded to Codecov. `codecov.yml` counts lines that
    gfortran marks as partly covered as covered, because gfortran adds branches that can never be taken.
  * The FORD docs are built into `build/doc` on every run. Pushes to `master` deploy them to the `gh-pages`
    branch.
  * pixi is pinned (v0.80.0) and installs from the lock file (`locked: true`).
* The `app/` hello-world program from `fpm new` was removed. The examples in `example/` replace it.

## Status

Phases 0–7 are implemented. Verified locally on osx-arm64 only:

* `pixi run test`: 35 tests pass (10 graph, 16 execution, 9 data). The suite was run 15 times with 1, 2, 4,
  8 and 16 threads, with no failures.
* With sending data disabled in the scheduler, 7 of the 9 data tests fail, so they detect it.
* `pixi run test-debug`: passes, with no compiler warnings under `-Wall -Wextra`.
* `pixi run test-serial`: passes. The parallelism test skips itself because there is no OpenMP.
* macOS `leaks` on the test program finds no leaks from ftask. The only report is 128 bytes from the test
  driver's main program, which is never freed.
* `pixi run examples` and `pixi run -e docs docs` work.

The other platforms will first be checked when CI runs on GitHub.

## Future upgrades

Possible additions to the OpenMP version, none scheduled yet. Effort: S is a few hours, M a day or two, L
more.

### Small

| Upgrade | Description | Effort |
|---|---|---|
| Failure messages | `ctx%set_message('file not found: x.dat')`. The message appears in the report, the trace and the SVG tooltip; today a failure is only a number. | S |
| Cooperative stop | `ctx%stop_requested()` lets long tasks notice that the run is stopping (after a failure under `FTASK_STOP_ALL`) and return early. `ctx%request_stop()` ends the run cleanly without counting as a failure. OpenMP can't kill a running task, so stopping has to be cooperative. | S |
| Retries | `add_task(..., retries=3)` reruns a failed task, with `ctx%attempt()` available to it. For flaky I/O or network steps. | S |
| Queue time and utilization | Record when each task became ready as well as when it started. The report then shows how long tasks waited for a thread and how busy each thread was, which tells whether more threads would help. | S |
| Critical path | From the last run's durations, find the longest chain of dependent tasks. Report it and the best possible speedup (total task time / critical path), and highlight it in the SVG. | S–M |

### Medium

| Upgrade | Description | Effort |
|---|---|---|
| Nested graphs use the whole thread team | A graph run inside a task gets one thread today, because OpenMP nesting is off by default. If `execute` detects that it is already in a parallel region, it could add its tasks to the current team and wait for them. A coarse task could then fan out fine-grained work across all threads. This is also the two-level structure a cluster version would need. | M |
| Resource limits | Tag tasks with resources, e.g. `add_task(..., resource='disk')` with `g%set_limit('disk', 2)`: at most two "disk" tasks run at once. A limit of 1 means one at a time, for libraries that aren't thread-safe. A ready task whose resource is fully in use waits in a queue and starts when one frees up. | M |
| Run a subset | `execute(..., targets=[id])` runs only a task and its ancestors; another option reruns only the failed and skipped tasks after the problem is fixed. Caveat: tasks that sent data in the earlier run can't send it again without rerunning, because the graph keeps no data after a run. | M |
| Conditional branches | `ctx%skip_successors()`: for example, a check finds the output is up to date, so the rebuild below it is skipped. Needs a new status, such as "not needed", distinct from skipping after a failure. | M |
| Progress callback | A user procedure called when each task starts and finishes, for progress bars or live logging. It runs on worker threads, so it must be thread-safe. | S–M |
| Benchmarks | The cost per task (for example a million empty tasks) and how speedup grows with the number of threads, for the README and to catch performance regressions. | S–M |

### Large

| Upgrade | Description | Effort |
|---|---|---|
| Priorities | OpenMP's `priority` clause is only a hint, and libgomp ignores it unless `OMP_MAX_TASK_PRIORITY` is set before the program starts. Real control over the order (critical path first, user priorities, resource-aware choices) would mean replacing OpenMP's task queue with ftask's own worker threads and a priority queue. | L |
| Adding tasks during a run | A task creates new tasks, as in recursive divide-and-conquer or work discovered on the fly. Needs the graph's arrays to grow safely while other threads read them. | L |

Suggested order if these are taken up: failure messages and cooperative stop; queue time, utilization and
critical path; nested graphs using the whole team; resource limits.

### Beyond one machine

Running a graph across the nodes of a Slurm cluster was discussed and deferred. The two candidate approaches:
* An MPI runtime inside one job, with a central scheduler as in Dask, one MPI rank per node running OpenMP
  threads, and data serialized between ranks.
* ftask launching each task as its own Slurm job step, with data passed through files.
