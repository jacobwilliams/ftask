!*******************************************************************************
!>
!  Reports of a run: a text table, a Graphviz graph colored by status, and
!  a Chrome trace (JSON) with one row per thread.

    submodule (ftask_graph_module) ftask_report

    use dag_module, only: dag

    implicit none

    contains
!*******************************************************************************

!*******************************************************************************
!>
!  Write a table of the last run: one row per task, then a summary.

    module subroutine print_report(me, unit)

    class(task_graph),intent(in) :: me
    integer,intent(in),optional :: unit

    integer :: iunit
    integer(ip) :: i, s
    integer(ip),dimension(FTASK_PENDING:FTASK_SKIPPED) :: counts
    real(wp) :: busy
    type(task_record) :: r
    character(len=24) :: name

    iunit = output_unit
    if (present(unit)) iunit = unit

    name = 'label'
    write(iunit,'(A6,1X,A24,1X,A8,1X,A6,1X,3(A12,1X),A6)') &
        'id', name, 'status', 'thread', 'start (s)', 'end (s)', 'duration (s)', 'istat'

    counts = 0_ip
    busy = 0.0_wp
    do i = 1, me%n
        r = me%record(i)
        name = me%nodes(i)%label   ! left-aligned, padded or cut to 24 characters
        if (len(me%nodes(i)%label) > len(name)) name(len(name)-2:) = '...'
        write(iunit,'(I6,1X,A24,1X,A8,1X,I6,1X,3(F12.6,1X),I6)') &
            i, name, status_name(r%status), r%thread, &
            r%t_start, r%t_end, r%t_end - r%t_start, r%istat
        s = r%status
        if (s >= FTASK_PENDING .and. s <= FTASK_SKIPPED) counts(s) = counts(s) + 1_ip
        if (s == FTASK_DONE .or. s == FTASK_FAILED) busy = busy + (r%t_end - r%t_start)
    end do

    write(iunit,'(A)') ''
    write(iunit,'(A,I0,A,I0,A,I0,A,I0,A,I0,A)') &
        'tasks: ', me%n, ' (done ', counts(FTASK_DONE), ', failed ', counts(FTASK_FAILED), &
        ', skipped ', counts(FTASK_SKIPPED), ', not run ', counts(FTASK_PENDING), ')'
    write(iunit,'(A,I0)')      'threads:          ', me%num_threads
    write(iunit,'(A,F12.6,A)') 'wall time:     ', me%wall_time, ' s'
    write(iunit,'(A,F12.6,A)') 'time in tasks: ', busy, ' s'
    if (me%wall_time > 0.0_wp) &
        write(iunit,'(A,F12.3)') 'parallelism:   ', busy / me%wall_time

    end subroutine print_report
!*******************************************************************************

!*******************************************************************************
!>
!  Write the graph in Graphviz dot format, with tasks colored by their
!  status in the last run. Arrows point from a task to the tasks that
!  depend on it.

    module subroutine save_graphviz(me, filename, rankdir, istat)

    class(task_graph),intent(in) :: me
    character(len=*),intent(in) :: filename
    character(len=*),intent(in),optional :: rankdir
    integer(ip),intent(out),optional :: istat

    type(dag) :: d
    integer(ip) :: i, j, ndeps
    integer :: iunit, iostat
    character(len=:),allocatable :: str

    if (me%n == 0_ip) then
        ! daglib does not allow an empty graph
        str = 'digraph G {'//new_line('a')//'}'
    else
        call d%set_vertices(me%n)
        do i = 1, me%n
            call d%set_vertex_info(i, label=escape(me%nodes(i)%label, '"'), &
                                   attributes=node_attributes(me%status(i)))
            ndeps = size(me%nodes(i)%deps, kind=ip)
            if (ndeps > 0_ip) then
                ! daglib draws an edge from a task to each of its dependencies.
                ! With rankdir=BT those point up, so tasks with no dependencies
                ! are at the top; dir=back puts the arrowhead on the dependent task.
                call d%set_edges(i, me%nodes(i)%deps, attributes=[('dir=back', j=1_ip, ndeps)])
            end if
        end do
        if (present(rankdir)) then
            str = d%generate_digraph(rankdir=rankdir)
        else
            str = d%generate_digraph(rankdir='BT')
        end if
        call d%destroy()
    end if

    open(newunit=iunit, file=filename, status='replace', action='write', iostat=iostat)
    if (iostat == 0) then
        write(iunit,'(A)',iostat=iostat) str
        close(iunit)
    end if
    if (present(istat)) istat = merge(FTASK_OK, FTASK_ERR_INVALID_ARGUMENT, iostat == 0)

    contains

        pure function node_attributes(s) result(att)
        integer(ip),intent(in) :: s
        character(len=:),allocatable :: att
        character(len=:),allocatable :: color
        select case (s)
        case (FTASK_DONE);    color = 'palegreen'
        case (FTASK_FAILED);  color = 'salmon'
        case (FTASK_SKIPPED); color = 'lightgrey'
        case (FTASK_RUNNING); color = 'gold'
        case default;         color = 'white'
        end select
        att = 'shape=box,style="rounded,filled",fillcolor="'//color//'"'
        end function node_attributes

    end subroutine save_graphviz
!*******************************************************************************

!*******************************************************************************
!>
!  Write the last run in Chrome trace event format (JSON).
!  Each task that ran is a complete ("X") event on the row of its thread.

    module subroutine save_trace(me, filename, istat)

    class(task_graph),intent(in) :: me
    character(len=*),intent(in) :: filename
    integer(ip),intent(out),optional :: istat

    integer :: iunit, iostat
    integer(ip) :: i
    logical :: first
    type(task_record) :: r

    open(newunit=iunit, file=filename, status='replace', action='write', iostat=iostat)
    if (iostat == 0) then
        write(iunit,'(A)') '{"displayTimeUnit": "ms", "traceEvents": ['
        first = .true.
        do i = 1, me%n
            r = me%record(i)
            if (r%thread < 0) cycle  ! never started
            if (.not. first) write(iunit,'(A)') ','
            first = .false.
            write(iunit,'(A)',advance='no') &
                '{"name": "'//escape(escape(me%nodes(i)%label, '\'), '"')//'", '// &
                '"cat": "'//status_name(r%status)//'", "ph": "X", '// &
                '"ts": '//json_number(1.0e6_wp*r%t_start)//', '// &          ! microseconds
                '"dur": '//json_number(1.0e6_wp*(r%t_end - r%t_start))//', '// &
                '"pid": 1, "tid": '//integer_to_string(int(r%thread, ip))//', '// &
                '"args": {"id": '//integer_to_string(i)//', "status": "'//status_name(r%status)// &
                '", "istat": '//integer_to_string(r%istat)//'}}'
        end do
        write(iunit,'(A)') ''
        write(iunit,'(A)') ']}'
        close(iunit)
    end if
    if (present(istat)) istat = merge(FTASK_OK, FTASK_ERR_INVALID_ARGUMENT, iostat == 0)

    end subroutine save_trace
!*******************************************************************************

!*******************************************************************************
!>
!  A real number as a JSON number, with 3 decimals. (The `F0.d` edit
!  descriptor can omit the leading zero, as in `.500`, which is not JSON.)

    pure function json_number(x) result(str)

    real(wp),intent(in) :: x
    character(len=:),allocatable :: str

    character(len=64) :: buffer

    write(buffer,'(F0.3)') x
    str = trim(adjustl(buffer))
    if (str(1:1) == '.') then
        str = '0'//str
    else if (str(1:2) == '-.') then
        str = '-0'//str(2:)
    end if

    end function json_number
!*******************************************************************************

!*******************************************************************************
!>
!  Put a backslash before every occurrence of character `c` in `str`.

    pure function escape(str, c) result(res)

    character(len=*),intent(in) :: str
    character(len=1),intent(in) :: c
    character(len=:),allocatable :: res

    integer :: k

    res = ''
    do k = 1, len(str)
        if (str(k:k) == c) res = res//'\'
        res = res//str(k:k)
    end do

    end function escape
!*******************************************************************************

    end submodule ftask_report
!*******************************************************************************
