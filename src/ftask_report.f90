!*******************************************************************************
!>
!  Reports of a run: a text table, a drawing of the graph colored by status
!  (SVG, or DOT for Graphviz), and a Chrome trace (JSON) with one row per
!  thread.
!
!  The graph is laid out and drawn by fdot (https://github.com/jacobwilliams/fdot),
!  which ports the layout algorithm of Graphviz dot to Fortran.

    submodule (ftask_graph_module) ftask_report

    use fdot, only: graph_t, RANK_LR, RANK_RL, FDOT_OK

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
!  Draw the graph as an SVG image, with tasks colored by their status in the
!  last run. Arrows point from a task to the tasks that depend on it.

    module subroutine save_svg(me, filename, direction, istat)

    class(task_graph),intent(in) :: me
    character(len=*),intent(in) :: filename
    character(len=*),intent(in),optional :: direction
    integer(ip),intent(out),optional :: istat

    type(graph_t) :: drawing
    character(len=:),allocatable :: svg
    integer(ip) :: istat_
    integer :: stat

    call build_drawing(me, direction, drawing, istat_)
    if (istat_ == FTASK_OK) then
        if (me%n == 0_ip) then
            svg = '<svg xmlns="http://www.w3.org/2000/svg" width="0" height="0"></svg>'
        else
            call drawing%layout(stat)
            if (stat == FDOT_OK) then
                call drawing%write_svg(svg)
            else
                istat_ = FTASK_ERR_LAYOUT
            end if
        end if
    end if
    if (istat_ == FTASK_OK) call write_text_file(filename, svg, istat_)
    if (present(istat)) istat = istat_

    end subroutine save_svg
!*******************************************************************************

!*******************************************************************************
!>
!  Write the graph in the DOT language of Graphviz, with tasks colored by
!  their status in the last run. Render it with, for example,
!  `dot -Tpng graph.dot -o graph.png`.

    module subroutine save_dot(me, filename, direction, istat)

    class(task_graph),intent(in) :: me
    character(len=*),intent(in) :: filename
    character(len=*),intent(in),optional :: direction
    integer(ip),intent(out),optional :: istat

    type(graph_t) :: drawing
    character(len=:),allocatable :: text
    integer(ip) :: istat_

    call build_drawing(me, direction, drawing, istat_)
    if (istat_ == FTASK_OK) then
        call drawing%write_dot(text)
        call write_text_file(filename, text, istat_)
    end if
    if (present(istat)) istat = istat_

    end subroutine save_dot
!*******************************************************************************

!*******************************************************************************
!>
!  The task graph as an fdot graph: node `i` is task `i`, and there is an
!  edge from each dependency to the task that depends on it.

    subroutine build_drawing(me, direction, drawing, istat)

    class(task_graph),intent(in) :: me
    character(len=*),intent(in),optional :: direction  !! 'LR' (default) or 'RL'
    type(graph_t),intent(out) :: drawing
    integer(ip),intent(out) :: istat  !! `FTASK_OK` or `FTASK_ERR_INVALID_ARGUMENT`

    integer :: rank_direction, id
    integer(ip) :: i, k, d

    istat = FTASK_OK
    rank_direction = RANK_LR
    if (present(direction)) then
        select case (direction)
        case ('LR', 'lr'); rank_direction = RANK_LR
        case ('RL', 'rl'); rank_direction = RANK_RL
        case default
            istat = FTASK_ERR_INVALID_ARGUMENT
            return
        end select
    end if

    call drawing%initialize(direction=rank_direction)
    do i = 1, me%n
        call drawing%add_node(me%nodes(i)%label, id, fill=status_colour(me%status(i)))
    end do
    do i = 1, me%n
        do k = 1, size(me%nodes(i)%deps, kind=ip)
            d = me%nodes(i)%deps(k)
            if (d >= 1_ip .and. d <= me%n) call drawing%add_edge(int(d), int(i))
        end do
    end do

    end subroutine build_drawing
!*******************************************************************************

!*******************************************************************************
!>
!  Fill colour of a task with status `s`. The text of a node is white,
!  so the colours are dark.

    pure function status_colour(s) result(colour)

    integer(ip),intent(in) :: s
    character(len=:),allocatable :: colour

    select case (s)
    case (FTASK_DONE);    colour = '#1d7a55'  ! green
    case (FTASK_FAILED);  colour = '#c0392b'  ! red
    case (FTASK_SKIPPED); colour = '#8a93a5'  ! light grey
    case (FTASK_RUNNING); colour = '#a15c00'  ! amber
    case default;         colour = '#646d7e'  ! slate: not run yet
    end select

    end function status_colour
!*******************************************************************************

!*******************************************************************************
!>
!  Write `text` to a file, replacing it.

    subroutine write_text_file(filename, text, istat)

    character(len=*),intent(in) :: filename
    character(len=*),intent(in) :: text
    integer(ip),intent(out) :: istat  !! `FTASK_OK` or `FTASK_ERR_IO`

    integer :: iunit, iostat

    open(newunit=iunit, file=filename, status='replace', action='write', iostat=iostat)
    if (iostat == 0) then
        write(iunit,'(A)',iostat=iostat) text
        close(iunit)
    end if
    istat = merge(FTASK_OK, FTASK_ERR_IO, iostat == 0)

    end subroutine write_text_file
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
    if (present(istat)) istat = merge(FTASK_OK, FTASK_ERR_IO, iostat == 0)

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
