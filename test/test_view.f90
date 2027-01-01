program test_view
    !! A grid that keeps the lines that did not change shows the same cells as
    !! one drawn anew, after each of many editing steps.
    use fortedit_doc
    use fortedit_view
    implicit none
    integer, parameter :: STEPS = 6000
    character(len=12), parameter :: WORDS(12) = [character(len=12) :: "word", "```", "# head", "*soft*", "`code`", &
        "$x^2$", "- item", "    ", "!$omp", "\begin{a}", "<!--", "call f('x')"]
    type(doc_t) :: d
    type(grid_t) :: kept
    type(palette_t) :: p
    real :: r(6)
    integer :: n, k, state(64), wrong, cols, rows
    character(len=8) :: query
    character(len=:), allocatable :: ghost

    state = 4711
    call random_seed(put=state)
    wrong = 0
    cols = 40
    rows = 14
    p = palette_for(.false.)
    query = ""
    ghost = ""
    call doc_new(d)
    do k = 1, 60
        call random_number(r)
        call doc_insert(d, trim(WORDS(1 + int(r(1) * 12))) // " " // repeat("lazy dog ", int(r(2) * 8.0)) // &
            trim(WORDS(1 + int(r(3) * 12))))
        call doc_newline(d)
    end do
    do n = 1, STEPS
        call random_number(r)
        select case (int(r(1) * 15))
        case (0, 1)
            call doc_insert(d, trim(WORDS(1 + int(r(2) * 12))) // merge(" ", achar(9), r(3) > 0.2))
        case (2)
            call doc_insert(d, achar(228 - 33) // achar(164) // achar(230) // achar(188) // achar(162)) ! a narrow and a wide one
        case (3)
            call doc_newline(d)
        case (4)
            call doc_backspace(d, r(2) > 0.5)
        case (5)
            if (r(2) > 0.7) call doc_delete_line(d)
        case (6, 7)
            call doc_move(d, 1 + int(r(2) * 6), r(3) > 0.6)
        case (8, 9)
            call doc_vertical(d, nint(8.0 * r(2) - 4.0), cols - 5, r(3) > 0.6)
        case (10)
            call doc_page(d, merge(rows, -rows, r(2) > 0.5), cols - 5, r(3) > 0.8)
        case (11)
            if (r(2) > 0.5) call doc_undo(d)
            if (r(2) < 0.3) call doc_redo(d)
        case (12)
            query = merge("lazy", "    ", r(2) > 0.7)
            ghost = ""
            if (r(3) > 0.7) ghost = "more" // achar(10) // "lines"
        case (13)
            p = palette_for(r(2) > 0.9)
            if (r(3) > 0.9) cols = 30 + int(r(4) * 30.0)
            if (r(3) < 0.1) rows = 10 + int(r(4) * 10.0)
        case (14)
            if (r(2) > 0.8) then
                d%markdown = r(3) < 0.5
                d%latex = r(3) > 0.5 .and. r(3) < 0.7
                d%fortran = r(3) > 0.7
                d%valid = 0
            end if
        end select
        call compare()
    end do
    if (wrong > 0) then
        print "(i0, a)", wrong, " grids differ from those drawn anew"
        error stop 1
    end if
    print "(i0, a)", STEPS, " grids as if drawn anew"

contains

    subroutine compare()
        type(grid_t) :: fresh
        call draw(kept)
        call draw(fresh)
        if (any(kept%cp /= fresh%cp) .or. any(kept%fg /= fresh%fg) .or. any(kept%bg /= fresh%bg) .or. &
            any(kept%attr /= fresh%attr) .or. any(kept%row_line /= fresh%row_line) .or. &
            any(kept%row_seg /= fresh%row_seg)) wrong = wrong + 1
    end subroutine compare

    subroutine draw(g)
        type(grid_t), intent(inout) :: g
        call grid_alloc(g, cols, rows, p)
        call draw_bar(g, 1, "", "", p, [character(len=8) :: "a.md"], 1)
        call draw_text(g, d, p, 2, rows - 2, .true., trim(query), ghost, 0)
        call draw_bar(g, rows, "a.md", "Ln 1", p)
    end subroutine draw

end program test_view
