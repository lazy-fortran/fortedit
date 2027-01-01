module fortedit_view
    !! The editor drawn into a grid of character cells: a tab bar, the text
    !! with line numbers and Markdown colours, and a status line. The same
    !! cells appear in a window and in a terminal.
    use iso_fortran_env, only: int32
    use fortui, only: ui_rgba, CELL_BOLD, CELL_ITALIC, CELL_UNDERLINE, CELL_STRIKE, CELL_WIDE, &
        CELL_CONT
    use fortui_frame, only: CELL_CURSOR, CELL_BAR
    use fortedit_buffer, only: utf8_next, utf8_decode
    use fortedit_markdown
    use fortedit_fortran, only: fortran_line
    use fortedit_latex, only: latex_line
    use fortedit_doc
    implicit none
    private

    public :: palette_t, palette_for, grid_t, grid_alloc, draw_text, draw_bar, gutter_width, &
        block_cursor

    type :: palette_t
        integer(int32) :: bg, fg, gutter, gutter_bg, line_bg, sel_bg, find_bg, bar_bg, bar_fg, &
            tab_bg, tab_active_bg, tab_fg, tab_active_fg, accent, warn
        integer(int32) :: cls_fg(0:MD_CLASSES - 1), ghost_fg
        integer :: cls_attr(0:MD_CLASSES - 1)
    end type palette_t

    type :: shown_t
        !! A line that the rows from here on show, one without cursor, selection
        !! and matches. While it stays the same they need no second look.
        integer :: rows = 0 ! 0: none
        integer :: line = 0, language = 0
        type(md_state_t) :: before
        character(len=:), allocatable :: text
    end type shown_t

    type :: grid_t
        !! Cells row by row from the top, and which line and segment each
        !! screen row shows (0 for rows below the text).
        integer :: cols = 0, rows = 0
        integer(int32), allocatable :: cp(:), fg(:), bg(:), attr(:)
        integer, allocatable :: row_line(:), row_seg(:)
        ! Columns where each tab's label starts and ends on the tab bar, and
        ! each button on the status line.
        integer, allocatable :: tab_from(:), tab_to(:), button_from(:), button_to(:)
        type(shown_t), allocatable, private :: shown(:) ! by the first row
        type(palette_t), private :: pal ! its colours
        integer, private :: gutter = 0
    end type grid_t

contains

    function palette_for(dark) result(p)
        logical, intent(in) :: dark
        type(palette_t) :: p
        p%cls_attr = 0
        if (dark) then
            p%bg = ui_rgba(31, 31, 34)
            p%fg = ui_rgba(214, 214, 210)
            p%gutter = ui_rgba(98, 100, 108)
            p%gutter_bg = p%bg
            p%line_bg = ui_rgba(40, 41, 46)
            p%sel_bg = ui_rgba(52, 78, 120)
            p%find_bg = ui_rgba(110, 90, 30)
            p%bar_bg = ui_rgba(44, 46, 52)
            p%bar_fg = ui_rgba(188, 190, 196)
            p%tab_bg = ui_rgba(38, 39, 44)
            p%tab_active_bg = p%bg
            p%tab_fg = ui_rgba(140, 142, 150)
            p%tab_active_fg = ui_rgba(236, 236, 232)
            p%accent = ui_rgba(110, 170, 255)
            p%warn = ui_rgba(240, 180, 90)
            p%ghost_fg = ui_rgba(112, 116, 126)
            p%cls_fg = p%fg
            p%cls_fg(MD_HEADING) = ui_rgba(130, 180, 255)
            p%cls_fg(MD_MARK) = ui_rgba(90, 130, 200)
            p%cls_fg(MD_EMPH) = ui_rgba(220, 200, 160)
            p%cls_fg(MD_STRONG) = ui_rgba(240, 210, 150)
            p%cls_fg(MD_CODE) = ui_rgba(150, 210, 150)
            p%cls_fg(MD_FENCE) = ui_rgba(110, 150, 110)
            p%cls_fg(MD_BLOCK) = ui_rgba(160, 200, 160)
            p%cls_fg(MD_LINK) = ui_rgba(120, 190, 230)
            p%cls_fg(MD_URL) = ui_rgba(110, 120, 140)
            p%cls_fg(MD_LIST) = ui_rgba(230, 150, 90)
            p%cls_fg(MD_QUOTE) = ui_rgba(150, 150, 160)
            p%cls_fg(MD_RULE) = ui_rgba(110, 112, 120)
            p%cls_fg(MD_HTML) = ui_rgba(200, 140, 190)
            p%cls_fg(MD_MATH) = ui_rgba(210, 160, 230)
            p%cls_fg(MD_META) = ui_rgba(140, 150, 170)
            p%cls_fg(MD_TABLE) = ui_rgba(120, 125, 135)
            p%cls_fg(MD_STRIKE) = ui_rgba(130, 130, 135)
            p%cls_fg(MD_ESCAPE) = ui_rgba(130, 130, 140)
            p%cls_fg(MD_COMMENT) = ui_rgba(110, 115, 125)
        else
            p%bg = ui_rgba(252, 252, 250)
            p%fg = ui_rgba(36, 36, 40)
            p%gutter = ui_rgba(160, 162, 168)
            p%gutter_bg = p%bg
            p%line_bg = ui_rgba(242, 243, 246)
            p%sel_bg = ui_rgba(190, 214, 250)
            p%find_bg = ui_rgba(250, 226, 140)
            p%bar_bg = ui_rgba(232, 233, 236)
            p%bar_fg = ui_rgba(70, 72, 80)
            p%tab_bg = ui_rgba(236, 237, 240)
            p%tab_active_bg = p%bg
            p%tab_fg = ui_rgba(120, 122, 130)
            p%tab_active_fg = ui_rgba(20, 20, 24)
            p%accent = ui_rgba(30, 100, 210)
            p%warn = ui_rgba(170, 100, 0)
            p%ghost_fg = ui_rgba(150, 153, 162)
            p%cls_fg = p%fg
            p%cls_fg(MD_HEADING) = ui_rgba(20, 80, 170)
            p%cls_fg(MD_MARK) = ui_rgba(90, 130, 200)
            p%cls_fg(MD_EMPH) = ui_rgba(120, 80, 20)
            p%cls_fg(MD_STRONG) = ui_rgba(110, 60, 0)
            p%cls_fg(MD_CODE) = ui_rgba(30, 120, 50)
            p%cls_fg(MD_FENCE) = ui_rgba(100, 140, 100)
            p%cls_fg(MD_BLOCK) = ui_rgba(40, 110, 60)
            p%cls_fg(MD_LINK) = ui_rgba(10, 100, 170)
            p%cls_fg(MD_URL) = ui_rgba(120, 125, 140)
            p%cls_fg(MD_LIST) = ui_rgba(190, 90, 20)
            p%cls_fg(MD_QUOTE) = ui_rgba(110, 110, 120)
            p%cls_fg(MD_RULE) = ui_rgba(150, 152, 160)
            p%cls_fg(MD_HTML) = ui_rgba(150, 60, 140)
            p%cls_fg(MD_MATH) = ui_rgba(120, 50, 160)
            p%cls_fg(MD_META) = ui_rgba(100, 110, 130)
            p%cls_fg(MD_TABLE) = ui_rgba(140, 145, 155)
            p%cls_fg(MD_STRIKE) = ui_rgba(140, 140, 145)
            p%cls_fg(MD_ESCAPE) = ui_rgba(140, 140, 150)
            p%cls_fg(MD_COMMENT) = ui_rgba(140, 145, 155)
        end if
        p%cls_attr(MD_HEADING) = CELL_BOLD
        p%cls_attr(MD_MARK) = CELL_BOLD
        p%cls_attr(MD_STRONG) = CELL_BOLD
        p%cls_attr(MD_EMPH) = CELL_ITALIC
        p%cls_attr(MD_LINK) = CELL_UNDERLINE
        p%cls_attr(MD_STRIKE) = CELL_STRIKE
        p%cls_attr(MD_QUOTE) = CELL_ITALIC
        p%cls_attr(MD_COMMENT) = CELL_ITALIC
    end function palette_for

    subroutine grid_alloc(g, cols, rows, p)
        !! A grid of this size. One that has it already keeps its cells, which
        !! draw_bar and draw_text then replace.
        type(grid_t), intent(inout) :: g
        integer, intent(in) :: cols, rows
        type(palette_t), intent(in) :: p
        if (allocated(g%cp)) then
            if (g%cols == cols .and. size(g%cp) == cols * rows) return
            deallocate(g%cp, g%fg, g%bg, g%attr, g%row_line, g%row_seg, g%shown)
        end if
        allocate(g%shown(rows))
        g%pal = p
        g%cols = cols
        g%rows = rows
        allocate(g%cp(cols * rows), g%fg(cols * rows), g%bg(cols * rows), g%attr(cols * rows))
        allocate(g%row_line(rows), g%row_seg(rows))
        g%cp = 32
        g%fg = p%fg
        g%bg = p%bg
        g%attr = 0
        g%row_line = 0
        g%row_seg = 0
    end subroutine grid_alloc

    pure integer function gutter_width(nlines) result(w)
        !! Columns of the line numbers with a space either side.
        integer, intent(in) :: nlines
        w = max(3, int(log10(real(max(1, nlines)))) + 1) + 2
    end function gutter_width

    subroutine put(g, row, col, text, fg, bg, attr, upto)
        !! Write UTF-8 `text` from column `col` (from 0) of `row` (from 1), not
        !! past column `upto`.
        type(grid_t), intent(inout) :: g
        integer, intent(in) :: row, col
        character(*), intent(in) :: text
        integer(int32), intent(in) :: fg, bg
        integer, intent(in) :: attr
        integer, intent(in), optional :: upto
        integer :: i, c, k, w, last
        last = g%cols - 1
        if (present(upto)) last = min(last, upto)
        c = col
        i = 1
        do while (i <= len(text) .and. c <= last)
            w = cell_width(utf8_decode(text, i))
            if (c + w - 1 > last) exit
            k = (row - 1) * g%cols + c + 1
            g%cp(k) = utf8_decode(text, i)
            g%fg(k) = fg
            g%bg(k) = bg
            g%attr(k) = attr
            if (w == 2) then
                g%attr(k) = ior(attr, CELL_WIDE)
                g%cp(k + 1) = 0
                g%fg(k + 1) = fg
                g%bg(k + 1) = bg
                g%attr(k + 1) = ior(attr, CELL_CONT)
            end if
            c = c + w
            i = utf8_next(text, i)
        end do
    end subroutine put

    subroutine fill_row(g, row, bg, fg)
        type(grid_t), intent(inout) :: g
        integer, intent(in) :: row
        integer(int32), intent(in) :: bg, fg
        integer :: a
        a = (row - 1) * g%cols
        g%cp(a + 1:a + g%cols) = 32
        g%bg(a + 1:a + g%cols) = bg
        g%fg(a + 1:a + g%cols) = fg
        g%attr(a + 1:a + g%cols) = 0
    end subroutine fill_row

    subroutine draw_text(g, d, p, row0, nrows, focused, query, ghost, outdent)
        !! The document's text on rows row0 .. row0+nrows-1, with the cursor,
        !! the selection and the matches of `query`. The suggestion `ghost`
        !! appears at the cursor as if it were text.
        type(grid_t), intent(inout) :: g
        type(doc_t), intent(inout) :: d
        type(palette_t), intent(in) :: p
        integer, intent(in) :: row0, nrows
        logical, intent(in) :: focused
        character(*), intent(in) :: query, ghost
        integer, intent(in) :: outdent !! columns it begins left of the cursor
        integer, allocatable :: starts(:), cls(:)
        type(md_state_t) :: st
        integer :: gw, w, l, seg, n, row, i, last, x, cw, k, cp, j, lo(2), hi(2), q
        integer :: from, to, real_rows, cursor_at
        logical :: in_sel, cursor_line
        integer(int32) :: bg
        character(len=:), allocatable :: num, hay, needle, s
        logical :: fold, is_plain
        integer :: language, first_row

        gw = gutter_width(d%b%n)
        w = max(1, g%cols - gw)
        call doc_follow(d, nrows, w)
        call order(d%anc, d%cur, lo, hi)
        ! States up to the last line that can be on screen.
        call doc_states(d, min(d%b%n, d%top(1) + nrows))
        fold = .false.
        needle = query
        if (len(query) > 0) then
            fold = lowercase(query) == query
        end if
        l = d%top(1)
        seg = d%top(2)
        row = row0
        if (g%gutter /= gw .or. .not. same_colours(g%pal, p)) g%shown%rows = 0
        g%gutter = gw
        g%pal = p
        language = merge(1, 0, d%markdown) + merge(2, 0, d%latex) + merge(4, 0, d%fortran) + merge(8, 0, d%fixed_form)
        do while (row < row0 + nrows)
            if (l > d%b%n) then
                g%shown(row)%rows = 0
                call fill_row(g, row, p%bg, p%fg)
                g%row_line(row) = 0
                g%row_seg(row) = 0
                row = row + 1
                cycle
            end if
            is_plain = seg == 1 .and. l /= d%cur(1) .and. len(needle) == 0 .and. &
                (all(lo == hi) .or. l < lo(1) .or. l > hi(1))
            if (is_plain) then
                if (is_shown()) then
                    row = row + g%shown(row)%rows
                    l = l + 1
                    cycle
                end if
            end if
            first_row = row
            block
                s = d%b%lines(l)%s
                allocate(cls(max(1, len(s))))
                cls = MD_TEXT
                if (d%markdown) then
                    st = d%states(l)
                    call md_line(s, l == 1, st, cls)
                else if (d%latex) then
                    st = d%states(l)
                    call latex_line(s, st, cls)
                else if (d%fortran) then
                    call fortran_line(s, d%fixed_form, cls)
                end if
                ! Matches of the search on this line, marked in `cls` as -1.
                if (len(needle) > 0) then
                    if (fold) then
                        hay = lowercase(s)
                    else
                        hay = s
                    end if
                    q = 1
                    do
                        if (q > len(hay)) exit
                        j = index(hay(q:), needle)
                        if (j == 0) exit
                        j = q + j - 1
                        cls(j:j + len(needle) - 1) = -1 - cls(j:j + len(needle) - 1)
                        q = j + len(needle)
                    end do
                end if
                cursor_line = l == d%cur(1)
                ! The first line of the suggestion, bytes from .. to of `s`.
                from = 1
                to = 0
                cursor_at = 0
                if (cursor_line .and. len(ghost) > 0) then
                    call doc_segments(s, w, starts, real_rows)
                    from = d%cur(2) - outdent
                    to = from - 1 + scan(ghost // achar(10), achar(10)) - 1
                    s = s(:from - 1) // ghost(:to - from + 1) // &
                        repeat(" ", max(0, d%cur(2) - to)) // s(d%cur(2):)
                    if (outdent > 0) to = max(to, d%cur(2))
                    if (to < from) s = d%b%lines(l)%s
                    if (to >= from) cls = [cls(:from - 1), spread(MD_TEXT, 1, to - from + 1), &
                        cls(d%cur(2):)]
                end if
                call doc_segments(s, w, starts, n)
                if (.not. (cursor_line .and. len(ghost) > 0)) real_rows = n
                do while (seg <= n .and. row < row0 + nrows)
                    bg = p%bg
                    if (cursor_line .and. .not. doc_has_selection(d)) bg = p%line_bg
                    g%shown(row)%rows = 0
                    call fill_row(g, row, bg, p%fg)
                    g%row_line(row) = l
                    g%row_seg(row) = min(seg, real_rows)
                    if (seg == 1) then
                        num = itoa(l)
                        call put(g, row, gw - 1 - len(num), num, &
                            merge(p%fg, p%gutter, cursor_line), bg, 0)
                    end if
                    i = starts(seg)
                    last = len(s) + 1
                    if (seg < n) last = starts(seg + 1)
                    x = 0
                    do while (i < last)
                        cp = utf8_decode(s, i)
                        if (s(i:i) == achar(9)) then
                            cw = 4 - modulo(x, 4)
                            cp = 32
                        else
                            cw = cell_width(cp)
                        end if
                        if (gw + x + cw > g%cols) exit
                        k = (row - 1) * g%cols + gw + x + 1
                        in_sel = after(l, i, lo) .and. .not. after(l, i, hi)
                        call cell(k, cp, cw, cls(i), in_sel, bg)
                        if (i >= from .and. i <= to) g%fg(k) = p%ghost_fg
                        if (i == d%cur(2) .and. to >= from .and. cursor_line) cursor_at = k
                        x = x + cw
                        i = utf8_next(s, i)
                    end do
                    ! Selected line ends show as one selected cell.
                    if (lo(1) /= hi(1) .and. l >= lo(1) .and. l < hi(1) .and. seg == n .and. &
                        gw + x < g%cols) g%bg((row - 1) * g%cols + gw + x + 1) = p%sel_bg
                    if (cursor_line .and. to < from) then
                        call cursor_cell(row, seg)
                    else if (cursor_at > 0) then
                        call mark_cursor(cursor_at)
                        cursor_at = 0
                    end if
                    seg = seg + 1
                    row = row + 1
                end do
                deallocate(cls)
                if (cursor_line) call ghost_rows()
                if (is_plain .and. seg > n) then ! all of it
                    associate (kept => g%shown(first_row))
                        kept%rows = n
                        kept%line = l
                        kept%language = language
                        kept%before = state_before()
                        kept%text = s
                    end associate
                end if
            end block
            l = l + 1
            seg = 1
        end do
    contains
        logical function is_shown()
            !! Line l, a plain one, is what the rows from `row` on show already.
            type(md_state_t) :: before
            is_shown = .false.
            associate (kept => g%shown(row))
                if (kept%rows == 0 .or. kept%line /= l .or. kept%language /= language) return
                if (row + kept%rows > row0 + nrows) return
                if (len(kept%text) /= len(d%b%lines(l)%s)) return
                before = state_before()
                if (kept%before%kind /= before%kind .or. kept%before%fence /= before%fence .or. &
                    kept%before%fence_len /= before%fence_len) return
                is_shown = kept%text == d%b%lines(l)%s
            end associate
        end function is_shown

        function state_before() result(before)
            type(md_state_t) :: before
            if (d%markdown .or. d%latex) before = d%states(l)
        end function state_before

        subroutine cell(k, cp, cw, c, in_sel, line_bg)
            integer, intent(in) :: k, cp, cw, c
            logical, intent(in) :: in_sel
            integer(int32), intent(in) :: line_bg
            integer :: cc, m
            logical :: found
            found = c < 0
            cc = c
            if (found) cc = -1 - c
            g%cp(k) = cp
            g%fg(k) = p%cls_fg(cc)
            g%attr(k) = p%cls_attr(cc)
            g%bg(k) = line_bg
            if (found) g%bg(k) = p%find_bg
            if (in_sel) g%bg(k) = p%sel_bg
            if (cw == 2) then
                g%attr(k) = ior(g%attr(k), CELL_WIDE)
                g%cp(k + 1) = 0
                g%fg(k + 1) = g%fg(k)
                g%bg(k + 1) = g%bg(k)
                g%attr(k + 1) = ior(g%attr(k), CELL_CONT)
            else if (cw > 2) then
                do m = 1, cw - 1
                    g%cp(k + m) = 32
                    g%bg(k + m) = g%bg(k)
                end do
            end if
        end subroutine cell

        subroutine cursor_cell(row, seg)
            integer, intent(in) :: row, seg
            integer :: cseg, cx
            call doc_cursor_row(d, d%cur, w, cseg, cx)
            if (cseg /= seg) return
            if (gw + cx >= g%cols) cx = g%cols - gw - 1
            call mark_cursor((row - 1) * g%cols + gw + cx + 1)
        end subroutine cursor_cell

        subroutine mark_cursor(k)
            integer, intent(in) :: k
            g%attr(k) = ior(g%attr(k), CELL_CURSOR)
            if (focused) then
                g%attr(k) = ior(g%attr(k), CELL_BAR)
                g%fg(k) = p%accent
            else
                g%attr(k) = ior(g%attr(k), CELL_UNDERLINE)
            end if
        end subroutine mark_cursor

        subroutine ghost_rows()
            !! The other lines of the suggestion, one row each, without numbers.
            integer :: a, b
            a = index(ghost, achar(10)) + 1
            if (a == 1) return
            do while (row < row0 + nrows)
                b = index(ghost(a:), achar(10))
                g%shown(row)%rows = 0
                call fill_row(g, row, p%bg, p%ghost_fg)
                g%row_line(row) = l
                g%row_seg(row) = real_rows
                if (b == 0) then
                    call put(g, row, gw, detabbed(ghost(a:)), p%ghost_fg, p%bg, 0)
                else
                    call put(g, row, gw, detabbed(ghost(a:a + b - 2)), p%ghost_fg, p%bg, 0)
                end if
                row = row + 1
                if (b == 0) return
                a = a + b
            end do
        end subroutine ghost_rows
    end subroutine draw_text

    pure logical function same_colours(a, b)
        type(palette_t), intent(in) :: a, b
        !! Of plain lines.
        same_colours = a%bg == b%bg .and. a%fg == b%fg .and. a%gutter == b%gutter .and. &
            all(a%cls_fg == b%cls_fg) .and. all(a%cls_attr == b%cls_attr)
    end function same_colours

    subroutine block_cursor(g, p)
        !! For a terminal, which has no bar between cells: the cell of the cursor
        !! filled. An underlined one belongs to text without the focus.
        type(grid_t), intent(inout) :: g
        type(palette_t), intent(in) :: p
        logical :: here(size(g%attr))
        here = iand(g%attr, CELL_CURSOR) /= 0 .and. &
            (iand(g%attr, CELL_BAR) /= 0 .or. iand(g%attr, CELL_UNDERLINE) == 0)
        where (here)
            g%fg = p%bg
            g%bg = p%accent
        end where
    end subroutine block_cursor

    pure function detabbed(s) result(t)
        !! `s` with its tabs as four blanks.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: i
        t = ""
        do i = 1, len(s)
            if (s(i:i) == achar(9)) then
                t = t // repeat(" ", 4 - modulo(len(t), 4))
            else
                t = t // s(i:i)
            end if
        end do
    end function detabbed

    pure logical function after(l, c, p)
        !! (l, c) is at or after position p.
        integer, intent(in) :: l, c, p(2)
        after = l > p(1) .or. (l == p(1) .and. c >= p(2))
    end function after

    pure subroutine order(a, b, lo, hi)
        integer, intent(in) :: a(2), b(2)
        integer, intent(out) :: lo(2), hi(2)
        if (a(1) < b(1) .or. (a(1) == b(1) .and. a(2) <= b(2))) then
            lo = a
            hi = b
        else
            lo = b
            hi = a
        end if
    end subroutine order

    subroutine draw_bar(g, row, left, right, p, tabs, active, buttons)
        !! The status line on `row` (text left and right, then `buttons` at the
        !! right edge), or with `tabs` the tab bar with tab `active` raised.
        type(grid_t), intent(inout) :: g
        integer, intent(in) :: row
        character(*), intent(in) :: left, right
        type(palette_t), intent(in) :: p
        character(*), intent(in), optional :: tabs(:), buttons(:)
        integer, intent(in), optional :: active
        integer :: k, col, wl, wb
        g%shown(row)%rows = 0
        if (present(tabs)) then
            call fill_row(g, row, p%tab_bg, p%tab_fg)
            if (allocated(g%tab_from)) deallocate(g%tab_from, g%tab_to)
            allocate(g%tab_from(size(tabs)), g%tab_to(size(tabs)))
            col = 0
            do k = 1, size(tabs)
                wl = text_width(trim(tabs(k))) + 2
                g%tab_from(k) = col
                g%tab_to(k) = col + wl - 1
                if (k == active) then
                    call put(g, row, col, repeat(" ", wl), p%tab_active_fg, p%tab_active_bg, 0)
                    call put(g, row, col + 1, trim(tabs(k)), p%tab_active_fg, p%tab_active_bg, &
                        CELL_BOLD)
                else
                    call put(g, row, col + 1, trim(tabs(k)), p%tab_fg, p%tab_bg, 0)
                end if
                col = col + wl
                if (col < g%cols) call put(g, row, col, " ", p%tab_fg, p%tab_bg, 0)
                col = col + 1
            end do
            return
        end if
        call fill_row(g, row, p%bar_bg, p%bar_fg)
        wb = 0
        if (allocated(g%button_from)) deallocate(g%button_from, g%button_to)
        if (present(buttons)) then
            allocate(g%button_from(size(buttons)), g%button_to(size(buttons)))
            do k = 1, size(buttons)
                wb = wb + text_width(trim(buttons(k))) + 3
            end do
            col = g%cols - wb
            do k = 1, size(buttons)
                wl = text_width(trim(buttons(k))) + 2
                g%button_from(k) = col
                g%button_to(k) = col + wl - 1
                call put(g, row, col, " " // trim(buttons(k)) // " ", p%tab_active_fg, &
                    p%tab_active_bg, CELL_BOLD)
                col = col + wl + 1
            end do
        end if
        wl = text_width(right)
        call put(g, row, 1, left, p%bar_fg, p%bar_bg, 0, g%cols - wl - wb - 3)
        if (g%cols - wl - wb - 1 > text_width(left) + 2) &
            call put(g, row, g%cols - wl - wb - 1, right, p%bar_fg, p%bar_bg, 0)
    end subroutine draw_bar

    integer function text_width(s) result(w)
        character(*), intent(in) :: s
        integer :: i
        w = 0
        i = 1
        do while (i <= len(s))
            w = w + cell_width(utf8_decode(s, i))
            i = utf8_next(s, i)
        end do
    end function text_width

    pure function lowercase(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        t = s
        do k = 1, len(s)
            c = iachar(s(k:k))
            if (c >= 65 .and. c <= 90) t(k:k) = achar(c + 32)
        end do
    end function lowercase

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module fortedit_view
