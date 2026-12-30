module fortedit_doc
    !! An open document: buffer, cursor and selection, scroll position and
    !! highlighting states, with the editing commands that work on it. Lines
    !! wrap at the width of the view, so vertical movement and scrolling go by
    !! screen rows.
    use fortedit_buffer
    use fortedit_markdown, only: md_state_t, md_line
    use fortedit_fortran, only: is_fortran, is_fixed_form
    use fortedit_latex, only: is_latex, latex_line
    use fortedit_format, only: format_end, format_all, indentation_of, LINE_LENGTH
    implicit none
    private

    public :: doc_t, doc_open, doc_new, doc_insert, doc_drop, doc_backspace, doc_delete_forward, &
        doc_newline, doc_move, doc_vertical, doc_page, doc_select_all, doc_selection, &
        doc_has_selection, doc_is_selected, doc_delete_selection, doc_indent, doc_undo, doc_redo, doc_find, &
        doc_delete_line, doc_select_line, doc_select_word, doc_segments, doc_cursor_row, &
        doc_byte_at, doc_scroll, doc_follow, doc_states, doc_title, doc_goto, doc_line_width, &
        cell_width, TAB_WIDTH, doc_set_language, doc_fit, doc_format, doc_is_formatted, doc_indentation, text_behind
    integer, parameter, public :: MOVE_LEFT = 1, MOVE_RIGHT = 2, MOVE_WORD_LEFT = 3, &
        MOVE_WORD_RIGHT = 4, MOVE_HOME = 5, MOVE_END = 6, MOVE_DOC_START = 7, MOVE_DOC_END = 8
    integer, parameter :: TAB_WIDTH = 4
    integer, parameter :: LAST_OTHER = 0, LAST_TYPE = 1, LAST_ERASE = 2

    type :: doc_t
        type(buffer_t) :: b
        integer :: cur(2) = [1, 1], anc(2) = [1, 1]
        ! Screen column the cursor keeps on vertical moves, -1 when unset.
        integer :: want_x = -1
        ! First shown screen row: line and wrapped segment of it.
        integer :: top(2) = [1, 1]
        ! Highlighting state before each line, valid up to line `valid`.
        type(md_state_t), allocatable :: states(:)
        integer :: valid = 0
        logical :: markdown = .true., fortran = .false., fixed_form = .false., latex = .false.
        integer :: last = LAST_OTHER
        character(len=:), allocatable :: name
    end type doc_t

contains

    ! --- opening ----------------------------------------------------------------------------------

    subroutine doc_open(d, path, ok)
        type(doc_t), intent(out) :: d
        character(*), intent(in) :: path
        logical, intent(out) :: ok
        call buf_load(d%b, path, ok)
        d%name = basename(path)
        call doc_set_language(d, path)
        allocate(d%states(64))
    end subroutine doc_open

    subroutine doc_new(d, text)
        type(doc_t), intent(out) :: d
        character(*), intent(in), optional :: text
        call buf_init(d%b, text)
        d%name = "untitled"
        d%markdown = .true.
        allocate(d%states(64))
    end subroutine doc_new

    function doc_title(d) result(t)
        type(doc_t), intent(in) :: d
        character(len=:), allocatable :: t
        t = d%name
        if (buf_dirty(d%b)) t = t // " *"
    end function doc_title

    pure function basename(path) result(name)
        character(*), intent(in) :: path
        character(len=:), allocatable :: name
        integer :: k
        k = index(path, "/", back=.true.)
        name = path(k + 1:)
    end function basename

    subroutine doc_set_language(d, path)
        type(doc_t), intent(inout) :: d
        character(*), intent(in) :: path
        d%markdown = is_markdown(path)
        d%fortran = is_fortran(path)
        d%latex = is_latex(path)
        d%valid = 0
        d%fixed_form = is_fixed_form(path)
    end subroutine doc_set_language

    pure logical function is_markdown(path)
        character(*), intent(in) :: path
        character(len=:), allocatable :: ext
        integer :: k
        k = index(path, ".", back=.true.)
        ext = ""
        if (k > index(path, "/", back=.true.)) ext = lower(path(k + 1:))
        is_markdown = ext == "md" .or. ext == "markdown" .or. ext == "mdx" .or. ext == "mkd" &
            .or. ext == "txt" .or. len(ext) == 0
    end function is_markdown

    pure function lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        t = s
        do k = 1, len(s)
            c = iachar(s(k:k))
            if (c >= 65 .and. c <= 90) t(k:k) = achar(c + 32)
        end do
    end function lower

    ! --- highlighting states ---------------------------------------------------------------------

    subroutine doc_states(d, upto)
        !! Make the state before each line valid up to line `upto`.
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: upto
        type(md_state_t), allocatable :: grown(:)
        type(md_state_t) :: st
        integer, allocatable :: cls(:)
        integer :: l, last
        last = min(upto, d%b%n)
        if (size(d%states) < d%b%n + 1) then
            allocate(grown(2 * (d%b%n + 1)))
            grown(1:size(d%states)) = d%states
            call move_alloc(grown, d%states)
        end if
        if (d%valid < 1) then
            d%states(1) = md_state_t()
            d%valid = 1
        end if
        do l = d%valid, last - 1
            st = d%states(l)
            allocate(cls(max(1, len(d%b%lines(l)%s))))
            if (d%latex) then
                call latex_line(d%b%lines(l)%s, st, cls)
            else
                call md_line(d%b%lines(l)%s, l == 1, st, cls)
            end if
            deallocate(cls)
            d%states(l + 1) = st
        end do
        d%valid = max(d%valid, last)
    end subroutine doc_states

    subroutine touched(d, l)
        !! Line `l` changed: states after it are stale.
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: l
        d%valid = min(d%valid, l)
    end subroutine touched

    ! --- selection -------------------------------------------------------------------------------

    pure logical function doc_has_selection(d)
        type(doc_t), intent(in) :: d
        doc_has_selection = any(d%cur /= d%anc)
    end function doc_has_selection

    pure logical function doc_is_selected(d, place)
        type(doc_t), intent(in) :: d
        integer, intent(in) :: place(2)
        integer :: lo(2), hi(2)
        call ordered(d, lo, hi)
        doc_is_selected = .not. is_before(place, lo) .and. is_before(place, hi)
    end function doc_is_selected

    pure subroutine ordered(d, lo, hi)
        type(doc_t), intent(in) :: d
        integer, intent(out) :: lo(2), hi(2)
        if (d%anc(1) < d%cur(1) .or. (d%anc(1) == d%cur(1) .and. d%anc(2) <= d%cur(2))) then
            lo = d%anc
            hi = d%cur
        else
            lo = d%cur
            hi = d%anc
        end if
    end subroutine ordered

    function doc_selection(d) result(text)
        type(doc_t), intent(in) :: d
        character(len=:), allocatable :: text
        integer :: lo(2), hi(2)
        call ordered(d, lo, hi)
        text = buf_text(d%b, lo(1), lo(2), hi(1), hi(2))
    end function doc_selection

    subroutine doc_delete_selection(d)
        type(doc_t), intent(inout) :: d
        integer :: lo(2), hi(2)
        if (.not. doc_has_selection(d)) return
        call ordered(d, lo, hi)
        call buf_delete(d%b, lo(1), lo(2), hi(1), hi(2), d%cur)
        d%cur = lo
        d%anc = lo
        call touched(d, lo(1))
    end subroutine doc_delete_selection

    subroutine doc_select_all(d)
        type(doc_t), intent(inout) :: d
        d%anc = [1, 1]
        d%cur = [d%b%n, len(d%b%lines(d%b%n)%s) + 1]
        d%last = LAST_OTHER
    end subroutine doc_select_all

    subroutine doc_select_line(d)
        type(doc_t), intent(inout) :: d
        integer :: lo(2), hi(2)
        call ordered(d, lo, hi)
        d%anc = [lo(1), 1]
        if (hi(1) < d%b%n) then
            d%cur = [hi(1) + 1, 1]
        else
            d%cur = [hi(1), len(d%b%lines(hi(1))%s) + 1]
        end if
    end subroutine doc_select_line

    subroutine doc_select_word(d)
        type(doc_t), intent(inout) :: d
        integer :: a, z
        associate(s => d%b%lines(d%cur(1))%s)
            a = d%cur(2)
            z = d%cur(2)
            do while (a > 1)
                if (.not. is_word(s, utf8_prev(s, a))) exit
                a = utf8_prev(s, a)
            end do
            do while (z <= len(s))
                if (.not. is_word(s, z)) exit
                z = utf8_next(s, z)
            end do
        end associate
        d%anc = [d%cur(1), a]
        d%cur = [d%cur(1), z]
    end subroutine doc_select_word

    ! --- editing ---------------------------------------------------------------------------------

    subroutine doc_insert(d, text)
        !! Type or paste `text` over the selection.
        type(doc_t), intent(inout) :: d
        character(*), intent(in) :: text
        integer :: el, ec
        logical :: typing
        typing = len(text) == 1 .and. .not. doc_has_selection(d)
        if (.not. typing .or. d%last /= LAST_TYPE) call buf_break_group(d%b)
        ! A word ends an undo step at the space after it.
        if (typing .and. text == " ") call buf_break_group(d%b)
        call doc_delete_selection(d)
        call buf_insert(d%b, d%cur(1), d%cur(2), text, el, ec, d%cur)
        call touched(d, d%cur(1))
        d%cur = [el, ec]
        d%anc = d%cur
        d%want_x = -1
        d%last = merge(LAST_TYPE, LAST_OTHER, typing)
    end subroutine doc_insert

    subroutine doc_drop(d, text, place, moves)
        !! `text` let go at a line and byte, selected then. With `moves` it is the
        !! selection, which leaves its old place in the same undo step.
        type(doc_t), intent(inout) :: d
        character(*), intent(in) :: text
        integer, intent(in) :: place(2)
        logical, intent(in) :: moves
        integer :: lo(2), hi(2), to(2)
        to = place
        call buf_break_group(d%b)
        if (moves) then
            call ordered(d, lo, hi)
            if (.not. (is_before(to, lo) .or. is_before(hi, to))) return
            if (is_before(hi, to)) then
                if (to(1) == hi(1)) to(2) = to(2) - hi(2) + lo(2)
                to(1) = to(1) - hi(1) + lo(1)
            end if
            call doc_delete_selection(d)
        end if
        call buf_insert(d%b, to(1), to(2), text, hi(1), hi(2), d%cur)
        call touched(d, to(1))
        d%anc = to
        d%cur = hi
        d%want_x = -1
        d%last = LAST_OTHER
    end subroutine doc_drop

    pure logical function is_before(a, b)
        integer, intent(in) :: a(2), b(2)
        is_before = a(1) < b(1) .or. (a(1) == b(1) .and. a(2) < b(2))
    end function is_before

    subroutine doc_newline(d)
        !! Line break keeping the indentation, and continuing a Markdown list
        !! or quote; Enter on an empty list item ends the list instead.
        type(doc_t), intent(inout) :: d
        character(len=:), allocatable :: s, lead
        integer :: k, j
        call buf_break_group(d%b)
        if (doc_is_formatted(d)) then
            call fortran_newline(d)
            return
        end if
        s = d%b%lines(d%cur(1))%s
        k = verify(s, " " // achar(9))
        if (k == 0) k = len(s) + 1
        lead = s(1:k - 1)
        if (d%markdown .and. k <= len(s)) then
            j = marker_end(s, k)
            if (j > k) then
                if (len_trim(s(j:)) == 0 .and. d%cur(2) > len(s)) then
                    ! Empty item: drop its marker.
                    call buf_delete(d%b, d%cur(1), 1, d%cur(1), len(s) + 1, d%cur)
                    call touched(d, d%cur(1))
                    d%cur = [d%cur(1), 1]
                    d%anc = d%cur
                    d%last = LAST_OTHER
                    return
                end if
                lead = lead // next_marker(s(k:j - 1))
            end if
        end if
        d%last = LAST_OTHER
        call doc_insert(d, achar(10) // lead)
        d%last = LAST_OTHER
    end subroutine doc_newline

    ! --- formatting of Fortran --------------------------------------------------------------------

    pure logical function doc_is_formatted(d)
        type(doc_t), intent(in) :: d
        doc_is_formatted = d%fortran .and. .not. d%fixed_form
    end function doc_is_formatted

    subroutine fortran_newline(d)
        !! Enter in Fortran: format the statement before the cursor, continue
        !! it with `&` if it cannot end there, and indent the new line.
        type(doc_t), intent(inout) :: d
        character(len=:), allocatable :: before, rest, source, lines
        integer :: first, lead, k, el, ec
        logical :: ok, in_comment
        call doc_delete_selection(d)
        d%last = LAST_OTHER
        associate (s => d%b%lines(d%cur(1))%s)
            before = s(:d%cur(2) - 1)
            rest = trim(adjustl(s(d%cur(2):)))
        end associate
        k = comment_start(before)
        in_comment = k > 0
        if (in_comment .and. len(rest) > 0) then
            call buf_delete(d%b, d%cur(1), d%cur(2), d%cur(1), &
                len(d%b%lines(d%cur(1))%s) + 1, d%cur)
            call buf_insert(d%b, d%cur(1), d%cur(2), achar(10) // comment_lead(before, k) // rest, &
                el, ec, d%cur)
            call touched(d, d%cur(1))
            call place(d, el, ec - len(rest))
            return
        end if
        source = buf_text(d%b, 1, 1, d%cur(1), d%cur(2))
        if (len_trim(before) > 0 .and. len(rest) > 0) then
            if (scan(rest(1:1), "+-*/,)=<>%.") == 1 .and. &
                before(len_trim(before):len_trim(before)) /= "&") source = source // " &"
        end if
        first = d%cur(1)
        call format_end(source, first, lines, lead, ok, &
            doc_indentation(d), continue_open=.true.)
        if (ok) then
            call replace_to_cursor(d, first, lines)
        else
            lead = verify(before // "x", " ") - 1
        end if
        ! The blanks at the cursor would add to the indentation.
        k = verify(d%b%lines(d%cur(1))%s(d%cur(2):) // "x", " " // achar(9)) - 1
        call buf_delete(d%b, d%cur(1), d%cur(2), d%cur(1), d%cur(2) + k, d%cur)
        call buf_insert(d%b, d%cur(1), d%cur(2), achar(10) // repeat(" ", lead), el, ec, d%cur)
        call touched(d, d%cur(1))
        call place(d, el, ec)
        if (len(rest) > 0) call fit_indentation(d, len(d%b%lines(el)%s) + 1)
    end subroutine fortran_newline

    subroutine doc_fit(d, accepted)
        !! After typing at the end of a line of Fortran: break it when it is too
        !! long, put a line in its column with its first character, whatever
        !! blanks were typed, and the end of a block as soon as it is one. An
        !! accepted suggestion puts its line in its column in any case.
        type(doc_t), intent(inout) :: d
        logical, intent(in), optional :: accepted
        character(len=:), allocatable :: before, lines
        integer :: first, lead, k
        logical :: ok, whole
        if (.not. doc_is_formatted(d) .or. doc_has_selection(d)) return
        whole = .false.
        if (present(accepted)) whole = accepted
        associate (s => d%b%lines(d%cur(1))%s)
            if (len_trim(s(d%cur(2):)) > 0) return
            before = s(:d%cur(2) - 1)
        end associate
        if (len_trim(before) > LINE_LENGTH) then
            k = comment_start(before)
            if (k > 0) then
                call wrap_comment(d, k)
                return
            end if
            first = d%cur(1)
            call format_end(buf_text(d%b, 1, 1, d%cur(1), d%cur(2)), first, lines, lead, ok, &
                doc_indentation(d, d%cur(1)), continue_open=.false.)
            ! Without a new line it only changed what is being typed.
            if (.not. ok .or. count_lines(lines) == d%cur(1) - first + 1) return
            lines = lines // repeat(" ", len(before) - len_trim(before))
            call replace_to_cursor(d, first, lines)
        else if (whole .or. may_end_block(before) .or. begins_statement(before)) then
            call fit_indentation(d, d%cur(2))
        end if
    end subroutine doc_fit

    subroutine doc_format(d, ok)
        !! Format the selected lines, or everything, as one undo step.
        type(doc_t), intent(inout) :: d
        logical, intent(out) :: ok
        character(len=:), allocatable :: source, lines, typed, rest
        integer :: from, to, el, ec, lead, last_column
        ok = doc_is_formatted(d)
        if (.not. ok) return
        from = 1
        to = d%b%n
        if (doc_has_selection(d)) then
            from = min(d%anc(1), d%cur(1))
            to = max(d%anc(1), d%cur(1))
            if (to > from .and. merge(d%cur(2), d%anc(2), d%cur(1) == to) == 1) to = to - 1
        end if
        last_column = len(d%b%lines(to)%s) + 1
        source = buf_text(d%b, 1, 1, to, last_column)
        if (doc_has_selection(d)) then
            call format_end(source, from, lines, lead, ok, doc_indentation(d), &
                continue_open=.false.)
        else
            call format_all(source, lines, ok)
            if (ok .and. len(lines) > 0) lines = lines(:len(lines) - 1)
        end if
        if (.not. ok) return
        source = buf_text(d%b, from, 1, to, last_column)
        if (same(lines, source)) return
        typed = ""
        if (d%cur(1) >= from .and. d%cur(1) <= to) &
            typed = buf_text(d%b, from, 1, d%cur(1), d%cur(2))
        call buf_break_group(d%b)
        call buf_delete(d%b, from, 1, to, last_column, d%cur)
        call buf_insert(d%b, from, 1, lines, el, ec, d%cur)
        call buf_break_group(d%b)
        call touched(d, from)
        d%last = LAST_OTHER
        if (len(typed) > 0) then
            call text_behind(typed, lines, rest, ok, broken=.true.)
            if (ok) then
                typed = lines(:len(lines) - len(rest))
                call place(d, from + count_lines(typed) - 1, &
                    len(typed) - index(typed, achar(10), back=.true.) + 1)
            end if
            ok = .true.
        end if
        el = min(d%cur(1), d%b%n)
        call place(d, el, min(d%cur(2), len(d%b%lines(el)%s) + 1))
    end subroutine doc_format

    subroutine text_behind(typed, text, rest, ok, broken)
        !! `rest` is what follows `typed` in `text`, where the blanks may differ.
        !! With `broken` line ends and `&` may differ too.
        character(*), intent(in) :: typed, text
        character(len=:), allocatable, intent(out) :: rest
        logical, intent(out) :: ok
        logical, intent(in) :: broken
        character(len=*), parameter :: NL = achar(10)
        integer :: i, j
        i = 1
        ok = .false.
        rest = ""
        do j = 1, len(typed)
            if (typed(j:j) == " " .or. typed(j:j) == achar(9)) then
                ! Taken from the text only if nothing but blanks follows.
                if (verify(typed(j:), " " // achar(9)) > 0) cycle
                if (i <= len(text)) then
                    if (text(i:i) == " ") i = i + 1
                end if
                cycle
            end if
            if (broken .and. (typed(j:j) == NL .or. typed(j:j) == "&")) cycle
            do
                if (i > len(text)) return
                if (text(i:i) == typed(j:j)) exit
                if (scan(text(i:i), " " // merge(NL // "&", "  ", broken)) == 0) return
                i = i + 1
            end do
            i = i + 1
        end do
        rest = text(i:)
        ok = .true.
    end subroutine text_behind

    subroutine replace_to_cursor(d, first, lines)
        !! The cursor stands behind `lines`, which replace all from line `first`.
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: first
        character(*), intent(in) :: lines
        integer :: el, ec
        if (same(buf_text(d%b, first, 1, d%cur(1), d%cur(2)), lines)) return
        call buf_delete(d%b, first, 1, d%cur(1), d%cur(2), d%cur)
        call buf_insert(d%b, first, 1, lines, el, ec, d%cur)
        call touched(d, first)
        if (len(lines) == 0) then
            el = first
            ec = 1
        end if
        call place(d, el, ec)
    end subroutine replace_to_cursor

    integer function doc_indentation(d, typed) result(width)
        !! Blanks per level in the whole file, 0 without any. Those of the line
        !! `typed` do not count, they are not placed yet.
        type(doc_t), intent(in) :: d
        integer, intent(in), optional :: typed
        character(len=:), allocatable :: text
        text = buf_all_text(d%b)
        if (present(typed)) text = buf_text(d%b, 1, 1, typed, 1) // &
            adjustl(d%b%lines(typed)%s) // buf_text(d%b, typed, len(d%b%lines(typed)%s) + 1, &
            d%b%n, len(d%b%lines(d%b%n)%s) + 1)
        width = indentation_of(text)
    end function doc_indentation

    subroutine fit_indentation(d, column)
        !! Indent the line of the cursor as its text before `column` asks for.
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: column
        character(len=:), allocatable :: lines
        integer :: l, first, next, old, new, el, ec
        logical :: ok
        l = d%cur(1)
        first = l
        call format_end(buf_text(d%b, 1, 1, l, column), first, lines, next, ok, &
            doc_indentation(d, l), continue_open=.false.)
        if (.not. ok .or. first /= l) return
        old = verify(d%b%lines(l)%s // "x", " ") - 1
        new = verify(lines // "x", " ") - 1
        if (old == new) return
        if (new < old) then
            call buf_delete(d%b, l, new + 1, l, old + 1, d%cur)
        else
            call buf_insert(d%b, l, old + 1, repeat(" ", new - old), el, ec, d%cur)
        end if
        call touched(d, l)
        call place(d, l, max(1, d%cur(2) + new - old))
    end subroutine fit_indentation

    pure logical function begins_statement(before) result(r)
        !! Its first character was typed. Not a label or a preprocessor line.
        character(*), intent(in) :: before
        character(len=:), allocatable :: t
        t = trim(adjustl(before))
        r = len(t) == 1
        if (r) r = verify(t, "0123456789#") == 1
    end function begins_statement

    subroutine indent_blank_line(d)
        !! Tab on an empty line of Fortran: the blanks its statement will have.
        type(doc_t), intent(inout) :: d
        character(len=:), allocatable :: lines
        integer :: first, lead, l, el, ec
        logical :: ok
        l = d%cur(1)
        first = l
        call format_end(buf_text(d%b, 1, 1, l, 1), first, lines, lead, ok, doc_indentation(d), &
            continue_open=.false.)
        if (.not. ok) return
        call buf_break_group(d%b)
        if (len(d%b%lines(l)%s) /= lead) then
            call buf_delete(d%b, l, 1, l, len(d%b%lines(l)%s) + 1, d%cur)
            call buf_insert(d%b, l, 1, repeat(" ", lead), el, ec, d%cur)
            call touched(d, l)
        end if
        d%last = LAST_OTHER
        call place(d, l, lead + 1)
    end subroutine indent_blank_line

    pure logical function may_end_block(before) result(r)
        !! The line begins like a statement that stands further left than the
        !! block before it, or did before its last character.
        character(*), intent(in) :: before
        character(len=8) :: t
        integer :: k
        t = adjustl(before)
        do k = 1, len(t)
            if (t(k:k) >= "A" .and. t(k:k) <= "Z") t(k:k) = achar(iachar(t(k:k)) + 32)
        end do
        r = t(:3) == "end" .or. t(:4) == "else" .or. t(:4) == "case" .or. t(:4) == "rank" .or. &
            t(:7) == "type is" .or. t(:8) == "class is" .or. t(:8) == "class de" .or. t == "contains"
    end function may_end_block

    pure integer function comment_start(s) result(k)
        !! Column of the `!` of a comment line, 0 for other lines and directives.
        character(*), intent(in) :: s
        k = verify(s, " " // achar(9))
        if (k == 0) return
        if (s(k:k) /= "!" .or. index(s(k:min(len(s), k + 5)), "$") > 0) k = 0
    end function comment_start

    pure function comment_lead(s, k) result(lead)
        !! For the next line of the comment line `s`: `!>` goes on with `!!`.
        character(*), intent(in) :: s
        integer, intent(in) :: k
        character(len=:), allocatable :: lead
        integer :: n
        n = verify(s(k:) // "x", "!") - 1
        lead = s(:k - 1) // repeat("!", n)
        if (k + n <= len(s)) then
            if (n == 1 .and. scan(s(k + n:k + n), "<>") == 1) lead = lead // "!"
        end if
        lead = lead // " "
    end function comment_lead

    subroutine wrap_comment(d, start)
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: start
        character(len=:), allocatable :: s, lead, lines
        integer :: k, l
        s = d%b%lines(d%cur(1))%s(:d%cur(2) - 1)
        lead = comment_lead(s, start)
        lines = ""
        do while (len_trim(s) > LINE_LENGTH)
            k = index(s(:LINE_LENGTH + 1), " ", back=.true.)
            if (len_trim(s(:max(0, k))) <= len_trim(lead)) exit
            l = len_trim(s(:k))
            lines = lines // s(:l) // achar(10)
            s = lead // s(k + 1:)
        end do
        if (len(lines) > 0) call replace_to_cursor(d, d%cur(1), lines // s)
    end subroutine wrap_comment

    subroutine place(d, l, c)
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: l, c
        d%cur = [l, c]
        d%anc = d%cur
        d%want_x = -1
    end subroutine place

    pure integer function count_lines(text) result(n)
        character(*), intent(in) :: text
        integer :: k
        n = 1
        do k = 1, len(text)
            if (text(k:k) == achar(10)) n = n + 1
        end do
    end function count_lines

    pure logical function same(a, b)
        !! Blanks at the end count, unlike with ==.
        character(*), intent(in) :: a, b
        same = len(a) == len(b)
        if (same) same = a == b
    end function same

    pure integer function marker_end(s, k) result(j)
        !! Byte after a list marker ("- ", "* ", "+ ", "1. ", "> ", task box)
        !! that starts at `k`, or `k` when there is none.
        character(*), intent(in) :: s
        integer, intent(in) :: k
        integer :: i
        j = k
        if (k + 1 > len(s)) return
        if (scan(s(k:k), "-*+>") > 0 .and. s(k + 1:k + 1) == " ") then
            j = k + 2
        else if (scan(s(k:k), "0123456789") > 0) then
            i = k + verify(s(k:), "0123456789") - 1
            if (i < k .or. i + 1 > len(s)) return
            if (scan(s(i:i), ".)") == 0 .or. s(i + 1:i + 1) /= " ") return
            j = i + 2
        end if
        if (j > k .and. j + 3 <= len(s) + 1) then
            if (j + 2 <= len(s)) then
                if (s(j:j) == "[" .and. s(j + 2:j + 2) == "]" .and. j + 3 <= len(s)) then
                    if (s(j + 3:j + 3) == " ") j = j + 4
                end if
            end if
        end if
    end function marker_end

    pure function next_marker(m) result(n)
        !! The marker of the next item: numbers count up, task boxes start
        !! empty.
        character(*), intent(in) :: m
        character(len=:), allocatable :: n
        integer :: i, num, ios
        character(len=16) :: buf
        i = verify(m, "0123456789")
        if (i > 1) then
            read(m(1:i - 1), *, iostat=ios) num
            write(buf, '(i0)') num + 1
            n = trim(buf) // m(i:)
        else
            n = m
        end if
        i = index(n, "[x]")
        if (i == 0) i = index(n, "[X]")
        if (i > 0) n = n(1:i) // " " // n(i + 2:)
    end function next_marker

    subroutine doc_backspace(d, word)
        type(doc_t), intent(inout) :: d
        logical, intent(in) :: word
        integer :: to(2)
        if (doc_has_selection(d)) then
            call buf_break_group(d%b)
            call doc_delete_selection(d)
            d%last = LAST_OTHER
            return
        end if
        if (d%last /= LAST_ERASE) call buf_break_group(d%b)
        to = d%cur
        if (word) then
            call word_left(d, to)
        else if (to(2) > 1) then
            to(2) = utf8_prev(d%b%lines(to(1))%s, to(2))
        else if (to(1) > 1) then
            to = [to(1) - 1, len(d%b%lines(to(1) - 1)%s) + 1]
        end if
        if (all(to == d%cur)) return
        call buf_delete(d%b, to(1), to(2), d%cur(1), d%cur(2), d%cur)
        call touched(d, to(1))
        d%cur = to
        d%anc = to
        d%want_x = -1
        d%last = LAST_ERASE
    end subroutine doc_backspace

    subroutine doc_delete_forward(d, word)
        type(doc_t), intent(inout) :: d
        logical, intent(in) :: word
        integer :: to(2)
        call buf_break_group(d%b)
        if (doc_has_selection(d)) then
            call doc_delete_selection(d)
            d%last = LAST_OTHER
            return
        end if
        to = d%cur
        if (word) then
            call word_right(d, to)
        else if (to(2) <= len(d%b%lines(to(1))%s)) then
            to(2) = utf8_next(d%b%lines(to(1))%s, to(2))
        else if (to(1) < d%b%n) then
            to = [to(1) + 1, 1]
        end if
        if (all(to == d%cur)) return
        call buf_delete(d%b, d%cur(1), d%cur(2), to(1), to(2), d%cur)
        call touched(d, d%cur(1))
        d%anc = d%cur
        d%want_x = -1
        d%last = LAST_OTHER
    end subroutine doc_delete_forward

    subroutine doc_delete_line(d)
        type(doc_t), intent(inout) :: d
        call buf_break_group(d%b)
        call doc_select_line(d)
        if (.not. doc_has_selection(d) .and. d%b%n > 1) d%anc = [d%cur(1) - 1, &
            len(d%b%lines(d%cur(1) - 1)%s) + 1]
        call doc_delete_selection(d)
        d%cur(2) = 1
        d%anc = d%cur
        d%last = LAST_OTHER
    end subroutine doc_delete_line

    subroutine doc_indent(d, outdent)
        !! Indent (or outdent) the selected lines by one tab width of spaces;
        !! without a selection Tab inserts spaces to the next tab stop.
        type(doc_t), intent(inout) :: d
        logical, intent(in) :: outdent
        integer :: lo(2), hi(2), l, n, last
        character(len=TAB_WIDTH) :: pad
        pad = repeat(" ", TAB_WIDTH)
        if (.not. doc_has_selection(d) .and. .not. outdent) then
            if (doc_is_formatted(d) .and. len_trim(d%b%lines(d%cur(1))%s) == 0) then
                call indent_blank_line(d)
                return
            end if
            n = TAB_WIDTH - modulo(doc_line_width(d%b%lines(d%cur(1))%s(1:d%cur(2) - 1)), &
                TAB_WIDTH)
            call doc_insert(d, repeat(" ", n))
            d%last = LAST_OTHER
            return
        end if
        call buf_break_group(d%b)
        call ordered(d, lo, hi)
        last = hi(1)
        if (hi(2) == 1 .and. hi(1) > lo(1)) last = hi(1) - 1
        do l = lo(1), last
            if (outdent) then
                n = verify(d%b%lines(l)%s, " ") - 1
                if (n < 0) n = len(d%b%lines(l)%s)
                n = min(n, TAB_WIDTH)
                if (n > 0) call buf_delete(d%b, l, 1, l, n + 1, d%cur)
                if (l == d%cur(1)) d%cur(2) = max(1, d%cur(2) - n)
                if (l == d%anc(1)) d%anc(2) = max(1, d%anc(2) - n)
            else
                if (len(d%b%lines(l)%s) == 0) cycle
                call buf_insert(d%b, l, 1, pad, n, n, d%cur)
                if (l == d%cur(1) .and. d%cur(2) > 1) d%cur(2) = d%cur(2) + TAB_WIDTH
                if (l == d%anc(1) .and. d%anc(2) > 1) d%anc(2) = d%anc(2) + TAB_WIDTH
            end if
        end do
        call touched(d, lo(1))
        d%last = LAST_OTHER
    end subroutine doc_indent

    subroutine doc_undo(d)
        type(doc_t), intent(inout) :: d
        logical :: done
        call buf_undo(d%b, d%cur, done)
        call clamp(d)
        d%anc = d%cur
        d%valid = 0
        d%last = LAST_OTHER
    end subroutine doc_undo

    subroutine doc_redo(d)
        type(doc_t), intent(inout) :: d
        logical :: done
        call buf_redo(d%b, d%cur, done)
        call clamp(d)
        d%anc = d%cur
        d%valid = 0
        d%last = LAST_OTHER
    end subroutine doc_redo

    subroutine clamp(d)
        type(doc_t), intent(inout) :: d
        d%cur(1) = max(1, min(d%cur(1), d%b%n))
        d%cur(2) = max(1, min(d%cur(2), len(d%b%lines(d%cur(1))%s) + 1))
        d%top(1) = max(1, min(d%top(1), d%b%n))
        d%top(2) = 1
    end subroutine clamp

    subroutine doc_goto(d, line)
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: line
        d%cur = [max(1, min(line, d%b%n)), 1]
        d%anc = d%cur
        d%want_x = -1
        d%last = LAST_OTHER
    end subroutine doc_goto

    logical function doc_find(d, query, forward)
        !! Select the next match of `query` after the cursor (or the previous
        !! one before it), wrapping around the end. Lower-case queries ignore
        !! case.
        type(doc_t), intent(inout) :: d
        character(*), intent(in) :: query
        logical, intent(in) :: forward
        logical :: fold
        integer :: l, k, from, step, start(2)
        character(len=:), allocatable :: q
        doc_find = .false.
        if (len(query) == 0) return
        fold = lower(query) == query
        q = query
        if (forward) then
            start = d%cur
            if (doc_has_selection(d)) start = maxpos(d)
        else
            start = d%cur
            if (doc_has_selection(d)) start = minpos(d)
        end if
        step = merge(1, -1, forward)
        l = start(1)
        do k = 0, d%b%n
            if (forward) then
                from = merge(start(2), 1, k == 0)
                call search(d%b%lines(l)%s, from, .true.)
            else
                from = merge(start(2) - 1, len(d%b%lines(l)%s), k == 0)
                call search(d%b%lines(l)%s, from, .false.)
            end if
            if (doc_find) return
            l = modulo(l - 1 + step, d%b%n) + 1
        end do
    contains
        subroutine search(s, from, ahead)
            character(*), intent(in) :: s
            integer, intent(in) :: from
            logical, intent(in) :: ahead
            character(len=:), allocatable :: hay
            integer :: at
            if (fold) then
                hay = lower(s)
            else
                hay = s
            end if
            if (ahead) then
                if (from > len(hay)) return
                at = index(hay(from:), q)
                if (at == 0) return
                at = from + at - 1
            else
                if (from < 1) return
                at = index(hay(1:min(len(hay), from + len(q) - 1)), q, back=.true.)
                if (at == 0 .or. at > from) then
                    if (at == 0) return
                end if
            end if
            d%anc = [l, at]
            d%cur = [l, at + len(q)]
            d%want_x = -1
            doc_find = .true.
        end subroutine search
    end function doc_find

    pure function maxpos(d) result(p)
        type(doc_t), intent(in) :: d
        integer :: p(2), lo(2)
        call ordered(d, lo, p)
    end function maxpos

    pure function minpos(d) result(p)
        type(doc_t), intent(in) :: d
        integer :: p(2), hi(2)
        call ordered(d, p, hi)
    end function minpos

    ! --- movement --------------------------------------------------------------------------------

    subroutine doc_move(d, how, extend)
        !! Move the cursor; `extend` keeps the anchor (Shift).
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: how
        logical, intent(in) :: extend
        integer :: lo(2), hi(2), k
        if (.not. extend .and. doc_has_selection(d) .and. (how == MOVE_LEFT .or. &
            how == MOVE_RIGHT)) then
            call ordered(d, lo, hi)
            d%cur = merge(lo, hi, how == MOVE_LEFT)
            d%anc = d%cur
            d%want_x = -1
            d%last = LAST_OTHER
            return
        end if
        associate(s => d%b%lines(d%cur(1))%s)
            select case (how)
            case (MOVE_LEFT)
                if (d%cur(2) > 1) then
                    d%cur(2) = utf8_prev(s, d%cur(2))
                else if (d%cur(1) > 1) then
                    d%cur = [d%cur(1) - 1, len(d%b%lines(d%cur(1) - 1)%s) + 1]
                end if
            case (MOVE_RIGHT)
                if (d%cur(2) <= len(s)) then
                    d%cur(2) = utf8_next(s, d%cur(2))
                else if (d%cur(1) < d%b%n) then
                    d%cur = [d%cur(1) + 1, 1]
                end if
            case (MOVE_WORD_LEFT)
                call word_left(d, d%cur)
            case (MOVE_WORD_RIGHT)
                call word_right(d, d%cur)
            case (MOVE_HOME)
                ! First non-blank, then column 1.
                k = verify(s, " " // achar(9))
                if (k == 0) k = len(s) + 1
                if (d%cur(2) == k) k = 1
                d%cur(2) = k
            case (MOVE_END)
                d%cur(2) = len(s) + 1
            case (MOVE_DOC_START)
                d%cur = [1, 1]
            case (MOVE_DOC_END)
                d%cur = [d%b%n, len(d%b%lines(d%b%n)%s) + 1]
            end select
        end associate
        if (.not. extend) d%anc = d%cur
        d%want_x = -1
        d%last = LAST_OTHER
    end subroutine doc_move

    subroutine word_left(d, p)
        type(doc_t), intent(in) :: d
        integer, intent(inout) :: p(2)
        if (p(2) == 1) then
            if (p(1) > 1) p = [p(1) - 1, len(d%b%lines(p(1) - 1)%s) + 1]
            return
        end if
        associate(s => d%b%lines(p(1))%s)
            do while (p(2) > 1)
                if (is_word(s, utf8_prev(s, p(2)))) exit
                p(2) = utf8_prev(s, p(2))
            end do
            do while (p(2) > 1)
                if (.not. is_word(s, utf8_prev(s, p(2)))) exit
                p(2) = utf8_prev(s, p(2))
            end do
        end associate
    end subroutine word_left

    subroutine word_right(d, p)
        type(doc_t), intent(in) :: d
        integer, intent(inout) :: p(2)
        associate(s => d%b%lines(p(1))%s)
            if (p(2) > len(s)) then
                if (p(1) < d%b%n) p = [p(1) + 1, 1]
                return
            end if
            do while (p(2) <= len(s))
                if (is_word(s, p(2))) exit
                p(2) = utf8_next(s, p(2))
            end do
            do while (p(2) <= len(s))
                if (.not. is_word(s, p(2))) exit
                p(2) = utf8_next(s, p(2))
            end do
        end associate
    end subroutine word_right

    pure logical function is_word(s, i)
        character(*), intent(in) :: s
        integer, intent(in) :: i
        integer :: c
        c = iachar(s(i:i))
        is_word = (c >= 48 .and. c <= 57) .or. (c >= 65 .and. c <= 90) .or. &
            (c >= 97 .and. c <= 122) .or. c == 95 .or. c >= 128
    end function is_word

    ! --- layout ----------------------------------------------------------------------------------

    pure integer function cell_width(cp) result(w)
        !! Cells a code point takes: two for East Asian wide and full-width
        !! characters and most emoji (Unicode East Asian Width W and F).
        integer, intent(in) :: cp
        w = 1
        if (cp < 4352) return
        if ((cp >= 4352 .and. cp <= 4447) .or. (cp >= 11904 .and. cp <= 42191 .and. cp /= 12351) &
            .or. (cp >= 44032 .and. cp <= 55203) .or. (cp >= 63744 .and. cp <= 64255) &
            .or. (cp >= 65040 .and. cp <= 65049) .or. (cp >= 65072 .and. cp <= 65135) &
            .or. (cp >= 65280 .and. cp <= 65376) .or. (cp >= 65504 .and. cp <= 65510) &
            .or. (cp >= 127744 .and. cp <= 128591) .or. (cp >= 128640 .and. cp <= 128767) &
            .or. (cp >= 129280 .and. cp <= 129791) .or. (cp >= 131072 .and. cp <= 262141)) w = 2
    end function cell_width

    integer function doc_line_width(s) result(x)
        !! Screen columns of `s` without wrapping.
        character(*), intent(in) :: s
        integer :: i
        x = 0
        i = 1
        do while (i <= len(s))
            if (s(i:i) == achar(9)) then
                x = x + TAB_WIDTH - modulo(x, TAB_WIDTH)
            else
                x = x + cell_width(utf8_decode(s, i))
            end if
            i = utf8_next(s, i)
        end do
    end function doc_line_width

    subroutine doc_segments(s, w, starts, n)
        !! Wrap `s` at `w` columns, after the last space that fits where there
        !! is one: starts(k) is the first byte of screen row k.
        character(*), intent(in) :: s
        integer, intent(in) :: w
        integer, allocatable, intent(inout) :: starts(:)
        integer, intent(out) :: n
        integer :: i, x, cw, space, seg
        if (.not. allocated(starts)) allocate(starts(16))
        n = 1
        starts(1) = 1
        x = 0
        space = 0
        seg = 1
        i = 1
        do while (i <= len(s))
            if (s(i:i) == achar(9)) then
                cw = TAB_WIDTH - modulo(x, TAB_WIDTH)
            else
                cw = cell_width(utf8_decode(s, i))
            end if
            if (x + cw > w .and. x > 0) then
                if (space > seg) then
                    seg = space
                else
                    seg = i
                end if
                call add(seg)
                x = row_width(s, seg, i)
                space = 0
                cycle
            end if
            x = x + cw
            if (s(i:i) == " ") space = i + 1
            i = utf8_next(s, i)
        end do
    contains
        subroutine add(at)
            integer, intent(in) :: at
            integer, allocatable :: grown(:)
            if (n == size(starts)) then
                allocate(grown(2 * n))
                grown(1:n) = starts(1:n)
                call move_alloc(grown, starts)
            end if
            n = n + 1
            starts(n) = at
        end subroutine add
    end subroutine doc_segments

    integer function row_width(s, a, b) result(x)
        !! Columns from byte `a` up to byte `b` on one screen row.
        character(*), intent(in) :: s
        integer, intent(in) :: a, b
        integer :: i
        x = 0
        i = a
        do while (i < b .and. i <= len(s))
            if (s(i:i) == achar(9)) then
                x = x + TAB_WIDTH - modulo(x, TAB_WIDTH)
            else
                x = x + cell_width(utf8_decode(s, i))
            end if
            i = utf8_next(s, i)
        end do
    end function row_width

    subroutine doc_cursor_row(d, p, w, seg, x)
        !! Screen row (segment of its line) and column of position `p`.
        type(doc_t), intent(in) :: d
        integer, intent(in) :: p(2), w
        integer, intent(out) :: seg, x
        integer, allocatable :: starts(:)
        integer :: n
        call doc_segments(d%b%lines(p(1))%s, w, starts, n)
        seg = n
        do while (seg > 1)
            if (starts(seg) <= p(2)) exit
            seg = seg - 1
        end do
        x = row_width(d%b%lines(p(1))%s, starts(seg), p(2))
    end subroutine doc_cursor_row

    integer function doc_byte_at(d, l, seg, x, w) result(c)
        !! Byte at column `x` of segment `seg` of line `l`.
        type(doc_t), intent(in) :: d
        integer, intent(in) :: l, seg, x, w
        integer, allocatable :: starts(:)
        integer :: n, last, i, col, cw
        call doc_segments(d%b%lines(l)%s, w, starts, n)
        associate(s => d%b%lines(l)%s)
            i = starts(min(seg, n))
            if (seg < n) then
                last = starts(seg + 1)
            else
                last = len(s) + 1
            end if
            col = 0
            do while (i < last)
                if (s(i:i) == achar(9)) then
                    cw = TAB_WIDTH - modulo(col, TAB_WIDTH)
                else
                    cw = cell_width(utf8_decode(s, i))
                end if
                if (col + (cw + 1) / 2 > x) exit
                col = col + cw
                i = utf8_next(s, i)
            end do
            ! The last byte of a wrapped segment belongs to the next row.
            if (seg < n .and. i == last) i = utf8_prev(s, last)
            if (seg < n .and. i < starts(seg)) i = starts(seg)
            c = i
        end associate
    end function doc_byte_at

    subroutine doc_vertical(d, rows, w, extend)
        !! Move the cursor `rows` screen rows down (negative: up).
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: rows, w
        logical, intent(in) :: extend
        integer, allocatable :: starts(:)
        integer :: seg, x, n, l, k
        call doc_cursor_row(d, d%cur, w, seg, x)
        if (d%want_x < 0) d%want_x = x
        l = d%cur(1)
        do k = 1, abs(rows)
            if (rows > 0) then
                call doc_segments(d%b%lines(l)%s, w, starts, n)
                if (seg < n) then
                    seg = seg + 1
                else if (l < d%b%n) then
                    l = l + 1
                    seg = 1
                else
                    d%cur(2) = len(d%b%lines(l)%s) + 1
                    exit
                end if
            else
                if (seg > 1) then
                    seg = seg - 1
                else if (l > 1) then
                    l = l - 1
                    call doc_segments(d%b%lines(l)%s, w, starts, n)
                    seg = n
                else
                    d%cur(2) = 1
                    exit
                end if
            end if
            d%cur = [l, doc_byte_at(d, l, seg, d%want_x, w)]
        end do
        if (.not. extend) d%anc = d%cur
        d%last = LAST_OTHER
    end subroutine doc_vertical

    subroutine doc_page(d, rows, w, extend)
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: rows, w
        logical, intent(in) :: extend
        call doc_scroll(d, rows, w)
        call doc_vertical(d, rows, w, extend)
    end subroutine doc_page

    subroutine doc_scroll(d, rows, w)
        !! Scroll the view `rows` screen rows down (negative: up).
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: rows, w
        integer, allocatable :: starts(:)
        integer :: k, n
        do k = 1, abs(rows)
            if (rows > 0) then
                call doc_segments(d%b%lines(d%top(1))%s, w, starts, n)
                if (d%top(2) < n) then
                    d%top(2) = d%top(2) + 1
                else if (d%top(1) < d%b%n) then
                    d%top = [d%top(1) + 1, 1]
                end if
            else
                if (d%top(2) > 1) then
                    d%top(2) = d%top(2) - 1
                else if (d%top(1) > 1) then
                    call doc_segments(d%b%lines(d%top(1) - 1)%s, w, starts, n)
                    d%top = [d%top(1) - 1, n]
                end if
            end if
        end do
    end subroutine doc_scroll

    subroutine doc_follow(d, rows, w)
        !! Scroll so the cursor is on screen, `rows` rows high.
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: rows, w
        integer, allocatable :: starts(:)
        integer :: seg, x, l, s, left, n
        d%top(1) = max(1, min(d%top(1), d%b%n))
        call doc_cursor_row(d, d%cur, w, seg, x)
        if (d%cur(1) < d%top(1) .or. (d%cur(1) == d%top(1) .and. seg < d%top(2))) then
            d%top = [d%cur(1), seg]
            return
        end if
        ! Count rows from the top to the cursor; too many: put the cursor on
        ! the last row.
        l = d%top(1)
        s = d%top(2)
        left = rows - 1
        do while (l < d%cur(1) .or. s < seg)
            left = left - 1
            if (left < 0) exit
            call doc_segments(d%b%lines(l)%s, w, starts, n)
            if (s < n) then
                s = s + 1
            else
                l = l + 1
                s = 1
            end if
        end do
        if (left >= 0) return
        d%top = [d%cur(1), seg]
        call doc_scroll(d, -(rows - 1), w)
    end subroutine doc_follow

end module fortedit_doc
