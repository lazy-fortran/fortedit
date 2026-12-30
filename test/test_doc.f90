program test_doc
    !! Editing commands: lists, wrapping, movement by screen rows, search.
    use fortedit_buffer, only: buf_all_text
    use fortedit_doc
    implicit none

    integer :: failures = 0
    type(doc_t) :: d
    integer, allocatable :: starts(:)
    integer :: n, seg, x
    logical :: found
    character(len=1), parameter :: nl = achar(10)

    ! Enter continues a list, numbers count up, an empty item ends the list.
    call doc_new(d, "- one")
    call at(1, 6)
    call doc_newline(d)
    call doc_insert(d, "two")
    call check(buf_all_text(d%b) == "- one" // nl // "- two", "bullet continues")
    call doc_newline(d)
    call doc_newline(d)
    call check(buf_all_text(d%b) == "- one" // nl // "- two" // nl, "empty item ends the list")
    call doc_new(d, "  9. nine")
    call at(1, 10)
    call doc_newline(d)
    call check(buf_all_text(d%b) == "  9. nine" // nl // "  10. ", "numbers count up, indent kept")
    call doc_new(d, "- [x] done")
    call at(1, 11)
    call doc_newline(d)
    call check(buf_all_text(d%b) == "- [x] done" // nl // "- [ ] ", "task box starts empty")

    ! Typing replaces the selection; undo takes back a word at a time.
    call doc_new(d, "hello world")
    d%anc = [1, 7]
    d%cur = [1, 12]
    call doc_insert(d, "there")
    call check(buf_all_text(d%b) == "hello there", "typing over a selection")
    call doc_new(d, "")
    call type_text("ab cd")
    call doc_undo(d)
    call check(buf_all_text(d%b) == "ab ", "undo takes back the last word")

    ! A selection that is pulled to another place of the text, behind it, before
    ! it and into itself, and a text from elsewhere.
    call doc_new(d, "one two" // nl // "three")
    call select([1, 1], [1, 5])
    call doc_drop(d, "one ", [1, 8], .true.)
    call check(buf_all_text(d%b) == "twoone " // nl // "three", "moved behind on its line")
    call check(doc_selection(d) == "one ", "and still selected")
    call doc_undo(d)
    call check(buf_all_text(d%b) == "one two" // nl // "three", "one undo step")
    call select([1, 5], [2, 3])
    call doc_drop(d, "two" // nl // "th", [2, 6], .true.)
    call check(buf_all_text(d%b) == "one reetwo" // nl // "th", "over two lines")
    call doc_new(d, "one two" // nl // "three")
    call select([2, 1], [2, 6])
    call doc_drop(d, "three", [1, 4], .true.)
    call check(buf_all_text(d%b) == "onethree two" // nl, "moved to a line before")
    call doc_drop(d, "three", [1, 5], .true.)
    call check(buf_all_text(d%b) == "onethree two" // nl, "into itself: nothing")
    call doc_drop(d, "x" // nl // "y", [2, 1], .false.)
    call check(buf_all_text(d%b) == "onethree two" // nl // "x" // nl // "y", "a text from elsewhere")

    ! Wrapping after the last space that fits.
    call doc_segments("aaaa bbbb cccc", 10, starts, n)
    call check(n == 2 .and. starts(2) == 11, "wrap after a space")
    call doc_segments("abcdefghijkl", 5, starts, n)
    call check(n == 3 .and. starts(2) == 6 .and. starts(3) == 11, "hard wrap without spaces")
    call doc_segments("日本語日本語", 4, starts, n)
    call check(n == 3 .and. starts(2) == 7, "wide characters take two columns")

    ! Down moves by screen rows within a wrapped line, keeping the column.
    call doc_new(d, "aaaa bbbb cccc" // nl // "x")
    call at(1, 3)
    call doc_vertical(d, 1, 10, .false.)
    call check(all(d%cur == [1, 13]), "down to the wrapped row")
    call doc_vertical(d, 1, 10, .false.)
    call check(all(d%cur == [2, 2]), "down to the next line, column clamped")
    call doc_cursor_row(d, [1, 12], 10, seg, x)
    call check(seg == 2 .and. x == 1, "screen row and column of a position")

    ! Search, ignoring case for lower-case queries, wrapping around.
    call doc_new(d, "Alpha beta" // nl // "gamma ALPHA")
    found = doc_find(d, "alpha", .true.)
    call check(found .and. all(d%anc == [1, 1]) .and. all(d%cur == [1, 6]), "first match")
    found = doc_find(d, "alpha", .true.)
    call check(found .and. all(d%anc == [2, 7]), "next match on the next line")
    found = doc_find(d, "alpha", .true.)
    call check(found .and. all(d%anc == [1, 1]), "search wraps around")
    found = doc_find(d, "ALPHA", .true.)
    call check(found .and. all(d%anc == [2, 7]), "upper case matches exactly")

    ! Words and indentation.
    call doc_new(d, "one two  three")
    call doc_move(d, MOVE_WORD_RIGHT, .false.)
    call doc_move(d, MOVE_WORD_RIGHT, .false.)
    call check(all(d%cur == [1, 8]), "word right")
    call doc_backspace(d, .true.)
    call check(buf_all_text(d%b) == "one   three", "delete the word before")
    call doc_new(d, "a" // nl // "b")
    call doc_select_all(d)
    call doc_indent(d, .false.)
    call check(buf_all_text(d%b) == "    a" // nl // "    b", "indent selected lines")
    call doc_indent(d, .true.)
    call check(buf_all_text(d%b) == "a" // nl // "b", "outdent them again")

    if (failures > 0) error stop "editing tests failed"
    print '(a)', "editing tests passed"

contains

    subroutine select(from, to)
        integer, intent(in) :: from(2), to(2)
        d%anc = from
        d%cur = to
    end subroutine select

    subroutine at(l, c)
        !! Cursor at (l, c) without a selection.
        integer, intent(in) :: l, c
        d%cur = [l, c]
        d%anc = d%cur
    end subroutine at

    subroutine type_text(s)
        character(*), intent(in) :: s
        integer :: k
        do k = 1, len(s)
            call doc_insert(d, s(k:k))
        end do
    end subroutine type_text

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

end program test_doc
