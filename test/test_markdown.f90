program test_markdown
    !! Markdown classes of known lines and states carried across lines.
    use fortedit_markdown
    implicit none

    integer :: failures = 0
    integer :: cls(200)
    type(md_state_t) :: st

    call line("## Heading", st)
    call check(all(cls(1:2) == MD_MARK) .and. all(cls(4:10) == MD_HEADING), "ATX heading")
    call line("#hashtag", st)
    call check(all(cls(1:8) == MD_TEXT), "no space after # is text")
    call line("Some *emph* and **bold** here", st)
    call check(all(cls(6:11) == MD_EMPH) .and. all(cls(17:24) == MD_STRONG) .and. &
        cls(1) == MD_TEXT, "emphasis and strong")
    call line("snake_case_name stays", st)
    call check(all(cls(1:15) == MD_TEXT), "underscores inside words")
    call line("use `x = 1` here", st)
    call check(all(cls(5:11) == MD_CODE) .and. cls(13) == MD_TEXT, "code span")
    call line("see [docs](https://x.org/a) now", st)
    call check(all(cls(5:10) == MD_LINK) .and. all(cls(11:27) == MD_URL) .and. &
        cls(29) == MD_TEXT, "link and target")
    call line("- [x] done", st)
    call check(cls(1) == MD_LIST .and. all(cls(3:5) == MD_LIST) .and. cls(7) == MD_TEXT, &
        "task list item")
    call line("12. twelve", st)
    call check(all(cls(1:3) == MD_LIST), "numbered item")
    call line("> quoted", st)
    call check(cls(1) == MD_QUOTE, "block quote")
    call line("---", st)
    call check(all(cls(1:3) == MD_RULE), "rule")
    call line("an $E = mc^2$ inline", st)
    call check(all(cls(4:13) == MD_MATH) .and. cls(15) == MD_TEXT, "inline math")

    st = md_state_t()
    call line("```fortran", st)
    call check(all(cls(1:10) == MD_FENCE), "opening fence")
    call line("x = *not emphasis*", st)
    call check(all(cls(1:18) == MD_BLOCK), "fenced code is not Markdown")
    call line("```", st)
    call check(all(cls(1:3) == MD_FENCE), "closing fence")
    call line("*back*", st)
    call check(all(cls(1:6) == MD_EMPH), "Markdown after the fence")

    st = md_state_t()
    call md_line("---", .true., st, cls)
    call check(all(cls(1:3) == MD_META), "front matter opens on line 1")
    call line("title: x", st)
    call check(all(cls(1:8) == MD_META), "front matter body")
    call line("---", st)
    call line("# after", st)
    call check(cls(1) == MD_MARK, "front matter closes")

    st = md_state_t()
    call line("$$", st)
    call line("a_b^c", st)
    call check(all(cls(1:5) == MD_MATH), "display math block")
    call line("$$", st)
    call line("_x_", st)
    call check(all(cls(1:3) == MD_EMPH), "math block closes")

    if (failures > 0) error stop "markdown tests failed"
    print '(a)', "markdown tests passed"

contains

    subroutine line(s, state)
        character(*), intent(in) :: s
        type(md_state_t), intent(inout) :: state
        cls = -99
        call md_line(s, .false., state, cls)
    end subroutine line

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

end program test_markdown
