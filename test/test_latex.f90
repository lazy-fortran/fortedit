program test_latex
    !! LaTeX: what of a suggested line is shown, and the colours.
    use fortedit_latex
    use fortedit_markdown, only: md_state_t, MD_TEXT, MD_MATH, MD_MARK, MD_COMMENT, MD_HEADING
    implicit none
    character(len=1), parameter :: nl = achar(10)
    integer :: failures = 0
    type(md_state_t) :: state
    integer :: cls(80)

    call strict("text", "", "The drift", .false.)
    call strict("behind a formula", "", "The drift $v$ of", .false.)
    call strict("in a formula", "", "The drift $v", .true.)
    call strict("behind an escaped dollar", "", "It costs 3 \$ and", .false.)
    call strict("equation", "\begin{equation}" // nl // "a = b" // nl, "c", .true.)
    call strict("behind an equation", "\begin{equation*}" // nl // "a" // nl // "\end{equation*}" // nl, "c", .false.)
    call strict("table", "\begin{tabular}{ll}" // nl, "a & ", .true.)
    call strict("behind a table", "\begin{tabular}{ll}" // nl // "\end{tabular}" // nl, "a", .false.)
    call strict("command", "", "The \text", .true.)
    call strict("reference", "", "See \ref{eq", .true.)
    call strict("caption", "", "\caption{The orbit", .false.)
    call strict("comment with a dollar", "% 3 $" // nl, "The", .false.)

    ! Text: ten characters have the log-likelihood `each`.
    call piece("sentence", " is conserved. The particle", -0.5, .false., "", " is conserved.")
    call piece("decimal number", " is 1.5 times larger. The", -0.5, .false., "", " is 1.5 times larger.")
    call piece("short form", " varies, see Fig. 2. The", -0.5, .false., "", " varies, see Fig. 2.")
    call piece("phrase", " is given by the sum of all the contributions", -3.0, .false., "", " is given by the sum")
    call piece("before the next clause", " is conserved in this field, where the other one", -2.4, .false., "", &
        " is conserved in this field")
    call piece("no invented citation", " is conserved \cite{north1963adiabatic}.", -0.6, .false., "", " is conserved")
    call piece("no invented number", " am Montag 20.02.2019 in Graz", -1.5, .false., "", " am Montag")
    call piece("formula in text", " $\mathbf{m} = \mu\,\mathbf{b}$ is conserved", -3.1, .false., "", " $\mathbf{m} = \mu\,\mathbf{b}$")
    call piece("no half formula in text", " moves along $\mathbf{b} + \mathbf{c}", -2.9, .false., "", " moves along")

    call piece("whole fraction", "\frac{p^2}{2m} + \mu B", -0.7, .true., "H = ", "\frac{p^2}{2m}")
    call piece("the first piece", "\frac{1}{2m} + \frac{1}{2}", -2.0, .true., "H = ", "\frac{1}{2m}")
    call piece("no half fraction", "\frac{p^2}{2m}", -5.0, .true., "H = ", "")
    call piece("right and its bracket", "b\right) + c", -1.6, .true., "\left(a + ", "b\right)")
    call piece("group open before", "p^2}{2m} + \mu B", -1.2, .true., "H = \frac{", "p^2}{2m}")
    call piece("brackets", "\left(a + b\right) c + d", -0.65, .true., "x = ", "\left(a + b\right)")
    call piece("arrow is no bracket", "a \leftarrow b + c", -0.6, .true., "$", "a \leftarrow b + c")

    call check(end_of("  mc + b", [-3.0, 0.0, -0.5, 0.0, 0.0, -4.0, 0.0, 0.0]) == 4, "indentation is no doubt")

    cls = -1
    call latex_line("a $x$ \section{T} % c", state, cls)
    call check(all(cls(:2) == MD_TEXT) .and. all(cls(3:5) == MD_MATH) .and. all(cls(7:14) == MD_MARK) .and. &
        cls(16) == MD_HEADING .and. all(cls(19:21) == MD_COMMENT), "colours of a line")
    call latex_line("\begin{align}", state, cls)
    call latex_line("x \% y", state, cls)
    call check(cls(1) == MD_MATH .and. cls(6) == MD_MATH, "colours in an equation")
    call latex_line("\end{align}", state, cls)
    call latex_line("x", state, cls)
    call check(cls(1) == MD_TEXT, "and behind it")

    if (failures > 0) error stop 1
    print '(a)', "latex tests passed"

contains

    subroutine strict(name, above, before, expected)
        character(*), intent(in) :: name, above, before
        logical, intent(in) :: expected
        call check(latex_is_strict(above, before) .eqv. expected, name)
    end subroutine strict

    subroutine piece(name, raw, each, is_strict, before, expected)
        character(*), intent(in) :: name, raw, before, expected
        real, intent(in) :: each
        logical, intent(in) :: is_strict
        real :: likely(len(raw))
        integer :: last
        logical :: known
        likely = each / 10.0
        call latex_end(raw, likely, 1, len(raw), .true., is_strict, before, last, known)
        call check(known .and. last == len(expected) .and. raw(:last) == expected, &
            name // ": [" // raw(:last) // "]")
    end subroutine piece

    integer function end_of(raw, likely)
        character(*), intent(in) :: raw
        real, intent(in) :: likely(:)
        logical :: known
        call latex_end(raw, likely, 1, len(raw), .false., .true., "", end_of, known)
    end function end_of

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check
end program test_latex
