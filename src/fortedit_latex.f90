module fortedit_latex
    !! LaTeX: highlighting line by line, and how much of a suggested line is
    !! worth showing. Running text goes on to the end of its sentence or phrase,
    !! because another wording serves as well. A formula, a table or a command is
    !! right or wrong, so there only likely pieces count, and only whole ones.
    use fortedit_markdown, only: md_state_t, MD_TEXT, MD_HEADING, MD_MARK, MD_CODE, MD_MATH, &
        MD_LINK, MD_COMMENT
    implicit none
    private

    public :: is_latex, latex_line, latex_is_strict, latex_end

    integer, parameter :: S_TEXT = 0, S_FORMULA = 10
    character(len=1), parameter :: BACKSLASH = achar(92), NL = achar(10)
    character(len=*), parameter :: FORMULAS = " equation align gather multline eqnarray flalign " // &
        "alignat displaymath math split aligned gathered cases array matrix pmatrix bmatrix " // &
        "vmatrix subequations "
    character(len=*), parameter :: TABLES = " tabular tabularx longtable tikzpicture verbatim lstlisting "
    ! Log-likelihood down to which the longest piece of a formula is shown, and
    ! the first piece of LEAST_PIECE bytes without one. Of 25 places in formulas
    ! 84 % then show something, 76 % of it as in the original and none cut
    ! within a group, the same for a second limit of -3.5 and -5. At -6 a
    ! typical \left( ... \right) fits. The first limit alone gives 68 % and 94 %.
    real, parameter :: LEAST_STRICT = -1.2, LEAST_FIRST = -6.0
    integer, parameter :: LEAST_PIECE = 4
    ! Running text: a phrase of some ten words. It only keeps out rambling.
    real, parameter :: LEAST_PROSE = -10.0
    integer, parameter :: LEAST_BYTES = 2
    ! No phrase ends with these.
    character(len=*), parameter :: LINKS = " a an the of to in by with and or for is are was were that " // &
        "on at from as be which where when if its their this than into between all no not can " // &
        "der die das dem den des ein eine einer eines einem einen und oder von zu zum zur mit " // &
        "im ist sind wird werden dass als auf aus bei durch " // &
        "nach wobei wenn sich "

contains

    pure logical function is_latex(path)
        character(*), intent(in) :: path
        integer :: k
        k = index(path, ".", back=.true.)
        is_latex = .false.
        if (k > 0 .and. k < len(path)) &
            is_latex = index(" tex sty cls ltx ", " " // path(k + 1:) // " ") > 0
    end function is_latex

    ! --- highlighting -----------------------------------------------------------------------------

    pure subroutine latex_line(s, state, cls)
        !! Classes of the bytes of line `s`. `state` is that before the line and
        !! becomes that after it: inside a displayed formula or not.
        character(*), intent(in) :: s
        type(md_state_t), intent(inout) :: state
        integer, intent(out) :: cls(:)
        character(len=:), allocatable :: name, argument
        integer :: i, j, k, plain
        logical :: inline
        cls = MD_TEXT
        inline = .false.
        i = 1
        do while (i <= len(s))
            plain = merge(MD_MATH, MD_TEXT, inline .or. state%kind == S_FORMULA)
            j = i
            select case (s(i:i))
            case ("%")
                cls(i:len(s)) = MD_COMMENT
                return
            case ("$")
                if (i < len(s)) then
                    if (s(i + 1:i + 1) == "$") j = i + 1
                end if
                cls(i:j) = MD_MATH
                if (j > i) then
                    state%kind = merge(S_TEXT, S_FORMULA, state%kind == S_FORMULA)
                else
                    inline = .not. inline
                end if
            case (BACKSLASH)
                j = command_end(s, i)
                name = s(i + 1:j)
                cls(i:j) = MD_MARK
                if (name == "[" .or. name == "(") state%kind = S_FORMULA
                if (name == "]" .or. name == ")") state%kind = S_TEXT
                k = argument_end(s, j + 1)
                if (k > 0) then
                    argument = s(j + 2:k - 1)
                    select case (name)
                    case ("begin", "end")
                        cls(j + 2:k - 1) = MD_LINK
                        if (is_one_of(argument, FORMULAS)) &
                            state%kind = merge(S_FORMULA, S_TEXT, name == "begin")
                        j = k
                    case ("section", "subsection", "subsubsection", "chapter", "title", "paragraph", &
                        "section*", "subsection*", "subsubsection*", "chapter*")
                        cls(j + 2:k - 1) = MD_HEADING
                        j = k
                    case ("label", "ref", "eqref", "autoref", "cref", "Cref", "pageref", "cite", "citep", &
                        "citet", "input", "include", "includegraphics", "usepackage", "url")
                        cls(j + 2:k - 1) = MD_CODE
                        j = k
                    end select
                end if
            case default
                cls(i:i) = plain
            end select
            i = j + 1
        end do
    end subroutine latex_line

    pure integer function command_end(s, i) result(j)
        !! Last byte of the command whose backslash is at `i`.
        character(*), intent(in) :: s
        integer, intent(in) :: i
        j = i
        do while (j < len(s))
            if (.not. is_letter(s(j + 1:j + 1))) exit
            j = j + 1
        end do
        if (j == i) then
            j = min(i + 1, len(s))
        else if (j < len(s)) then
            if (s(j + 1:j + 1) == "*") j = j + 1
        end if
    end function command_end

    pure integer function argument_end(s, i) result(j)
        !! The `}` that belongs to a `{` at `i`, 0 without one in this line.
        character(*), intent(in) :: s
        integer, intent(in) :: i
        integer :: depth
        j = 0
        if (i > len(s)) return
        if (s(i:i) /= "{") return
        depth = 0
        do j = i, len(s)
            if (is_escaped(s, j)) cycle
            if (s(j:j) == "{") depth = depth + 1
            if (s(j:j) == "}") depth = depth - 1
            if (depth == 0) return
        end do
        j = 0
    end function argument_end

    ! --- suggestions ------------------------------------------------------------------------------

    pure logical function latex_is_strict(above, before) result(strict)
        !! Whether the text at the cursor is a formula, a table or a command.
        !! `above` are some lines before that of the cursor, `before` is its
        !! beginning.
        character(*), intent(in) :: above, before
        type(md_state_t) :: state
        integer, allocatable :: cls(:)
        character(len=:), allocatable :: name
        integer :: from, to, k, tables_open
        strict = .true.
        tables_open = 0
        from = 1
        allocate(cls(len(above) + 1))
        do while (from <= len(above))
            to = from + index(above(from:) // NL, NL) - 2
            call latex_line(above(from:to), state, cls(from:to))
            k = index(above(from:to), BACKSLASH // "begin{")
            if (k > 0) then
                name = above(from + k + 6:to)
                if (is_one_of(name(:index(name // "}", "}") - 1), TABLES)) tables_open = 1
            end if
            k = index(above(from:to), BACKSLASH // "end{")
            if (k > 0) then
                name = above(from + k + 4:to)
                if (is_one_of(name(:index(name // "}", "}") - 1), TABLES)) tables_open = 0
            end if
            from = to + 2
        end do
        if (tables_open > 0) return
        deallocate(cls)
        allocate(cls(len(before) + 1))
        call latex_line(before, state, cls)
        if (state%kind == S_FORMULA .or. modulo(dollars(before), 2) == 1) return
        ! In the name or in the argument of a command, but not in a text argument.
        k = index(before, BACKSLASH, back=.true.)
        if (k > 0) then
            to = command_end(before, k)
            if (to == len(before)) return
            if (before(to + 1:to + 1) == "{" .and. argument_end(before, to + 1) == 0) then
                name = before(k + 1:to)
                if (.not. is_one_of(name, " emph textbf textit footnote caption section subsection " // &
                    "subsubsection paragraph title chapter ")) return
            end if
        end if
        strict = .false.
    end function latex_is_strict

    pure subroutine latex_end(raw, likely, from, to, ended, strict, before, last, known)
        !! `last` byte of raw(from:to) to show, 0 for none. `known` means that
        !! more of the line, unless it has `ended`, would not change it.
        character(*), intent(in) :: raw, before
        real, intent(in) :: likely(:)
        integer, intent(in) :: from, to
        logical, intent(in) :: ended, strict
        integer, intent(out) :: last
        logical, intent(out) :: known
        real :: total
        integer :: k, clause
        last = 0
        clause = 0
        total = 0.0
        known = ended
        do k = from, to
            if (verify(raw(from:k - 1), " ") == 0 .and. likely(k) < 0.0) then
                ! How far to indent is no doubt about what follows.
                total = likely(k)
            else
                total = total + likely(k)
            end if
            if (strict .and. total < LEAST_STRICT) then
                known = last >= from
                if (known) known = len_trim(adjustl(raw(from:last))) >= LEAST_PIECE
                if (known) exit
            end if
            if (total < merge(LEAST_FIRST, LEAST_PROSE, strict)) then
                known = .true.
                exit
            end if
            ! The piece can end here only if the next byte shows it.
            if (k == to .and. .not. ended) exit
            if (.not. is_whole(raw(from:to), k - from + 1, before)) cycle
            if (strict) then
                ! An operator waits for its other side.
                if (k < to .and. scan(raw(k:k), "+-=*/<>&,") == 1) cycle
                if (total >= LEAST_STRICT) then
                    last = k
                else if (len_trim(adjustl(raw(from:k))) >= LEAST_PIECE) then
                    last = k
                    known = .true.
                    exit
                end if
                cycle
            end if
            if (total < LEAST_STRICT .and. (invents_key(raw(from:k)) .or. &
                invents_number(raw(from:k), before))) then
                known = .true.
                exit
            end if
            if (scan(raw(k:k), ",;:") == 1) then
                if (k - from > 15) clause = k - 1
                cycle
            end if
            if (scan(raw(k:k), ".?!") == 1) then
                if (k < to) then
                    if (raw(k + 1:k + 1) /= " " .or. is_short_form(raw(from:k - 1))) cycle
                end if
                last = k
                known = .true.
                clause = 0
                exit
            end if
            if (k == to .or. .not. is_link(raw(from:k), before)) last = k
        end do
        if (.not. known) return
        ! An unfinished sentence ends better before its next clause.
        if (.not. strict .and. clause > 0 .and. .not. (ended .and. last == to)) last = clause
        if (last > 0) then
            if (len_trim(adjustl(raw(from:last))) < LEAST_BYTES) last = 0
        end if
    end subroutine latex_end

    pure logical function is_whole(t, k, before) result(r)
        !! t(:k) ends behind a word, with no group, formula or bracket open that
        !! it opened itself.
        character(*), intent(in) :: t, before
        integer, intent(in) :: k
        integer :: i, depth, brackets
        r = .false.
        if (scan(t(k:k), " _^{([" // BACKSLASH) == 1 .and. .not. is_escaped(t, k)) return
        if (k < len(t)) then
            if (is_word(t(k:k)) .and. is_word(t(k + 1:k + 1))) return
            ! The argument of a command or an index follows.
            if (scan(t(k + 1:k + 1), "{_^") == 1) return
            ! The end of the group belongs to it.
            if (t(k + 1:k + 1) == "}") return
            if (t(k:k) == "-" .and. is_word(t(k + 1:k + 1))) return
            ! \left and \right come with their bracket.
            i = index(t(:k), BACKSLASH, back=.true.)
            if (i > 0) then
                if (is_one_of(t(i + 1:k), " left right big Big bigg Bigg bigl bigr Bigl Bigr ")) return
            end if
        end if
        depth = 0
        brackets = 0
        do i = 1, k
            if (t(i:i) == BACKSLASH) then
                if (starts(t(i:k), "left")) brackets = brackets + 1
                if (starts(t(i:k), "right")) brackets = brackets - 1
            end if
            if (is_escaped(t, i)) cycle
            if (t(i:i) == "{") depth = depth + 1
            if (t(i:i) == "}") depth = depth - 1
        end do
        if (depth > 0 .or. brackets > 0) return
        r = modulo(dollars(t(:k)), 2) == 0 .or. modulo(dollars(before), 2) == 1
    end function is_whole

    pure logical function starts(t, name)
        !! The command `name` and no longer one, such as \leftarrow.
        character(*), intent(in) :: t, name
        starts = .false.
        if (len(t) < len(name) + 1) return
        if (t(2:len(name) + 1) /= name) return
        starts = .true.
        if (len(t) > len(name) + 1) starts = .not. is_letter(t(len(name) + 2:len(name) + 2))
    end function starts

    pure logical function invents_key(t)
        !! A citation or reference, of which the model does not know the key.
        character(*), intent(in) :: t
        invents_key = index(t, BACKSLASH // "cite") > 0 .or. index(t, "ref{") > 0
    end function invents_key

    pure logical function invents_number(t, before)
        !! `t` ends with a digit outside of formulas: a date, a year, a value.
        character(*), intent(in) :: t, before
        invents_number = t(len(t):) >= "0" .and. t(len(t):) <= "9"
        if (invents_number) invents_number = modulo(dollars(before // t), 2) == 0
    end function invents_number

    pure logical function is_link(t, before)
        !! The last word of `before` and `t` connects to a next one.
        character(*), intent(in) :: t, before
        character(len=:), allocatable :: line
        integer :: k
        line = before // t
        k = len(line)
        do while (k > 0)
            if (.not. is_letter(line(k:k))) exit
            k = k - 1
        end do
        is_link = .false.
        if (k < len(line)) is_link = is_one_of(line(k + 1:), LINKS)
    end function is_link

    pure logical function is_short_form(t)
        !! The full stop behind `t` ends no sentence.
        character(*), intent(in) :: t
        character(len=:), allocatable :: last
        last = t(scan(t, " ~(", back=.true.) + 1:)
        is_short_form = index(" e.g i.e cf al vs Fig Figs Eq Eqs Sec Ref Refs bzw z.B d.h vgl Abb Gl ", &
            " " // last // " ") > 0
    end function is_short_form

    pure logical function is_one_of(name, list)
        !! Without the star of a name.
        character(*), intent(in) :: name, list
        integer :: n
        n = len(name)
        is_one_of = .false.
        if (n == 0) return
        if (name(n:n) == "*") n = n - 1
        is_one_of = index(list, " " // name(:n) // " ") > 0
    end function is_one_of

    pure integer function dollars(t) result(n)
        character(*), intent(in) :: t
        integer :: i
        n = 0
        do i = 1, len(t)
            if (t(i:i) == "$" .and. .not. is_escaped(t, i)) n = n + 1
        end do
    end function dollars

    pure logical function is_escaped(t, i) result(r)
        character(*), intent(in) :: t
        integer, intent(in) :: i
        integer :: k
        k = i - 1
        do while (k > 0)
            if (t(k:k) /= BACKSLASH) exit
            k = k - 1
        end do
        r = modulo(i - 1 - k, 2) == 1
    end function is_escaped

    pure logical function is_letter(ch)
        character(len=1), intent(in) :: ch
        is_letter = (ch >= "A" .and. ch <= "Z") .or. (ch >= "a" .and. ch <= "z")
    end function is_letter

    pure logical function is_word(ch)
        character(len=1), intent(in) :: ch
        is_word = is_letter(ch) .or. (ch >= "0" .and. ch <= "9") .or. iachar(ch) >= 128
    end function is_word

end module fortedit_latex
