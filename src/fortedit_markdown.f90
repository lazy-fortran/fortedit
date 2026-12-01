module fortedit_markdown
    !! Markdown highlighting, line by line. Each line gets a class per byte
    !! (MD_*) from the state the line before left behind: inside a fenced
    !! code block, YAML front matter, a $$ math block or an HTML comment.
    implicit none
    private

    public :: md_line, md_state_t
    integer, parameter, public :: MD_TEXT = 0, MD_HEADING = 1, MD_MARK = 2, MD_EMPH = 3, &
        MD_STRONG = 4, MD_CODE = 5, MD_FENCE = 6, MD_BLOCK = 7, MD_LINK = 8, MD_URL = 9, &
        MD_LIST = 10, MD_QUOTE = 11, MD_RULE = 12, MD_HTML = 13, MD_MATH = 14, MD_META = 15, &
        MD_TABLE = 16, MD_STRIKE = 17, MD_ESCAPE = 18, MD_COMMENT = 19
    integer, parameter, public :: MD_CLASSES = 20

    integer, parameter :: S_TEXT = 0, S_FENCE = 1, S_META = 2, S_MATH = 3, S_COMMENT = 4

    type :: md_state_t
        integer :: kind = S_TEXT
        ! Fence character ("`" or "~") and length of the opening fence.
        character :: fence = " "
        integer :: fence_len = 0
    end type md_state_t

contains

    subroutine md_line(s, first, state, cls)
        !! Classes of the bytes of line `s`; `state` enters as the state before
        !! the line and leaves as the state after it. `first` marks line 1,
        !! where front matter may start.
        character(*), intent(in) :: s
        logical, intent(in) :: first
        type(md_state_t), intent(inout) :: state
        integer, intent(out) :: cls(:)
        integer :: i, ind, n, k
        character :: ch

        cls(1:len(s)) = MD_TEXT
        select case (state%kind)
        case (S_FENCE)
            if (closes_fence(s, state)) then
                cls(1:len(s)) = MD_FENCE
                state = md_state_t()
            else
                cls(1:len(s)) = MD_BLOCK
            end if
            return
        case (S_META)
            cls(1:len(s)) = MD_META
            if (trim(s) == "---" .or. trim(s) == "...") state = md_state_t()
            return
        case (S_MATH)
            cls(1:len(s)) = MD_MATH
            if (index(s, "$$") > 0) state = md_state_t()
            return
        case (S_COMMENT)
            k = index(s, "-->")
            if (k == 0) then
                cls(1:len(s)) = MD_COMMENT
                return
            end if
            cls(1:k + 2) = MD_COMMENT
            state = md_state_t()
            call inline(s, k + 3, cls)
            return
        end select

        if (first .and. trim(s) == "---") then
            cls(1:len(s)) = MD_META
            state%kind = S_META
            return
        end if
        ind = indent(s)
        if (ind >= len(s) + 1) return
        ! Four spaces or more: indented code.
        if (ind >= 5) then
            cls(1:len(s)) = MD_BLOCK
            return
        end if
        ch = s(ind:ind)
        ! Fenced code: three or more backticks or tildes.
        if (ch == "`" .or. ch == "~") then
            n = run(s, ind, ch)
            if (n >= 3 .and. (ch == "~" .or. index(s(ind + n:), "`") == 0)) then
                cls(1:len(s)) = MD_FENCE
                state%kind = S_FENCE
                state%fence = ch
                state%fence_len = n
                return
            end if
        end if
        if (s(ind:) == "$$" .or. (len(s) - ind >= 1 .and. s(ind:min(len(s), ind + 1)) == "$$" &
            .and. index(s(ind + 2:), "$$") == 0)) then
            cls(1:len(s)) = MD_MATH
            state%kind = S_MATH
            return
        end if
        if (ch == "#") then
            n = run(s, ind, "#")
            if (n <= 6) then
                if (ind + n > len(s)) then
                    cls(ind:len(s)) = MD_MARK
                    return
                else if (s(ind + n:ind + n) == " ") then
                    cls(ind:len(s)) = MD_HEADING
                    cls(ind:ind + n - 1) = MD_MARK
                    return
                end if
            end if
        end if
        if (is_rule(s, ind)) then
            cls(1:len(s)) = MD_RULE
            return
        end if
        i = ind
        ! Block quotes, possibly nested.
        do while (i <= len(s))
            if (s(i:i) /= ">") exit
            cls(i) = MD_QUOTE
            i = i + 1
            if (i <= len(s)) then
                if (s(i:i) == " ") i = i + 1
            end if
        end do
        i = list_marker(s, i, cls)
        if (index(s, "<!--") > 0 .and. index(s, "-->") == 0) then
            k = index(s, "<!--")
            call inline(s(1:k - 1), i, cls)
            cls(k:len(s)) = MD_COMMENT
            state%kind = S_COMMENT
            return
        end if
        call inline(s, i, cls)
        if (scan(s, "|") > 0 .and. (s(ind:ind) == "|" .or. index(s, " | ") > 0)) then
            do k = 1, len(s)
                if (s(k:k) == "|" .and. cls(k) == MD_TEXT) cls(k) = MD_TABLE
                if (is_table_rule(s) .and. cls(k) == MD_TEXT) cls(k) = MD_TABLE
            end do
        end if
    end subroutine md_line

    pure integer function indent(s) result(i)
        !! First byte that is not a space (tabs count as four spaces' worth by
        !! being one byte; only spaces matter here).
        character(*), intent(in) :: s
        i = verify(s, " ")
        if (i == 0) i = len(s) + 1
    end function indent

    pure integer function run(s, i, ch) result(n)
        character(*), intent(in) :: s
        integer, intent(in) :: i
        character, intent(in) :: ch
        n = 0
        do while (i + n <= len(s))
            if (s(i + n:i + n) /= ch) exit
            n = n + 1
        end do
    end function run

    logical function closes_fence(s, state)
        character(*), intent(in) :: s
        type(md_state_t), intent(in) :: state
        integer :: ind, n
        ind = indent(s)
        closes_fence = .false.
        if (ind > len(s) .or. ind > 4) return
        n = run(s, ind, state%fence)
        closes_fence = n >= state%fence_len .and. len_trim(s(ind + n:)) == 0
    end function closes_fence

    logical function is_rule(s, ind)
        character(*), intent(in) :: s
        integer, intent(in) :: ind
        character :: ch
        integer :: k, count
        is_rule = .false.
        ch = s(ind:ind)
        if (ch /= "-" .and. ch /= "*" .and. ch /= "_") return
        count = 0
        do k = ind, len(s)
            if (s(k:k) == ch) then
                count = count + 1
            else if (s(k:k) /= " ") then
                return
            end if
        end do
        is_rule = count >= 3
    end function is_rule

    logical function is_table_rule(s)
        !! A table's delimiter row, such as "| --- | :-: |".
        character(*), intent(in) :: s
        is_table_rule = len_trim(s) > 0 .and. verify(trim(s), " |-:") == 0 .and. index(s, "-") > 0
    end function is_table_rule

    integer function list_marker(s, i0, cls) result(i)
        !! Bullet or number of a list item at `i0`, with a task box; the byte
        !! after the marker.
        character(*), intent(in) :: s
        integer, intent(in) :: i0
        integer, intent(inout) :: cls(:)
        integer :: j
        i = i0
        if (i > len(s)) return
        j = i + verify(s(i:), " ") - 1
        if (j < i) return
        if (scan(s(j:j), "-*+") > 0) then
            if (j + 1 <= len(s)) then
                if (s(j + 1:j + 1) /= " ") return
            end if
            cls(j) = MD_LIST
            i = j + 2
        else if (scan(s(j:j), "0123456789") > 0) then
            i = j + verify(s(j:), "0123456789") - 1
            if (i < j .or. i > len(s)) then
                i = i0
                return
            end if
            if (scan(s(i:i), ".)") == 0) then
                i = i0
                return
            end if
            if (i + 1 <= len(s)) then
                if (s(i + 1:i + 1) /= " ") then
                    i = i0
                    return
                end if
            end if
            cls(j:i) = MD_LIST
            i = i + 2
        else
            return
        end if
        if (i + 2 <= len(s)) then
            if (s(i:i) == "[" .and. s(i + 2:i + 2) == "]" .and. scan(s(i + 1:i + 1), " xX") > 0) then
                cls(i:i + 2) = MD_LIST
                i = i + 3
            end if
        end if
    end function list_marker

    subroutine inline(s, from, cls)
        !! Spans inside a line: escapes, code, math, links, URLs, HTML,
        !! strong, emphasis and strike-through.
        character(*), intent(in) :: s
        integer, intent(in) :: from
        integer, intent(inout) :: cls(:)
        integer :: i, j, n, close, k
        i = max(1, from)
        do while (i <= len(s))
            select case (s(i:i))
            case ("\")
                if (i < len(s)) then
                    if (scan(s(i + 1:i + 1), "\`*_{}[]()#+-.!<>$|~") > 0) then
                        cls(i:i + 1) = MD_ESCAPE
                        i = i + 2
                        cycle
                    end if
                end if
            case ("`")
                n = run(s, i, "`")
                close = find_run(s, i + n, "`", n)
                if (close > 0) then
                    cls(i:close + n - 1) = MD_CODE
                    i = close + n
                    cycle
                end if
                i = i + n
                cycle
            case ("$")
                if (i < len(s)) then
                    if (s(i + 1:i + 1) /= " " .and. s(i + 1:i + 1) /= "$") then
                        close = index(s(i + 1:), "$")
                        if (close > 0) then
                            close = i + close
                            if (s(close - 1:close - 1) /= " ") then
                                cls(i:close) = MD_MATH
                                i = close + 1
                                cycle
                            end if
                        end if
                    end if
                end if
            case ("!", "[")
                j = i
                if (s(i:i) == "!") then
                    if (i == len(s)) exit
                    if (s(i + 1:i + 1) /= "[") then
                        i = i + 1
                        cycle
                    end if
                    j = i + 1
                end if
                close = index(s(j + 1:), "]")
                if (close > 0) then
                    close = j + close
                    cls(i:close) = MD_LINK
                    i = close + 1
                    if (i <= len(s)) then
                        if (s(i:i) == "(") then
                            k = index(s(i:), ")")
                            if (k > 0) then
                                cls(i:i + k - 1) = MD_URL
                                i = i + k
                            end if
                        else if (s(i:i) == "[") then
                            k = index(s(i:), "]")
                            if (k > 0) then
                                cls(i:i + k - 1) = MD_URL
                                i = i + k
                            end if
                        else if (s(i:i) == ":") then
                            cls(i:len(s)) = MD_URL
                            exit
                        end if
                    end if
                    cycle
                end if
            case ("<")
                close = index(s(i:), ">")
                if (close > 1) then
                    if (index(s(i:i + close - 1), " ") == 0 .or. scan(s(i + 1:i + 1), &
                        "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ/!") > 0) then
                        if (index(s(i:i + close - 1), "://") > 0 .or. index(s(i:i + close - 1), "@") > 0) then
                            cls(i:i + close - 1) = MD_URL
                        else
                            cls(i:i + close - 1) = MD_HTML
                        end if
                        i = i + close
                        cycle
                    end if
                end if
            case ("h")
                if (starts(s, i, "https://") .or. starts(s, i, "http://")) then
                    j = i + scan(s(i:), " )>") - 1
                    if (j < i) j = len(s) + 1
                    cls(i:j - 1) = MD_URL
                    i = j
                    cycle
                end if
            case ("*", "_")
                n = run(s, i, s(i:i))
                if (s(i:i) == "_" .and. i > 1) then
                    if (is_word(s(i - 1:i - 1))) then
                        i = i + n
                        cycle
                    end if
                end if
                if (i + n <= len(s)) then
                    if (s(i + n:i + n) /= " ") then
                        close = find_run(s, i + n, s(i:i), min(n, 3))
                        if (close > 0) then
                            if (min(n, 3) >= 2) then
                                cls(i:close + min(n, 3) - 1) = MD_STRONG
                            else
                                cls(i:close) = MD_EMPH
                            end if
                            if (min(n, 3) == 3) cls(i:close + 2) = MD_STRONG
                            i = close + min(n, 3)
                            cycle
                        end if
                    end if
                end if
                i = i + n
                cycle
            case ("~")
                n = run(s, i, "~")
                if (n == 2) then
                    close = find_run(s, i + 2, "~", 2)
                    if (close > 0) then
                        cls(i:close + 1) = MD_STRIKE
                        i = close + 2
                        cycle
                    end if
                end if
                i = i + n
                cycle
            end select
            i = i + 1
        end do
    end subroutine inline

    integer function find_run(s, from, ch, n) result(at)
        !! Start of the next run of exactly `n` characters `ch` from `from`,
        !! not preceded by a space (emphasis) — 0 if none.
        character(*), intent(in) :: s
        integer, intent(in) :: from, n
        character, intent(in) :: ch
        integer :: i, m
        at = 0
        i = from
        do while (i <= len(s))
            if (s(i:i) == ch) then
                m = run(s, i, ch)
                if (m == n .or. (ch /= "`" .and. m >= n)) then
                    if (ch == "`" .or. s(i - 1:i - 1) /= " ") then
                        at = i
                        return
                    end if
                end if
                i = i + m
            else
                i = i + 1
            end if
        end do
    end function find_run

    pure logical function starts(s, i, prefix)
        character(*), intent(in) :: s, prefix
        integer, intent(in) :: i
        starts = .false.
        if (i + len(prefix) - 1 > len(s)) return
        starts = s(i:i + len(prefix) - 1) == prefix
    end function starts

    pure logical function is_word(ch)
        character, intent(in) :: ch
        is_word = scan(ch, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789") > 0 &
            .or. iachar(ch) >= 128
    end function is_word

end module fortedit_markdown
