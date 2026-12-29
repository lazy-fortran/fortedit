module fortedit_fortran
    !! Fortran highlighting. Each line stands alone: a character constant that
    !! goes on in the next line loses its colour there.
    use fortedit_markdown, only: MD_TEXT, MD_MARK, MD_MATH, MD_CODE, MD_LIST, MD_HTML, MD_COMMENT
    implicit none
    private

    public :: fortran_line, is_fortran, is_fixed_form, opens_block, closes_block
    ! The colours are those of Markdown classes that look right for them.
    integer, parameter, public :: FT_TEXT = MD_TEXT, FT_KEYWORD = MD_MARK, FT_TYPE = MD_MATH, &
        FT_STRING = MD_CODE, FT_NUMBER = MD_LIST, FT_DIRECTIVE = MD_HTML, FT_COMMENT = MD_COMMENT

    character(len=*), parameter :: LETTERS = "abcdefghijklmnopqrstuvwxyz"
    character(len=*), parameter :: DIGITS = "0123456789"

    character(len=*), parameter :: TYPES = " integer real complex logical character double " // &
        "precision type class procedure parameter dimension allocatable pointer target save " // &
        "intent in out inout optional value external intrinsic public private protected " // &
        "volatile asynchronous contiguous bind codimension kind len deferred nopass pass " // &
        "non_overridable extends abstract sequence enum enumerator generic final "
    character(len=*), parameter :: KEYWORDS = " program module submodule subroutine function " // &
        "interface end endif enddo endprogram endmodule endsubroutine endfunction contains " // &
        "use only implicit none import result recursive pure elemental impure non_recursive " // &
        "if then else elseif elsewhere where endwhere do while concurrent forall select case " // &
        "default rank block associate critical endselect endtype endinterface endassociate " // &
        "endblock call return exit cycle stop error continue goto go to allocate deallocate " // &
        "nullify move_alloc print write read open close inquire rewind backspace flush format " // &
        "namelist data common equivalence include entry assignment operator is reduce local " // &
        "local_init shared sync all images memory wait endfile "

contains

    pure logical function is_fortran(path)
        character(*), intent(in) :: path
        is_fortran = index(" f90 f95 f03 f08 f18 f23 fpp f for ftn f77 ", &
            " " // extension(path) // " ") > 0 .and. len(extension(path)) > 0
    end function is_fortran

    pure logical function is_fixed_form(path)
        character(*), intent(in) :: path
        is_fixed_form = index(" f for ftn f77 ", " " // extension(path) // " ") > 0 .and. &
            len(extension(path)) > 0
    end function is_fixed_form

    pure function extension(path) result(ext)
        character(*), intent(in) :: path
        character(len=:), allocatable :: ext
        integer :: dot
        ext = ""
        dot = index(path, ".", back=.true.)
        if (dot > index(path, "/", back=.true.)) ext = lower(path(dot + 1:))
    end function extension

    pure logical function opens_block(line)
        !! The lines below `line` belong to it: a Fortran block or comment, or
        !! a line that ends like a block in other languages.
        character(*), intent(in) :: line
        character(len=:), allocatable :: t, first
        integer :: k
        t = trim(adjustl(lower(line)))
        opens_block = .false.
        if (len(t) == 0) return
        opens_block = scan(t(len(t):), "&{:(") > 0 .or. scan(t(1:1), "!#") > 0
        if (opens_block .or. closes_block(t)) return
        ! A construct may have a name: "outer: do i = 1, n".
        k = index(t, ": ")
        if (k > 1) then
            if (word_end(t, 1) == k - 1) t = adjustl(t(k + 1:))
        end if
        first = t(:max(1, word_end(t, 1)))
        opens_block = index(" do select associate block interface critical where forall ", &
            " " // first // " ") > 0 .or. ends_with(t, "then") .or. &
            (first == "type" .and. index(t, "type(") /= 1 .and. index(t, "type (") /= 1)
        if (opens_block) return
        ! Headers of procedures, with any prefix before.
        k = index(" " // t, " subroutine ")
        if (k == 0) k = index(" " // t, " function ")
        if (k > 0) opens_block = scan(t(:k), "='""") == 0 .and. ends_with(t, ")")
    end function opens_block

    pure logical function closes_block(line)
        !! `line` ends a Fortran block or the part of one before it.
        character(*), intent(in) :: line
        character(len=:), allocatable :: t
        t = adjustl(lower(line)) // " "
        closes_block = index(t, "end ") == 1 .or. index(t, "enddo") == 1 .or. &
            index(t, "endif") == 1 .or. index(t, "else") == 1 .or. index(t, "case") == 1 .or. &
            index(t, "contains ") == 1 .or. index(t, "}") == 1
    end function closes_block

    pure logical function ends_with(t, word)
        character(*), intent(in) :: t, word
        ends_with = .false.
        if (len_trim(t) >= len(word)) &
            ends_with = t(len_trim(t) - len(word) + 1:len_trim(t)) == word
    end function ends_with

    pure subroutine fortran_line(s, fixed, cls)
        !! Classes of the bytes of line `s`.
        character(*), intent(in) :: s
        logical, intent(in) :: fixed
        integer, intent(out) :: cls(:)
        character(len=:), allocatable :: t
        character(len=1) :: ch
        integer :: i, j, n
        n = len(s)
        cls(1:n) = FT_TEXT
        if (n == 0) return
        t = lower(s)
        if (t(1:1) == "#") then
            cls(1:n) = FT_DIRECTIVE
            return
        end if
        if (fixed .and. scan(t(1:1), "c*d") > 0) then
            cls(1:n) = merge(FT_DIRECTIVE, FT_COMMENT, index(t, "$") == 2)
            return
        end if
        i = 1
        do while (i <= n)
            ch = t(i:i)
            j = i
            if (ch == "!") then
                cls(i:n) = FT_COMMENT
                if (i < n) then
                    if (t(i + 1:i + 1) == "$") cls(i:n) = FT_DIRECTIVE
                end if
                return
            else if (ch == "'" .or. ch == '"') then
                ! A doubled quote ends one constant and starts the next.
                j = index(t(i + 1:), ch)
                j = merge(n, i + j, j == 0)
                cls(i:j) = FT_STRING
            else if (index(LETTERS // "_", ch) > 0) then
                j = word_end(t, i)
                cls(i:j) = word_class(t, i, j)
            else if (index(DIGITS, ch) > 0) then
                j = number_end(t, i)
                cls(i:j) = FT_NUMBER
            else if (ch == ".") then
                j = i + index(t(i + 1:), ".")
                if (j > i + 1) then
                    if (verify(t(i + 1:j - 1), LETTERS // "_") == 0) then
                        cls(i:j) = FT_KEYWORD
                    else
                        j = i
                    end if
                else
                    j = i
                end if
            end if
            i = j + 1
        end do
    end subroutine fortran_line

    pure integer function word_class(t, i, j) result(class)
        !! Components behind "%" and names before "=" are never keywords.
        character(*), intent(in) :: t
        integer, intent(in) :: i, j
        integer :: k
        class = FT_TEXT
        k = len_trim(t(:i - 1))
        if (k > 0) then
            if (t(k:k) == "%") return
        end if
        k = j + verify(t(j + 1:) // "x", " ")
        if (k < len(t)) then
            if (t(k:k) == "=" .and. t(k + 1:k + 1) /= "=" .and. &
                index(" kind len ", " " // t(i:j) // " ") == 0) return
        end if
        if (index(TYPES, " " // t(i:j) // " ") > 0) then
            class = FT_TYPE
        else if (index(KEYWORDS, " " // t(i:j) // " ") > 0) then
            class = FT_KEYWORD
        end if
    end function word_class

    pure integer function word_end(t, i) result(j)
        character(*), intent(in) :: t
        integer, intent(in) :: i
        j = verify(t(i:), LETTERS // DIGITS // "_")
        j = merge(len(t), i + j - 2, j == 0)
    end function word_end

    pure integer function number_end(t, i) result(j)
        !! Digits, a fraction, an exponent and a kind: 1.5e-3_dp. The point of
        !! 1.eq.2 belongs to the operator.
        character(*), intent(in) :: t
        integer, intent(in) :: i
        integer :: k
        j = digits_end(t, i)
        if (j < len(t)) then
            if (t(j + 1:j + 1) == ".") then
                k = j + 1 + verify(t(j + 2:) // " ", LETTERS // "_")
                if (.not. (k > j + 2 .and. t(min(k, len(t)):min(k, len(t))) == ".")) &
                    j = digits_end(t, j + 2)
            end if
        end if
        if (j < len(t)) then
            if (scan(t(j + 1:j + 1), "edq") > 0) then
                k = j + 2
                if (k <= len(t)) then
                    if (scan(t(k:k), "+-") > 0) k = k + 1
                end if
                if (digits_end(t, k) >= k) j = digits_end(t, k)
            end if
        end if
        if (j < len(t)) then
            if (t(j + 1:j + 1) == "_") j = word_end(t, j + 1)
        end if
    end function number_end

    pure integer function digits_end(t, i) result(j)
        !! Last of the digits from `i` on, i - 1 without any.
        character(*), intent(in) :: t
        integer, intent(in) :: i
        j = i - 1
        if (i > len(t)) return
        j = verify(t(i:), DIGITS)
        j = merge(len(t), i + j - 2, j == 0)
    end function digits_end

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

end module fortedit_fortran
