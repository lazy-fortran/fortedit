program test_format
    !! Fortran formatted while it is typed: every key goes through the calls of
    !! the editor, and the text must come out as it stands here.
    use fortedit_buffer, only: buf_all_text
    use fortedit_doc
    implicit none
    character(len=1), parameter :: nl = achar(10)
    integer :: failures = 0
    type(doc_t) :: d
    logical :: ok

    call typed("blocks", "program p" // nl // "integer::i" // nl // "do i=1,3" // nl // &
        "if(i==2)then" // nl // "print *,i" // nl // "else" // nl // "endpoint=1" // nl // &
        "end if" // nl // "end do" // nl // "contains" // nl // "subroutine s" // nl // &
        "end subroutine s" // nl // "end program p", &
        "program p" // nl // "    integer :: i" // nl // "    do i = 1, 3" // nl // &
        "        if (i == 2) then" // nl // "            print *, i" // nl // "        else" // nl // &
        "            endpoint = 1" // nl // "        end if" // nl // "    end do" // nl // &
        "contains" // nl // "    subroutine s" // nl // "    end subroutine s" // nl // "end program p")
    call typed("cases", "select case(i)" // nl // "case(1)" // nl // "a=1" // nl // "case default" // &
        nl // "a=2" // nl // "end select", "select case (i)" // nl // "case (1)" // nl // "    a = 1" // &
        nl // "case default" // nl // "    a = 2" // nl // "end select")
    call typed("Enter in a statement", "call f(a," // nl // "b, &" // nl // "c)" // nl // "x=a+" // nl // &
        "b" // nl // "y=1", "call f(a, &" // nl // "    b, &" // nl // "    c)" // nl // "x = a+ &" // nl // &
        "    b" // nl // "y = 1")
    call typed("a line that gets too long", "call some_procedure_name(first_argument_name, " // &
        "second_argument_name, third_argument_names)" // nl // "x=1", &
        "call some_procedure_name(first_argument_name, second_argument_name, &" // nl // &
        "    third_argument_names)" // nl // "x = 1")
    call typed("a comment that gets too long", "program p" // nl // "!> " // repeat("word ", 18) // "end", &
        "program p" // nl // "    !> " // repeat("word ", 15) // "word" // nl // "    !! word word end")
    call typed("a long text stays", "s = '" // repeat("abc", 40) // "'", &
        "s = '" // repeat("abc", 40) // "'")
    call typed("a directive stays", "!$omp parallel do private(" // repeat("name, ", 14) // "k)", &
        "!$omp parallel do private(" // repeat("name, ", 14) // "k)")

    ! The lines of the file stay as they are, and new ones follow their style.
    call open_text("module m" // nl // "contains" // nl // "subroutine s" // nl // "  integer::k" // nl // &
        "end subroutine", 4, 13)
    call type_text(nl // "do k=1,2" // nl // "k=k" // nl // "end do")
    call check("style of the file", "module m" // nl // "contains" // nl // "subroutine s" // nl // &
        "  integer :: k" // nl // "  do k = 1, 2" // nl // "    k = k" // nl // "  end do" // nl // &
        "end subroutine")
    if (any(d%cur /= [7, 9])) call fail("cursor behind end do")

    ! Enter within a line.
    call open_text("if (a) then" // nl // "    call f(a, b)" // nl // "end if", 2, 14)
    call type_text(nl)
    call check("within parentheses", "if (a) then" // nl // "    call f(a, &" // nl // "        b)" // nl // "end if")
    if (any(d%cur /= [3, 9])) call fail("cursor before b")
    call open_text("if (a) then" // nl // "    x = 1 end if", 2, 10)
    call type_text(nl)
    call check("before the end of a block", "if (a) then" // nl // "    x = 1" // nl // "end if")
    call open_text("! one two", 1, 6)
    call type_text(nl)
    call check("within a comment", "! one" // nl // "! two")
    call open_text("x = a + b", 1, 6)
    call type_text(nl)
    call check("before an operator", "x = a &" // nl // "    + b")

    ! One undo takes back Enter with all it did.
    call open_text("if(a)then", 1, 10)
    call type_text(nl)
    call doc_undo(d)
    call check("undo", "if(a)then")

    ! Everything, and the selected lines. The cursor stays at its text.
    call open_text("if(a)then" // nl // "b=1" // nl // "c=2" // nl // "endif", 3, 2)
    call doc_format(d, ok)
    call check("everything", "if (a) then" // nl // "    b = 1" // nl // "    c = 2" // nl // "endif")
    if (.not. ok .or. any(d%cur /= [3, 6])) call fail("cursor behind c")
    call doc_undo(d)
    call check("undo of everything", "if(a)then" // nl // "b=1" // nl // "c=2" // nl // "endif")
    d%anc = [2, 1]
    d%cur = [3, 1]
    call doc_format(d, ok)
    call check("selected lines", "if(a)then" // nl // "    b = 1" // nl // "c=2" // nl // "endif")

    ! Blanks and Tabs of habit, on a line that is indented already.
    call open_text("", 1, 1)
    call type_text("program p" // nl // "    integer :: i" // nl // achar(9) // "do i = 1, 3" // nl // &
        "  print *, i" // nl // achar(9) // achar(9) // "a")
    call check("own blanks", "program p" // nl // "    integer :: i" // nl // "    do i = 1, 3" // nl // &
        "        print *, i" // nl // "        a")
    call open_text("", 1, 1)
    call type_text("program p" // nl)
    d%anc = [2, 1]
    call doc_delete_selection(d)
    call type_text("  integer :: i")
    call check("two blanks in a new file", "program p" // nl // "    integer :: i")
    call open_text("program p" // nl // nl // "  i = 1" // nl // "end program p", 2, 1)
    call type_text("    integer :: i")
    call check("style of the lines behind", "program p" // nl // "  integer :: i" // nl // "  i = 1" // nl // &
        "end program p")
    call open_text("do i = 1, 3" // nl // nl // "end do", 2, 1)
    call type_text(achar(9))
    if (d%cur(2) /= 5) call fail("Tab on an empty line")
    call type_text(achar(9))
    if (d%cur(2) /= 5) call fail("a second Tab")

    ! Enter, blanks and Tabs in a statement that goes on, labels and directives.
    call open_text("", 1, 1)
    call type_text("x = a + &" // nl // achar(9) // "b" // nl // "10 continue" // nl // "#ifdef A")
    call check("no statements", "x = a + &" // nl // "    b" // nl // "10 continue" // nl // "#ifdef A")

    ! A suggestion that was accepted on a line that stood wrong.
    call open_text("do i = 1, 3" // nl // "          a = i", 2, 16)
    call doc_fit(d)
    call check("not touched by typing", "do i = 1, 3" // nl // "          a = i")
    call doc_fit(d, accepted=.true.)
    call check("accepted", "do i = 1, 3" // nl // "    a = i")

    ! Other languages and fixed form are left alone.
    call open_text("", 1, 1, "a.py")
    call type_text("if a:" // nl // "x=1")
    call check("Python", "if a:" // nl // "x=1")
    call open_text("", 1, 1, "a.f")
    call type_text("      if(a)then" // nl // "x=1")
    call check("fixed form", "      if(a)then" // nl // "      x=1")
    call doc_format(d, ok)
    if (ok) call fail("fixed form is not formatted")

    if (failures > 0) error stop 1
    print '(a)', "format: all passed"

contains

    subroutine open_text(text, line, column, name)
        character(*), intent(in) :: text
        integer, intent(in) :: line, column
        character(*), intent(in), optional :: name
        call doc_new(d, text)
        if (present(name)) then
            call doc_set_language(d, name)
        else
            call doc_set_language(d, "a.f90")
        end if
        d%cur = [line, column]
        d%anc = d%cur
    end subroutine open_text

    subroutine type_text(text)
        character(*), intent(in) :: text
        integer :: k
        do k = 1, len(text)
            if (text(k:k) == nl) then
                call doc_newline(d)
            else if (text(k:k) == achar(9)) then
                call doc_indent(d, .false.)
            else
                call doc_insert(d, text(k:k))
                if (text(k:k) /= " ") call doc_fit(d)
            end if
        end do
    end subroutine type_text

    subroutine typed(name, text, expected)
        !! The last line is formatted by Enter, which `expected` leaves out.
        character(*), intent(in) :: name, text, expected
        call open_text("", 1, 1)
        call type_text(text // nl)
        d%anc = [d%cur(1) - 1, len(d%b%lines(d%cur(1) - 1)%s) + 1]
        call doc_delete_selection(d)
        call check(name, expected)
    end subroutine typed

    subroutine check(name, expected)
        character(*), intent(in) :: name, expected
        character(len=:), allocatable :: text
        text = buf_all_text(d%b)
        if (text == expected .and. len(text) == len(expected)) return
        call fail(name)
        print '(a)', text, "--- instead of", expected
    end subroutine check

    subroutine fail(name)
        character(*), intent(in) :: name
        failures = failures + 1
        print '(a)', "FAIL " // name
    end subroutine fail
end program test_format
