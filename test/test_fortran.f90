program test_fortran
    !! Classes of Fortran lines, one letter per byte: k keyword, t type or
    !! attribute, s string, n number, d directive, c comment, "." the rest.
    use fortedit_fortran
    implicit none
    integer :: failures = 0

    call line("    integer, intent(in) :: n  ! size", &
              "....ttttttt..tttttt.tt........cccccc")
    call line("end subroutine foo", "kkk.kkkkkkkkkk....")
    call line("x = 1.5e-3_dp*y1 + 2", "....nnnnnnnnn......n")
    call line("if (a.eq.1.and.b == 1.d0) stop", "kk...kkkknkkkkk.....nnnn..kkkk")
    call line("print *, 'it''s ! no', ""a'b""", "kkkkk....ssssssssssss..sssss")
    call line("s = 'open ! end", "....sssssssssss")
    call line("!$omp parallel do", "ddddddddddddddddd")
    call line("#ifdef REAL", "ddddddddddd")
    call line("call a%end(data = 3, KIND=dp)", "kkkk..............n..tttt....")
    call line("result = x == .true.", "..............kkkkkk")
    call line("", "")
    call line("1.", "nn")
    call line("a(1:2).", "..n.n..")
    call line("c old comment", "ccccccccccccc", .true.)
    call line("      call foo", "......kkkk....", .true.)
    call check(is_fortran("/a.b/x.F90") .and. is_fortran("x.f") .and. .not. is_fortran("x.md") &
        .and. .not. is_fortran("/a.f90/x"), "file names")
    call check(opens_block("  outer: do i = 1, n") .and. opens_block("if (a) THEN") .and. &
        opens_block("  pure real function f(x)") .and. opens_block("type :: t") .and. &
        opens_block("! sum of all") .and. opens_block("call f(a, &") .and. &
        opens_block("select case (k)"), "heads of blocks")
    call check(.not. opens_block("type(t) :: a") .and. .not. opens_block("if (a) x = 1") .and. &
        .not. opens_block("end function f") .and. .not. opens_block("s = 'a function (b)'") .and. &
        .not. opens_block("done = 1") .and. .not. opens_block(""), "no heads of blocks")
    call check(closes_block("  END DO") .and. closes_block("else if (a) then") .and. &
        closes_block("end") .and. closes_block("contains") .and. .not. closes_block("ending = 1") &
        .and. .not. closes_block(""), "ends of blocks")
    call check(is_fixed_form("x.f") .and. .not. is_fixed_form("x.f90"), "fixed form")

    if (failures > 0) error stop "fortran tests failed"
    print '(a)', "fortran tests passed"

contains

    subroutine line(s, expected, fixed)
        character(*), intent(in) :: s, expected
        logical, intent(in), optional :: fixed
        integer :: cls(max(1, len(s))), k
        character(len=len(s)) :: got
        logical :: is_fixed
        is_fixed = .false.
        if (present(fixed)) is_fixed = fixed
        call fortran_line(s, is_fixed, cls)
        do k = 1, len(s)
            select case (cls(k))
            case (FT_TEXT)
                got(k:k) = "."
            case (FT_KEYWORD)
                got(k:k) = "k"
            case (FT_TYPE)
                got(k:k) = "t"
            case (FT_STRING)
                got(k:k) = "s"
            case (FT_NUMBER)
                got(k:k) = "n"
            case (FT_DIRECTIVE)
                got(k:k) = "d"
            case (FT_COMMENT)
                got(k:k) = "c"
            case default
                got(k:k) = "?"
            end select
        end do
        call check(got == expected .and. len(got) == len(expected), &
            s // new_line("a") // "      " // got // new_line("a") // "      " // expected)
    end subroutine line

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

end program test_fortran
