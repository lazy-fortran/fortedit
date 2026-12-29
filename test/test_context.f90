program test_context
    !! What the model learns about modules in other files.
    use fortedit_sys, only: sys_mkdir_p, sys_write_file, sys_cwd
    use fortedit_buffer, only: buffer_t, buf_init
    use fortedit_context
    implicit none
    character(len=1), parameter :: nl = achar(10)
    character(len=:), allocatable :: source, root
    type(context_t) :: c
    type(buffer_t) :: b
    integer :: failures = 0
    logical :: ok

    source = "module grid_mod" // nl // &
        "    integer, parameter :: dp = kind(1d0), other = 3" // nl // &
        "    type, extends(base_t) :: grid_t" // nl // &
        "        integer :: n ! points" // nl // &
        "    end type grid_t" // nl // &
        "    type(grid_t) :: saved" // nl // &
        "contains" // nl // &
        "    pure subroutine Fill(g, &" // nl // &
        "        x)" // nl // &
        "        !! Fill it." // nl // &
        "        use other_mod, only: y" // nl // &
        "        type(grid_t), intent(inout) :: g" // nl // &
        "        real(dp), intent(in) :: &" // nl // &
        "            x" // nl // &
        "        integer :: i" // nl // &
        "        i = 3" // nl // &
        "    end subroutine Fill" // nl // &
        "    real function area(g)" // nl // &
        "        type(grid_t), intent(in) :: g" // nl // &
        "        area = 1" // nl // &
        "    end function area" // nl // &
        "end module grid_mod"
    call equal(module_interface(source, " fill "), "    pure subroutine Fill(g, &" // nl // &
        "        x)" // nl // "        !! Fill it." // nl // &
        "        type(grid_t), intent(inout) :: g" // nl // &
        "        real(dp), intent(in) :: &" // nl // "            x" // nl, "a procedure")
    call equal(module_interface(source, " grid_t dp "), &
        "    integer, parameter :: dp = kind(1d0), other = 3" // nl // &
        "    type, extends(base_t) :: grid_t" // nl // "        integer :: n ! points" // nl // &
        "    end type grid_t" // nl, "a type and a constant")
    call check(index(module_interface(source, ""), "real function area(g)") > 0 .and. &
        index(module_interface(source, ""), "area = 1") == 0, "all, without code")
    call equal(module_interface("subroutine s(a)", " s "), "subroutine s(a)" // nl, "one line")
    call equal(module_interface("", ""), "", "nothing")

    ! In a project: files by name, dependencies too, read again when needed.
    root = sys_cwd() // "/build/test_context/"
    ok = sys_mkdir_p(root // "src/deep") .and. sys_mkdir_p(root // "build/dependencies/lib/src") &
        .and. sys_mkdir_p(root // "build/old")
    call check(ok, "folders")
    call write("fpm.toml", "")
    call write("src/deep/grid.f90", source)
    call write("build/old/lib_m.f90", "integer, parameter :: wrong = 1")
    call write("build/dependencies/lib/src/lib_m.f90", "integer, parameter :: right = 1")
    call buf_init(b, "module m" // nl // "  USE grid_mod, only: size_of => area, & ! c" // nl // &
        "      & saved" // nl // "  use, intrinsic :: iso_c_binding" // nl // "use lib_m" // nl // &
        "  used = 1")
    b%path = root // "src/m.f90"
    call searched()
    call context_update(c, b)
    call equal(c%text, "! module grid_mod" // nl // "    real function area(g)" // nl // &
        "        type(grid_t), intent(in) :: g" // nl // "! module lib_m" // nl // &
        "integer, parameter :: right = 1" // nl, "two modules")
    call buf_init(b, "use m" // nl // "use missing" // nl // "x = 1")
    b%path = root // "src/m.f90"
    call context_update(c, b)
    call equal(c%text, "", "not itself, nor what is not there")
    call write("src/long.f90", repeat("integer, parameter :: long = 1" // nl, 400))
    call buf_init(b, "use long")
    b%path = root // "src/n.f90"
    c = context_t()
    call searched()
    call context_update(c, b)
    call check(len(c%text) > 5900 .and. len(c%text) <= 6000 .and. &
        c%text(len(c%text) - 1:) == "1" // nl, "whole lines up to the limit")

    if (failures > 0) error stop "context tests failed"
    print '(a)', "context tests passed"

contains

    subroutine searched()
        integer :: k
        do k = 1, 1000
            if (context_search(c, b%path)) return
        end do
        call check(.false., "the search ends")
    end subroutine searched

    subroutine write(path, text)
        character(*), intent(in) :: path, text
        logical :: ok
        call sys_write_file(root // path, text, ok)
        call check(ok, path)
    end subroutine write

    subroutine equal(got, expected, what)
        character(*), intent(in) :: got, expected, what
        call check(got == expected .and. len(got) == len(expected), &
            what // ":" // nl // got // "---" // nl // expected)
    end subroutine equal

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

end program test_context
