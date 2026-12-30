program test_app
    !! The editor from outside: keys and clicks in tabs, and what the files
    !! hold afterwards.
    use iso_fortran_env, only: error_unit
    use fortui
    use fortui_backends, only: ui_init
    use fortui_input, only: KEY_NONE
    use fortui_testing, only: ui_inject_pointer, ui_inject_press
    use fortedit_app, only: app_init, app_frame
    use fortedit_sys, only: sys_read_file, sys_write_file, sys_cwd, sys_mkdir_p
    implicit none

    character(len=1), parameter :: nl = achar(10)
    integer :: failures = 0, stat, k
    character(len=:), allocatable :: dir, many
    character(len=512) :: files(3)
    logical :: ok

    call ui_init("headless", 800, 600, "app", stat=stat)
    if (stat /= 0) error stop "no headless host"
    dir = sys_cwd() // "/build/test-app"
    if (.not. sys_mkdir_p(dir)) error stop "no folder for the test"
    many = repeat("a line" // nl, 100)
    files = [character(512) :: dir // "/one.txt", dir // "/two.txt", &
        dir // "/other.txt"]
    call sys_write_file(trim(files(1)), many, ok)
    call sys_write_file(trim(files(2)), "short", ok)
    call app_init(files(:2), dir, .false., .false.)
    call frames()

    ! "Save as" was asked about the first file, not about the one clicked then.
    call click_tab(1)
    call chord("S", MOD_CTRL + MOD_SHIFT)
    call click_tab(2)
    call press(KEY_ENTER)
    call check(content(1) == many, "the first file keeps its text")

    ! A search begins where the cursor of the shown tab is.
    call click_tab(1)
    call press(KEY_END, MOD_CTRL)
    call chord("f", MOD_CTRL)
    call click_tab(2)
    call chord("z", 0)
    call press(KEY_ESCAPE)
    call press(KEY_HOME, MOD_CTRL)
    call chord("s", MOD_CTRL)
    call check(index(content(2), "short") > 0, "the second file keeps its text")

    ! The second Ctrl+W closes only what the first one asked about.
    call click_tab(1)
    call chord("x", 0)
    call click_tab(2)
    call chord("y", 0)
    call chord("w", MOD_CTRL)
    call click_tab(1)
    call chord("w", MOD_CTRL)
    call press(KEY_HOME, MOD_CTRL)
    call chord("s", MOD_CTRL)
    call check(index(content(1), "x") > 0, "the first file is still open with its change")

    ! "Save as" asks before it replaces another file.
    call sys_write_file(trim(files(3)), "other", ok)
    call chord("S", MOD_CTRL + MOD_SHIFT)
    call erase(len("one.txt"))
    call write_text("other.txt")
    call press(KEY_ENTER)
    call check(content(3) == "other", "a file that exists is not replaced at once")
    call write_text("x")
    call erase(1)
    call press(KEY_ENTER)
    call check(content(3) == "other", "another key takes the question back")
    call press(KEY_ENTER)
    call check(content(3) == content(1), "Enter again replaces it")

    ! What another program wrote since is not overwritten without a question.
    call sys_write_file(trim(files(3)), "from elsewhere", ok)
    call chord("x", 0)
    call chord("s", MOD_CTRL)
    call check(content(3) == "from elsewhere", "a file changed elsewhere is not overwritten at once")
    call chord("y", 0)
    call chord("s", MOD_CTRL)
    call check(content(3) == "from elsewhere", "another change is asked about again")
    call chord("s", MOD_CTRL)
    call check(index(content(3), "xy") > 0, "Ctrl+S again overwrites it")
    call chord("z", 0)
    call chord("s", MOD_CTRL)
    call check(index(content(3), "xyz") > 0, "its own file is saved without a question")

    call ui_shutdown()
    if (failures > 0) error stop 1
    print '(a)', "app: all passed"

contains

    subroutine frames()
        do k = 1, 2
            call ui_frame_begin()
            call app_frame()
            call ui_present()
        end do
    end subroutine frames

    subroutine press(key, mods)
        integer, intent(in) :: key
        integer, intent(in), optional :: mods
        integer :: held
        held = 0
        if (present(mods)) held = mods
        call ui_inject_press(key, 0, held)
        call frames()
    end subroutine press

    subroutine chord(letter, mods)
        character, intent(in) :: letter
        integer, intent(in) :: mods
        call ui_inject_press(KEY_NONE, iachar(letter), mods)
        call frames()
    end subroutine chord

    subroutine write_text(letters)
        character(*), intent(in) :: letters
        integer :: i
        do i = 1, len(letters)
            call chord(letters(i:i), 0)
        end do
    end subroutine write_text

    subroutine erase(n)
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            call press(KEY_BACKSPACE)
        end do
    end subroutine erase

    subroutine click_tab(n)
        !! The tabs are " one.txt " and " two.txt " with a cell between them,
        !! perhaps with a mark for changes.
        integer, intent(in) :: n
        real :: w, h
        call ui_cell_metrics(14.0, w, h)
        call ui_inject_pointer(w * merge(3.5, 14.5, n == 1), 0.5 * h, .true.)
        call frames()
        call ui_inject_pointer(w * merge(3.5, 14.5, n == 1), 0.5 * h, .false.)
        call frames()
    end subroutine click_tab

    function content(n) result(text)
        integer, intent(in) :: n
        character(len=:), allocatable :: text
        logical :: exists
        call sys_read_file(trim(files(n)), text, ok, exists)
    end function content

    subroutine check(passed, what)
        logical, intent(in) :: passed
        character(*), intent(in) :: what
        if (passed) return
        failures = failures + 1
        write (error_unit, '(2a)') "FAILED: ", what
        flush (error_unit)     ! also when a later step crashes
    end subroutine check
end program test_app
