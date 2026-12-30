program test_unsaved
    !! Closing the window keeps unsaved text for the next start, and asks first
    !! where that is impossible.
    use iso_c_binding, only: c_char, c_int, c_null_char
    use iso_fortran_env, only: error_unit
    use fortui
    use fortui_backends, only: ui_window_open
    use fortui_input, only: KEY_NONE
    use fortui_testing, only: ui_inject_press
    use fortedit_app, only: app_init, app_frame, app_may_close
    use fortedit_sys, only: sys_read_file, sys_write_file, sys_cwd, sys_mkdir_p, sys_remove
    implicit none
    interface
        integer(c_int) function setenv(name, value, overwrite) bind(C, name="setenv")
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function setenv
    end interface

    type(ui_window_t) :: window
    character(len=:), allocatable :: dir, content
    character(len=512) :: files(1)
    integer :: failures = 0, stat
    logical :: ok, exists

    dir = sys_cwd() // "/build/test-unsaved"
    if (.not. sys_mkdir_p(dir // "/good")) error stop "no folder for the test"
    call sys_remove(dir // "/good/fortedit/unsaved.tsv")
    ! No folder can be made below a file.
    call sys_write_file(dir // "/blocked", "a file", ok)
    call set("XDG_RUNTIME_DIR", dir)
    call set("XDG_STATE_HOME", dir // "/blocked")
    call ui_window_open(window, "headless", 800, 600, "unsaved", stat=stat)
    if (stat /= 0) error stop "no headless host"
    files(1) = dir // "/one.txt"
    call sys_write_file(trim(files(1)), "old", ok)
    call app_init(files, dir, .true., .false.)
    call frames()

    call check(app_may_close(), "without changes it closes")
    call chord("x", 0)
    call chord("q", MOD_CTRL)
    call check(ui_should_close(), "Ctrl+Q asks to close")
    call check(.not. app_may_close(), "text that cannot be kept holds the window")
    call ui_window_keep_open(window)
    call frames()
    call check(.not. ui_should_close(), "the window stays")
    call chord("y", 0)
    call check(.not. app_may_close(), "another change is asked about again")
    call check(app_may_close(), "the second time it closes")

    call chord("z", 0)
    call set("XDG_STATE_HOME", dir // "/good")
    call check(app_may_close(), "text that is kept does not hold the window")
    call sys_read_file(dir // "/good/fortedit/unsaved-1.txt", content, ok, exists)
    call check(ok .and. exists .and. index(content, "z") > 0, "the text is there for the next start")

    call ui_shutdown()
    if (failures > 0) error stop 1
    print '(a)', "unsaved: all passed"

contains

    subroutine set(name, value)
        character(*), intent(in) :: name, value
        if (setenv(name // c_null_char, value // c_null_char, 1_c_int) /= 0) error stop "setenv"
    end subroutine set

    subroutine frames()
        integer :: k
        do k = 1, 2
            call ui_frame_begin()
            call app_frame()
            call ui_present()
        end do
    end subroutine frames

    subroutine chord(letter, mods)
        character, intent(in) :: letter
        integer, intent(in) :: mods
        call ui_inject_press(KEY_NONE, iachar(letter), mods)
        call frames()
    end subroutine chord

    subroutine check(passed, what)
        logical, intent(in) :: passed
        character(*), intent(in) :: what
        if (passed) return
        failures = failures + 1
        write (error_unit, '(2a)') "FAILED: ", what
        flush (error_unit)
    end subroutine check
end program test_unsaved
