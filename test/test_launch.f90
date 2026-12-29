program test_launch
    !! Where `fed` opens: the cases of a desktop user, of ssh and of tmux.
    use fortedit_launch
    implicit none

    integer :: failures = 0
    type(launch_facts_t) :: f

    f = launch_facts_t(tty=.true., display=.true.)
    call check(launch_mode(f) == MODE_RUNNING, "terminal on the desktop uses only a running window")
    f = launch_facts_t(tty=.true., display=.false.)
    call check(launch_mode(f) == MODE_TTY, "no display edits in the terminal")
    f = launch_facts_t(tty=.true., display=.true., ssh=.true.)
    call check(launch_mode(f) == MODE_TTY, "ssh with X forwarding stays in the terminal")
    f = launch_facts_t(tty=.true., display=.true., tmux_remote=.true.)
    call check(launch_mode(f) == MODE_TTY, "tmux attached over ssh stays in the terminal")
    f = launch_facts_t(tty=.false., display=.true.)
    call check(launch_mode(f) == MODE_GUI, "Open With on the desktop opens the window")
    f = launch_facts_t(tty=.true., display=.true., ssh=.true., forced="gui")
    call check(launch_mode(f) == MODE_GUI, "--gui wins")
    f = launch_facts_t(tty=.true., display=.true., forced="tty")
    call check(launch_mode(f) == MODE_TTY, "--tty wins")
    call check(index(socket_path(), "/fed-") > 0, "a socket per user and display")

    if (failures > 0) error stop "launch tests failed"
    print '(a)', "launch tests passed"

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

end program test_launch
