module fortedit_launch
    !! Where `fed` opens files: the terminal it runs in, or the desktop window.
    !! The desktop is used only when the person typing can see it, which ssh
    !! sessions, also inside tmux, cannot.
    use fortedit_sys, only: sys_env, sys_isatty
    implicit none
    private

    public :: launch_facts_t, launch_mode, gather_facts, ipc_path
    integer, parameter, public :: MODE_TTY = 1, MODE_GUI = 2

    type :: launch_facts_t
        ! "--gui" or "--tty" given, else empty.
        character(len=8) :: forced = ""
        ! A terminal on standard input or output.
        logical :: tty = .false.
        ! A display server this process could use (X11 or Wayland), or macOS.
        logical :: display = .false.
        ! This process runs in an ssh session.
        logical :: ssh = .false.
        ! Inside tmux, the client last attached came over ssh, or without a
        ! display.
        logical :: tmux_remote = .false.
    end type launch_facts_t

contains

    pure integer function launch_mode(f) result(mode)
        !! MODE_GUI or MODE_TTY. Without a terminal ("Open with" on the
        !! desktop) the window is the only choice.
        type(launch_facts_t), intent(in) :: f
        if (f%forced == "gui") then
            mode = MODE_GUI
        else if (f%forced == "tty") then
            mode = MODE_TTY
        else if (.not. f%tty) then
            mode = MODE_GUI
        else if (f%ssh .or. f%tmux_remote) then
            mode = MODE_TTY
        else if (f%display) then
            mode = MODE_GUI
        else
            mode = MODE_TTY
        end if
    end function launch_mode

    subroutine gather_facts(forced, f)
        character(*), intent(in) :: forced
        type(launch_facts_t), intent(out) :: f
        f%forced = forced
        f%tty = sys_isatty(0) .or. sys_isatty(1)
#ifdef __APPLE__
        f%display = .true.
#else
        f%display = len(sys_env("DISPLAY")) > 0 .or. len(sys_env("WAYLAND_DISPLAY")) > 0
#endif
        f%ssh = len(sys_env("SSH_CONNECTION")) > 0 .or. len(sys_env("SSH_TTY")) > 0 .or. &
            len(sys_env("SSH_CLIENT")) > 0
        f%tmux_remote = .false.
        if (len(forced) == 0 .and. f%tty .and. .not. f%ssh .and. len(sys_env("TMUX")) > 0) &
            f%tmux_remote = tmux_says_remote()
    end subroutine gather_facts

    logical function tmux_says_remote()
        !! tmux copies SSH_CONNECTION and DISPLAY from each attaching client into
        !! the session; "-NAME" marks a variable the client did not have. A
        !! pane's own environment still holds what the server started with.
        character(len=:), allocatable :: out
        out = command_output("tmux show-environment SSH_CONNECTION 2>/dev/null; " // &
            "tmux show-environment DISPLAY 2>/dev/null")
        tmux_says_remote = index(out, "SSH_CONNECTION=") > 0
#ifndef __APPLE__
        if (index(out, "-DISPLAY") > 0) tmux_says_remote = .true.
#endif
    end function tmux_says_remote

    function command_output(command) result(out)
        character(*), intent(in) :: command
        character(len=:), allocatable :: out
        character(len=:), allocatable :: tmp
        character(len=512) :: line
        integer :: u, ios, stat
        tmp = sys_env("TMPDIR")
        if (len(tmp) == 0) tmp = "/tmp"
        tmp = tmp // "/fed-tmux-" // itoa(getpid_like()) // ".txt"
        call execute_command_line("{ " // command // "; } > '" // tmp // "'", exitstat=stat)
        out = ""
        open(newunit=u, file=tmp, action="read", iostat=ios)
        if (ios /= 0) return
        do
            read(u, '(a)', iostat=ios) line
            if (ios /= 0) exit
            out = out // trim(line) // achar(10)
        end do
        close(u, status="delete")
    end function command_output

    integer function getpid_like()
        !! A number that differs between concurrent runs.
        integer :: count
        call system_clock(count)
        getpid_like = abs(count)
    end function getpid_like

    function ipc_path() result(path)
        !! The FIFO of the window on this display, one per user and display.
        use fortedit_sys, only: sys_uid
        character(len=:), allocatable :: path, dir, display
        integer :: k
#ifdef __APPLE__
        ! Programs started by Finder see another TMPDIR than shells.
        dir = "/tmp"
#else
        dir = sys_env("XDG_RUNTIME_DIR")
        if (len(dir) == 0) dir = "/tmp"
#endif
        if (dir(len(dir):len(dir)) == "/") dir = dir(1:len(dir) - 1)
#ifdef __APPLE__
        display = "aqua"
#else
        display = sys_env("WAYLAND_DISPLAY")
        if (len(display) == 0) display = sys_env("DISPLAY")
#endif
        do k = 1, len(display)
            if (scan(display(k:k), "/: ") > 0) display(k:k) = "_"
        end do
        path = dir // "/fed-" // itoa(sys_uid()) // "-" // display
    end function ipc_path

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module fortedit_launch
