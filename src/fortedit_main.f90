module fortedit_main
    !! fortedit's command. `fed FILE...` opens the files in the terminal it
    !! runs in, or as tabs of an editor window that is open in front of the user
    !! (see fortedit_launch).
    use fortui, only: ui_run, ui_shutdown, ui_instance_send, ui_window_t, ui_window_keep_open
    use fortui_backends, only: ui_window_open
    use fortedit_sys
    use fortedit_launch
    use fortedit_app
    use fortedit_complete, only: COMPLETE_URL
    implicit none
    private

    public :: fortedit_run

    character(len=:), allocatable :: forced, base_dir
    character(len=4096), allocatable :: files(:)
    logical :: instance, help, show_version
    integer :: mode, nfiles
    type(launch_facts_t) :: facts

contains

    subroutine fortedit_run()
        call parse_args()
        if (help) then
            call usage()
            stop
        end if
        if (show_version) then
            print '(a)', "fed (fortedit) " // VERSION
            stop
        end if
        base_dir = sys_cwd()
        call absolute_paths()

        if (instance) then
            call run("gui")
            stop
        end if
        call gather_facts(forced, facts)
        mode = launch_mode(facts)
        if (mode /= MODE_TTY) then
            if (hand_over()) stop
        end if
        ! Without a terminal to give back this process is the window itself
        instance = mode == MODE_GUI .and. .not. facts%tty
        if (mode == MODE_GUI .and. facts%tty) then
            if (start_window()) stop
        end if
        call run(merge("gui", "tui", instance))
    end subroutine fortedit_run

    subroutine run(backend)
        character(*), intent(in) :: backend
        type(ui_window_t) :: window
        integer :: stat
        call ui_window_open(window, backend, 1100, 760, "fortedit", stat=stat)
        if (stat /= 0 .and. backend == "gui") then
            if (.not. sys_isatty(0)) error stop "fed: no display"
            call ui_window_open(window, "tui", 1100, 760, "fortedit", stat=stat)
            instance = .false.
        end if
        if (stat /= 0) error stop "fed: neither a window nor a terminal is available"
        call app_init(files(1:nfiles), base_dir, instance, .false.)
        do
            call ui_run(app_frame)
            if (app_may_close()) exit
            call ui_window_keep_open(window)
        end do
        call app_finish()
        call ui_shutdown()
    end subroutine run

    ! --- command line -----------------------------------------------------------------------------

    subroutine parse_args()
        integer :: k, n
        character(len=4096) :: a
        n = command_argument_count()
        allocate(files(n))
        nfiles = 0
        forced = ""
        instance = .false.
        help = .false.
        show_version = .false.
        do k = 1, n
            call get_command_argument(k, a)
            select case (trim(a))
            case ("-g", "--gui")
                forced = "gui"
            case ("-t", "--tty", "--terminal")
                forced = "tty"
            case ("--gui-instance")
                instance = .true.
            case ("-h", "--help")
                help = .true.
            case ("-V", "--version")
                show_version = .true.
            case default
                nfiles = nfiles + 1
                files(nfiles) = a
            end select
        end do
    end subroutine parse_args

    subroutine usage()
        write(*, '(a)') "usage: fed [-g|--gui] [-t|--tty] [FILE...]", &
            "", &
            "Open FILEs in fortedit, in this terminal. When an editor window is open on the", &
            "desktop, they become tabs of it, except in ssh sessions (also inside tmux).", &
            "", &
            "  -g, --gui   use the window, which starts when none runs", &
            "  -t, --tty   always edit in this terminal", &
            "", &
            "Keys (Cmd on macOS for Ctrl): Ctrl+S save, Ctrl+O open, Ctrl+N new tab,", &
            "Ctrl+W close tab, Ctrl+Q quit, Ctrl+F find, Ctrl+G go to line,", &
            "Ctrl+Z undo, Ctrl+Y redo, Ctrl+PageDown/PageUp or Alt+1..9 switch tabs,", &
            "Tab accept a line of the grey suggestion, Ctrl+Right a word, Esc dismiss it,", &
            "Ctrl+Space ask for one, Ctrl+E switch them on or off.", &
            "", &
            "FED_COMPLETION: address of the llama.cpp server for suggestions, or off", &
            "(default " // COMPLETE_URL // ").", &
            "FED_COMPLETION_AUTO=off: suggestions only on Ctrl+Space.", &
            "FED_COMPLETION_DELAY: milliseconds without a key before one appears (200)."
    end subroutine usage

    subroutine absolute_paths()
        integer :: k
        do k = 1, nfiles
            if (files(k)(1:1) /= "/") files(k) = base_dir // "/" // trim(files(k))
        end do
    end subroutine absolute_paths

    ! --- the window -------------------------------------------------------------------------------

    logical function hand_over()
        !! Give the files to a running window on this display.
        character(len=:), allocatable :: msg
        integer :: k
        msg = ""
        do k = 1, nfiles
            msg = msg // "open" // achar(9) // trim(files(k)) // achar(10)
        end do
        if (nfiles == 0) msg = "new" // achar(10)
        hand_over = ui_instance_send(socket_path(), msg)
    end function hand_over

    logical function start_window()
        !! Start the window detached from this terminal.
        character(len=4096), allocatable :: args(:)
        character(len=4096) :: exe
        call get_command_argument(0, exe)
        allocate(args(nfiles + 2))
        args(1) = exe
        args(2) = "--gui-instance"
        if (nfiles > 0) args(3:) = files(1:nfiles)
        start_window = sys_spawn_detached(args)
    end function start_window

end module fortedit_main
