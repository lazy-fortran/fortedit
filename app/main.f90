program fed
    !! fortedit's command. `fed FILE...` opens the files in the terminal it
    !! runs in, or as tabs of the editor window when the desktop is the one in
    !! front of the user (see fortedit_launch).
    use iso_fortran_env, only: error_unit, int32
    use fortui
    use fortui_backends, only: ui_init
    use fortui_theme, only: theme
    use fortui_frame, only: CELL_CURSOR
    use fortui_input, only: KEY_NONE
    use fortedit_sys
    use fortedit_launch
    use fortedit_buffer, only: buf_save, buf_dirty, utf8_encode, utf8_prev
    use fortedit_doc
    use fortedit_view
    implicit none

    character(len=*), parameter :: VERSION = "0.1.0"
    integer, parameter :: P_NONE = 0, P_FIND = 1, P_OPEN = 2, P_GOTO = 3, P_SAVE_AS = 4

    type(doc_t), allocatable :: docs(:)
    integer :: ndocs = 0, active = 0
    character(len=:), allocatable :: forced, base_dir, fifo, message, clip, query
    character(len=4096), allocatable :: files(:)
    logical :: instance, help, show_version, listening
    integer :: mode, nfiles
    type(launch_facts_t) :: facts
    ! The prompt on the status line.
    integer :: prompt = P_NONE, find_from(2) = [1, 1]
    character(len=:), allocatable :: prompt_text
    ! Unsaved changes confirmed by pressing Close or Quit twice.
    logical :: confirm_close = .false., confirm_quit = .false.
    real :: font_size = 14.0
    type(palette_t) :: pal
    type(grid_t) :: grid
    integer :: generation = 0, text_cols = 80, text_rows = 24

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
    message = ""
    clip = ""
    query = ""
    prompt_text = ""

    if (instance) then
        call run("gui")
        stop
    end if
    call gather_facts(forced, facts)
    mode = launch_mode(facts)
    if (mode == MODE_GUI) then
        if (hand_over()) stop
        if (start_window()) stop
        if (.not. facts%tty) then
            write(error_unit, '(a)') "fed: could not start the editor window"
            error stop 1
        end if
    end if
    call run("tui")

contains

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
            "Open FILEs in fortedit. In a terminal of an ssh session (also inside tmux),", &
            "or without a display, fed edits in the terminal. Otherwise the files open", &
            "as tabs of the editor window, which starts when none runs.", &
            "", &
            "  -g, --gui   always use the window", &
            "  -t, --tty   always edit in this terminal", &
            "", &
            "Keys (Cmd on macOS for Ctrl): Ctrl+S save, Ctrl+O open, Ctrl+N new tab,", &
            "Ctrl+W close tab, Ctrl+Q quit, Ctrl+F find, Ctrl+G go to line,", &
            "Ctrl+Z undo, Ctrl+Y redo, Ctrl+PageDown/PageUp or Alt+1..9 switch tabs."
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
        hand_over = sys_ipc_send(ipc_path(), msg) == 0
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

    ! --- editor ------------------------------------------------------------------------------------

    subroutine run(backend)
        character(*), intent(in) :: backend
        integer :: stat, k
        type(canvas_events_t) :: ev
        type(key_press_t), allocatable :: presses(:)
        integer :: n, gw, w
        real :: cw, ch
        logical :: focused_once
        character(len=:), allocatable :: title, shown_title

        call ui_init(backend, 1100, 760, "fortedit", stat=stat)
        if (stat /= 0 .and. backend == "gui") then
            if (.not. sys_isatty(0)) error stop "fed: no display"
            call ui_init("tui", 1100, 760, "fortedit", stat=stat)
            instance = .false.
        end if
        if (stat /= 0) error stop "fed: neither a window nor a terminal is available"
        pal = palette_for(theme%dark .or. ui_get_backend_is_tui())
        call ui_set_window_background(pal%bg)
        call ui_set_window_margin(0.0)
        allocate(docs(8))
        listening = .false.
        if (instance) then
            fifo = ipc_path()
            listening = sys_ipc_listen(fifo, ui_waker())
            call restore_unsaved()
        end if
        do k = 1, nfiles
            call open_file(trim(files(k)))
        end do
        if (ndocs == 0) call new_doc()
        focused_once = .false.
        shown_title = ""

        do while (.not. ui_should_close())
            call ui_frame_begin()
            if (listening) call take_messages()
            if (ndocs == 0) exit
            call canvas_begin("editor", canvas_view_t(), ev, UI_FILL, UI_FILL, fill=pal%bg, &
                keyboard=.true.)
            call ui_cell_metrics(font_size, cw, ch)
            grid%cols = max(10, int(ev%width / cw))
            grid%rows = max(3, int(ev%height / ch))
            gw = gutter_width(docs(active)%b%n)
            w = max(1, grid%cols - gw)
            text_cols = w
            text_rows = max(1, grid%rows - 2)
            call canvas_keys(presses, n)
            do k = 1, n
                call key(presses(k))
                if (ndocs == 0) exit
            end do
            if (ndocs == 0) then
                call canvas_end()
                exit
            end if
            call pointer(ev, cw, ch, gw, w)
            call compose(ev%focused)
            generation = modulo(generation + 1, 2**30)
            call canvas_cells("cells", generation, grid%cols, grid%rows, grid%cp, grid%fg, &
                grid%bg, grid%attr, 0.0, 0.0, real(grid%cols) * cw, real(grid%rows) * ch, &
                font_size, extend_edges=.true.)
            call canvas_end()
            if (.not. focused_once) then
                call ui_focus("editor")
                call ui_request_frame()
                focused_once = .true.
            end if
            ! Without a waker, files handed over arrive on a timer.
            if (listening .and. .not. waker_present()) call ui_wake_after(0.3)
            call ui_present()
            title = doc_title(docs(active)) // " - fortedit"
            if (title /= shown_title) then
                call ui_set_title(title)
                shown_title = title
            end if
        end do
        call ui_set_window_visible(.false.)
        if (instance) call keep_unsaved()
        if (listening) call sys_ipc_close(fifo)
        call ui_shutdown()
    end subroutine run

    logical function waker_present()
        use iso_c_binding, only: c_associated
        waker_present = c_associated(ui_waker())
    end function waker_present

    logical function ui_get_backend_is_tui()
        ui_get_backend_is_tui = .not. ui_backend_capabilities_graphical()
    end function ui_get_backend_is_tui

    logical function ui_backend_capabilities_graphical()
        type(ui_backend_caps_t) :: caps
        caps = ui_backend_capabilities()
        ui_backend_capabilities_graphical = caps%graphical
    end function ui_backend_capabilities_graphical

    subroutine compose(focused)
        logical, intent(in) :: focused
        character(len=256), allocatable :: labels(:)
        character(len=:), allocatable :: left, right
        integer :: k, seg, x
        call grid_alloc(grid, grid%cols, grid%rows, pal)
        allocate(labels(ndocs))
        do k = 1, ndocs
            labels(k) = doc_title(docs(k))
        end do
        call draw_bar(grid, 1, "", "", pal, labels, active)
        call draw_text(grid, docs(active), pal, 2, grid%rows - 2, focused .and. prompt == P_NONE, &
            merge(prompt_text, "", prompt == P_FIND))
        if (prompt /= P_NONE) then
            call draw_bar(grid, grid%rows, prompt_label() // prompt_text, message, pal)
            k = (grid%rows - 1) * grid%cols + min(grid%cols, 2 + width_of(prompt_label() // &
                prompt_text))
            grid%attr(k) = ior(grid%attr(k), CELL_CURSOR)
        else
            call doc_cursor_row(docs(active), docs(active)%cur, text_cols, seg, x)
            left = docs(active)%name
            if (len(docs(active)%b%path) == 0) left = left // " (not saved yet)"
            if (buf_dirty(docs(active)%b)) left = left // " [modified]"
            if (len(message) > 0) left = left // "   " // message
            right = "Ln " // itoa(docs(active)%cur(1)) // ", Col " // itoa(column()) // "   " // &
                merge("Markdown", "Text    ", docs(active)%markdown)
            call draw_bar(grid, grid%rows, left, right, pal)
        end if
    end subroutine compose

    integer function column()
        integer :: seg, x
        call doc_cursor_row(docs(active), [docs(active)%cur(1), docs(active)%cur(2)], &
            huge(1) / 4, seg, x)
        column = x + 1
    end function column

    integer function width_of(s)
        character(*), intent(in) :: s
        width_of = doc_line_width(s)
    end function width_of

    function prompt_label() result(s)
        character(len=:), allocatable :: s
        select case (prompt)
        case (P_FIND)
            s = "Find: "
        case (P_OPEN)
            s = "Open: "
        case (P_GOTO)
            s = "Go to line: "
        case (P_SAVE_AS)
            s = "Save as: "
        case default
            s = ""
        end select
    end function prompt_label

    ! --- documents ---------------------------------------------------------------------------------

    subroutine add_doc(d)
        type(doc_t), intent(inout) :: d
        type(doc_t), allocatable :: grown(:)
        integer :: k
        if (ndocs == size(docs)) then
            allocate(grown(2 * size(docs)))
            do k = 1, ndocs
                call move_doc(docs(k), grown(k))
            end do
            call move_alloc(grown, docs)
        end if
        ndocs = ndocs + 1
        call move_doc(d, docs(ndocs))
        active = ndocs
    end subroutine add_doc

    subroutine move_doc(from, to)
        type(doc_t), intent(inout) :: from, to
        to = from
    end subroutine move_doc

    subroutine new_doc()
        type(doc_t) :: d
        call doc_new(d)
        call add_doc(d)
    end subroutine new_doc

    subroutine open_file(path)
        !! Show `path`: its tab when open, else a new tab (replacing an empty
        !! untitled one).
        character(*), intent(in) :: path
        type(doc_t) :: d
        logical :: ok
        integer :: k
        if (sys_is_dir(path)) then
            base_dir = path
            message = "Folder " // path // ": Ctrl+O opens files in it"
            return
        end if
        do k = 1, ndocs
            if (docs(k)%b%path == path) then
                active = k
                return
            end if
        end do
        call doc_open(d, path, ok)
        if (.not. ok) then
            message = "Cannot read " // path
            return
        end if
        message = ""
        if (.not. sys_exists(path)) message = "New file " // path
        if (ndocs == 1) then
            if (len(docs(1)%b%path) == 0 .and. .not. buf_dirty(docs(1)%b) .and. &
                docs(1)%b%n == 1 .and. len(docs(1)%b%lines(1)%s) == 0) then
                call move_doc(d, docs(1))
                active = 1
                return
            end if
        end if
        call add_doc(d)
    end subroutine open_file

    subroutine close_doc(k)
        integer, intent(in) :: k
        integer :: j
        do j = k, ndocs - 1
            call move_doc(docs(j + 1), docs(j))
        end do
        ndocs = ndocs - 1
        active = max(1, min(active, ndocs))
        if (active > k) active = active - 1
    end subroutine close_doc

    subroutine save(as)
        logical, intent(in) :: as
        logical :: ok
        if (as .or. len(docs(active)%b%path) == 0) then
            call open_prompt(P_SAVE_AS, docs(active)%b%path)
            return
        end if
        call buf_save(docs(active)%b, ok)
        if (ok) then
            message = "Saved"
        else
            message = "Could not save " // docs(active)%b%path
        end if
    end subroutine save

    subroutine take_messages()
        !! Files a later `fed` handed over.
        character(len=:), allocatable :: msg, line
        integer :: k
        msg = sys_ipc_take()
        do while (len(msg) > 0)
            k = index(msg, achar(10))
            if (k == 0) k = len(msg) + 1
            line = msg(1:k - 1)
            msg = msg(min(k + 1, len(msg) + 1):)
            if (line(1:min(5, len(line))) == "open" // achar(9)) then
                call open_file(line(6:))
            else if (line == "new") then
                call new_doc()
            end if
            call ui_set_window_visible(.true.)
            call ui_request_frame()
        end do
    end subroutine take_messages

    ! --- unsaved buffers survive closing the window --------------------------------------------

    function state_dir() result(dir)
        character(len=:), allocatable :: dir
        dir = sys_env("XDG_STATE_HOME")
        if (len(dir) == 0) dir = sys_env("HOME") // "/.local/state"
        dir = dir // "/fortedit"
    end function state_dir

    subroutine keep_unsaved()
        !! Write unsaved buffers next to an index, read back at the next start.
        integer :: u, k, ios, m
        logical :: ok
        character(len=:), allocatable :: dir, file
        type(doc_t) :: copy
        dir = state_dir()
        if (.not. any([(buf_dirty(docs(k)%b), k = 1, ndocs)])) return
        if (.not. sys_mkdir_p(dir)) return
        open(newunit=u, file=dir // "/unsaved.tsv", status="replace", action="write", iostat=ios)
        if (ios /= 0) return
        m = 0
        do k = 1, ndocs
            if (.not. buf_dirty(docs(k)%b)) cycle
            m = m + 1
            file = dir // "/unsaved-" // itoa(m) // ".txt"
            copy = docs(k)
            call buf_save(copy%b, ok, file)
            if (ok) write(u, '(a)') file // achar(9) // docs(k)%b%path
        end do
        close(u)
    end subroutine keep_unsaved

    subroutine restore_unsaved()
        integer :: u, ios, k
        character(len=8192) :: line
        character(len=:), allocatable :: index_file, file, path
        type(doc_t) :: d
        logical :: ok
        index_file = state_dir() // "/unsaved.tsv"
        open(newunit=u, file=index_file, status="old", action="read", iostat=ios)
        if (ios /= 0) return
        do
            read(u, '(a)', iostat=ios) line
            if (ios /= 0) exit
            k = index(line, achar(9))
            if (k == 0) cycle
            file = line(1:k - 1)
            path = trim(line(k + 1:))
            call doc_open(d, file, ok)
            if (.not. ok) cycle
            d%b%path = path
            if (len(path) > 0) then
                d%name = path(index(path, "/", back=.true.) + 1:)
            else
                d%name = "untitled"
            end if
            d%b%saved = -1
            call add_doc(d)
            call sys_remove(file)
        end do
        close(u, status="delete")
        if (ndocs > 0) message = "Restored unsaved changes"
    end subroutine restore_unsaved

    ! --- input ----------------------------------------------------------------------------------

    logical function command(p)
        !! Commands on Ctrl (Cmd on macOS) chords. A focused editor canvas
        !! receives these chords itself, so they are handled here rather than
        !! as FortUI shortcuts.
        type(key_press_t), intent(in) :: p
        logical :: primary, shift, ctrl
        integer :: c
        command = .false.
        shift = iand(p%mods, MOD_SHIFT) /= 0
        ctrl = iand(p%mods, MOD_CTRL) /= 0
        if (p%mac) then
            primary = iand(p%mods, MOD_META) /= 0
        else
            primary = ctrl
        end if
        ! Tabs: Ctrl+PageDown/PageUp and Ctrl+Tab on every system.
        if (ctrl .and. (p%key == KEY_PAGE_DOWN .or. p%key == KEY_PAGE_UP .or. &
            p%key == KEY_TAB)) then
            if (p%key == KEY_PAGE_DOWN .or. (p%key == KEY_TAB .and. .not. shift)) then
                call switch_tab(1)
            else
                call switch_tab(-1)
            end if
            command = .true.
            return
        end if
        if (p%key /= KEY_NONE) return
        c = p%code
        if (c >= 65 .and. c <= 90) c = c + 32
        ! Alt+1..9 (Cmd+1..9 on macOS, where Option types characters).
        if (c >= 49 .and. c <= 57 .and. ((.not. p%mac .and. iand(p%mods, MOD_ALT) /= 0 .and. &
            .not. ctrl) .or. (p%mac .and. primary))) then
            if (c - 48 <= ndocs) active = c - 48
            prompt = P_NONE
            command = .true.
            return
        end if
        if (.not. primary) return
        command = .true.
        select case (achar(c))
        case ("s")
            call save(shift)
        case ("o")
            call open_prompt(P_OPEN, prompt_dir())
        case ("n")
            call new_doc()
        case ("w")
            call close_request()
        case ("q")
            call quit_request()
        case ("f")
            call open_prompt(P_FIND, query)
        case ("g")
            call open_prompt(P_GOTO, "")
        case ("z")
            call edit(merge(2, 1, shift))
        case ("y")
            call edit(2)
        case ("x")
            call edit(3)
        case ("c")
            call edit(4)
        case ("v")
            call edit(5)
        case ("a")
            call edit(6)
        case ("l")
            call edit(7)
        case ("d")
            call edit(8)
        case ("k")
            if (shift) call edit(9)
        case ("=", "+")
            font_size = min(40.0, font_size + 1.0)
        case ("-")
            font_size = max(8.0, font_size - 1.0)
        case ("0")
            font_size = 14.0
        case default
            command = .false.
        end select
    end function command

    subroutine switch_tab(step)
        integer, intent(in) :: step
        active = modulo(active - 1 + step, ndocs) + 1
        prompt = P_NONE
    end subroutine switch_tab

    subroutine close_request()
        if (buf_dirty(docs(active)%b) .and. .not. confirm_close) then
            message = "Unsaved changes: Ctrl+W again closes without saving"
            confirm_close = .true.
            return
        end if
        call close_doc(active)
        confirm_close = .false.
        message = ""
        ! The window stays with an empty tab; the terminal is done.
        if (ndocs == 0 .and. instance) call new_doc()
        if (ndocs == 0) call ui_request_quit()
    end subroutine close_request

    subroutine quit_request()
        integer :: k
        ! The window keeps unsaved buffers for the next start; the terminal
        ! asks first.
        if (.not. instance .and. any([(buf_dirty(docs(k)%b), k = 1, ndocs)]) .and. &
            .not. confirm_quit) then
            message = "Unsaved changes: Ctrl+Q again quits without saving"
            confirm_quit = .true.
            return
        end if
        call ui_request_quit()
    end subroutine quit_request

    subroutine edit(what)
        integer, intent(in) :: what
        character(len=:), allocatable :: t
        associate(d => docs(active))
            select case (what)
            case (1)
                call doc_undo(d)
            case (2)
                call doc_redo(d)
            case (3, 4)
                if (doc_has_selection(d)) then
                    t = doc_selection(d)
                else
                    ! Without a selection: the whole line.
                    call doc_select_line(d)
                    t = doc_selection(d)
                    if (what == 4) d%anc = d%cur
                    if (what == 4) call doc_move(d, MOVE_LEFT, .false.)
                end if
                clip = t
                call ui_clipboard_set(t)
                if (what == 3) call doc_delete_selection(d)
                if (what == 4) then
                    message = "Copied"
                end if
            case (5)
                t = ui_clipboard_text()
                if (len(t) == 0) t = clip
                call doc_insert(d, without_cr(t))
            case (6)
                call doc_select_all(d)
            case (7)
                call doc_select_line(d)
            case (8)
                call doc_select_word(d)
            case (9)
                call doc_delete_line(d)
            end select
        end associate
    end subroutine edit

    pure function without_cr(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: i, n
        allocate(character(len=len(s)) :: t)
        n = 0
        do i = 1, len(s)
            if (s(i:i) == achar(13)) cycle
            n = n + 1
            t(n:n) = s(i:i)
        end do
        t = t(1:n)
    end function without_cr

    subroutine key(p)
        type(key_press_t), intent(in) :: p
        logical :: shift, word, mac_cmd, ctrl
        if (command(p)) then
            if (achar(max(0, p%code)) /= "w" .and. achar(max(0, p%code)) /= "W") &
                confirm_close = .false.
            if (achar(max(0, p%code)) /= "q" .and. achar(max(0, p%code)) /= "Q") &
                confirm_quit = .false.
            return
        end if
        if (prompt /= P_NONE) then
            call prompt_key(p)
            return
        end if
        if (p%key /= KEY_NONE .or. p%code /= 0) then
            message = ""
            if (p%key /= KEY_NONE) then
                if (.not. (iand(p%mods, MOD_CTRL) /= 0 .and. p%key == KEY_ESCAPE)) then
                    confirm_close = .false.
                    confirm_quit = .false.
                end if
            end if
        end if
        shift = iand(p%mods, MOD_SHIFT) /= 0
        ctrl = iand(p%mods, MOD_CTRL) /= 0
        mac_cmd = p%mac .and. iand(p%mods, MOD_META) /= 0
        word = (ctrl .and. .not. p%mac) .or. iand(p%mods, MOD_ALT) /= 0
        associate(d => docs(active))
            select case (p%key)
            case (KEY_NONE)
                if (p%code == 0) return
                if (ctrl .or. iand(p%mods, MOD_META) /= 0) return
                confirm_close = .false.
                confirm_quit = .false.
                call doc_insert(d, utf8_encode(p%code))
            case (KEY_SPACE)
                if (ctrl .or. iand(p%mods, MOD_META) /= 0) return
                call doc_insert(d, " ")
            case (KEY_ENTER)
                call doc_newline(d)
            case (KEY_BACKSPACE)
                call doc_backspace(d, word)
            case (KEY_DELETE)
                call doc_delete_forward(d, word)
            case (KEY_TAB)
                call doc_indent(d, shift)
            case (KEY_ARROW_LEFT)
                if (mac_cmd) then
                    call doc_move(d, MOVE_HOME, shift)
                else
                    call doc_move(d, merge(MOVE_WORD_LEFT, MOVE_LEFT, word), shift)
                end if
            case (KEY_ARROW_RIGHT)
                if (mac_cmd) then
                    call doc_move(d, MOVE_END, shift)
                else
                    call doc_move(d, merge(MOVE_WORD_RIGHT, MOVE_RIGHT, word), shift)
                end if
            case (KEY_ARROW_UP)
                if (mac_cmd) then
                    call doc_move(d, MOVE_DOC_START, shift)
                else if (ctrl .and. .not. p%mac) then
                    call doc_scroll(d, -1, text_cols)
                    return
                else
                    call doc_vertical(d, -1, text_cols, shift)
                end if
            case (KEY_ARROW_DOWN)
                if (mac_cmd) then
                    call doc_move(d, MOVE_DOC_END, shift)
                else if (ctrl .and. .not. p%mac) then
                    call doc_scroll(d, 1, text_cols)
                    return
                else
                    call doc_vertical(d, 1, text_cols, shift)
                end if
            case (KEY_HOME)
                call doc_move(d, merge(MOVE_DOC_START, MOVE_HOME, ctrl .or. mac_cmd), shift)
            case (KEY_END)
                call doc_move(d, merge(MOVE_DOC_END, MOVE_END, ctrl .or. mac_cmd), shift)
            case (KEY_PAGE_UP)
                call doc_page(d, -(text_rows - 1), text_cols, shift)
            case (KEY_PAGE_DOWN)
                call doc_page(d, text_rows - 1, text_cols, shift)
            case (KEY_ESCAPE)
                d%anc = d%cur
            end select
        end associate
    end subroutine key

    subroutine pointer(ev, cw, ch, gw, w)
        type(canvas_events_t), intent(in) :: ev
        real, intent(in) :: cw, ch
        integer, intent(in) :: gw, w
        integer :: row, col, l, seg, c, k
        if (.not. (ev%hovered .or. ev%captured .or. ev%released)) return
        row = int(ev%local_y / ch) + 1
        col = int(ev%local_x / cw)
        associate(d => docs(active))
            if (ev%wheel /= 0.0) then
                k = nint(3.0 * ev%wheel)
                if (k == 0) k = merge(1, -1, ev%wheel > 0.0)
                call doc_scroll(d, -k, w)
                ! Scrolling leaves the cursor where it is.
                call keep_view(d)
            end if
            if (row == 1 .and. ev%pressed .and. allocated(grid%tab_from)) then
                do k = 1, min(ndocs, size(grid%tab_from))
                    if (col >= grid%tab_from(k) .and. col <= grid%tab_to(k)) active = k
                end do
                return
            end if
            if (row < 2 .or. row > grid%rows - 1) return
            if (.not. allocated(grid%row_line)) return
            if (row > size(grid%row_line)) return
            if (.not. (ev%pressed .or. (ev%dragging .and. ev%captured) .or. ev%double_clicked)) &
                return
            l = grid%row_line(row)
            seg = grid%row_seg(row)
            if (l == 0) then
                l = d%b%n
                c = len(d%b%lines(l)%s) + 1
            else
                c = doc_byte_at(d, l, seg, max(0, col - gw), w)
            end if
            if (ev%double_clicked) then
                d%cur = [l, c]
                call doc_select_word(d)
                return
            end if
            d%cur = [l, c]
            if (ev%pressed .and. iand(ev%mods, MOD_SHIFT) == 0) d%anc = d%cur
            d%want_x = -1
            prompt = merge(prompt, P_NONE, prompt == P_FIND)
        end associate
    end subroutine pointer

    subroutine keep_view(d)
        !! After scrolling, keep the cursor where it is even if it left the
        !! screen: drawing would otherwise scroll back to it.
        type(doc_t), intent(inout) :: d
        integer :: seg, x, l, s
        call doc_cursor_row(d, d%cur, text_cols, seg, x)
        l = d%top(1)
        s = d%top(2)
        if (d%cur(1) < l .or. (d%cur(1) == l .and. seg < s)) then
            d%cur = [l, doc_byte_at(d, l, s, x, text_cols)]
            d%anc = d%cur
        else
            call doc_scroll(d, text_rows - 1, text_cols)
            l = d%top(1)
            s = d%top(2)
            call doc_scroll(d, -(text_rows - 1), text_cols)
            if (d%cur(1) > l .or. (d%cur(1) == l .and. seg > s)) then
                d%cur = [l, doc_byte_at(d, l, s, x, text_cols)]
                d%anc = d%cur
            end if
        end if
    end subroutine keep_view

    ! --- prompt ---------------------------------------------------------------------------------

    function prompt_dir() result(dir)
        character(len=:), allocatable :: dir
        integer :: k
        dir = base_dir
        if (ndocs > 0) then
            k = index(docs(active)%b%path, "/", back=.true.)
            if (k > 1) dir = docs(active)%b%path(1:k - 1)
        end if
        dir = dir // "/"
        if (dir(1:len(base_dir)) == base_dir .and. len(dir) > len(base_dir)) &
            dir = dir(len(base_dir) + 2:)
    end function prompt_dir

    subroutine open_prompt(kind, initial)
        integer, intent(in) :: kind
        character(*), intent(in) :: initial
        prompt = kind
        prompt_text = initial
        if (ndocs > 0) find_from = docs(active)%cur
        if (kind == P_FIND .and. ndocs > 0) then
            if (doc_has_selection(docs(active)) .and. docs(active)%cur(1) == docs(active)%anc(1)) &
                prompt_text = doc_selection(docs(active))
            find_from = [min(docs(active)%cur(1), docs(active)%anc(1)), 1]
            if (docs(active)%cur(1) == docs(active)%anc(1)) &
                find_from(2) = min(docs(active)%cur(2), docs(active)%anc(2))
        end if
    end subroutine open_prompt

    subroutine prompt_key(p)
        type(key_press_t), intent(in) :: p
        integer :: line, ios
        logical :: found, changed
        changed = .false.
        select case (p%key)
        case (KEY_NONE, KEY_SPACE)
            if (iand(p%mods, MOD_CTRL + MOD_META) /= 0) return
            if (p%key == KEY_SPACE) then
                prompt_text = prompt_text // " "
            else
                if (p%code == 0) return
                prompt_text = prompt_text // utf8_encode(p%code)
            end if
            changed = .true.
        case (KEY_BACKSPACE)
            if (len(prompt_text) > 0) prompt_text = prompt_text(1:utf8_prev(prompt_text, &
                len(prompt_text) + 1) - 1)
            changed = .true.
        case (KEY_ESCAPE)
            if (prompt == P_FIND) query = prompt_text
            prompt = P_NONE
            return
        case (KEY_TAB)
            if (prompt == P_OPEN .or. prompt == P_SAVE_AS) call complete_path()
            return
        case (KEY_ARROW_DOWN)
            if (prompt == P_FIND) found = doc_find(docs(active), prompt_text, .true.)
            return
        case (KEY_ARROW_UP)
            if (prompt == P_FIND) found = doc_find(docs(active), prompt_text, .false.)
            return
        case (KEY_ENTER)
            select case (prompt)
            case (P_FIND)
                query = prompt_text
                found = doc_find(docs(active), prompt_text, iand(p%mods, MOD_SHIFT) == 0)
                if (.not. found) message = "Not found: " // prompt_text
                return
            case (P_GOTO)
                read(prompt_text, *, iostat=ios) line
                if (ios == 0) call doc_goto(docs(active), line)
            case (P_OPEN)
                if (len(prompt_text) > 0) call open_file(full_path(prompt_text))
            case (P_SAVE_AS)
                if (len(prompt_text) > 0) call save_as(full_path(prompt_text))
            end select
            prompt = P_NONE
            return
        end select
        if (changed .and. prompt == P_FIND) then
            docs(active)%cur = find_from
            docs(active)%anc = find_from
            found = doc_find(docs(active), prompt_text, .true.)
            if (.not. found) docs(active)%anc = docs(active)%cur
        end if
    end subroutine prompt_key

    function full_path(p) result(path)
        character(*), intent(in) :: p
        character(len=:), allocatable :: path
        if (p(1:1) == "/") then
            path = p
        else if (p(1:1) == "~") then
            path = sys_env("HOME") // p(2:)
        else
            path = base_dir // "/" // p
        end if
    end function full_path

    subroutine save_as(path)
        character(*), intent(in) :: path
        logical :: ok
        call buf_save(docs(active)%b, ok, path)
        if (ok) then
            docs(active)%name = path(index(path, "/", back=.true.) + 1:)
            message = "Saved " // path
        else
            message = "Could not save " // path
        end if
    end subroutine save_as

    subroutine complete_path()
        !! Complete the prompt to the longest prefix shared by the matching
        !! entries of its directory.
        character(len=:), allocatable :: dir, stem, names, name, common, shown
        integer :: k, j, n
        k = index(prompt_text, "/", back=.true.)
        dir = prompt_text(1:k)
        stem = prompt_text(k + 1:)
        names = sys_list_dir(full_path(merge(dir, "./", len(dir) > 0)), &
            len(stem) > 0 .and. stem(1:min(1, len(stem))) == ".")
        common = ""
        n = 0
        shown = ""
        do while (len(names) > 0)
            j = index(names, achar(10))
            name = names(1:j - 1)
            names = names(j + 1:)
            if (len(name) < len(stem)) cycle
            if (name(1:len(stem)) /= stem) cycle
            n = n + 1
            if (n == 1) then
                common = name
            else
                common = common(1:shared(common, name))
            end if
            if (n <= 6) shown = shown // name // "  "
        end do
        if (n == 0) then
            message = "No match"
            return
        end if
        prompt_text = dir // common
        if (n > 1) message = shown
    end subroutine complete_path

    pure integer function shared(a, b) result(n)
        character(*), intent(in) :: a, b
        n = 0
        do while (n < min(len(a), len(b)))
            if (a(n + 1:n + 1) /= b(n + 1:n + 1)) exit
            n = n + 1
        end do
    end function shared

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function itoa

end program fed
