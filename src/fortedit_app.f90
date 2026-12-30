module fortedit_app
    !! The editor itself: open documents, the frame that draws them into a
    !! cell grid and takes keys and pointer, and the prompt on the status line.
    !! The same frame runs in a window, in a terminal and in a browser, where
    !! the browser calls it whenever something happened.
    use fortui
    use fortui_theme, only: theme
    use fortui_frame, only: CELL_CURSOR
    use fortui_input, only: KEY_NONE, POINTER_TOUCH
    use fortedit_sys
    use fortedit_buffer, only: buf_save, buf_dirty, buf_is_outdated, utf8_encode, utf8_prev
    use fortedit_doc
    use fortedit_complete
    use fortedit_view
    implicit none
    private

    public :: app_init, app_frame, app_may_close, app_finish, VERSION

    character(len=*), parameter :: VERSION = "0.1.0"
    integer, parameter :: P_NONE = 0, P_FIND = 1, P_OPEN = 2, P_GOTO = 3, P_SAVE_AS = 4

    type(doc_t), allocatable :: docs(:)
    integer :: ndocs = 0, active = 0
    character(len=:), allocatable :: base_dir, message, clip, query
    ! A window that other `fed` processes hand files to; a browser page.
    logical :: instance = .false., web = .false., listening = .false.
    ! The prompt on the status line.
    integer :: prompt = P_NONE, find_from(2) = [1, 1]
    character(len=:), allocatable :: prompt_text
    ! The file that "Save as" has asked about, since it exists.
    character(len=:), allocatable :: asked
    ! Unsaved changes confirmed by pressing Close or Quit twice.
    logical :: confirm_close = .false., confirm_quit = .false.
    ! The same for a file that another program changed.
    logical :: confirm_save = .false.
    real :: font_size = 14.0
    type(palette_t) :: pal
    type(grid_t) :: grid
    type(completion_t) :: completion
    integer :: generation = 0, text_cols = 80, text_rows = 24
    logical :: focused_once = .false.
    character(len=:), allocatable :: shown_title
    ! Versions of the documents when the browser last kept drafts of them.
    integer :: drafted = -1
    ! A finger moving the text: the pointer height where the drag stands.
    real :: drag_y = 0.0
    logical :: dragging_text = .false.
    ! The button went down in the selection, the document whose selection the
    ! pointer carries (0: none), and when it did so last. What comes back
    ! within OWN_TIME seconds is that selection.
    logical :: pulling = .false.
    integer :: pulled = 0
    double precision :: pulled_at = 0d0
    double precision, parameter :: OWN_TIME = 1d0
    ! Buttons on the status line: in a browser, and once a finger touched.
    logical :: touch = .false.

contains

    subroutine app_init(files, dir, is_instance, is_web)
        !! After ui_init: the documents of `files` (absolute paths) in tabs,
        !! paths relative to `dir`.
        character(*), intent(in) :: files(:), dir
        logical, intent(in) :: is_instance, is_web
        integer :: k
        instance = is_instance
        web = is_web
        touch = is_web
        base_dir = dir
        message = ""
        clip = ""
        query = ""
        prompt_text = ""
        asked = ""
        shown_title = ""
        pal = palette_for(theme%dark .or. ui_get_backend_is_tui())
        call ui_set_window_background(pal%bg)
        call ui_set_window_margin(0.0)
        allocate(docs(8))
        ! A page may not ask another server than its own.
        if (.not. web) call complete_start(completion, sys_env("FED_COMPLETION"), &
            sys_env("FED_COMPLETION_AUTO"), sys_env("FED_COMPLETION_DELAY"))
        if (instance) then
            listening = ui_instance_listen(socket_path())
        end if
        if (instance .or. web) call restore_unsaved()
        do k = 1, size(files)
            call open_file(trim(files(k)))
        end do
        if (web .and. ndocs == 0) call welcome()
        if (ndocs == 0) call new_doc()
    end subroutine app_init

    subroutine app_frame()
        !! One frame: keys, pointer, the cells.
        integer :: k, n, gw, w
        type(canvas_events_t) :: ev
        type(key_press_t), allocatable :: presses(:)
        real :: cw, ch
        character(len=:), allocatable :: title
        if (listening) call take_messages()
        if (ndocs == 0) then
            call ui_request_quit()
            return
        end if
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
            call ui_request_quit()
            return
        end if
        call pointer(ev, cw, ch, gw, w)
        if (prompt /= P_NONE) call complete_drop(completion)
        call complete_update(completion, docs(active), active, ui_time())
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
        ! A browser may end the page at any moment: drafts follow every change.
        if (web) call keep_drafts()
        title = doc_title(docs(active)) // " - fortedit"
        if (title /= shown_title) then
            call ui_set_title(title)
            shown_title = title
        end if
    end subroutine app_frame

    logical function app_may_close()
        !! After a request to close the window: its unsaved text is kept for the
        !! next start. Where that is impossible the person is asked first.
        app_may_close = .true.
        if (.not. instance) return
        call keep_unsaved(app_may_close)
        if (app_may_close .or. confirm_quit) then
            app_may_close = .true.
            return
        end if
        confirm_quit = .true.
        message = "Unsaved changes cannot be kept: closing again loses them"
        call ui_request_frame()
    end function app_may_close

    subroutine app_finish()
        !! After the last frame of a window or a terminal.
        call ui_set_window_visible(.false.)
    end subroutine app_finish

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
        call grid_alloc(grid, (grid%cols), (grid%rows), pal)
        allocate(labels(ndocs))
        do k = 1, ndocs
            labels(k) = doc_title(docs(k))
        end do
        call draw_bar(grid, 1, "", "", pal, labels, active)
        call draw_text(grid, docs(active), pal, 2, grid%rows - 2, focused .and. prompt == P_NONE, &
            merge(prompt_text, "", prompt == P_FIND), complete_text(completion), &
            complete_outdent(completion, docs(active)))
        if (prompt /= P_NONE .and. touch) then
            if (prompt == P_FIND) then
                call draw_bar(grid, grid%rows, prompt_label() // prompt_text, message, pal, &
                    buttons=[character(8) :: "Prev", "Next", "Close"])
            else
                call draw_bar(grid, grid%rows, prompt_label() // prompt_text, message, pal, &
                    buttons=[character(8) :: "OK", "Close"])
            end if
            k = (grid%rows - 1) * grid%cols + min(grid%cols, 2 + width_of(prompt_label() // &
                prompt_text))
            grid%attr(k) = ior(grid%attr(k), CELL_CURSOR)
        else if (prompt /= P_NONE) then
            call draw_bar(grid, grid%rows, prompt_label() // prompt_text, message, pal)
            k = (grid%rows - 1) * grid%cols + min(grid%cols, 2 + width_of(prompt_label() // &
                prompt_text))
            grid%attr(k) = ior(grid%attr(k), CELL_CURSOR)
        else
            call doc_cursor_row(docs(active), docs(active)%cur, text_cols, seg, x)
            left = docs(active)%name
            if (len(docs(active)%b%path) == 0) left = left // " (not saved yet)"
            if (buf_dirty(docs(active)%b)) left = left // merge(" *         ", " [modified]", touch)
            if (len(message) > 0) left = left // "   " // message
            right = "Ln " // itoa(docs(active)%cur(1)) // ", Col " // itoa(column()) // "   " // &
                language()
            if (len(complete_state(completion, docs(active), ui_time())) > 0) &
                right = right // "   " // complete_state(completion, docs(active), ui_time())
            if (touch) then
                right = itoa(docs(active)%cur(1)) // ":" // itoa(column())
                call draw_bar(grid, grid%rows, left, right, pal, &
                    buttons=[character(8) :: "Save", "Undo", "Redo", "Find"])
            else
                call draw_bar(grid, grid%rows, left, right, pal)
            end if
        end if
        if (ui_get_backend_is_tui()) call block_cursor(grid, pal)
    end subroutine compose

    function language() result(name)
        character(len=:), allocatable :: name
        name = "Text"
        if (docs(active)%markdown) name = "Markdown"
        if (docs(active)%fortran) name = "Fortran"
        if (docs(active)%latex) name = "LaTeX"
    end function language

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
        call show_tab(ndocs)
    end subroutine add_doc

    subroutine show_tab(k)
        !! What was asked about the tab before is not asked about this one.
        integer, intent(in) :: k
        if (k == active) return
        active = k
        prompt = P_NONE
        confirm_close = .false.
        confirm_save = .false.
    end subroutine show_tab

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
                call show_tab(k)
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
        if (.not. confirm_save) then
            confirm_save = buf_is_outdated(docs(active)%b)
            if (confirm_save) then
                message = "Changed by another program: Ctrl+S again overwrites it"
                return
            end if
        end if
        confirm_save = .false.
        call buf_save(docs(active)%b, ok)
        if (ok) then
            message = "Saved"
        else
            message = "Could not save " // docs(active)%b%path
        end if
    end subroutine save


    subroutine take_messages()
        !! Files a later `fed` handed over.
        character(len=:), allocatable :: line
        do
            line = ui_instance_pop()
            if (len(line) == 0) exit
            if (line(1:min(5, len(line))) == "open" // achar(9)) then
                call open_file(line(6:))
            else if (line == "new") then
                call new_doc()
            end if
            call ui_set_window_visible(.true.)
            call ui_request_frame()
        end do
    end subroutine take_messages


    ! --- unsaved buffers survive closing the window or the page ---------------------------------

    subroutine keep_unsaved(kept)
        !! Write unsaved buffers next to an index, read back at the next start.
        !! `kept`: none of them is missing there.
        logical, intent(out) :: kept
        integer :: k, m
        logical :: ok
        character(len=:), allocatable :: dir, file, list
        type(doc_t) :: copy
        dir = sys_state_dir()
        list = ""
        kept = .not. any([(buf_dirty(docs(k)%b), k = 1, ndocs)])
        if (.not. sys_mkdir_p(dir)) return
        kept = .true.
        m = 0
        do k = 1, ndocs
            if (.not. buf_dirty(docs(k)%b)) cycle
            m = m + 1
            file = dir // "/unsaved-" // itoa(m) // ".txt"
            copy = docs(k)
            call buf_save(copy%b, ok, file)
            if (ok) list = list // file // achar(9) // docs(k)%b%path // achar(10)
            kept = kept .and. ok
        end do
        if (m == 0) then
            if (sys_exists(dir // "/unsaved.tsv")) call sys_remove(dir // "/unsaved.tsv")
            return
        end if
        call sys_write_file(dir // "/unsaved.tsv", list, ok)
        kept = kept .and. ok
    end subroutine keep_unsaved

    subroutine keep_drafts()
        !! In a browser: unsaved buffers after every change, and the open tabs.
        integer :: k, sum
        logical :: ok
        character(len=:), allocatable :: tabs
        sum = active
        tabs = ""
        do k = 1, ndocs
            sum = sum + docs(k)%b%version * k + docs(k)%b%saved
            tabs = tabs // docs(k)%b%path // achar(10)
        end do
        if (sum == drafted) return
        drafted = sum
        call keep_unsaved(ok)
        call sys_write_file(sys_state_dir() // "/tabs", tabs, ok)
    end subroutine keep_drafts

    subroutine restore_unsaved()
        !! Buffers kept by keep_unsaved, and in a browser the tabs that were open.
        integer :: k
        character(len=:), allocatable :: list, line, file, path, index_file
        type(doc_t) :: d
        logical :: ok, exists
        index_file = sys_state_dir() // "/unsaved.tsv"
        call sys_read_file(index_file, list, ok, exists)
        if (exists .and. ok) then
            do while (len(list) > 0)
                k = index(list, achar(10))
                if (k == 0) k = len(list) + 1
                line = list(1:k - 1)
                list = list(min(k + 1, len(list) + 1):)
                k = index(line, achar(9))
                if (k == 0) cycle
                file = line(1:k - 1)
                path = line(k + 1:)
                call doc_open(d, file, ok)
                if (.not. ok) cycle
                d%b%path = path
                ! That was the kept text, not the file.
                if (allocated(d%b%seen)) deallocate (d%b%seen)
                if (len(path) > 0) then
                    d%name = path(index(path, "/", back=.true.) + 1:)
                else
                    d%name = "untitled"
                end if
                call doc_set_language(d, path)
                d%b%saved = -1
                call add_doc(d)
                if (.not. web) call sys_remove(file)
            end do
            if (.not. web) call sys_remove(index_file)
            if (ndocs > 0) message = "Restored unsaved changes"
        end if
        if (.not. web) return
        call sys_read_file(sys_state_dir() // "/tabs", list, ok, exists)
        do while (len(list) > 0)
            k = index(list, achar(10))
            if (k == 0) k = len(list) + 1
            line = list(1:k - 1)
            list = list(min(k + 1, len(list) + 1):)
            if (len(line) > 0) then
                if (sys_exists(line)) call open_file(line)
            end if
        end do
        if (ndocs > 0) active = 1
    end subroutine restore_unsaved

    subroutine welcome()
        !! The first visit in a browser: a document that explains the editor.
        type(doc_t) :: d
        logical :: ok
        character(len=1), parameter :: nl = achar(10)
        call doc_new(d, "# fortedit" // nl // nl // &
            "A Markdown editor written in Fortran. Files live in this browser." // nl // nl // &
            "- Tap the text to type, drag to scroll." // nl // &
            "- **Save**, **Undo**, **Redo** and **Find** are on the status line." // nl // &
            "- With a keyboard: Ctrl+S, Ctrl+Z, Ctrl+F, Ctrl+O (Cmd on Apple)." // nl // nl // &
            "Some *emphasis*, `code` and a [link](https://github.com/lazy-fortran/fortedit)." // nl)
        d%name = "welcome.md"
        d%b%path = "/welcome.md"
        call buf_save(d%b, ok)
        call add_doc(d)
    end subroutine welcome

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
        ! As in other editors, but terminals send neither this one nor
        ! Ctrl+Shift+I: there it is Ctrl+R. macOS types a character with Option.
        if (iand(p%mods, MOD_ALT) /= 0 .and. .not. ctrl .and. (p%code == iachar("F") .or. &
            (shift .and. c == iachar("f")) .or. (p%mac .and. p%code == 207))) then
            call format_now()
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
        case ("e")
            call complete_toggle(completion, docs(active))
        case ("k")
            if (shift) call edit(9)
        case ("r")
            call format_now()
        case ("i")
            if (shift) call format_now()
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

    subroutine format_now()
        logical :: ok
        call doc_format(docs(active), ok)
        message = "Formatted"
        if (.not. ok) message = "Not formatted: no free-form Fortran, or it cannot be read"
    end subroutine format_now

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
        call close_doc((active))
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
            if (achar(max(0, p%code)) /= "s" .and. achar(max(0, p%code)) /= "S") &
                confirm_save = .false.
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
                    confirm_save = .false.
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
                confirm_save = .false.
                call doc_insert(d, utf8_encode(p%code))
                call doc_fit(d)
            case (KEY_SPACE)
                if (ctrl) call complete_now(completion, ui_time())
                if (ctrl .or. iand(p%mods, MOD_META) /= 0) return
                call doc_insert(d, " ")
            case (KEY_ENTER)
                call doc_newline(d)
            case (KEY_BACKSPACE)
                call doc_backspace(d, word)
            case (KEY_DELETE)
                call doc_delete_forward(d, word)
            case (KEY_TAB)
                if (.not. shift) then
                    if (complete_accept(completion, d, ACCEPT_LINE, ui_time())) then
                        call doc_fit(d, accepted=.true.)
                        return
                    end if
                end if
                call doc_indent(d, shift)
            case (KEY_ARROW_LEFT)
                if (mac_cmd) then
                    call doc_move(d, MOVE_HOME, shift)
                else
                    call doc_move(d, merge(MOVE_WORD_LEFT, MOVE_LEFT, word), shift)
                end if
            case (KEY_ARROW_RIGHT)
                if (word .and. .not. shift) then
                    if (complete_accept(completion, d, ACCEPT_WORD, ui_time())) then
                        call doc_fit(d, accepted=.true.)
                        return
                    end if
                end if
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
                call complete_drop(completion)
                d%anc = d%cur
            end select
        end associate
    end subroutine key

    subroutine pointer(ev, cw, ch, gw, w)
        type(canvas_events_t), intent(in) :: ev
        real, intent(in) :: cw, ch
        integer, intent(in) :: gw, w
        integer :: row, col, k, place(2)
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
            ! Buttons and tabs act once, when the press ends where it began.
            if (row == 1 .and. ev%clicked .and. allocated(grid%tab_from)) then
                do k = 1, min(ndocs, size(grid%tab_from))
                    if (col >= grid%tab_from(k) .and. col <= grid%tab_to(k)) then
                        call show_tab(k)
                        exit
                    end if
                end do
                return
            end if
            if (row == grid%rows .and. ev%clicked .and. allocated(grid%button_from)) then
                do k = 1, size(grid%button_from)
                    if (col >= grid%button_from(k) .and. col <= grid%button_to(k)) call tap_button(k)
                end do
                return
            end if
            if (ev%kind == POINTER_TOUCH) then
                touch = .true.
                call finger(d, ev, ch, gw, w, row, col)
                return
            end if
            if (ev%dropped == UI_DRAG_FILES) then
                call open_all(ev%drop_text)
                return
            end if
            if (row < 2 .or. row > grid%rows - 1) return
            if (.not. allocated(grid%row_line)) return
            if (row > size(grid%row_line)) return
            if (ev%dropped == UI_DRAG_TEXT) then
                k = active
                if (iand(ev%mods, MOD_CTRL) /= 0 .or. ui_time() - pulled_at > OWN_TIME) k = 0
                call doc_drop(d, without_cr(ev%drop_text), text_place(d, row, col, gw, w), k == pulled .and. k > 0)
                pulled = 0
                return
            end if
            if (carries(d, ev, text_place(d, row, col, gw, w))) return
            ! A quick click may press and release within one frame.
            if (.not. (ev%pressed .or. ev%clicked .or. (ev%dragging .and. ev%captured) .or. &
                ev%double_clicked)) return
            place = text_place(d, row, col, gw, w)
            if (ev%double_clicked) then
                d%cur = place
                call doc_select_word(d)
                return
            end if
            d%cur = place
            if ((ev%pressed .or. ev%clicked) .and. iand(ev%mods, MOD_SHIFT) == 0) d%anc = d%cur
            d%want_x = -1
            prompt = merge(prompt, P_NONE, prompt == P_FIND)
        end associate
    end subroutine pointer

    logical function carries(d, ev, place)
        !! A press in the selection keeps it: a movement pulls the text out, and
        !! only a click puts the cursor there.
        type(doc_t), intent(inout) :: d
        type(canvas_events_t), intent(in) :: ev
        integer, intent(in) :: place(2)
        if (ev%pressed) then
            pulled = 0
            pulling = doc_is_selected(d, place) .and. iand(ev%mods, MOD_SHIFT) == 0
        end if
        carries = pulling .or. pulled > 0
        if (pulling .and. ev%dragging) then
            pulling = .false.
            pulled = active
            call ui_drag(UI_DRAG_TEXT, doc_selection(d))
        end if
        if (pulled > 0 .and. ev%captured) pulled_at = ui_time()
        if (ev%released .and. pulling) then
            pulling = .false.
            carries = .false.
            d%cur = place
            d%anc = place
        end if
        if (ev%double_clicked) carries = .false.
    end function carries

    function text_place(d, row, col, gw, w) result(place)
        !! Line and byte below a cell of the screen, the end below the last line.
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: row, col, gw, w
        integer :: place(2)
        place(1) = grid%row_line(row)
        if (place(1) == 0) then
            place(1) = d%b%n
            place(2) = len(d%b%lines(d%b%n)%s) + 1
        else
            place(2) = doc_byte_at(d, place(1), grid%row_seg(row), max(0, col - gw), w)
        end if
    end function text_place

    subroutine open_all(paths)
        !! One path per line.
        character(*), intent(in) :: paths
        integer :: first, last
        first = 1
        do while (first <= len(paths))
            last = first + index(paths(first:) // achar(10), achar(10)) - 2
            if (last >= first) call open_file(paths(first:last))
            first = last + 2
        end do
    end subroutine open_all

    subroutine finger(d, ev, ch, gw, w, row, col)
        !! A finger: dragging scrolls the text, a tap puts the cursor there and
        !! keeps the system keyboard, a double tap selects a word.
        type(doc_t), intent(inout) :: d
        type(canvas_events_t), intent(in) :: ev
        real, intent(in) :: ch
        integer, intent(in) :: gw, w, row, col
        integer :: rows, place(2)
        if (ev%pressed) then
            drag_y = ev%local_y
            dragging_text = .false.
        end if
        if (ev%captured .and. .not. ev%released) then
            rows = int((drag_y - ev%local_y) / ch)
            if (rows /= 0) then
                call doc_scroll(d, rows, w)
                call keep_view(d)
                drag_y = drag_y - real(rows) * ch
                dragging_text = .true.
            end if
            return
        end if
        if (.not. (ev%released .or. ev%clicked) .or. dragging_text) return
        if (row < 2 .or. row > grid%rows - 1 .or. .not. allocated(grid%row_line)) return
        if (row > size(grid%row_line)) return
        place = text_place(d, row, col, gw, w)
        d%cur = place
        if (ev%double_clicked) then
            call doc_select_word(d)
        else
            d%anc = d%cur
        end if
        d%want_x = -1
        if (prompt /= P_FIND) prompt = P_NONE
    end subroutine finger

    subroutine tap_button(k)
        !! A tap on the k-th button of the status line.
        integer, intent(in) :: k
        logical :: found
        integer :: line, ios
        if (prompt == P_FIND) then
            select case (k)
            case (1, 2)
                query = prompt_text
                found = doc_find(docs(active), prompt_text, k == 2)
                if (.not. found) message = "Not found: " // prompt_text
            case default
                query = prompt_text
                prompt = P_NONE
            end select
            return
        end if
        if (prompt /= P_NONE) then
            if (k == 1) then
                select case (prompt)
                case (P_GOTO)
                    read(prompt_text, *, iostat=ios) line
                    if (ios == 0) call doc_goto(docs(active), line)
                case (P_OPEN)
                    if (len(prompt_text) > 0) call open_file(full_path(prompt_text))
                case (P_SAVE_AS)
                    if (len(prompt_text) > 0) then
                        if (.not. save_as(full_path(prompt_text))) return
                    end if
                end select
            end if
            prompt = P_NONE
            return
        end if
        select case (k)
        case (1)
            call save(.false.)
        case (2)
            call edit(1)
        case (3)
            call edit(2)
        case (4)
            call open_prompt(P_FIND, query)
        end select
    end subroutine tap_button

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
        asked = ""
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
        if (len(asked) > 0 .and. p%key /= KEY_ENTER) then
            asked = ""
            message = ""
        end if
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
                if (len(prompt_text) > 0) then
                    if (.not. save_as(full_path(prompt_text))) return
                end if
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

    logical function save_as(path) result(is_done)
        !! False: another file is there, and the prompt stays with the question.
        character(*), intent(in) :: path
        logical :: ok
        is_done = path == asked .or. .not. sys_exists(path) .or. sys_is_dir(path)
        if (path == docs(active)%b%path .and. .not. is_done) is_done = .not. buf_is_outdated(docs(active)%b)
        if (.not. is_done) then
            asked = path
            message = "It exists: Enter again replaces it"
            return
        end if
        asked = ""
        call buf_save(docs(active)%b, ok, path)
        if (ok) then
            docs(active)%name = path(index(path, "/", back=.true.) + 1:)
            call doc_set_language(docs(active), path)
            message = "Saved " // path
        else
            message = "Could not save " // path
        end if
    end function save_as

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

end module fortedit_app
