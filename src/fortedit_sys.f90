module fortedit_sys
    !! Files of the editor, and Fortran faces of the services in fortedit_sys.c.
    use iso_c_binding, only: c_char, c_int, c_null_char, c_funptr
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_exists, file_read_all, file_remove, file_write_all, &
        folder_create, folder_exists, folder_list, name_resolve, system_is_terminal, system_user_id, &
        KIND_FOLDER, KIND_LINK
    implicit none
    private

    public :: sys_isatty, sys_cwd, sys_is_dir, sys_exists, sys_mkdir_p, &
        sys_remove, sys_list_dir, sys_spawn_detached, sys_ipc_send, &
        sys_ipc_listen, sys_ipc_take, sys_ipc_close, sys_env, sys_read_file, sys_write_file, &
        sys_state_dir, ipc_path

    interface
        integer(c_int) function fed_spawn_detached(args, nargs) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: args(*)
            integer(c_int), value :: nargs
        end function
        integer(c_int) function fed_ipc_send(path, msg, len) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: path(*), msg(*)
            integer(c_int), value :: len
        end function
        integer(c_int) function fed_ipc_listen(path, wake) bind(c)
            import :: c_char, c_int, c_funptr
            character(kind=c_char) :: path(*)
            type(c_funptr), value :: wake
        end function
        integer(c_int) function fed_ipc_take(buf, cap) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: buf(*)
            integer(c_int), value :: cap
        end function
        subroutine fed_ipc_close(path) bind(c)
            import :: c_char
            character(kind=c_char) :: path(*)
        end subroutine
    end interface

contains

    logical function sys_isatty(fd)
        integer, intent(in) :: fd
        sys_isatty = system_is_terminal(fd)
    end function sys_isatty

    function sys_cwd() result(dir)
        character(len=:), allocatable :: dir
        type(status_t) :: status
        call name_resolve(".", dir, status)
    end function sys_cwd

    logical function sys_is_dir(path)
        character(*), intent(in) :: path
        sys_is_dir = folder_exists(path)
    end function sys_is_dir

    logical function sys_exists(path)
        character(*), intent(in) :: path
        sys_exists = file_exists(path) .or. folder_exists(path)
    end function sys_exists

    logical function sys_mkdir_p(path)
        character(*), intent(in) :: path
        type(status_t) :: status
        call folder_create(path, status, permissions=int(o"700"), parents=.true.)
        sys_mkdir_p = status%ok()
    end function sys_mkdir_p

    subroutine sys_remove(path)
        character(*), intent(in) :: path
        type(status_t) :: status
        call file_remove(path, status)
    end subroutine sys_remove

    function sys_list_dir(dir, hidden) result(text)
        !! Entries of `dir`, one per line, directories ending in "/".
        character(*), intent(in) :: dir
        logical, intent(in) :: hidden
        character(len=:), allocatable :: text, folder
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        logical :: is_folder
        integer :: k
        folder = dir
        if (len(folder) == 0) folder = "."
        call folder_list(folder, names, kinds, status)
        text = ""
        do k = 1, names%n
            associate (name => names%items(k)%s)
                if (name(1:1) == "." .and. .not. hidden) cycle
                is_folder = kinds(k) == KIND_FOLDER
                if (kinds(k) == KIND_LINK) is_folder = folder_exists(folder // "/" // name)
                text = text // name
                if (is_folder) text = text // "/"
                text = text // new_line("a")
            end associate
        end do
    end function sys_list_dir

    logical function sys_spawn_detached(args)
        !! Start args(1) with the others as its arguments, detached.
        character(*), intent(in) :: args(:)
        character(len=:), allocatable :: packed
        integer :: k
        packed = ""
        do k = 1, size(args)
            packed = packed // trim(args(k)) // c_null_char
        end do
        sys_spawn_detached = fed_spawn_detached(packed, int(size(args), c_int)) == 0
    end function sys_spawn_detached

    integer function sys_ipc_send(path, msg)
        !! 0 delivered, 1 nobody listens, -1 failure.
        character(*), intent(in) :: path, msg
        sys_ipc_send = int(fed_ipc_send(path // c_null_char, msg, int(len(msg), c_int)))
    end function sys_ipc_send

    logical function sys_ipc_listen(path, wake)
        character(*), intent(in) :: path
        type(c_funptr), intent(in) :: wake
        sys_ipc_listen = fed_ipc_listen(path // c_null_char, wake) == 0
    end function sys_ipc_listen

    function sys_ipc_take() result(msg)
        character(len=:), allocatable :: msg
        character(kind=c_char, len=65536) :: buf
        integer :: n
        n = fed_ipc_take(buf, int(len(buf), c_int))
        msg = buf(1:n)
    end function sys_ipc_take

    subroutine sys_ipc_close(path)
        character(*), intent(in) :: path
        call fed_ipc_close(path // c_null_char)
    end subroutine sys_ipc_close

    function sys_env(name) result(value)
        !! The variable's value, empty when unset.
        character(*), intent(in) :: name
        character(len=:), allocatable :: value
        integer :: n, st
        call get_environment_variable(name, length=n, status=st)
        if (st /= 0 .or. n == 0) then
            value = ""
            return
        end if
        allocate(character(len=n) :: value)
        call get_environment_variable(name, value)
    end function sys_env

    subroutine sys_read_file(path, text, ok, exists)
        !! The bytes of `path`; a missing file gives "" with `exists` false.
        character(*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: ok, exists
        type(status_t) :: status
        call file_read_all(path, text, status)
        exists = status%code /= STD_ERR_NOT_FOUND
        ok = status%ok() .or. .not. exists
    end subroutine sys_read_file

    subroutine sys_write_file(path, text, ok)
        !! Replaces the file in one step and keeps its permissions.
        character(*), intent(in) :: path, text
        logical, intent(out) :: ok
        type(status_t) :: status
        call file_write_all(path, text, status)
        ok = status%ok()
    end subroutine sys_write_file

    function sys_state_dir() result(dir)
        !! Where fortedit keeps unsaved buffers between runs.
        character(len=:), allocatable :: dir
        dir = sys_env("XDG_STATE_HOME")
        if (len(dir) == 0) dir = sys_env("HOME") // "/.local/state"
        dir = dir // "/fortedit"
    end function sys_state_dir

    function ipc_path() result(path)
        !! The FIFO of the window on this display, one per user and display.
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
        display = sys_env("DISPLAY")
#endif
        do k = 1, len(display)
            if (scan(display(k:k), "/: ") > 0) display(k:k) = "_"
        end do
        path = dir // "/fed-" // itoa_(int(system_user_id())) // "-" // display
    end function ipc_path

    function itoa_(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function itoa_

end module fortedit_sys
