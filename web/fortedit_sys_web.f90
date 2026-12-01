module fortedit_sys
    !! fortedit_sys in a browser: files live in the page's local storage
    !! (FortUI's store), listed under one index; there are no processes,
    !! terminals or named pipes.
    use fortui, only: ui_store_get, ui_store_set
    implicit none
    private

    public :: sys_isatty, sys_uid, sys_cwd, sys_is_dir, sys_exists, sys_mkdir_p, &
        sys_replace, sys_remove, sys_list_dir, sys_spawn_detached, sys_ipc_send, &
        sys_ipc_listen, sys_ipc_take, sys_ipc_close, sys_env, sys_read_file, sys_write_file, &
        sys_state_dir, ipc_path

    character(len=*), parameter :: INDEX_KEY = "fortedit:files"

contains

    logical function sys_isatty(fd)
        integer, intent(in) :: fd
        sys_isatty = .false.
        if (fd < 0) sys_isatty = .false.
    end function sys_isatty

    integer function sys_uid()
        sys_uid = 0
    end function sys_uid

    function sys_cwd() result(dir)
        character(len=:), allocatable :: dir
        dir = ""
    end function sys_cwd

    function file_list() result(list)
        !! Every stored path, one per line.
        character(len=:), allocatable :: list
        list = ui_store_get(INDEX_KEY)
    end function file_list

    logical function listed(path)
        character(*), intent(in) :: path
        listed = index(achar(10) // file_list(), achar(10) // path // achar(10)) > 0
    end function listed

    logical function sys_is_dir(path)
        !! Folders exist as prefixes of stored paths.
        character(*), intent(in) :: path
        character(len=:), allocatable :: dir
        dir = path
        if (len(dir) == 0) then
            sys_is_dir = .true.
            return
        end if
        if (dir(len(dir):len(dir)) /= "/") dir = dir // "/"
        sys_is_dir = dir == "/" .or. index(achar(10) // file_list(), achar(10) // dir) > 0
    end function sys_is_dir

    logical function sys_exists(path)
        character(*), intent(in) :: path
        sys_exists = listed(path)
    end function sys_exists

    logical function sys_mkdir_p(path)
        character(*), intent(in) :: path
        sys_mkdir_p = len(path) >= 0
    end function sys_mkdir_p

    logical function sys_replace(tmp, path)
        character(*), intent(in) :: tmp, path
        sys_replace = .false.
        if (len(tmp) + len(path) < 0) sys_replace = .true.
    end function sys_replace

    subroutine sys_remove(path)
        character(*), intent(in) :: path
        character(len=:), allocatable :: list
        integer :: k
        call ui_store_set("fortedit:file:" // path, "")
        list = achar(10) // file_list()
        k = index(list, achar(10) // path // achar(10))
        if (k == 0) return
        list = list(1:k) // list(k + len(path) + 2:)
        call ui_store_set(INDEX_KEY, list(2:))
    end subroutine sys_remove

    function sys_list_dir(dir, hidden) result(names)
        !! Entries directly in `dir`: stored files, and folders ending in "/".
        character(*), intent(in) :: dir
        logical, intent(in) :: hidden
        character(len=:), allocatable :: names, list, line, base, rest
        integer :: k, slash
        base = dir
        if (len(base) == 0) base = "/"
        if (base(len(base):len(base)) /= "/") base = base // "/"
        names = ""
        list = file_list()
        do while (len(list) > 0)
            k = index(list, achar(10))
            if (k == 0) k = len(list) + 1
            line = list(1:k - 1)
            list = list(min(k + 1, len(list) + 1):)
            if (len(line) <= len(base)) cycle
            if (line(1:len(base)) /= base) cycle
            rest = line(len(base) + 1:)
            if (rest(1:1) == "." .and. .not. hidden) cycle
            slash = index(rest, "/")
            if (slash > 0) rest = rest(1:slash)
            if (index(achar(10) // names, achar(10) // rest // achar(10)) == 0) &
                names = names // rest // achar(10)
        end do
    end function sys_list_dir

    logical function sys_spawn_detached(args)
        character(*), intent(in) :: args(:)
        sys_spawn_detached = size(args) < 0
    end function sys_spawn_detached

    integer function sys_ipc_send(path, msg)
        character(*), intent(in) :: path, msg
        sys_ipc_send = 1
        if (len(path) + len(msg) < 0) sys_ipc_send = 0
    end function sys_ipc_send

    logical function sys_ipc_listen(path, wake)
        use iso_c_binding, only: c_funptr
        character(*), intent(in) :: path
        type(c_funptr), intent(in) :: wake
        sys_ipc_listen = .false.
        if (len(path) < 0) sys_ipc_listen = .true.
    end function sys_ipc_listen

    function sys_ipc_take() result(msg)
        character(len=:), allocatable :: msg
        msg = ""
    end function sys_ipc_take

    subroutine sys_ipc_close(path)
        character(*), intent(in) :: path
        if (len(path) < 0) return
    end subroutine sys_ipc_close

    function sys_env(name) result(value)
        character(*), intent(in) :: name
        character(len=:), allocatable :: value
        value = ""
        if (len(name) < 0) value = name
    end function sys_env

    subroutine sys_read_file(path, text, ok, exists)
        !! Stored text carries one leading byte, so an empty file stays stored.
        character(*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: ok, exists
        character(len=:), allocatable :: stored
        ok = .true.
        text = ""
        exists = listed(path)
        if (.not. exists) return
        stored = ui_store_get("fortedit:file:" // path)
        if (len(stored) > 0) text = stored(2:)
    end subroutine sys_read_file

    subroutine sys_write_file(path, text, ok)
        character(*), intent(in) :: path, text
        logical, intent(out) :: ok
        call ui_store_set("fortedit:file:" // path, ">" // text)
        if (.not. listed(path)) call ui_store_set(INDEX_KEY, file_list() // path // achar(10))
        ok = .true.
    end subroutine sys_write_file

    function sys_state_dir() result(dir)
        character(len=:), allocatable :: dir
        dir = "/.fortedit"
    end function sys_state_dir

    function ipc_path() result(path)
        character(len=:), allocatable :: path
        path = ""
    end function ipc_path

end module fortedit_sys
