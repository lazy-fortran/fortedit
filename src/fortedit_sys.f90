module fortedit_sys
    !! Fortran faces of the POSIX services in fortedit_sys.c.
    use iso_c_binding, only: c_char, c_int, c_null_char, c_funptr
    implicit none
    private

    public :: sys_isatty, sys_uid, sys_cwd, sys_is_dir, sys_exists, sys_mkdir_p, &
        sys_replace, sys_remove, sys_list_dir, sys_spawn_detached, sys_ipc_send, &
        sys_ipc_listen, sys_ipc_take, sys_ipc_close, sys_env

    interface
        integer(c_int) function fed_isatty(fd) bind(c)
            import :: c_int
            integer(c_int), value :: fd
        end function
        integer(c_int) function fed_getuid() bind(c)
            import :: c_int
        end function
        integer(c_int) function fed_getcwd(buf, cap) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: buf(*)
            integer(c_int), value :: cap
        end function
        integer(c_int) function fed_is_dir(path) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: path(*)
        end function
        integer(c_int) function fed_exists(path) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: path(*)
        end function
        integer(c_int) function fed_mkdir_p(path) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: path(*)
        end function
        integer(c_int) function fed_replace(tmp, path) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: tmp(*), path(*)
        end function
        integer(c_int) function fed_remove(path) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: path(*)
        end function
        integer(c_int) function fed_list_dir(dir, hidden, buf, cap) bind(c)
            import :: c_char, c_int
            character(kind=c_char) :: dir(*), buf(*)
            integer(c_int), value :: hidden, cap
        end function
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
        sys_isatty = fed_isatty(int(fd, c_int)) == 1
    end function sys_isatty

    integer function sys_uid()
        sys_uid = int(fed_getuid())
    end function sys_uid

    function sys_cwd() result(dir)
        character(len=:), allocatable :: dir
        character(kind=c_char, len=4096) :: buf
        integer :: n
        n = fed_getcwd(buf, int(len(buf), c_int))
        dir = buf(1:n)
    end function sys_cwd

    logical function sys_is_dir(path)
        character(*), intent(in) :: path
        sys_is_dir = fed_is_dir(path // c_null_char) == 1
    end function sys_is_dir

    logical function sys_exists(path)
        character(*), intent(in) :: path
        sys_exists = fed_exists(path // c_null_char) == 1
    end function sys_exists

    logical function sys_mkdir_p(path)
        character(*), intent(in) :: path
        sys_mkdir_p = fed_mkdir_p(path // c_null_char) == 0
    end function sys_mkdir_p

    logical function sys_replace(tmp, path)
        !! Rename `tmp` over `path`, keeping the permissions `path` had.
        character(*), intent(in) :: tmp, path
        sys_replace = fed_replace(tmp // c_null_char, path // c_null_char) == 0
    end function sys_replace

    subroutine sys_remove(path)
        character(*), intent(in) :: path
        integer(c_int) :: rc
        rc = fed_remove(path // c_null_char)
    end subroutine sys_remove

    function sys_list_dir(dir, hidden) result(names)
        !! Entries of `dir`, one per line, directories ending in "/".
        character(*), intent(in) :: dir
        logical, intent(in) :: hidden
        character(len=:), allocatable :: names
        character(kind=c_char, len=262144) :: buf
        integer :: n
        n = fed_list_dir(dir // c_null_char, merge(1_c_int, 0_c_int, hidden), buf, &
            int(len(buf), c_int))
        names = buf(1:n)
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

end module fortedit_sys
