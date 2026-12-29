module fortedit_context
    !! What a Fortran file uses from other files: the types, constants and
    !! procedure headers behind its `use` statements, as text for a model that
    !! completes the file. Modules are found by the names of the files below the
    !! project folder and in the dependencies fpm fetched into `build`.
    use fortedit_sys, only: sys_list_dir, sys_read_file, sys_exists
    use fortedit_buffer, only: buffer_t
    use fortedit_fortran, only: is_fortran
    use iso_fortran_env, only: int64
    implicit none
    private

    public :: context_t, context_search, context_update, module_interface

    character(len=1), parameter :: NL = achar(10), TAB = achar(9)
    ! With 6000 bytes the first call of a procedure from another file was
    ! right 118 instead of 96 times in 240 places in Fortran sources.
    integer, parameter :: MOST_BYTES = 6000
    integer, parameter :: MOST_FOLDERS = 1500, DEEPEST = 8, SEARCH_MS = 4

    type :: context_t
        character(len=:), allocatable :: text
        ! What `text` was made for.
        character(len=:), allocatable :: uses, path
        ! The project folder and the Fortran files in it, one per line.
        character(len=:), allocatable :: root, files
        ! The folders still to search, how many more at most, and the path of
        ! the file the search was for.
        character(len=:), allocatable :: folders, searched
        integer :: left = 0
    end type context_t

contains

    subroutine context_update(c, b)
        !! Make `c%text` fit the `use` statements in `b`, once the search is
        !! over. Files are read again only when these change.
        type(context_t), intent(inout) :: c
        type(buffer_t), intent(in) :: b
        character(len=:), allocatable :: uses, rest, name, only, path, text
        logical :: ok, exists
        integer :: k, colon
        if (.not. context_search(c, b%path)) then
            c%text = ""
            return
        end if
        uses = use_statements(b)
        if (allocated(c%uses) .and. allocated(c%path)) then
            if (c%uses == uses .and. c%path == b%path) return
        end if
        c%uses = uses
        c%path = b%path
        c%text = ""
        if (len(uses) == 0 .or. len(b%path) == 0) return
        rest = uses
        do while (len(rest) > 0 .and. len(c%text) < MOST_BYTES)
            k = index(rest, NL)
            name = rest(:k - 1)
            rest = rest(k + 1:)
            colon = index(name, ":")
            only = name(colon + 1:)
            name = name(:colon - 1)
            path = file_of(name, c%files)
            if (len(path) == 0 .or. path == b%path) cycle
            call sys_read_file(path, text, ok, exists)
            if (.not. (ok .and. exists)) cycle
            text = module_interface(text, only)
            if (len(text) > 0) c%text = c%text // "! module " // name // NL // text
        end do
        if (len(c%text) > MOST_BYTES) &
            c%text = c%text(:index(c%text(:MOST_BYTES), NL, back=.true.))
    end subroutine context_update

    function use_statements(b) result(uses)
        !! "name: a b c" per statement, in lower case with the names behind
        !! `only`, or none of them for all.
        type(buffer_t), intent(in) :: b
        character(len=:), allocatable :: uses, s, name
        integer :: l, k
        uses = ""
        l = 1
        do while (l <= b%n)
            s = without_comment(b%lines(l)%s)
            k = verify(s // "x", " " // TAB)
            s = s(k:)
            if (len(s) < 5) then
                l = l + 1
                cycle
            end if
            if (lower(s(1:3)) /= "use" .or. scan(s(4:4), " ,:") == 0) then
                l = l + 1
                cycle
            end if
            do while (s(len(s):) == "&" .and. l < b%n)
                l = l + 1
                s = s(:len(s) - 1) // " " // trim(adjustl(without_comment(b%lines(l)%s)))
                k = index(s, " &", back=.true.)
                if (k > 0 .and. k < len(s) - 1) s(k + 1:k + 1) = " "
            end do
            l = l + 1
            s = lower(s(4:))
            k = index(s, "::")
            if (k > 0) then
                if (index(s(:k), "intrinsic") > 0 .and. index(s(:k), "non_") == 0) cycle
                s = s(k + 2:)
            end if
            s = adjustl(s)
            k = scan(s // ",", ", ")
            name = s(:k - 1)
            s = s(min(k, len(s) + 1):)
            k = index(s, "only")
            if (k > 0) k = index(s, ":")
            uses = uses // name // ":"
            if (k > 0) uses = uses // names_in(s(k + 1:))
            uses = uses // NL
        end do
    end function use_statements

    pure function names_in(list) result(names)
        !! The names in "a, b => c", for a renamed one that in its module.
        character(*), intent(in) :: list
        character(len=:), allocatable :: names, rest, item
        integer :: k
        names = " "
        rest = list // ","
        do while (len(rest) > 0)
            k = index(rest, ",")
            item = rest(:k - 1)
            rest = rest(k + 1:)
            k = index(item, "=>")
            if (k > 0) item = item(k + 2:)
            item = trim(adjustl(item))
            if (len(item) > 0) names = names // item // " "
        end do
    end function names_in

    function project_folder(path) result(root)
        !! The nearest folder above `path` that looks like a project, or its own.
        character(*), intent(in) :: path
        character(len=:), allocatable :: root, own
        own = path(:index(path, "/", back=.true.))
        root = own
        do while (len(root) > 1)
            if (sys_exists(root // "fpm.toml") .or. sys_exists(root // ".git") .or. &
                sys_exists(root // "CMakeLists.txt") .and. .not. &
                sys_exists(root // "../CMakeLists.txt")) return
            root = root(:index(root(:len(root) - 1), "/", back=.true.))
        end do
        root = own
    end function project_folder

    logical function context_search(c, path) result(done)
        !! Look for Fortran files in the project of `path`, for a few
        !! milliseconds. A large project takes several calls.
        type(context_t), intent(inout) :: c
        character(*), intent(in) :: path
        character(len=:), allocatable :: names, name, folder
        integer(int64) :: start, now, rate
        integer :: k
        done = .true.
        if (allocated(c%searched)) then
            if (c%searched == path .and. len(c%folders) == 0) return
        end if
        if (len(path) == 0) return
        call system_clock(start, rate)
        folder = project_folder(path)
        done = allocated(c%root)
        if (done) done = c%root == folder
        if (.not. done) then
            c%root = folder
            c%files = NL
            c%folders = folder // NL
            c%left = MOST_FOLDERS
            c%uses = ""
        end if
        c%searched = path
        do while (len(c%folders) > 0)
            call system_clock(now)
            if (now - start > rate * SEARCH_MS / 1000) exit
            k = index(c%folders, NL)
            folder = c%folders(:k - 1)
            c%folders = c%folders(k + 1:)
            c%left = c%left - 1
            if (c%left < 0) then
                c%folders = ""
                exit
            end if
            names = sys_list_dir(folder, .false.)
            do while (len(names) > 0)
                k = index(names, NL)
                name = names(:k - 1)
                names = names(k + 1:)
                if (name(len(name):) /= "/") then
                    if (is_fortran(name)) c%files = c%files // folder // name // NL
                else if (name == "build/") then
                    if (sys_exists(folder // "build/dependencies")) &
                        c%folders = c%folders // folder // "build/dependencies/" // NL
                else if (name /= "node_modules/" .and. &
                    depth(folder) - depth(c%root) < DEEPEST) then
                    c%folders = c%folders // folder // name // NL
                end if
            end do
        end do
        done = len(c%folders) == 0
    end function context_search

    pure integer function depth(folder)
        character(*), intent(in) :: folder
        integer :: k
        depth = 0
        do k = 1, len(folder)
            if (folder(k:k) == "/") depth = depth + 1
        end do
    end function depth

    pure function file_of(name, files) result(path)
        !! The file of module `name`: named like it, or without its "_mod".
        character(*), intent(in) :: name, files
        character(len=:), allocatable :: path, low
        character(len=*), parameter :: ENDS(4) = [character(7) :: "", "_module", "_mod", "_m"]
        integer :: k, j, from, to
        low = lower(files)
        path = ""
        do j = 1, size(ENDS)
            k = len(name) - len_trim(ENDS(j))
            if (k < 1) cycle
            if (name(k + 1:) /= trim(ENDS(j))) cycle
            k = index(low, "/" // name(:k) // ".")
            if (k == 0) cycle
            from = index(files(:k), NL, back=.true.) + 1
            to = k + index(files(k + 1:), NL) - 1
            path = files(from:to)
            return
        end do
    end function file_of

    function module_interface(source, only) result(text)
        !! Types, constants and headers with their arguments, for the names in
        !! `only` (each between blanks, lower case), or for all.
        character(*), intent(in) :: source, only
        character(len=:), allocatable :: text, s, t, name
        integer :: at, from
        logical :: more
        text = ""
        at = 1
        do while (at <= len(source))
            from = at
            call next(s)
            t = lower(adjustl(without_comment(s))) // " "
            name = ""
            if (index(t, "end") == 1) cycle
            if (index(t, "type") == 1 .and. scan(adjustl(t(5:)) // "(", "(") /= 1 .and. &
                index(t, "=") == 0) then
                name = last_name(t)
                do while (at <= len(source))
                    call next(s)
                    t = adjustl(lower(s))
                    if (index(t, "end type") == 1 .or. index(t, "endtype") == 1) exit
                end do
                call take(source(from:at - 1))
            else if (procedure_name(t) /= "") then
                name = procedure_name(t)
                call rest_of_statement()
                call take(source(from:at - 1))
                ! Its arguments and what is said about it.
                do while (at <= len(source))
                    from = at
                    call next(s)
                    t = lower(adjustl(s))
                    more = index(t, "intent(") > 0 .or. index(t, "!!") == 1
                    if (.not. more .and. index(t, "::") == 0 .and. index(t, "use ") /= 1 .and. &
                        index(t, "implicit") /= 1 .and. index(t, "import") /= 1) then
                        at = from
                        exit
                    end if
                    call rest_of_statement()
                    if (more) call take(source(from:at - 1))
                end do
            else if (index(t, "::") > 0 .and. index(t, "parameter") > 0) then
                name = adjustl(t(index(t, "::") + 2:))
                name = name(:scan(name // " ", " =(,") - 1)
                call rest_of_statement()
                call take(source(from:at - 1))
            end if
        end do
    contains
        subroutine next(line)
            character(len=:), allocatable, intent(out) :: line
            integer :: k
            k = index(source(at:), NL)
            if (k == 0) k = len(source) - at + 2
            line = source(at:at + k - 2)
            at = min(at + k, len(source) + 1)
        end subroutine next

        subroutine rest_of_statement()
            do while (at <= len(source))
                if (s(max(1, len_trim(s)):) /= "&") return
                call next(s)
                s = without_comment(s)
            end do
        end subroutine rest_of_statement

        subroutine take(lines)
            character(*), intent(in) :: lines
            if (len_trim(only) > 0 .and. index(only, " " // name // " ") == 0) return
            text = text // lines
            if (len(text) > 0) then
                if (text(len(text):) /= NL) text = text // NL
            end if
        end subroutine take
    end function module_interface

    pure function procedure_name(t) result(name)
        !! Of a line in lower case that begins a procedure, otherwise empty.
        character(*), intent(in) :: t
        character(len=:), allocatable :: name
        integer :: k, n
        name = ""
        n = 12
        k = index(" " // t, " subroutine ")
        if (k == 0) then
            n = 10
            k = index(" " // t, " function ")
        end if
        if (k == 0) return
        if (scan(t(:k - 1), "='""!") > 0) return
        name = adjustl(t(k + n - 1:))
        name = name(:scan(name // " ", " (&") - 1)
    end function procedure_name

    pure function last_name(t) result(name)
        character(*), intent(in) :: t
        character(len=:), allocatable :: name
        name = trim(t)
        name = name(scan(name, " :,", back=.true.) + 1:)
    end function last_name

    pure function without_comment(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        character(len=1) :: quote
        integer :: k
        quote = " "
        do k = 1, len(s)
            if (quote /= " ") then
                if (s(k:k) == quote) quote = " "
            else if (s(k:k) == "'" .or. s(k:k) == '"') then
                quote = s(k:k)
            else if (s(k:k) == "!") then
                t = trim(s(:k - 1))
                return
            end if
        end do
        t = trim(s)
    end function without_comment

    pure function lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        t = s
        do k = 1, len(s)
            c = iachar(s(k:k))
            if (c >= 65 .and. c <= 90) t(k:k) = achar(c + 32)
        end do
    end function lower

end module fortedit_context
