module fortedit_buffer
    !! A text buffer: UTF-8 lines with undo and redo. Positions are (line,
    !! byte), both from 1; byte len+1 is the end of a line. Loading and saving
    !! keep the file's bytes: line ends (LF or CRLF) and the final newline.
    use fortedit_sys, only: sys_read_file, sys_write_file
    use fortstd_hash, only: sha256_string
    implicit none
    private

    public :: buffer_t, line_t, buf_init, buf_load, buf_save, buf_is_outdated, buf_insert, buf_delete, &
        buf_text, buf_undo, buf_redo, buf_break_group, buf_dirty, buf_all_text
    public :: utf8_next, utf8_prev, utf8_decode, utf8_encode

    type :: line_t
        character(len=:), allocatable :: s
    end type line_t

    type :: edit_t
        ! 1 inserted `text` at (l, c), 2 deleted `text` that started at (l, c).
        integer :: kind = 0, l = 0, c = 0, group = 0
        character(len=:), allocatable :: text
        ! The cursor before the edit, restored by undo.
        integer :: cl = 1, cc = 1
    end type edit_t

    type :: buffer_t
        type(line_t), allocatable :: lines(:)
        integer :: n = 0
        character(len=:), allocatable :: path
        logical :: crlf = .false.
        ! Checksum of the file as it was read or written last: empty without
        ! a file, not allocated where nobody knows.
        character(len=:), allocatable :: seen
        ! `version` counts edits; `saved` is the version on disk.
        integer :: version = 0, saved = 0
        type(edit_t), allocatable :: undo(:), redo(:)
        integer :: nundo = 0, nredo = 0, group = 1
        logical :: replaying = .false.
    end type buffer_t

contains

    ! --- UTF-8 ---------------------------------------------------------------------------------

    pure integer function utf8_next(s, i) result(j)
        !! Byte after the code point that starts at `i`.
        character(*), intent(in) :: s
        integer, intent(in) :: i
        integer :: b
        if (i > len(s)) then
            j = i + 1
            return
        end if
        b = iachar(s(i:i))
        if (b < 128) then
            j = i + 1
        else if (b >= 240) then
            j = i + 4
        else if (b >= 224) then
            j = i + 3
        else if (b >= 192) then
            j = i + 2
        else
            j = i + 1
        end if
        j = min(j, len(s) + 1)
    end function utf8_next

    pure integer function utf8_prev(s, i) result(j)
        !! Start of the code point before byte `i`.
        character(*), intent(in) :: s
        integer, intent(in) :: i
        j = i - 1
        do while (j > 1)
            if (iand(iachar(s(j:j)), 192) /= 128) exit
            j = j - 1
        end do
        j = max(1, j)
    end function utf8_prev

    pure integer function utf8_decode(s, i) result(cp)
        !! Code point that starts at byte `i` (U+FFFD for broken bytes).
        character(*), intent(in) :: s
        integer, intent(in) :: i
        integer :: b, n, k
        b = iachar(s(i:i))
        if (b < 128) then
            cp = b
            return
        end if
        if (b >= 240) then
            n = 3
            cp = iand(b, 7)
        else if (b >= 224) then
            n = 2
            cp = iand(b, 15)
        else if (b >= 192) then
            n = 1
            cp = iand(b, 31)
        else
            cp = 65533
            return
        end if
        if (i + n > len(s)) then
            cp = 65533
            return
        end if
        do k = 1, n
            cp = ior(ishft(cp, 6), iand(iachar(s(i + k:i + k)), 63))
        end do
    end function utf8_decode

    pure function utf8_encode(cp) result(s)
        integer, intent(in) :: cp
        character(len=:), allocatable :: s
        if (cp < 128) then
            s = achar(cp)
        else if (cp < 2048) then
            s = achar(192 + ishft(cp, -6)) // achar(128 + iand(cp, 63))
        else if (cp < 65536) then
            s = achar(224 + ishft(cp, -12)) // achar(128 + iand(ishft(cp, -6), 63)) // &
                achar(128 + iand(cp, 63))
        else
            s = achar(240 + ishft(cp, -18)) // achar(128 + iand(ishft(cp, -12), 63)) // &
                achar(128 + iand(ishft(cp, -6), 63)) // achar(128 + iand(cp, 63))
        end if
    end function utf8_encode

    ! --- life cycle ----------------------------------------------------------------------------

    subroutine buf_init(b, text)
        !! A buffer holding `text` (default empty), not tied to a file.
        type(buffer_t), intent(out) :: b
        character(*), intent(in), optional :: text
        allocate(b%lines(64))
        b%n = 1
        b%lines(1)%s = ""
        b%path = ""
        allocate(b%undo(64), b%redo(16))
        if (present(text)) then
            b%replaying = .true.
            call set_text(b, text)
            b%replaying = .false.
        end if
    end subroutine buf_init

    subroutine set_text(b, text)
        type(buffer_t), intent(inout) :: b
        character(*), intent(in) :: text
        integer :: i, start, k, nl
        nl = 1
        do i = 1, len(text)
            if (text(i:i) == achar(10)) nl = nl + 1
        end do
        call reserve(b, nl)
        b%n = nl
        start = 1
        k = 0
        do i = 1, len(text)
            if (text(i:i) == achar(10)) then
                k = k + 1
                b%lines(k)%s = text(start:i - 1)
                start = i + 1
            end if
        end do
        b%lines(nl)%s = text(start:)
    end subroutine set_text

    subroutine buf_load(b, path, ok)
        !! Read `path` into a new buffer; a missing file gives an empty buffer
        !! that saves to `path`.
        type(buffer_t), intent(out) :: b
        character(*), intent(in) :: path
        logical, intent(out) :: ok
        character(len=:), allocatable :: text
        integer :: k, n
        logical :: exists
        call buf_init(b)
        b%path = path
        call sys_read_file(path, text, ok, exists)
        if (.not. ok) return
        b%seen = ""
        if (.not. exists) return
        b%seen = sha256_string(text)
        b%crlf = only_crlf(text)
        b%replaying = .true.
        call set_text(b, text)
        b%replaying = .false.
        if (b%crlf) then
            do k = 1, b%n - 1
                n = len(b%lines(k)%s)
                b%lines(k)%s = b%lines(k)%s(1:n - 1)
            end do
        end if
    end subroutine buf_load

    pure logical function only_crlf(text)
        !! Every line ends with CRLF. In a file with both kinds of line ends
        !! the CR stays in its line, so that saving does not change the others.
        character(*), intent(in) :: text
        integer :: i
        only_crlf = .false.
        do i = 1, len(text)
            if (text(i:i) /= achar(10)) cycle
            only_crlf = i > 1
            if (only_crlf) only_crlf = text(i - 1:i - 1) == achar(13)
            if (.not. only_crlf) return
        end do
    end function only_crlf

    subroutine buf_save(b, ok, path)
        !! Write the buffer to its path (or `path`, which it takes on success).
        type(buffer_t), intent(inout) :: b
        logical, intent(out) :: ok
        character(*), intent(in), optional :: path
        character(len=:), allocatable :: text, eol, to
        integer :: k, total, pos
        to = b%path
        if (present(path)) to = path
        ok = .false.
        if (len(to) == 0) return
        eol = achar(10)
        if (b%crlf) eol = achar(13) // achar(10)
        total = (b%n - 1) * len(eol)
        do k = 1, b%n
            total = total + len(b%lines(k)%s)
        end do
        allocate(character(len=total) :: text)
        pos = 1
        do k = 1, b%n
            text(pos:pos + len(b%lines(k)%s) - 1) = b%lines(k)%s
            pos = pos + len(b%lines(k)%s)
            if (k < b%n) then
                text(pos:pos + len(eol) - 1) = eol
                pos = pos + len(eol)
            end if
        end do
        call sys_write_file(to, text, ok)
        if (.not. ok) return
        b%path = to
        b%saved = b%version
        b%seen = sha256_string(text)
    end subroutine buf_save

    logical function buf_is_outdated(b) result(is_outdated)
        !! Another program has written the file since. One that it removed can
        !! be written without a loss.
        type(buffer_t), intent(in) :: b
        character(len=:), allocatable :: text
        logical :: ok, exists
        is_outdated = .false.
        if (.not. allocated(b%seen)) return
        call sys_read_file(b%path, text, ok, exists)
        if (ok .and. exists) is_outdated = sha256_string(text) /= b%seen
    end function buf_is_outdated

    logical function buf_dirty(b)
        type(buffer_t), intent(in) :: b
        buf_dirty = b%version /= b%saved
    end function buf_dirty

    function buf_all_text(b) result(text)
        type(buffer_t), intent(in) :: b
        character(len=:), allocatable :: text
        text = buf_text(b, 1, 1, b%n, len(b%lines(b%n)%s) + 1)
    end function buf_all_text

    ! --- edits ---------------------------------------------------------------------------------

    subroutine reserve(b, n)
        !! Room for `n` lines; existing lines move, not copy.
        type(buffer_t), intent(inout) :: b
        integer, intent(in) :: n
        type(line_t), allocatable :: grown(:)
        integer :: k
        if (n <= size(b%lines)) return
        allocate(grown(max(n, 2 * size(b%lines))))
        do k = 1, b%n
            call move_alloc(b%lines(k)%s, grown(k)%s)
        end do
        call move_alloc(grown, b%lines)
    end subroutine reserve

    subroutine buf_insert(b, l, c, text, el, ec, cursor)
        !! Insert `text` (may hold line feeds) before byte `c` of line `l`; (el,
        !! ec) is the position after it. `cursor` is the cursor before the edit.
        type(buffer_t), intent(inout) :: b
        integer, intent(in) :: l, c
        character(*), intent(in) :: text
        integer, intent(out) :: el, ec
        integer, intent(in), optional :: cursor(2)
        character(len=:), allocatable :: head, tail
        integer :: nl, i, k, start, j
        if (len(text) == 0) then
            el = l
            ec = c
            return
        end if
        call record(b, 1, l, c, text, cursor)
        nl = 0
        do i = 1, len(text)
            if (text(i:i) == achar(10)) nl = nl + 1
        end do
        head = b%lines(l)%s(1:c - 1)
        tail = b%lines(l)%s(c:)
        if (nl == 0) then
            b%lines(l)%s = head // text // tail
            el = l
            ec = c + len(text)
            return
        end if
        call reserve(b, b%n + nl)
        do k = b%n, l + 1, -1
            call move_alloc(b%lines(k)%s, b%lines(k + nl)%s)
        end do
        b%n = b%n + nl
        start = 1
        j = l
        do i = 1, len(text)
            if (text(i:i) == achar(10)) then
                if (j == l) then
                    b%lines(j)%s = head // text(start:i - 1)
                else
                    b%lines(j)%s = text(start:i - 1)
                end if
                j = j + 1
                start = i + 1
            end if
        end do
        b%lines(j)%s = text(start:) // tail
        el = j
        ec = len(text) - start + 2
    end subroutine buf_insert

    subroutine buf_delete(b, l1, c1, l2, c2, cursor)
        !! Delete from (l1, c1) up to, not including, (l2, c2).
        type(buffer_t), intent(inout) :: b
        integer, intent(in) :: l1, c1, l2, c2
        integer, intent(in), optional :: cursor(2)
        integer :: k, gone
        if (l1 == l2 .and. c1 >= c2) return
        if (l2 < l1) return
        call record(b, 2, l1, c1, buf_text(b, l1, c1, l2, c2), cursor)
        if (l1 == l2) then
            b%lines(l1)%s = b%lines(l1)%s(1:c1 - 1) // b%lines(l1)%s(c2:)
            return
        end if
        b%lines(l1)%s = b%lines(l1)%s(1:c1 - 1) // b%lines(l2)%s(c2:)
        gone = l2 - l1
        do k = l2 + 1, b%n
            call move_alloc(b%lines(k)%s, b%lines(k - gone)%s)
        end do
        do k = b%n - gone + 1, b%n
            if (allocated(b%lines(k)%s)) deallocate(b%lines(k)%s)
        end do
        b%n = b%n - gone
    end subroutine buf_delete

    function buf_text(b, l1, c1, l2, c2) result(text)
        !! Text from (l1, c1) up to (l2, c2), lines joined by line feeds.
        type(buffer_t), intent(in) :: b
        integer, intent(in) :: l1, c1, l2, c2
        character(len=:), allocatable :: text
        integer :: k, total, pos
        if (l1 == l2) then
            text = b%lines(l1)%s(c1:c2 - 1)
            return
        end if
        total = len(b%lines(l1)%s) - c1 + 1 + c2 - 1 + (l2 - l1)
        do k = l1 + 1, l2 - 1
            total = total + len(b%lines(k)%s)
        end do
        allocate(character(len=total) :: text)
        pos = 1
        call put(b%lines(l1)%s(c1:))
        do k = l1 + 1, l2 - 1
            call put(achar(10))
            call put(b%lines(k)%s)
        end do
        call put(achar(10))
        call put(b%lines(l2)%s(1:c2 - 1))
    contains
        subroutine put(s)
            character(*), intent(in) :: s
            text(pos:pos + len(s) - 1) = s
            pos = pos + len(s)
        end subroutine put
    end function buf_text

    ! --- undo ----------------------------------------------------------------------------------

    subroutine buf_break_group(b)
        !! The next edit starts a new undo step.
        type(buffer_t), intent(inout) :: b
        b%group = b%group + 1
    end subroutine buf_break_group

    subroutine record(b, kind, l, c, text, cursor)
        type(buffer_t), intent(inout) :: b
        integer, intent(in) :: kind, l, c
        character(*), intent(in) :: text
        integer, intent(in), optional :: cursor(2)
        type(edit_t), allocatable :: grown(:)
        b%version = b%version + 1
        if (b%replaying) return
        b%nredo = 0
        if (b%nundo == size(b%undo)) then
            allocate(grown(2 * size(b%undo)))
            grown(1:b%nundo) = b%undo(1:b%nundo)
            call move_alloc(grown, b%undo)
        end if
        b%nundo = b%nundo + 1
        b%undo(b%nundo) = edit_t(kind, l, c, b%group, text, l, c)
        if (present(cursor)) then
            b%undo(b%nundo)%cl = cursor(1)
            b%undo(b%nundo)%cc = cursor(2)
        end if
    end subroutine record

    subroutine buf_undo(b, cursor, done)
        !! Take back the last undo step; `cursor` is where the cursor goes.
        type(buffer_t), intent(inout) :: b
        integer, intent(inout) :: cursor(2)
        logical, intent(out) :: done
        integer :: g
        done = b%nundo > 0
        if (.not. done) return
        g = b%undo(b%nundo)%group
        b%replaying = .true.
        do while (b%nundo > 0)
            if (b%undo(b%nundo)%group /= g) exit
            call revert(b, (b%undo(b%nundo)), cursor)
            call push_redo(b, b%undo(b%nundo))
            b%nundo = b%nundo - 1
        end do
        b%replaying = .false.
        b%group = b%group + 1
    end subroutine buf_undo

    subroutine buf_redo(b, cursor, done)
        type(buffer_t), intent(inout) :: b
        integer, intent(inout) :: cursor(2)
        logical, intent(out) :: done
        integer :: g, el, ec
        done = b%nredo > 0
        if (.not. done) return
        g = b%redo(b%nredo)%group
        b%replaying = .true.
        do while (b%nredo > 0)
            if (b%redo(b%nredo)%group /= g) exit
            associate(e => b%redo(b%nredo))
                if (e%kind == 1) then
                    call buf_insert(b, e%l, e%c, e%text, el, ec)
                    cursor = [el, ec]
                else
                    call end_of(e%l, e%c, e%text, el, ec)
                    call buf_delete(b, e%l, e%c, el, ec)
                    cursor = [e%l, e%c]
                end if
            end associate
            b%nundo = b%nundo + 1
            if (b%nundo > size(b%undo)) call grow_undo(b)
            b%undo(b%nundo) = b%redo(b%nredo)
            b%nredo = b%nredo - 1
        end do
        b%replaying = .false.
        b%group = b%group + 1
    end subroutine buf_redo

    subroutine grow_undo(b)
        type(buffer_t), intent(inout) :: b
        type(edit_t), allocatable :: grown(:)
        allocate(grown(2 * size(b%undo)))
        grown(1:size(b%undo)) = b%undo
        call move_alloc(grown, b%undo)
    end subroutine grow_undo

    subroutine push_redo(b, e)
        type(buffer_t), intent(inout) :: b
        type(edit_t), intent(in) :: e
        type(edit_t), allocatable :: grown(:)
        if (b%nredo == size(b%redo)) then
            allocate(grown(2 * size(b%redo)))
            grown(1:b%nredo) = b%redo(1:b%nredo)
            call move_alloc(grown, b%redo)
        end if
        b%nredo = b%nredo + 1
        b%redo(b%nredo) = e
    end subroutine push_redo

    subroutine revert(b, e, cursor)
        type(buffer_t), intent(inout) :: b
        type(edit_t), intent(in) :: e
        integer, intent(inout) :: cursor(2)
        integer :: el, ec
        if (e%kind == 1) then
            call end_of(e%l, e%c, e%text, el, ec)
            call buf_delete(b, e%l, e%c, el, ec)
        else
            call buf_insert(b, e%l, e%c, e%text, el, ec)
        end if
        cursor = [e%cl, e%cc]
    end subroutine revert

    pure subroutine end_of(l, c, text, el, ec)
        !! Position after `text` inserted at (l, c).
        integer, intent(in) :: l, c
        character(*), intent(in) :: text
        integer, intent(out) :: el, ec
        integer :: i, last
        el = l
        last = 0
        do i = 1, len(text)
            if (text(i:i) == achar(10)) then
                el = el + 1
                last = i
            end if
        end do
        if (el == l) then
            ec = c + len(text)
        else
            ec = len(text) - last + 1
        end if
    end subroutine end_of

end module fortedit_buffer
