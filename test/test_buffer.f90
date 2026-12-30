program test_buffer
    !! Buffer edits against a plain string, file round trips and undo.
    use fortedit_buffer
    implicit none

    integer :: failures = 0

    call random_edits()
    call round_trips()
    call undo_steps()
    call utf8_steps()

    if (failures > 0) error stop "buffer tests failed"
    print '(a)', "buffer tests passed"

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

    subroutine random_edits()
        !! 3000 random inserts and deletes give the same text as the same edits
        !! on one string, after every step; undoing all of them restores the
        !! start.
        type(buffer_t) :: b
        character(len=:), allocatable :: ref, ins, start
        character(len=*), parameter :: alphabet = "ab c" // achar(10) // "ä€"
        integer :: step, at, at2, l, c, l2, c2, el, ec, n, k, cur(2)
        real :: r
        logical :: same, done
        call random_seed(put=[(17 * k, k = 1, 64)])
        start = "first line" // achar(10) // "second" // achar(10) // achar(10) // "last"
        call buf_init(b, start)
        ref = start
        same = .true.
        do step = 1, 3000
            call buf_break_group(b)
            call random_number(r)
            if (r < 0.6 .or. len(ref) < 2) then
                at = boundary(ref, pick(len(ref) + 1))
                call random_number(r)
                n = 1 + int(4 * r)
                ins = ""
                do k = 1, n
                    call random_number(r)
                    ins = ins // piece(int(r * 6))
                end do
                call position(ref, at, l, c)
                call buf_insert(b, l, c, ins, el, ec)
                ref = ref(1:at - 1) // ins // ref(at:)
            else
                at = boundary(ref, pick(len(ref)))
                at2 = boundary(ref, min(len(ref) + 1, at + pick(8)))
                if (at2 <= at) cycle
                call position(ref, at, l, c)
                call position(ref, at2, l2, c2)
                call buf_delete(b, l, c, l2, c2)
                ref = ref(1:at - 1) // ref(at2:)
            end if
            if (buf_all_text(b) /= ref) then
                same = .false.
                exit
            end if
        end do
        call check(same, "random edits match the string reference")
        cur = [1, 1]
        do
            call buf_undo(b, cur, done)
            if (.not. done) exit
        end do
        call check(buf_all_text(b) == start, "undoing every edit restores the start")
    end subroutine random_edits

    function piece(k) result(s)
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        select case (k)
        case (0)
            s = "a"
        case (1)
            s = "b c"
        case (2)
            s = achar(10)
        case (3)
            s = "ä"
        case (4)
            s = "€"
        case default
            s = "xy" // achar(10) // "z"
        end select
    end function piece

    integer function pick(n)
        integer, intent(in) :: n
        real :: r
        call random_number(r)
        pick = 1 + min(n - 1, int(r * n))
    end function pick

    integer function boundary(s, i) result(j)
        !! `i` moved back to the start of its code point.
        character(*), intent(in) :: s
        integer, intent(in) :: i
        j = i
        do while (j > 1 .and. j <= len(s))
            if (iand(iachar(s(j:j)), 192) /= 128) exit
            j = j - 1
        end do
    end function boundary

    subroutine position(s, at, l, c)
        !! Line and byte of offset `at` in `s`.
        character(*), intent(in) :: s
        integer, intent(in) :: at
        integer, intent(out) :: l, c
        integer :: i, start
        l = 1
        start = 1
        do i = 1, at - 1
            if (s(i:i) == achar(10)) then
                l = l + 1
                start = i + 1
            end if
        end do
        c = at - start + 1
    end subroutine position

    subroutine round_trips()
        !! Files come back byte for byte: LF, CRLF, without final newline.
        call trip("a" // achar(10) // "b" // achar(10), "LF with final newline")
        call trip("a" // achar(13) // achar(10) // "b" // achar(13) // achar(10), "CRLF")
        call trip("a" // achar(13) // achar(10) // "b" // achar(10) // "c", "CRLF and LF")
        call trip("a" // achar(13) // achar(10) // "b" // achar(13), "CR at the end")
        call check_failed_save_as()
        call trip("no newline at end", "without final newline")
        call trip("", "empty file")
        call trip("Grüße € 日本" // achar(10), "UTF-8")
    end subroutine round_trips

    subroutine check_failed_save_as()
        !! The buffer still belongs to its file when the other cannot be written.
        type(buffer_t) :: b
        logical :: ok
        call buf_init(b, "text")
        b%path = "kept.txt"
        call buf_save(b, ok, "no-such-folder/other.txt")
        call check(.not. ok, "no save into a missing folder")
        call check(b%path == "kept.txt", "a failed save as keeps the path")
    end subroutine check_failed_save_as

    subroutine trip(text, what)
        character(*), intent(in) :: text, what
        type(buffer_t) :: b
        character(len=:), allocatable :: path, back
        integer :: u, sz
        logical :: ok
        path = "test_buffer_trip.txt"
        open(newunit=u, file=path, access="stream", form="unformatted", status="replace")
        write(u) text
        close(u)
        call buf_load(b, path, ok)
        call check(ok, what // ": loads")
        call buf_save(b, ok)
        call check(ok, what // ": saves")
        inquire(file=path, size=sz)
        allocate(character(len=sz) :: back)
        open(newunit=u, file=path, access="stream", form="unformatted", status="old")
        if (sz > 0) read(u) back
        close(u, status="delete")
        call check(back == text, what // ": same bytes")
    end subroutine trip

    subroutine undo_steps()
        type(buffer_t) :: b
        integer :: el, ec, cur(2)
        logical :: done
        call buf_init(b, "abc")
        call buf_insert(b, 1, 4, "d", el, ec)
        call buf_insert(b, 1, 5, "e", el, ec)
        call buf_break_group(b)
        call buf_insert(b, 1, 6, achar(10) // "f", el, ec)
        call check(buf_all_text(b) == "abcde" // achar(10) // "f", "inserts")
        call check(buf_dirty(b), "dirty after edits")
        cur = [2, 2]
        call buf_undo(b, cur, done)
        call check(buf_all_text(b) == "abcde", "undo takes back one step")
        call buf_undo(b, cur, done)
        call check(buf_all_text(b) == "abc", "edits of one step undo together")
        call buf_redo(b, cur, done)
        call check(buf_all_text(b) == "abcde", "redo")
        call buf_delete(b, 1, 2, 1, 4)
        call check(buf_all_text(b) == "ade", "delete")
        call buf_redo(b, cur, done)
        call check(.not. done, "a new edit drops the redo steps")
    end subroutine undo_steps

    subroutine utf8_steps()
        character(len=*), parameter :: s = "aä€😀"
        call check(utf8_next(s, 1) == 2 .and. utf8_next(s, 2) == 4 .and. utf8_next(s, 4) == 7 &
            .and. utf8_next(s, 7) == 11, "code point steps forward")
        call check(utf8_prev(s, 11) == 7 .and. utf8_prev(s, 7) == 4 .and. utf8_prev(s, 4) == 2, &
            "code point steps back")
        call check(utf8_decode(s, 4) == 8364 .and. utf8_decode(s, 7) == 128512, "decode")
        call check(utf8_encode(8364) == "€" .and. utf8_encode(128512) == "😀", "encode")
    end subroutine utf8_steps

end program test_buffer
