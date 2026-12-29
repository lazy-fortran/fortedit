module test_complete_server
    !! A model server whose answers the test decides.
    use fortui_net_transport
    implicit none
    private
    public :: reset_server, answer, finish, refuse
    integer, public :: asked = 0, closed = 0, open_id = 0
    character(len=:), allocatable, public :: last_body
    character(len=200) :: events(20)
    integer :: event_id(20) = 0, waiting = 0, final = NET_OPEN

    type, extends(net_transport_t), public :: server_t
    contains
        procedure :: start => server_start
        procedure :: take => server_take
        procedure :: next_message => server_next
        procedure :: cancel => server_cancel
        procedure :: wakes => server_wakes
    end type server_t
contains
    subroutine reset_server()
        asked = 0
        closed = 0
        open_id = 0
        waiting = 0
        final = NET_OPEN
    end subroutine reset_server

    subroutine answer(content, id)
        !! `content` as JSON text, for the open request or for request `id`.
        character(*), intent(in) :: content
        integer, intent(in), optional :: id
        waiting = waiting + 1
        events(waiting) = '{"index":0,"content":"' // content // '","stop":false}'
        event_id(waiting) = open_id
        if (present(id)) event_id(waiting) = id
    end subroutine answer

    subroutine finish()
        final = NET_DONE
    end subroutine finish

    subroutine refuse()
        final = NET_FAILED
    end subroutine refuse

    logical function server_start(self, id, method, url, body, content_type, stream, headers, again)
        class(server_t), intent(inout) :: self
        integer, intent(in) :: id
        character(*), intent(in) :: method, url, body, content_type, headers
        logical, intent(in) :: stream, again
        server_start = same_type_as(self, self) .and. method == "POST" .and. stream .and. &
            .not. again .and. url == "http://127.0.0.1:8080/infill" .and. &
            content_type == "application/json" .and. len(headers) == 0
        asked = asked + 1
        open_id = id
        last_body = body
        final = NET_OPEN
    end function server_start

    subroutine server_take(self, id, status, code, body, message)
        class(server_t), intent(inout) :: self
        integer, intent(in) :: id
        integer, intent(out) :: status, code
        character(:), allocatable, intent(out) :: body, message
        status = NET_FAILED
        code = id
        body = ""
        message = ""
        if (.not. same_type_as(self, self)) code = 0
    end subroutine server_take

    subroutine server_next(self, id, status, data, got)
        class(server_t), intent(inout) :: self
        integer, intent(in) :: id
        integer, intent(out) :: status
        character(:), allocatable, intent(out) :: data
        logical, intent(out) :: got
        integer :: k
        data = ""
        got = .false.
        status = NET_OPEN
        if (.not. same_type_as(self, self)) return
        do k = 1, waiting
            if (event_id(k) /= id) cycle
            data = trim(events(k))
            got = .true.
            event_id(k) = 0
            return
        end do
        status = final
    end subroutine server_next

    subroutine server_cancel(self, id)
        class(server_t), intent(inout) :: self
        integer, intent(in) :: id
        if (same_type_as(self, self) .and. id == open_id) closed = closed + 1
    end subroutine server_cancel

    logical function server_wakes(self)
        class(server_t), intent(in) :: self
        server_wakes = same_type_as(self, self)
    end function server_wakes
end module test_complete_server

program test_complete
    !! Suggestions: when the server is asked, what of its answer appears, and
    !! what typing, accepting and late answers do to it.
    use fortui, only: ui_shutdown
    use fortui_frame, only: CELL_CURSOR
    use fortui_backends, only: ui_init
    use fortui_net, only: net_use
    use fortstd_json_parse, only: json_extract_string
    use fortedit_buffer, only: buf_all_text
    use fortedit_doc
    use fortedit_complete
    use fortedit_view
    use test_complete_server
    implicit none

    character(len=1), parameter :: nl = achar(10)
    integer :: failures = 0, stat, late, before, k
    type(doc_t) :: d
    type(completion_t) :: c
    double precision :: now
    character(len=:), allocatable :: first, second, text
    logical :: ok

    call ui_init("headless", 800, 600, "completion", stat=stat)
    if (stat /= 0) error stop "no headless host"
    call net_use(server_t())

    ! The server is asked once the keys pause, with the text on both sides.
    call open_doc("x = " // nl // "end", 1, 5)
    call typed("f")
    call check(asked == 0, "nothing is asked while keys come")
    call wait()
    call check(asked == 1, "asked after the pause")
    call check(field("input_prefix") == "x = f", "the text before the cursor")
    call check(field("input_suffix") == nl // "end", "the text behind the cursor")

    ! The answer appears as it comes and ends with its line.
    call answer("oo(a")
    call look()
    call check(complete_text(c) == "oo(a", "the beginning shows at once")
    call answer(", b)\n  y = 2")
    call look()
    call check(complete_text(c) == "oo(a, b)", "the suggestion ends with the line")
    call check(closed == 1, "the rest is not generated")
    call check(buf_all_text(d%b) == "x = f" // nl // "end", "a suggestion is not in the text")

    ! What follows is fetched ahead, as if the suggestion were accepted.
    call check(asked == 2, "asked ahead")
    call check(field("input_prefix") == "x = foo(a, b)", "ahead: behind the suggestion")
    call answer("\n  y = 2\n")
    call look()

    ! Typing along shortens it without asking.
    call typed("o")
    call check(complete_text(c) == "o(a, b)" .and. asked == 2, "typing along")
    ok = complete_accept(c, d)
    call look()
    call check(ok .and. buf_all_text(d%b) == "x = foo(a, b)" // nl // "end", "accepted")
    call check(complete_text(c) == nl // "  y = 2", "the next one shows at once")
    ok = complete_accept(c, d)
    call check(buf_all_text(d%b) == "x = foo(a, b)" // nl // "  y = 2" // nl // "end", &
        "a new line accepted")
    call doc_undo(d)
    call check(buf_all_text(d%b) == "x = foo(a, b)" // nl // "end", "one undo step each")

    ! Typing something else closes the request, and its late answer is lost.
    call open_doc("", 1, 1)
    call typed("a")
    call wait()
    late = open_id
    call typed("z")
    call check(closed == 1, "an outdated request is closed")
    call wait()
    call answer("LATE", late)
    call answer("new")
    call look()
    call check(complete_text(c) == "new", "a late answer is not shown")
    call typed("q")
    call check(complete_text(c) == "", "another letter takes the suggestion away")

    ! Moving the cursor asks nothing, and nothing appears inside a line.
    call open_doc("call foo(bar)", 1, 14)
    call doc_move(d, MOVE_LEFT, .false.)
    call wait()
    call check(asked == 0, "moving asks nothing")
    call doc_move(d, MOVE_HOME, .false.)
    call typed("r")
    call wait()
    call check(asked == 0, "nothing in the middle of a line")

    ! Text that stands behind the cursor already.
    call open_doc("call foo()", 1, 10)
    call typed("a")
    call wait()
    call answer(", b)\n")
    call look()
    call check(complete_text(c) == ", b", "the closing bracket is there")
    call open_doc("a = 1" // nl // "  b = 2", 1, 6)
    call typed("0")
    call wait()
    call answer("\n  b = 2\n")
    call look()
    call check(complete_text(c) == "", "the line below is there")

    ! Without a server there is a rest before the next attempt.
    call open_doc("", 1, 1)
    call typed("a")
    call wait()
    call refuse()
    call look()
    call typed("b")
    call wait()
    call check(asked == 1, "a missing server is not asked at every key")
    now = now + 11d0
    call typed("c")
    call wait()
    call check(asked == 2, "but again later")

    ! The first line sent stays while the user writes further lines.
    text = ""
    do k = 1, 400
        text = text // "line" // achar(48 + modulo(k / 100, 10)) // achar(48 + modulo(k / 10, 10)) // &
            achar(48 + modulo(k, 10)) // nl
    end do
    call open_doc(text, 390, 8)
    call typed("a")
    call wait()
    first = field("input_prefix")
    do k = 1, 20
        call doc_newline(d)
        call typed("b")
        call wait()
    end do
    second = field("input_prefix")
    call check(index(second, first) == 1 .and. len(second) == len(first) + 40, &
        "the text sent only grows")
    call check(first(1:7) == "line198", "and begins 192 lines before the cursor")

    ! The same with long lines, where the bytes and not the lines are the limit.
    text = repeat(repeat("z", 99) // nl, 300)
    call open_doc(text, 290, 100)
    call typed("a")
    call wait()
    first = field("input_prefix")
    do k = 1, 10
        call doc_newline(d)
        call typed("b")
        call wait()
    end do
    second = field("input_prefix")
    call check(index(second, first) == 1 .and. len(second) == len(first) + 20, &
        "long lines: the text sent only grows")
    call check(len(first) > 7000 .and. len(first) <= 8100, "long lines: half of the limit")

    ! On screen: the suggestion stands at the cursor and moves the text down.
    call open_doc("ab()" // nl // "end", 1, 4)
    call typed("x")
    call draw(", y" // nl // "  z", first, before)
    call check(first == "   1 ab(x, y)  |       z       |   2 end       ", "drawn as text: " // first)
    call check(before == 10, "the cursor stands before it")
    call draw("", first, before)
    call check(first == "   1 ab(x)     |   2 end       |               ", "drawn without: " // first)

    call ui_shutdown()
    if (failures > 0) error stop "completion tests failed"
    print '(a)', "completion tests passed"

contains

    subroutine open_doc(text, l, col)
        character(*), intent(in) :: text
        integer, intent(in) :: l, col
        call complete_drop(c)
        call reset_server()
        call doc_new(d, text)
        d%cur = [l, col]
        d%anc = d%cur
        now = 1000d0
        call complete_start(c, "")
        c%doc = 0
        c%not_before = 0d0
        call look()
    end subroutine open_doc

    subroutine typed(s)
        character(*), intent(in) :: s
        now = now + 0.01d0
        call doc_insert(d, s)
        call look()
    end subroutine typed

    subroutine wait()
        now = now + 0.1d0
        call look()
    end subroutine wait

    subroutine look()
        call complete_update(c, d, 1, now)
    end subroutine look

    function field(name) result(value)
        character(*), intent(in) :: name
        character(len=:), allocatable :: value
        logical :: found
        call json_extract_string(last_body, name, value, found)
        if (.not. found) value = "(missing)"
    end function field

    subroutine draw(ghost, cells, cursor)
        !! Three rows of 15 cells as text, and the cell with the cursor.
        character(*), intent(in) :: ghost
        character(len=:), allocatable, intent(out) :: cells
        integer, intent(out) :: cursor
        type(grid_t) :: g
        type(palette_t) :: p
        integer :: i
        p = palette_for(.true.)
        call grid_alloc(g, 15, 3, p)
        call draw_text(g, d, p, 1, 3, .true., "", ghost)
        cells = ""
        cursor = 0
        do i = 1, 45
            cells = cells // achar(g%cp(i))
            if (modulo(i, 15) == 0 .and. i < 45) cells = cells // "|"
            if (iand(g%attr(i), CELL_CURSOR) /= 0) cursor = i
        end do
    end subroutine draw

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

end program test_complete
