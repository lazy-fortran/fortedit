module fortedit_complete
    !! Suggestions for the text at the cursor from a model server that fills in
    !! the middle (POST /infill of llama.cpp), streamed while the user types.
    !! A suggestion ends with its first line that is not blank. While it stands
    !! the text after it is fetched, so accepting one shows the next at once.
    use fortui, only: net_stream_t, net_stream_open, net_stream_next, net_stream_close, &
        ui_wake_after, NET_PENDING, NET_OPEN, NET_FAILED, NET_UNSUPPORTED
    use fortstd_json_build, only: json_builder_t, json_new, json_object_start, json_object_end, &
        json_key_string, json_key_int, json_key_bool, json_to_string
    use fortstd_json_parse, only: json_extract_string
    use fortedit_buffer, only: buf_text, utf8_next
    use fortedit_doc, only: doc_t, doc_insert, doc_has_selection
    implicit none
    private

    public :: completion_t, complete_start, complete_update, complete_accept, complete_drop, &
        complete_now, complete_text, COMPLETE_URL

    character(len=*), parameter :: COMPLETE_URL = "http://127.0.0.1:8080/infill"
    character(len=1), parameter :: NL = achar(10), TAB = achar(9), CR = achar(13)

    ! Seconds without a key before asking, and without a server before trying again.
    real, parameter :: TYPING_PAUSE = 0.05
    double precision, parameter :: SERVER_PAUSE = 10d0
    ! Lines before the cursor. The first line sent stays the same while it is
    ! between LINES_LEAST and LINES_MOST away and MOST_BEFORE bytes are enough:
    ! the server reads again everything behind the first difference to the
    ! request before.
    integer, parameter :: LINES_LEAST = 32, LINES_USUAL = 192, LINES_MOST = 320
    integer, parameter :: LINES_AFTER = 16
    integer, parameter :: MOST_BEFORE = 16000, MOST_AFTER = 4000, MOST_TOKENS = 48

    type :: completion_t
        logical :: on = .false.
        character(len=:), allocatable :: url
        ! The suggestion at the cursor, of which the user typed `used` bytes.
        character(len=:), allocatable :: full
        integer :: used = 0
        logical :: complete = .false.
        ! What follows the suggestion, once it is known.
        character(len=:), allocatable :: ahead
        logical :: has_ahead = .false.
        ! The open request: for the cursor, or for the text ahead.
        type(net_stream_t) :: stream
        character(len=:), allocatable :: raw
        logical :: for_ahead = .false.
        double precision :: due = -1d0, not_before = 0d0
        integer :: first_line = 0
        ! The document at the last look.
        integer :: doc = 0, version = -1, at(2) = 0, lines = 0, behind = 0
    end type completion_t

contains

    subroutine complete_start(c, setting)
        !! `setting` is the address of the server, "off", or empty for a
        !! server on this computer.
        type(completion_t), intent(inout) :: c
        character(*), intent(in) :: setting
        c%on = setting /= "off"
        c%url = setting
        if (len(setting) == 0) c%url = COMPLETE_URL
        call forget(c)
    end subroutine complete_start

    function complete_text(c) result(text)
        !! What the suggestion adds at the cursor, empty without one.
        type(completion_t), intent(in) :: c
        character(len=:), allocatable :: text
        text = ""
        if (.not. allocated(c%full)) return
        if (c%used < len(c%full)) text = c%full(c%used + 1:)
    end function complete_text

    subroutine complete_update(c, d, doc, now)
        !! Once in every frame, after its input: follow the edits of document
        !! number `doc`, take what arrived and ask when it is time.
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        integer, intent(in) :: doc
        double precision, intent(in) :: now
        if (.not. c%on) return
        if (doc /= c%doc) then
            call complete_drop(c)
            c%first_line = 0
        else if (d%b%version /= c%version) then
            if (typed_along(c, d)) then
                if (len(complete_text(c)) == 0 .and. c%complete) call advance(c, now)
            else
                call complete_drop(c)
                if (has_room(d)) c%due = now + TYPING_PAUSE
            end if
        else if (any(d%cur /= c%at) .or. doc_has_selection(d)) then
            call complete_drop(c)
        end if
        call remember(c, d, doc)
        call receive(c, d, now)
        if (c%due >= 0d0) then
            if (now < c%not_before) then
                c%due = -1d0
            else if (now >= c%due) then
                c%due = -1d0
                call ask(c, d, .false., now)
            else
                call ui_wake_after(real(c%due - now))
            end if
        else if (c%complete .and. .not. c%has_ahead .and. .not. is_waiting(c) .and. &
            len(complete_text(c)) > 0 .and. now >= c%not_before) then
            if (len_trim(rest_of_line(d)) == 0) call ask(c, d, .true., now)
        end if
    end subroutine complete_update

    logical function complete_accept(c, d)
        !! Insert the suggestion as one undo step. False without one.
        type(completion_t), intent(in) :: c
        type(doc_t), intent(inout) :: d
        character(len=:), allocatable :: text
        text = complete_text(c)
        complete_accept = len(text) > 0 .and. all(d%cur == c%at) .and. d%b%version == c%version
        if (complete_accept) call doc_insert(d, text)
    end function complete_accept

    subroutine complete_now(c, now)
        !! Ask at the cursor without an edit before.
        type(completion_t), intent(inout) :: c
        double precision, intent(in) :: now
        call complete_drop(c)
        c%not_before = 0d0
        c%due = now
    end subroutine complete_now

    subroutine complete_drop(c)
        !! No suggestion until the next edit. Closing the connection stops the
        !! server too.
        type(completion_t), intent(inout) :: c
        call net_stream_close(c%stream)
        call forget(c)
    end subroutine complete_drop

    subroutine forget(c)
        type(completion_t), intent(inout) :: c
        c%full = ""
        c%used = 0
        c%complete = .false.
        c%ahead = ""
        c%has_ahead = .false.
        c%raw = ""
        c%for_ahead = .false.
        c%due = -1d0
    end subroutine forget

    subroutine remember(c, d, doc)
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        integer, intent(in) :: doc
        c%doc = doc
        c%version = d%b%version
        c%at = d%cur
        c%lines = d%b%n
        c%behind = len(d%b%lines(d%cur(1))%s) - d%cur(2)
    end subroutine remember

    logical function typed_along(c, d) result(along)
        !! The only change since the last look is that the beginning of the
        !! suggestion now stands before the cursor.
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        character(len=:), allocatable :: text, typed
        along = .false.
        text = complete_text(c)
        if (len(text) == 0 .or. doc_has_selection(d)) return
        if (d%cur(1) < c%at(1) .or. (d%cur(1) == c%at(1) .and. d%cur(2) <= c%at(2))) return
        if (d%b%n - c%lines /= d%cur(1) - c%at(1)) return
        if (len(d%b%lines(d%cur(1))%s) - d%cur(2) /= c%behind) return
        if (c%at(2) > len(d%b%lines(c%at(1))%s) + 1) return
        typed = buf_text(d%b, c%at(1), c%at(2), d%cur(1), d%cur(2))
        if (len(typed) > len(text)) return
        along = text(1:len(typed)) == typed
        if (along) c%used = c%used + len(typed)
    end function typed_along

    subroutine advance(c, now)
        !! The suggestion is used up: what was fetched ahead takes its place.
        type(completion_t), intent(inout) :: c
        double precision, intent(in) :: now
        c%full = ""
        c%used = 0
        if (c%has_ahead) then
            c%full = c%ahead
            c%ahead = ""
            c%has_ahead = .false.
        else if (c%for_ahead .and. is_waiting(c)) then
            c%for_ahead = .false.
            c%complete = .false.
        else
            c%complete = .false.
            c%due = now
        end if
    end subroutine advance

    logical function is_waiting(c)
        type(completion_t), intent(in) :: c
        is_waiting = c%stream%status == NET_PENDING .or. c%stream%status == NET_OPEN
    end function is_waiting

    subroutine receive(c, d, now)
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        double precision, intent(in) :: now
        character(len=:), allocatable :: event, piece, text
        logical :: found, whole
        if (.not. is_waiting(c)) return
        do while (net_stream_next(c%stream, event))
            call json_extract_string(event, "content", piece, found)
            if (found) c%raw = c%raw // piece
        end do
        if (c%stream%status == NET_FAILED) then
            call forget(c)
            c%not_before = now + SERVER_PAUSE
            return
        end if
        whole = .not. is_waiting(c)
        call shape(c%raw, d, c%for_ahead, text, whole)
        if (whole) call net_stream_close(c%stream)
        if (.not. c%for_ahead) then
            c%full = text
            c%complete = whole
        else if (whole) then
            c%ahead = text
            c%has_ahead = .true.
        end if
    end subroutine receive

    subroutine shape(raw, d, is_ahead, text, whole)
        !! The suggestion in the model's answer so far: up to the end of its
        !! first line that is not blank. `whole` becomes true with that end.
        character(*), intent(in) :: raw
        type(doc_t), intent(in) :: d
        logical, intent(in) :: is_ahead
        character(len=:), allocatable, intent(out) :: text
        logical, intent(inout) :: whole
        character(len=:), allocatable :: rest, next
        integer :: from, to, k
        text = ""
        from = 1
        do
            k = index(raw(from:), NL)
            to = len(raw)
            if (k > 0) to = from + k - 2
            if (verify(raw(from:to), " " // TAB // CR) > 0) exit
            if (k == 0) return
            from = from + k
        end do
        if (k > 0) whole = .true.
        rest = rest_of_line(d)
        if (from > 1 .and. .not. is_ahead) then
            ! A new line is worth showing only behind a finished one.
            if (len_trim(rest) > 0 .or. len_trim(d%b%lines(d%cur(1))%s) == 0) then
                whole = .true.
                return
            end if
        end if
        if (whole) to = from - 1 + verify(raw(from:to), " " // TAB // CR, back=.true.)
        ! The line that stands below already is no suggestion.
        next = next_line(d)
        associate (line => raw(from:to))
            if (from > 1 .and. len(next) > 0) then
                if (index(next, trim(adjustl(line))) == 1 .and. &
                    (.not. whole .or. next == trim(adjustl(line)))) return
            end if
            k = len(line)
            if (len_trim(rest) > 0 .and. k >= len_trim(rest)) then
                if (line(k - len_trim(rest) + 1:) == trim(rest)) to = to - len_trim(rest)
            end if
        end associate
        text = raw(1:to)
    end subroutine shape

    function rest_of_line(d) result(rest)
        type(doc_t), intent(in) :: d
        character(len=:), allocatable :: rest
        rest = d%b%lines(d%cur(1))%s(d%cur(2):)
    end function rest_of_line

    function next_line(d) result(line)
        !! The next line that is not blank, without the blanks around it.
        type(doc_t), intent(in) :: d
        character(len=:), allocatable :: line
        integer :: k
        line = ""
        do k = d%cur(1) + 1, min(d%b%n, d%cur(1) + LINES_AFTER)
            line = trim(adjustl(d%b%lines(k)%s))
            if (len(line) > 0) return
        end do
    end function next_line

    logical function has_room(d)
        !! At the end of a line, or before nothing but closing characters.
        type(doc_t), intent(in) :: d
        has_room = verify(rest_of_line(d), " )]}>,;:&'""" // TAB) == 0 .and. &
            .not. doc_has_selection(d)
    end function has_room

    subroutine ask(c, d, is_ahead, now)
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        logical, intent(in) :: is_ahead
        double precision, intent(in) :: now
        type(json_builder_t) :: jb
        character(len=:), allocatable :: before, behind
        integer :: last, k
        call choose_first_line(c, d)
        before = buf_text(d%b, c%first_line, 1, d%cur(1), d%cur(2))
        if (len(before) > MOST_BEFORE) before = before(utf8_next(before, &
            len(before) - MOST_BEFORE):)
        if (is_ahead) before = before // complete_text(c)
        last = min(d%b%n, d%cur(1) + LINES_AFTER)
        behind = buf_text(d%b, d%cur(1), d%cur(2), last, len(d%b%lines(last)%s) + 1)
        if (len(behind) > MOST_AFTER) then
            k = utf8_next(behind, MOST_AFTER - 4)
            behind = behind(1:k - 1)
        end if
        jb = json_new()
        call json_object_start(jb)
        call json_key_string(jb, "input_prefix", before)
        call json_key_string(jb, "input_suffix", behind)
        call json_key_int(jb, "n_predict", MOST_TOKENS)
        call json_key_int(jb, "temperature", 0)
        call json_key_bool(jb, "cache_prompt", .true.)
        call json_key_bool(jb, "stream", .true.)
        call json_object_end(jb)
        c%raw = ""
        c%for_ahead = is_ahead
        call net_stream_open(c%stream, c%url, body=json_to_string(jb))
        if (c%stream%status == NET_UNSUPPORTED) c%not_before = now + SERVER_PAUSE
    end subroutine ask

    subroutine choose_first_line(c, d)
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        integer :: distance, bytes
        distance = d%cur(1) - c%first_line
        if (c%first_line >= 1 .and. distance <= LINES_MOST .and. &
            (distance >= LINES_LEAST .or. (c%first_line == 1 .and. distance >= 0))) then
            if (bytes_from(c%first_line) <= MOST_BEFORE) return
        end if
        ! Half of the bytes, so that the next lines fit without another choice.
        c%first_line = max(1, d%cur(1) - LINES_USUAL)
        bytes = bytes_from(c%first_line)
        do while (bytes > MOST_BEFORE / 2 .and. c%first_line < d%cur(1))
            bytes = bytes - len(d%b%lines(c%first_line)%s) - 1
            c%first_line = c%first_line + 1
        end do
    contains
        integer function bytes_from(line) result(bytes)
            integer, intent(in) :: line
            integer :: k
            bytes = d%cur(2) - 1
            do k = line, d%cur(1) - 1
                bytes = bytes + len(d%b%lines(k)%s) + 1
            end do
        end function bytes_from
    end subroutine choose_first_line

end module fortedit_complete
