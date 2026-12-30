module fortedit_complete
    !! Suggestions for the text at the cursor from a model server that fills in
    !! the middle (llama.cpp), streamed while the user types.
    !! A suggestion is the rest of the line. It goes on to the end of a
    !! statement that is continued, and to the end of the block where the cursor
    !! is on a new line that begins or ends one: there it moves no text the user
    !! works on. Lines the model itself holds for unlikely are left out. While a
    !! suggestion stands the text after it is fetched, so accepting one shows
    !! the next at once.
    use fortui, only: net_stream_t, net_stream_open, net_stream_next, net_stream_close, &
        net_request_t, net_fetch, net_poll, net_cancel, ui_wake_after, NET_PENDING, NET_OPEN, NET_DONE, &
        NET_FAILED, NET_UNSUPPORTED
    use fortstd_json_build, only: json_builder_t, json_new, json_object_start, json_object_end, &
        json_key, json_array_start, json_array_end, &
        json_key_string, json_key_int, json_key_bool, json_to_string, json_escape_string
    use fortstd_json_parse, only: json_extract_string
    use fortedit_buffer, only: buf_text, utf8_next
    use fortedit_doc, only: doc_t, doc_insert, doc_has_selection, doc_is_formatted, &
        doc_indentation, text_behind
    use fortedit_format, only: format_end
    use fortedit_prompt, only: model_form, build_prompt, FORM_INFILL
    use fortedit_context, only: context_t, context_search, context_update
    use fortedit_fortran, only: opens_block, closes_block
    use fortedit_latex, only: latex_is_strict, latex_end
    implicit none
    private

    public :: completion_t, complete_start, complete_update, complete_accept, complete_drop, &
        complete_outdent, &
        complete_now, complete_text, complete_toggle, complete_state, COMPLETE_URL
    integer, parameter, public :: ACCEPT_LINE = 1, ACCEPT_WORD = 2

    character(len=*), parameter :: COMPLETE_URL = "http://127.0.0.1:8080/infill"
    character(len=1), parameter :: NL = achar(10), TAB = achar(9), CR = achar(13)

    ! Seconds without a key before asking, and without a server before trying again.
    real, parameter :: TYPING_PAUSE = 0.05
    double precision, parameter :: SERVER_PAUSE = 10d0
    ! Seconds after the last key before a suggestion appears, so that none
    ! flickers between two keys.
    real, parameter :: SHOW_DELAY = 0.2
    ! Nobody reads a suggestion faster: a Tab that comes earlier indents.
    double precision, parameter :: READING_TIME = 0.25d0
    ! Lines less likely than this are left out. Of 1192 suggestions of
    ! Qwen2.5-Coder 14B in Fortran, C, Python and formulas it hides 195 of 466
    ! that differ from the original and 16 of 726 that agree. At -1.1 it hid 99
    ! that agree, among them most long lines.
    real, parameter :: LEAST_LOG_LIKELIHOOD = -3.0
    ! Of a line that is left out, the whole words at its beginning that are
    ! together at least this likely are shown: 18 of 35 such lines have some,
    ! 13 of them right.
    real, parameter :: SURE_LOG_LIKELIHOOD = -0.5
    integer, parameter :: LEAST_SURE = 3
    ! Lines before the cursor. The first line sent stays the same while it is
    ! between LINES_LEAST and LINES_MOST away and MOST_BEFORE bytes are enough:
    ! the server reads again everything behind the first difference to the
    ! request before. 64, 192 and 400 lines gave 196, 195 and 195 right
    ! suggestions of 300, 64 instead of 16 lines behind the cursor 198.
    integer, parameter :: LINES_LEAST = 32, LINES_USUAL = 64, LINES_MOST = 192
    integer, parameter :: LINES_AFTER = 16
    integer, parameter :: MOST_BEFORE = 8000, MOST_AFTER = 4000, MOST_TOKENS = 160, MOST_LINES = 8

    type :: completion_t
        logical :: on = .false.
        ! The user named a server. The usual one counts only while it answers.
        logical :: configured = .false., answers = .false., looked = .false.
        ! Suggestions without being asked, in code and in prose.
        logical :: in_code = .true., in_prose = .true.
        real :: delay = SHOW_DELAY
        character(len=:), allocatable :: url
        ! The suggestion at the cursor, of which the user typed `used` bytes.
        character(len=:), allocatable :: full
        integer :: used = 0
        ! Blanks before the cursor that the suggestion takes away, such as `end do`.
        integer :: outdent = 0
        logical :: complete = .false.
        ! It appears at `show_at` once a line is known, and did `shown_at`.
        logical :: shown = .false.
        double precision :: show_at = 0d0, shown_at = 0d0
        ! The user asked for this one: it appears whatever its likelihood.
        logical :: wanted = .false.
        ! A line of it is known; a part was accepted now, or before.
        logical :: line_known = .false., accepted = .false., chained = .false.
        ! Its first line is unlikely and waits in `raw` for a request.
        logical :: doubtful = .false.
        ! What follows the suggestion, once it is known.
        character(len=:), allocatable :: ahead
        logical :: has_ahead = .false.
        ! The open request: for the cursor, or for the text ahead.
        type(net_stream_t) :: stream
        character(len=:), allocatable :: raw
        ! Log-likelihood of each piece of `raw`, at its first byte.
        real, allocatable :: likely(:)
        logical :: for_ahead = .false., many = .false.
        double precision :: due = -1d0, not_before = 0d0
        integer :: first_line = 0
        ! The form for the model, asked of the server before the first request
        ! and after a failed one. The answer begins with `skip` typed bytes.
        type(net_request_t) :: model
        integer :: form = FORM_INFILL, skip = 0
        logical :: form_known = .false.
        ! What the file uses from others.
        type(context_t) :: context
        ! The document at the last look.
        integer :: doc = 0, version = -1, at(2) = 0, lines = 0, behind = 0, lead = 0
    end type completion_t

contains

    subroutine complete_start(c, setting, automatic, delay)
        !! `setting` is the address of the server, "off", or empty for a
        !! server on this computer. `automatic` is "off" for suggestions only on
        !! request, `delay` the milliseconds before one appears.
        type(completion_t), intent(inout) :: c
        character(*), intent(in) :: setting, automatic, delay
        integer :: ms, stat
        c%on = setting /= "off"
        c%configured = len(setting) > 0
        c%answers = .false.
        c%looked = .false.
        c%not_before = 0d0
        call net_cancel(c%model)
        c%url = setting
        if (len(setting) == 0) c%url = COMPLETE_URL
        c%form_known = .false.
        c%in_code = automatic /= "off"
        c%in_prose = c%in_code
        c%delay = SHOW_DELAY
        if (len(delay) > 0) then
            read(delay, *, iostat=stat) ms
            if (stat == 0 .and. ms >= 0) c%delay = real(ms) / 1000.0
        end if
        call forget(c)
    end subroutine complete_start

    function complete_text(c) result(text)
        !! What the suggestion adds at the cursor, empty while none is shown.
        type(completion_t), intent(in) :: c
        character(len=:), allocatable :: text
        text = ""
        if (c%shown) text = rest_of(c)
    end function complete_text

    integer function complete_outdent(c, d) result(n)
        !! So many columns left of the cursor the shown suggestion begins.
        type(completion_t), intent(in) :: c
        type(doc_t), intent(in) :: d
        n = 0
        if (.not. c%shown .or. c%used > 0 .or. c%outdent >= d%cur(2)) return
        if (len_trim(d%b%lines(d%cur(1))%s) == 0) n = c%outdent
    end function complete_outdent

    function rest_of(c) result(text)
        type(completion_t), intent(in) :: c
        character(len=:), allocatable :: text
        text = ""
        if (.not. allocated(c%full)) return
        if (c%used < len(c%full)) text = c%full(c%used + 1:)
    end function rest_of

    function complete_state(c, d, now) result(text)
        !! For the status line: whether suggestions come by themselves, and
        !! what became of a request. Empty where no model is.
        type(completion_t), intent(in) :: c
        type(doc_t), intent(in) :: d
        double precision, intent(in) :: now
        character(len=:), allocatable :: text
        text = ""
        if (.not. (c%on .and. (c%configured .or. c%answers))) return
        text = "AI on Ctrl+Space"
        if (automatic(c, d) .and. .not. c%doubtful) text = "AI on"
        if (now < c%not_before) then
            text = "AI: no answer"
        else if (c%wanted .and. .not. c%complete) then
            text = "AI ..."
        else if (c%wanted .and. len(rest_of(c)) == 0) then
            text = "AI: nothing"
        end if
    end function complete_state

    subroutine complete_toggle(c, d)
        !! Suggestions by themselves on or off, for code or for prose,
        !! whichever `d` is.
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        call complete_drop(c)
        if (is_prose(d)) then
            c%in_prose = .not. c%in_prose
        else
            c%in_code = .not. c%in_code
        end if
    end subroutine complete_toggle

    logical function automatic(c, d)
        type(completion_t), intent(in) :: c
        type(doc_t), intent(in) :: d
        automatic = merge(c%in_prose, c%in_code, is_prose(d))
    end function automatic

    logical function is_prose(d)
        !! LaTeX counts as code, for its formulas and commands.
        type(doc_t), intent(in) :: d
        integer :: k
        is_prose = d%markdown
        k = index(d%name, ".", back=.true.)
        if (k > 0) is_prose = is_prose .or. any(d%name(k:) == [character(4) :: ".rst", ".org", ".txt"])
    end function is_prose

    logical function goes_by_phrases(d)
        !! LaTeX and prose, but not the code in a Markdown fence.
        type(doc_t), intent(in) :: d
        integer :: k
        logical :: fenced
        goes_by_phrases = d%latex .or. is_prose(d)
        if (.not. d%markdown) return
        fenced = .false.
        do k = 1, d%cur(1) - 1
            if (len(d%b%lines(k)%s) < 3) cycle
            if (index("``` ~~~", d%b%lines(k)%s(:3)) > 0) fenced = .not. fenced
        end do
        if (fenced) goes_by_phrases = .false.
    end function goes_by_phrases

    subroutine complete_update(c, d, doc, now)
        !! Once in every frame, after its input: follow the edits of document
        !! number `doc`, take what arrived and ask when it is time.
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        integer, intent(in) :: doc
        double precision, intent(in) :: now
        logical :: whole
        if (.not. c%on) return
        if (doc /= c%doc) then
            call complete_drop(c)
            c%first_line = 0
        else if (d%b%version /= c%version) then
            if (typed_along(c, d)) then
                if (.not. (c%shown .or. c%accepted)) c%show_at = now + c%delay
                if (len(rest_of(c)) == 0 .and. c%complete) call advance(c, now)
            else
                call complete_drop(c)
                if (has_room(d) .and. automatic(c, d)) then
                    c%due = now + min(TYPING_PAUSE, c%delay)
                    c%show_at = now + c%delay
                end if
            end if
        else if (any(d%cur /= c%at) .or. doc_has_selection(d)) then
            call complete_drop(c)
        end if
        c%accepted = .false.
        if (d%fortran) then
            if (.not. context_search(c%context, d%b%path)) call ui_wake_after(0.0)
        end if
        call remember(c, d, doc)
        call receive(c, d, now)
        if (c%doubtful .and. c%wanted) then
            whole = .true.
            call shape(c, d, c%full, whole, c%line_known, c%doubtful)
        end if
        if (.not. c%looked) then
            c%looked = knows_form(c, now)
            if (c%model%status /= NET_PENDING) c%looked = .true.
        end if
        if (c%due >= 0d0) then
            if (now < c%not_before) then
                c%due = -1d0
            else if (now >= c%due .and. .not. knows_form(c, now)) then
                continue
            else if (now >= c%due) then
                c%due = -1d0
                call ask(c, d, .false., now)
            else
                call ui_wake_after(real(c%due - now))
            end if
        else if (c%complete .and. .not. (c%has_ahead .or. c%doubtful) .and. .not. is_waiting(c) .and. &
            len(rest_of(c)) > 0 .and. now >= c%not_before) then
            if (len_trim(rest_of_line(d)) == 0 .and. knows_form(c, now)) call ask(c, d, .true., now)
        end if
        if (.not. c%shown .and. len(rest_of(c)) > 0 .and. (c%complete .or. c%line_known)) then
            if (now >= c%show_at) then
                c%shown = .true.
                c%shown_at = now
            else
                call ui_wake_after(real(c%show_at - now))
            end if
        end if
    end subroutine complete_update

    logical function complete_accept(c, d, how, now)
        !! Insert the next line or word of the suggestion as one undo step.
        !! False without one, and for a Tab that was meant to indent.
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(inout) :: d
        integer, intent(in) :: how
        double precision, intent(in) :: now
        character(len=:), allocatable :: text
        text = complete_text(c)
        complete_accept = len(text) > 0 .and. all(d%cur == c%at) .and. d%b%version == c%version
        if (.not. complete_accept) return
        if (how == ACCEPT_LINE .and. .not. (c%chained .or. c%wanted) .and. &
            now - c%shown_at < READING_TIME .and. &
            len_trim(d%b%lines(d%cur(1))%s(:d%cur(2) - 1)) == 0) then
            complete_accept = .false.
            return
        end if
        c%accepted = .true.
        c%chained = .true.
        ! As one step: the blanks it takes away are replaced.
        d%anc = [d%cur(1), d%cur(2) - complete_outdent(c, d)]
        call doc_insert(d, text(:piece_end(text, how)))
    end function complete_accept

    pure integer function piece_end(text, how) result(to)
        !! Last byte of the first line that is not blank, or of the first word
        !! or run of other characters.
        character(*), intent(in) :: text
        integer, intent(in) :: how
        integer :: from, k
        character(len=*), parameter :: BLANKS = " " // TAB // CR // NL
        from = max(1, verify(text, BLANKS))
        if (how == ACCEPT_LINE) then
            k = index(text(from:), NL)
        else if (is_word(text(from:from))) then
            do k = 1, len(text) - from + 1
                if (.not. is_word(text(from + k - 1:from + k - 1))) exit
            end do
        else
            do k = 1, len(text) - from + 1
                if (is_word(text(from + k - 1:from + k - 1)) .or. &
                    scan(text(from + k - 1:from + k - 1), BLANKS) > 0) exit
            end do
        end if
        to = len(text)
        if (k > 0) to = min(to, from + k - 2)
    end function piece_end

    pure logical function is_word(ch)
        character(len=1), intent(in) :: ch
        is_word = (ch >= "0" .and. ch <= "9") .or. (ch >= "A" .and. ch <= "Z") .or. &
            (ch >= "a" .and. ch <= "z") .or. ch == "_" .or. iachar(ch) >= 128
    end function is_word

    subroutine complete_now(c, now)
        !! Ask at the cursor without an edit before.
        type(completion_t), intent(inout) :: c
        double precision, intent(in) :: now
        if (c%doubtful) then
            ! The answer is there already.
            c%wanted = .true.
            c%show_at = now
            return
        end if
        call complete_drop(c)
        c%not_before = 0d0
        c%due = now
        c%show_at = now
        c%wanted = c%on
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
        c%outdent = 0
        c%complete = .false.
        c%ahead = ""
        c%has_ahead = .false.
        call empty_raw(c)
        c%for_ahead = .false.
        c%due = -1d0
        c%shown = .false.
        c%accepted = .false.
        c%chained = .false.
        c%line_known = .false.
        c%wanted = .false.
        c%doubtful = .false.
    end subroutine forget

    subroutine empty_raw(c)
        type(completion_t), intent(inout) :: c
        c%raw = ""
        if (allocated(c%likely)) deallocate(c%likely)
        allocate(c%likely(0))
    end subroutine empty_raw

    subroutine remember(c, d, doc)
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        integer, intent(in) :: doc
        c%doc = doc
        c%version = d%b%version
        c%at = d%cur
        c%lines = d%b%n
        c%lead = lead_of(d%b%lines(d%cur(1))%s)
        c%behind = len(d%b%lines(d%cur(1))%s) - d%cur(2)
    end subroutine remember

    logical function typed_along(c, d) result(along)
        !! The only change since the last look is that the beginning of the
        !! suggestion now stands before the cursor.
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        character(len=:), allocatable :: text, typed
        integer :: at(2), moved
        along = .false.
        text = rest_of(c)
        if (len(text) == 0 .or. doc_has_selection(d)) return
        if (c%at(1) > d%b%n) return
        ! The end of a block moves to the left as soon as it is typed.
        at = c%at
        moved = lead_of(d%b%lines(at(1))%s) - c%lead
        if (moved < 0 .or. c%lead < at(2) - 1) at(2) = max(1, at(2) + moved)
        if (d%cur(1) < at(1) .or. (d%cur(1) == at(1) .and. d%cur(2) <= at(2))) return
        if (d%b%n - c%lines /= d%cur(1) - c%at(1)) return
        if (len(d%b%lines(d%cur(1))%s) - d%cur(2) /= c%behind) return
        if (at(2) > len(d%b%lines(at(1))%s) + 1) return
        typed = buf_text(d%b, at(1), at(2), d%cur(1), d%cur(2))
        if (len(typed) > len(text)) return
        along = text(1:len(typed)) == typed
        if (along) c%used = c%used + len(typed)
    end function typed_along

    pure integer function lead_of(line)
        character(*), intent(in) :: line
        lead_of = verify(line // "x", " " // TAB) - 1
    end function lead_of

    subroutine format_suggestion(c, d, text)
        !! The suggestion as Fortran is formatted when typed, so that it stays as
        !! shown when accepted and goes on when typed: too long lines broken,
        !! every line in its column.
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        character(len=:), allocatable, intent(inout) :: text
        character(len=:), allocatable :: used, rest, before, lines
        integer :: first, lead
        logical :: ok
        if (len_trim(text) == 0 .or. .not. doc_is_formatted(d)) return
        if (len_trim(rest_of_line(d)) > 0) return
        used = ""
        rest = text
        if (.not. c%for_ahead .and. c%used > 0) then
            used = c%full(:c%used)
            call text_behind(used, text, rest, ok, broken=.false.)
            if (.not. ok) return
        end if
        before = buf_text(d%b, 1, 1, d%cur(1), d%cur(2))
        if (c%for_ahead) before = before // rest_of(c)
        first = d%cur(1)
        call format_end(before // rest, first, lines, lead, ok, doc_indentation(d, d%cur(1)), &
            continue_open=.false.)
        if (.not. ok) return
        before = buf_text(d%b, first, 1, d%cur(1), d%cur(2))
        if (c%for_ahead) before = before // rest_of(c)
        call text_behind(before, lines, rest, ok, broken=.false.)
        if (.not. ok .or. len(rest) == 0) return
        text = used // rest
        if (c%for_ahead .or. c%used > 0 .or. first /= d%cur(1)) return
        if (len_trim(before) == 0 .and. index(text, NL) /= 1) &
            c%outdent = max(0, len(before) - lead_of(lines))
    end subroutine format_suggestion

    subroutine advance(c, now)
        !! The suggestion is used up: what was fetched ahead takes its place.
        type(completion_t), intent(inout) :: c
        double precision, intent(in) :: now
        c%full = ""
        c%used = 0
        c%outdent = 0
        c%shown = .false.
        c%line_known = .false.
        c%wanted = .false.
        c%doubtful = .false.
        c%show_at = now
        if (.not. c%accepted) c%show_at = now + c%delay
        if (c%has_ahead) then
            c%full = c%ahead
            c%ahead = ""
            c%has_ahead = .false.
        else if (c%for_ahead .and. is_waiting(c)) then
            c%for_ahead = .false.
            c%complete = .false.
        else
            c%complete = .false.
            if (c%accepted .or. c%in_code) c%due = now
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
        real, allocatable :: weight(:)
        integer :: k
        logical :: found, whole, doubtful
        if (.not. is_waiting(c)) return
        do while (net_stream_next(c%stream, event))
            call json_extract_string(event, "content", piece, found)
            if (.not. found) cycle
            k = min(c%skip, len(piece))
            c%skip = c%skip - k
            piece = piece(k + 1:)
            if (len(piece) == 0) cycle
            c%raw = c%raw // piece
            allocate(weight(len(piece)))
            weight = 0.0
            weight(1) = log_likelihood(event)
            c%likely = [c%likely, weight]
            deallocate(weight)
        end do
        if (c%stream%status == NET_FAILED) then
            call forget(c)
            c%not_before = now + SERVER_PAUSE
            c%form_known = .false.
            return
        end if
        whole = .not. is_waiting(c)
        call shape(c, d, text, whole, found, doubtful)
        if (whole) call net_stream_close(c%stream)
        if (whole .or. found) call format_suggestion(c, d, text)
        if (.not. c%for_ahead) then
            c%full = text
            c%complete = whole
            c%line_known = found
            c%doubtful = doubtful
        else if (whole) then
            c%ahead = text
            c%has_ahead = .true.
        end if
    end subroutine receive

    pure real function log_likelihood(event) result(value)
        !! Of the piece of text in `event`, 0 from a server that sends none.
        !! In JSON no text contains the name with these quotes.
        character(*), intent(in) :: event
        character(len=*), parameter :: NAME = '"logprob":'
        integer :: from, to, stat
        value = 0.0
        from = index(event, NAME)
        if (from == 0) return
        from = from + len(NAME)
        to = scan(event(from:), ",}")
        if (to < 2) return
        read(event(from:from + to - 2), *, iostat=stat) value
        if (stat /= 0) value = 0.0
    end function log_likelihood

    subroutine shape(c, d, text, whole, line_known, doubtful)
        !! The suggestion in the model's answer so far. `whole` becomes true
        !! with its end, `line_known` with the end of its first line, and
        !! `doubtful` when that line is too unlikely to show, at least beyond the
        !! words `text` then has.
        type(completion_t), intent(in) :: c
        type(doc_t), intent(in) :: d
        character(len=:), allocatable, intent(out) :: text
        logical, intent(inout) :: whole
        logical, intent(out) :: line_known, doubtful
        character(len=*), parameter :: BLANKS = " " // TAB // CR
        character(len=:), allocatable :: rest, next, line
        integer :: from, to, k, lines, base
        logical :: ended, known, by_phrases
        text = ""
        line_known = .false.
        doubtful = .false.
        rest = rest_of_line(d)
        next = next_line(d)
        by_phrases = goes_by_phrases(d)
        associate (raw => c%raw, before => d%b%lines(d%cur(1))%s(:d%cur(2) - 1))
            from = 1
            do
                k = index(raw(from:), NL)
                to = merge(len(raw), from + k - 2, k == 0)
                if (verify(raw(from:to), BLANKS) > 0) exit
                if (k == 0) return
                from = from + k
            end do
            if (from > 1 .and. .not. c%for_ahead) then
                ! A new line is worth showing only behind a finished one.
                if (len_trim(rest) > 0 .or. len_trim(before) == 0) then
                    whole = .true.
                    return
                end if
            end if
            base = lead_of(before)
            if (doc_is_formatted(d) .and. d%cur(1) > 1) then
                ! Below the head of a block its end belongs to the suggestion.
                if (opens_block(d%b%lines(d%cur(1) - 1)%s)) &
                    base = min(base, lead_of(d%b%lines(d%cur(1) - 1)%s))
            end if
            lines = 0
            do
                ended = k > 0 .or. whole
                line = raw(from:to)
                if (ended) line = line(:verify(line, BLANKS, back=.true.))
                ! The line that stands below already is no suggestion.
                if ((from > 1 .or. lines > 0) .and. len(next) > 0) then
                    if (index(next, trim(adjustl(line))) == 1 .and. &
                        (.not. ended .or. next == trim(adjustl(line)))) then
                        whole = whole .or. ended
                        exit
                    end if
                end if
                if (by_phrases .and. lines == 0 .and. .not. (c%wanted .and. .not. c%for_ahead)) then
                    call latex_end(raw, c%likely, from, to, ended, is_strict(c, d), latex_before(), &
                        k, known)
                    if (.not. known) exit
                    doubtful = k == 0
                    if (k < from - 1 + len(line)) then
                        line_known = k > 0
                        if (line_known) text = raw(:k)
                        whole = .true.
                        exit
                    end if
                    k = index(raw(from:), NL)
                else if (.not. (c%wanted .and. .not. c%for_ahead) .and. &
                    sum(c%likely(from:to)) < LEAST_LOG_LIKELIHOOD) then
                    doubtful = lines == 0
                    if (doubtful .and. .not. ended) exit
                    if (doubtful) then
                        k = sure_end(raw, c%likely, from, to)
                        line_known = k > 0
                        if (line_known) text = raw(:k)
                    end if
                    whole = .true.
                    exit
                end if
                if (.not. ended) then
                    ! The beginning of the first line serves typing along.
                    if (lines == 0) text = raw(:to)
                    exit
                end if
                if (lines == 0 .and. len_trim(rest) > 0) then
                    k = len(line) - len_trim(rest)
                    if (k >= 0) then
                        if (line(k + 1:) == trim(rest)) line = line(:k)
                    end if
                    text = raw(:from - 1) // line
                    line_known = .true.
                    whole = .true.
                    exit
                end if
                text = raw(:from - 1) // line
                lines = lines + 1
                line_known = .true.
                if (k == 0 .or. lines == MOST_LINES) then
                    whole = .true.
                    exit
                end if
                if (.not. c%many .and. .not. (d%fortran .and. is_continued(line))) then
                    whole = .true.
                    exit
                end if
                from = to + 2
                k = index(raw(from:), NL)
                to = merge(len(raw), from + k - 2, k == 0)
                ! The block ends with a blank line or with less indentation.
                if (from > len(raw)) exit
                k = verify(raw(from:to), " " // TAB)
                if (k == 0) then
                    whole = whole .or. index(raw(from:), NL) > 0
                    exit
                end if
                if (k - 1 < base) then
                    whole = .true.
                    exit
                end if
                k = index(raw(from:), NL)
            end do
        end associate
        if (by_phrases .and. from == 1 .and. len_trim(text) > 0) then
            ! On an empty line the user has indented already.
            if (len_trim(latex_before()) == 0) text = text(verify(text, " "):)
        end if
    contains
        function latex_before() result(line)
            !! The line that raw(from:) goes on, up to there.
            character(len=:), allocatable :: line
            line = ""
            if (from > 1) return
            line = d%b%lines(d%cur(1))%s(:d%cur(2) - 1)
            if (c%for_ahead) line = line // rest_of(c)
            line = line(index(line, NL, back=.true.) + 1:)
        end function latex_before

        logical function is_strict(c, d)
            type(completion_t), intent(in) :: c
            type(doc_t), intent(in) :: d
            character(len=:), allocatable :: above
            integer :: first
            first = max(1, d%cur(1) - LINES_USUAL)
            above = buf_text(d%b, first, 1, d%cur(1), d%cur(2))
            if (c%for_ahead) above = above // rest_of(c)
            if (from > 1) above = above // NL
            first = index(above, NL, back=.true.)
            is_strict = latex_is_strict(above(:first), above(first + 1:))
        end function is_strict
    end subroutine shape

    pure integer function sure_end(raw, likely, from, to) result(last)
        !! Last byte of the likely words that begin raw(from:to), 0 without any.
        character(*), intent(in) :: raw
        real, intent(in) :: likely(:)
        integer, intent(in) :: from, to
        real :: total
        integer :: k
        last = 0
        total = likely(from)
        do k = from, to - 1
            if (total < SURE_LOG_LIKELIHOOD) exit
            total = total + likely(k + 1)
            if (is_word(raw(k:k)) .and. is_word(raw(k + 1:k + 1))) cycle
            if (raw(k:k) /= " " .and. raw(k:k) /= TAB) last = k
        end do
        if (last > 0) then
            if (len_trim(adjustl(raw(from:last))) < LEAST_SURE) last = 0
        end if
    end function sure_end

    pure logical function is_continued(line)
        character(*), intent(in) :: line
        is_continued = .false.
        if (len_trim(line) > 0) is_continued = line(len_trim(line):len_trim(line)) == "&"
    end function is_continued

    logical function takes_many(c, d, is_ahead)
        !! A new line that begins or ends a block, or a request by the user.
        type(completion_t), intent(in) :: c
        type(doc_t), intent(in) :: d
        logical, intent(in) :: is_ahead
        character(len=:), allocatable :: above, below
        integer :: k, column
        takes_many = c%wanted .and. .not. is_ahead
        if (takes_many) return
        associate (line => d%b%lines(d%cur(1))%s)
            if (.not. is_ahead .and. len_trim(line) > 0) return
            above = ""
            if (is_ahead) then
                above = c%full(index(c%full, NL, back=.true.) + 1:)
                if (index(c%full, NL) == 0) above = line(:d%cur(2) - 1) // rest_of(c)
            end if
            do k = d%cur(1), max(1, d%cur(1) - LINES_AFTER), -1
                if (len_trim(above) > 0) exit
                above = d%b%lines(k)%s
            end do
            column = verify(above // "x", " " // TAB)
        end associate
        below = ""
        do k = d%cur(1) + 1, d%b%n
            below = d%b%lines(k)%s
            if (len_trim(below) > 0) exit
        end do
        takes_many = len_trim(below) == 0 .or. verify(below // "x", " " // TAB) < column .or. &
            opens_block(above) .or. closes_block(below)
    end function takes_many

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
        character(len=:), allocatable :: before, behind, prompt, typed
        integer :: last, k
        c%many = takes_many(c, d, is_ahead)
        call choose_first_line(c, d)
        before = buf_text(d%b, c%first_line, 1, d%cur(1), d%cur(2))
        if (len(before) > MOST_BEFORE) before = before(utf8_next(before, &
            len(before) - MOST_BEFORE):)
        if (is_ahead) before = before // rest_of(c)
        if (c%first_line == 1) before = name_comment(d%name) // before
        last = min(d%b%n, d%cur(1) + LINES_AFTER)
        behind = buf_text(d%b, d%cur(1), d%cur(2), last, len(d%b%lines(last)%s) + 1)
        if (len(behind) > MOST_AFTER) then
            k = utf8_next(behind, MOST_AFTER - 4)
            behind = behind(1:k - 1)
        end if
        jb = json_new()
        call json_object_start(jb)
        if (d%fortran) call context_update(c%context, d%b)
        c%skip = 0
        if (c%form /= FORM_INFILL) then
            if (d%fortran) before = c%context%text // before
            call build_prompt(c%form, before, behind, prompt, typed)
            call json_key_string(jb, "prompt", prompt)
            if (len(typed) > 0) call json_key_string(jb, "grammar", &
                'root ::= "' // json_escape_string(typed) // '" [\x00-\U0010FFFF]*')
            ! Its first word on a line comes with the blank between words.
            if (len(typed) == 0 .and. prompt(len(prompt):) == NL) call json_key_string(jb, &
                "grammar", "root ::= ([^ ] [\x00-\U0010FFFF]*)?")
            c%skip = len(typed)
        else
            call json_key_string(jb, "input_prefix", before)
            call json_key_string(jb, "input_suffix", behind)
            if (d%fortran .and. len(c%context%text) > 0) then
                call json_key(jb, "input_extra")
                call json_array_start(jb)
                call json_object_start(jb)
                call json_key_string(jb, "filename", "modules.f90")
                call json_key_string(jb, "text", c%context%text)
                call json_object_end(jb)
                call json_array_end(jb)
            end if
        end if
        call json_key_int(jb, "n_predict", MOST_TOKENS)
        call json_key_int(jb, "temperature", 0)
        call json_key_int(jb, "n_probs", 1)
        call json_key_bool(jb, "cache_prompt", .true.)
        call json_key_bool(jb, "stream", .true.)
        call json_object_end(jb)
        call empty_raw(c)
        c%for_ahead = is_ahead
        call net_stream_open(c%stream, address(c), body=json_to_string(jb))
        if (c%stream%status == NET_UNSUPPORTED) c%not_before = now + SERVER_PAUSE
    end subroutine ask

    logical function knows_form(c, now)
        !! False while the server is asked for its model, and for a while after
        !! none answered. One that does not name its model is asked by /infill.
        type(completion_t), intent(inout) :: c
        double precision, intent(in) :: now
        character(len=:), allocatable :: file
        integer :: k
        logical :: found
        k = index(c%url, "/infill", back=.true.)
        if (k == 0) c%form_known = .true.
        if (.not. c%form_known .and. c%model%status /= NET_PENDING) &
            call net_fetch(c%model, c%url(:k) // "props")
        if (c%model%status == NET_PENDING) then
            if (.not. net_poll(c%model)) then
                knows_form = .false.
                return
            end if
        end if
        if (.not. c%form_known) then
            c%answers = c%model%status == NET_DONE .and. &
                (c%model%code == 200 .or. c%configured)
            if (.not. c%answers) then
                c%not_before = now + SERVER_PAUSE
                c%due = -1d0
                c%wanted = .false.
                knows_form = .false.
                return
            end if
            c%form = FORM_INFILL
            if (c%model%status == NET_DONE .and. c%model%code == 200) then
                call json_extract_string(c%model%body, "model_path", file, found)
                if (found) c%form = model_form(file)
            end if
            c%form_known = .true.
        end if
        knows_form = .true.
    end function knows_form

    pure function address(c) result(url)
        type(completion_t), intent(in) :: c
        character(len=:), allocatable :: url
        url = c%url
        if (c%form /= FORM_INFILL) url = url(:index(url, "/infill", back=.true.)) // "completion"
    end function address

    pure function name_comment(name) result(text)
        !! The file name as a comment line. On the first lines of a file nothing
        !! else tells the model the language.
        character(*), intent(in) :: name
        character(len=:), allocatable :: text
        integer :: k
        text = ""
        k = index(name, ".", back=.true.)
        if (k == 0) return
        select case (name(k + 1:))
        case ("f90", "F90", "f95", "f03", "f08", "f18")
            text = "! "
        case ("c", "h", "cpp", "hpp", "cc", "cu", "js", "ts", "go", "rs", "java")
            text = "// "
        case ("py", "sh", "jl", "toml", "yml", "yaml", "cmake")
            text = "# "
        case ("tex", "sty", "cls", "bib", "m")
            text = "% "
        case default
            return
        end select
        text = text // name // NL
    end function name_comment

    subroutine choose_first_line(c, d)
        type(completion_t), intent(inout) :: c
        type(doc_t), intent(in) :: d
        integer :: distance, bytes
        distance = d%cur(1) - c%first_line
        if (c%first_line >= 1 .and. distance >= 0 .and. distance <= LINES_MOST) then
            bytes = bytes_from(c%first_line)
            if (bytes <= MOST_BEFORE .and. (distance >= LINES_LEAST .or. &
                bytes >= MOST_BEFORE / 4 .or. c%first_line == 1)) return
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
