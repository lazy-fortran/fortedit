module test_complete_server
    !! A model server whose answers the test decides.
    use fortui_net_transport
    implicit none
    private
    public :: reset_server, answer, finish, refuse
    integer, public :: asked = 0, closed = 0, open_id = 0
    ! No server at all, and how often one was looked for.
    logical, public :: absent = .false.
    integer, public :: looked_for = 0
    character(len=:), allocatable, public :: last_body, last_url
    ! The file of its model, unknown without.
    character(len=:), allocatable, public :: model
    character(len=400) :: events(20)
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
        looked_for = 0
        closed = 0
        open_id = 0
        waiting = 0
        final = NET_OPEN
    end subroutine reset_server

    subroutine answer(content, id, logprob)
        !! `content` as JSON text, for the open request or for request `id`,
        !! with its log-likelihood as llama.cpp sends it.
        character(*), intent(in) :: content
        integer, intent(in), optional :: id
        character(*), intent(in), optional :: logprob
        waiting = waiting + 1
        events(waiting) = '{"index":0,"content":"' // content // '","stop":false}'
        if (present(logprob)) events(waiting) = '{"index":0,"content":"' // content // &
            '","stop":false,"completion_probabilities":[{"id":5,"token":"' // content // &
            '","bytes":[32],"logprob":' // logprob // ',"top_logprobs":[{"id":5,"logprob":-9}]}]}'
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
            .not. again .and. index(url, "http://127.0.0.1:8080/") == 1 .and. &
            content_type == "application/json" .and. len(headers) == 0
        if (method == "GET") then
            server_start = url == "http://127.0.0.1:8080/props"
            looked_for = looked_for + 1
            return
        end if
        asked = asked + 1
        last_url = url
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
        if (absent) return
        status = NET_DONE
        code = 200
        body = "{}"
        if (.not. allocated(model)) return
        body = '{"model_alias":"x","model_path":"' // model // '"}'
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
    use fortedit_sys, only: sys_cwd, sys_mkdir_p, sys_write_file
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
    call check(field("input_prefix") == "! a.f90" // nl // "x = f", "the text before the cursor")
    call check(field("input_suffix") == nl // "end", "the text behind the cursor")

    ! The answer appears once its line is known and the keys rest.
    call answer("oo(a")
    call wait()
    call check(complete_text(c) == "", "half a line does not show")
    call answer(", b)\n  y = 2")
    c%show_at = now + 0.05d0
    call look()
    call check(complete_text(c) == "", "nothing shows right after a key")
    call wait()
    call check(complete_text(c) == "oo(a, b)", "the suggestion ends with the line")
    call check(closed == 1, "the rest is not generated")
    call check(buf_all_text(d%b) == "x = f" // nl // "end", "a suggestion is not in the text")

    ! What follows is fetched ahead, as if the suggestion were accepted.
    call check(asked == 2, "asked ahead")
    call check(field("input_prefix") == "! a.f90" // nl // "x = foo(a, b)", &
        "ahead: behind the suggestion")
    call answer("\n  y = 2\n")
    call look()

    ! Typing along shortens it without asking.
    call typed("o")
    call check(complete_text(c) == "o(a, b)" .and. asked == 2, "typing along")
    ok = complete_accept(c, d, ACCEPT_LINE, now)
    call look()
    call check(ok .and. buf_all_text(d%b) == "x = foo(a, b)" // nl // "end", "accepted")
    call check(complete_text(c) == nl // "y = 2", "the next one shows at once, indented")
    ok = complete_accept(c, d, ACCEPT_LINE, now)
    call check(buf_all_text(d%b) == "x = foo(a, b)" // nl // "y = 2" // nl // "end", &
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
    call answer("new\n")
    call wait()
    call wait()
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
    call wait()
    call wait()
    call check(complete_text(c) == ", b", "the closing bracket is there")
    call open_doc("a = 1" // nl // "  b = 2", 1, 6)
    call typed("0")
    call wait()
    call answer("\n  b = 2\n")
    call wait()
    call check(complete_text(c) == "", "the line below is there")

    call check(c%complete, "and nothing more is generated")

    ! A new line inside a block takes one line, at its end the whole block.
    call open_doc("do i = 1, n" // nl // "  b(i) = 1" // nl // "  c(i) = 2" // nl // "end do", 2, 11)
    call new_line_answered("a = 1\n  d = 2\nend do\n")
    call check(complete_text(c) == "a = 1", "one line before other lines")
    call open_doc("do i = 1, n" // nl // "  b(i) = 1" // nl // "end do" // nl // "x = 3", 2, 11)
    call new_line_answered("a = 1\n  d = 2\nend do\nx = 3\n")
    call check(complete_text(c) == "a = 1" // nl // "  d = 2", "to the end of the block")
    call check(closed == 1, "and not further")
    call open_doc("  if (a) then" // nl // "    b = 1" // nl // "  end if", 2, 10)
    call new_line_answered("c = 1\n   d = 2\n")
    call check(complete_text(c) == "c = 1", "a line further left ends the block")
    call open_doc("program p" // nl // "  do i = 1, n" // nl // "  x = 3" // nl // "  y = 4", 2, 14)
    call new_line_answered("a = 1\n  end do\n\n  z = 5")
    call check(complete_text(c) == "a = 1" // nl // "  end do", "below the head of a block")

    ! The suggestion stands as it will be formatted: broken where it is too
    ! long. Taken line by line it stays, also when the end of a block moves.
    call open_doc("", 1, 1)
    call typed("x = ")
    call wait()
    call answer(repeat("long_function_name(a,b) + ", 4) // "c\n")
    call wait()
    call wait()
    call check(complete_text(c) == repeat("long_function_name(a, b) + ", 3) // "&" // nl // &
        "    long_function_name(a, b) + c", "a long line broken")
    call typed("long")
    call check(index(complete_text(c), "_function_name(a, b) + long") == 1, "and typed along")
    call open_doc("do i = 1, n" // nl // "    b(i) = 1", 2, 13)
    call new_line_answered("end do\nx = 1\n")
    call check(complete_text(c) == "end do" .and. complete_outdent(c, d) == 4, "the end of a block in its column")
    call check(asked == 2, "asked ahead of the end of a block")
    call answer("\nx = 1\n")
    call look()
    ok = complete_accept(c, d, ACCEPT_LINE, now + 1d0)
    call look()
    call check(buf_all_text(d%b) == "do i = 1, n" // nl // "    b(i) = 1" // nl // "end do", &
        "and taken there")
    call check(complete_text(c) == nl // "x = 1", "and the suggestion goes on")
    call open_doc("", 1, 1)
    call new_line_answered("a\nb\nc\nd\ne\nf\ng\nh\ni\nj\n")
    call check(complete_text(c) == "a" // nl // "b" // nl // "c" // nl // "d" // nl // "e" // nl // &
        "f" // nl // "g" // nl // "h", "at most eight lines")

    ! Tab takes a line of it, a word goes without asking again.
    before = asked
    ok = complete_accept(c, d, ACCEPT_LINE, now + 1d0)
    call look()
    call check(ok .and. buf_all_text(d%b) == nl // "a" .and. index(complete_text(c), nl // "b") == 1, &
        "one line of several")
    ok = complete_accept(c, d, ACCEPT_LINE, now)
    call look()
    call check(ok .and. buf_all_text(d%b) == nl // "a" // nl // "b" .and. asked == before, &
        "and the next at once")
    call open_doc("", 1, 1)
    call typed("c")
    call wait()
    call answer("all f_1(x, y)\n")
    call wait()
    call wait()
    ok = complete_accept(c, d, ACCEPT_WORD, now)
    call look()
    ok = complete_accept(c, d, ACCEPT_WORD, now)
    call look()
    call check(buf_all_text(d%b) == "call f_1", "two words: " // buf_all_text(d%b))
    ok = complete_accept(c, d, ACCEPT_WORD, now)
    call look()
    call check(buf_all_text(d%b) == "call f_1(" .and. complete_text(c) == "x, y)", "a bracket")

    ! A statement that goes on is suggested to its end, in Fortran.
    call open_doc("x = 1" // nl // "y = 2", 1, 6)
    call typed("+")
    call wait()
    call answer("a + &\n    b\nz = 1\n")
    call wait()
    call wait()
    call check(complete_text(c) == "a + &" // nl // "    b", "a continued statement")

    ! Tab right after a suggestion appeared on an empty line was meant to indent.
    call open_doc("", 1, 1)
    call new_line_answered("a = 1\n\n")
    ok = complete_accept(c, d, ACCEPT_LINE, c%shown_at + 0.1d0)
    call check(.not. ok .and. len(complete_text(c)) > 0, "a quick Tab indents")
    ok = complete_accept(c, d, ACCEPT_LINE, c%shown_at + 0.3d0)
    call check(ok, "a later one accepts")

    ! Every model is asked in its own form.
    call check(last_url == "http://127.0.0.1:8080/infill", "a server that does not name its model")
    model = "/models/Codestral-22B-v0.1-Q4_K_M.gguf"
    call open_doc("x = fo" // nl // "end", 1, 7)
    call typed("o")
    call wait()
    call check(last_url == "http://127.0.0.1:8080/completion", "the address for a prompt")
    call check(field("prompt") == "[SUFFIX]" // nl // "end[PREFIX]! a.f90" // nl // "x =", &
        "Codestral goes on before the word: " // field("prompt"))
    call check(index(field("grammar"), 'root ::= " foo" ') == 1, "the word begins the answer")
    call answer(" f")
    call answer("oobar(a)\n")
    call wait()
    call wait()
    call check(complete_text(c) == "bar(a)", "without the word: " // complete_text(c))
    model = "/models/Seed-Coder-8B-Base.Q4_K_M.gguf"
    call open_doc("x = fo" // nl // "end", 1, 7)
    call typed("o")
    call wait()
    call check(field("prompt") == "<[fim-suffix]>" // nl // "end<[fim-prefix]>! a.f90" // nl // &
        "x = foo<[fim-middle]>", "Seed-Coder: " // field("prompt"))
    call check(field("grammar") == "(missing)", "Seed-Coder goes on within a word")
    call answer("bar(a)\n")
    call wait()
    call wait()
    call check(complete_text(c) == "bar(a)", "the answer of Seed-Coder")
    model = "/models/Qwen2.5-Coder-14B.Q4_K_M.gguf"
    call open_doc("x = fo", 1, 7)
    call typed("o")
    call wait()
    call check(last_url == "http://127.0.0.1:8080/infill" .and. &
        field("input_prefix") == "! a.f90" // nl // "x = foo", "Qwen by /infill")
    deallocate(model)

    ! Unlikely lines are left out, the likelihood of a line is the product.
    call open_doc("", 1, 1)
    call typed("a")
    call wait()
    call answer("b", logprob="-0.7")
    call answer(" + c", logprob="-2.2")
    call answer("\n", logprob="-5")
    call wait()
    call wait()
    call check(complete_text(c) == "b + c", "a likely line")
    call open_doc("", 1, 1)
    call typed("a")
    call wait()
    call answer("b", logprob="-0.7")
    call answer(" + c", logprob="-2.4")
    call answer("\n", logprob="-0.1")
    call wait()
    call wait()
    call check(complete_text(c) == "" .and. asked == 1, "an unlikely line")
    call check(complete_state(c, d, now) == "AI on Ctrl+Space", "is announced")
    call complete_now(c, now)
    call look()
    call check(complete_text(c) == "b + c" .and. closed == 1, "and shown on request, at once")
    ! Of an unlikely line the words that are sure, all of it on request.
    call open_doc("", 1, 1)
    call typed("sub")
    call wait()
    call answer("rout", logprob="-0.1")
    call answer("ine", logprob="-0.1")
    call answer(" test", logprob="-3")
    call answer("1", logprob="-0.1")
    call answer("\n", logprob="-0.1")
    call wait()
    call wait()
    call check(complete_text(c) == "routine" .and. asked == 1, "the sure beginning: " // complete_text(c))
    call complete_now(c, now)
    call look()
    call check(complete_text(c) == "routine test1", "the whole line on request")
    call open_doc("", 1, 1)
    call typed("sub")
    call wait()
    call answer("rout", logprob="-0.1")
    call answer("ines_of", logprob="-3")
    call answer("\n", logprob="-0.1")
    call wait()
    call wait()
    call check(complete_text(c) == "", "no half of a word")
    call open_doc("", 1, 1)
    call typed("sub")
    call wait()
    call answer("routine", logprob="-0.1")
    call answer(" test", logprob="-3")
    call answer("\n", logprob="-0.1")
    call wait()
    call wait()
    ok = complete_accept(c, d, ACCEPT_LINE, now)
    call look()
    call check(ok .and. buf_all_text(d%b) == "subroutine" .and. asked == 2, "and on from there")

    call open_doc("", 1, 1)
    call doc_newline(d)
    call look()
    call wait()
    call answer("a", logprob="-0.1")
    call answer("\n", logprob="-0.1")
    call answer("b", logprob="-4e0")
    call answer("\n", logprob="-0.1")
    call wait()
    call wait()
    call check(complete_text(c) == "a", "the likely beginning of a block")

    ! On request also the unlikely, at once, with several lines, and an answer.
    call open_doc("x = 1" // nl // "y = 2", 1, 5)
    call complete_now(c, now)
    call look()
    call check(asked == 1 .and. complete_state(c, d, now) == "AI ...", "asked by the user")
    call open_doc("x = " // nl // "y = 2", 1, 5)
    call complete_now(c, now)
    call look()
    call answer("3", logprob="-4")
    call answer("\n", logprob="-4")
    call answer("z = 2", logprob="-4")
    call answer("\n\n", logprob="-4")
    call look()
    call check(complete_text(c) == "3" // nl // "z = 2", "several lines on request")
    call answer("\n")
    call answer("q = 1", logprob="-4")
    call answer("\n")
    call look()
    ok = complete_accept(c, d, ACCEPT_LINE, now)
    call look()
    ok = complete_accept(c, d, ACCEPT_LINE, now)
    call look()
    call check(ok .and. complete_text(c) == "", "what follows it is likely again")
    call open_doc("x = " // nl // "y = 2", 1, 5)
    call complete_now(c, now)
    call look()
    call answer("\ny = 2\n")
    call look()
    call check(complete_state(c, d, now) == "AI: nothing", "the user learns of no answer")

    ! Prose is asked by itself too, and the switch holds for its kind of text.
    call open_doc("", 1, 1)
    d%name = "notes.rst"
    call typed("a")
    call wait()
    call check(asked == 1 .and. complete_state(c, d, now) == "AI on", "prose goes on")
    call answer(" field line is", logprob="-4")
    call answer(" straight. Then", logprob="-3")
    call wait()
    call wait()
    call check(complete_text(c) == " field line is straight.", "to the end of the sentence, though unlikely")
    call complete_toggle(c, d)
    k = asked
    call typed("b")
    call wait()
    call check(asked == k .and. complete_state(c, d, now) == "AI on Ctrl+Space", "until switched off")
    ! In a fence of Markdown it is code, where the likelihood of the line counts.
    call open_doc("```" // nl // "x", 2, 2)
    d%name = "notes.md"
    d%markdown = .true.
    d%fortran = .false.
    call typed(" ")
    call wait()
    call answer("= 1 and more", logprob="-4")
    call answer("\n", logprob="-0.1")
    call wait()
    call wait()
    call check(complete_text(c) == "", "code in Markdown stays strict")
    call open_doc("", 1, 1)
    d%name = "paper.tex"
    call typed("a")
    call wait()
    call check(asked == 1 .and. field("input_prefix") == "% paper.tex" // nl // "a", &
        "LaTeX is asked by itself, with the name of the file")
    d%name = "a.f90"
    call complete_toggle(c, d)
    call typed("c")
    call wait()
    call check(asked == 1, "code switched off")
    call complete_start(c, "", "off", "")
    call look()
    call check(complete_state(c, d, now) == "AI on Ctrl+Space", "off from the start")
    call complete_start(c, "off", "", "")
    call check(complete_state(c, d, now) == "", "no word without suggestions")

    ! The delay is a setting.
    call open_doc("", 1, 1)
    call complete_start(c, "", "", "1000")
    call typed("a")
    call wait()
    call answer("b\n")
    now = now + 0.8d0
    call look()
    call check(complete_text(c) == "", "a longer delay")
    call wait()
    call check(complete_text(c) == "b", "and its end")

    ! What the file uses from another file goes along.
    ok = sys_mkdir_p(sys_cwd() // "/build/test_complete")
    call sys_write_file(sys_cwd() // "/build/test_complete/fpm.toml", "", ok)
    call sys_write_file(sys_cwd() // "/build/test_complete/grid.f90", &
        "module grid" // nl // "integer, parameter :: nr = 7" // nl // "end module", ok)
    call open_doc("use grid, only: nr" // nl, 2, 1)
    d%b%path = sys_cwd() // "/build/test_complete/a.f90"
    call typed("x")
    call wait()
    call check(ok .and. index(last_body, '"input_extra":[{"filename":"modules.f90","text":' // &
        '"! module grid\ninteger, parameter :: nr = 7\n"}]') > 0, "with the module it uses")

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

    ! Without a model nothing is announced and it is looked for once in a while.
    absent = .true.
    call open_doc("", 1, 1)
    call check(looked_for == 1 .and. complete_state(c, d, now) == "", "no word without a model")
    do k = 1, 20
        call typed("a")
        call wait()
    end do
    call check(looked_for == 1 .and. asked == 0, "no request at a key")
    call complete_now(c, now)
    call look()
    call check(looked_for == 2 .and. asked == 0 .and. complete_state(c, d, now) == "", &
        "one attempt on request, without a complaint")
    call complete_start(c, "http://127.0.0.1:8080/infill", "", "")
    call look()
    call check(complete_state(c, d, now) == "AI: no answer", "a server the user named is missed")
    absent = .false.
    call open_doc("", 1, 1)
    absent = .true.
    call complete_start(c, "", "", "")
    call look()
    absent = .false.
    now = now + 11d0
    call typed("a")
    call wait()
    call check(asked == 1 .and. complete_state(c, d, now) == "AI on", "a model that comes later is used")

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
    call check(first(1:7) == "line326", "and begins 64 lines before the cursor")

    ! The same with long lines, where the bytes and not the lines are the limit.
    text = repeat(repeat("z", 199) // nl, 300)
    call open_doc(text, 290, 200)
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
    call check(len(first) > 3700 .and. len(first) <= 4200, "long lines: half of the limit")

    ! On screen: the suggestion stands at the cursor and moves the text down.
    call open_doc("ab()" // nl // "end", 1, 4)
    call typed("x")
    call draw(", y" // nl // "  z", 0, first, before)
    call check(first == "   1 ab(x, y)  |       z       |   2 end       ", "drawn as text: " // first)
    call check(before == 10, "the cursor stands before it")
    call draw("", 0, first, before)
    call check(first == "   1 ab(x)     |   2 end       |               ", "drawn without: " // first)

    call open_doc("do" // nl // "    ", 2, 5)
    call draw("end do", 4, first, before)
    call check(first == "   1 do        |   2 end do    |               ", "the end of a block in its column: " // first)
    call check(before == 15 + 10, "while the cursor stays")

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
        call doc_set_language(d, "a.f90")
        d%name = "a.f90"
        d%cur = [l, col]
        d%anc = d%cur
        now = 1000d0
        call complete_start(c, "", "", "")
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

    subroutine new_line_answered(content)
        !! Enter at the cursor, and what the model writes there.
        character(*), intent(in) :: content
        call doc_newline(d)
        call look()
        call wait()
        call answer(content)
        call wait()
        call wait()
    end subroutine new_line_answered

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

    subroutine draw(ghost, outdent, cells, cursor)
        !! Three rows of 15 cells as text, and the cell with the cursor.
        character(*), intent(in) :: ghost
        integer, intent(in) :: outdent
        character(len=:), allocatable, intent(out) :: cells
        integer, intent(out) :: cursor
        type(grid_t) :: g
        type(palette_t) :: p
        integer :: i
        p = palette_for(.true.)
        call grid_alloc(g, 15, 3, p)
        call draw_text(g, d, p, 1, 3, .true., "", ghost, outdent)
        cells = ""
        cursor = 0
        do i = 1, 45
            cells = cells // achar(g%cp(i))
            if (modulo(i, 15) == 0 .and. i < 45) cells = cells // "|"
            if (iand(g%attr(i), CELL_CURSOR) /= 0) cursor = i
        end do
        ! A terminal shows the cursor by the colour of its cell alone.
        call block_cursor(g, p)
        call check(count(g%bg == p%accent) == 1 .and. g%bg(max(1, cursor)) == p%accent .and. &
            g%fg(max(1, cursor)) /= p%accent, "the cursor in a terminal")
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
