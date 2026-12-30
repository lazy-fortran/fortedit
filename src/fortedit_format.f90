module fortedit_format
    !! Formatting of free-form Fortran with fortfmt, as the user types and on
    !! request, in lines of at most LINE_LENGTH characters. `web/` has a
    !! replacement without fortfmt for the browser.
    use fortfmt, only: format_lines, format_source, indentation_of
    implicit none
    private

    public :: format_end, format_all, indentation_of, LINE_LENGTH
    integer, parameter :: LINE_LENGTH = 88

contains

    subroutine format_end(source, first, lines, next_lead, ok, indentation, continue_open)
        !! `lines` replaces `source` from line `first` on, which moves to the
        !! beginning of its statement. `next_lead` blanks belong before the line
        !! after it. `continue_open` adds the `&` to an unfinished statement.
        !! `indentation` is that of the file, 0 if it has none yet.
        character(*), intent(in) :: source
        integer, intent(inout) :: first
        character(len=:), allocatable, intent(out) :: lines
        integer, intent(out) :: next_lead
        logical, intent(out) :: ok
        integer, intent(in) :: indentation
        logical, intent(in) :: continue_open
        character(len=:), allocatable :: error
        call format_lines(source, first, lines, next_lead, error, indentation, LINE_LENGTH, &
            continue_open=continue_open)
        ok = len(error) == 0
    end subroutine format_end

    subroutine format_all(source, lines, ok)
        character(*), intent(in) :: source
        character(len=:), allocatable, intent(out) :: lines
        logical, intent(out) :: ok
        character(len=:), allocatable :: error
        call format_source(source, lines, error, line_length=LINE_LENGTH)
        ok = len(error) == 0
    end subroutine format_all

end module fortedit_format

subroutine put_error_byte(byte)
    !! fortfront's output of messages. The formatter reads only its tokens,
    !! which have none.
    integer, intent(in) :: byte
    if (byte < 0) return
end subroutine put_error_byte
