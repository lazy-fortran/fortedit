module fortedit_format
    !! fortedit_format in a browser: no formatting.
    implicit none
    private

    public :: format_end, format_all, indentation_of, LINE_LENGTH
    integer, parameter :: LINE_LENGTH = 88

contains

    subroutine format_end(source, first, lines, next_lead, ok, indentation, continue_open)
        character(*), intent(in) :: source
        integer, intent(inout) :: first
        character(len=:), allocatable, intent(out) :: lines
        integer, intent(out) :: next_lead
        logical, intent(out) :: ok
        integer, intent(in) :: indentation
        logical, intent(in) :: continue_open
        lines = source
        next_lead = min(0, indentation)
        ok = .false.
        if (continue_open) first = max(1, first)
    end subroutine format_end

    pure integer function indentation_of(source)
        character(*), intent(in) :: source
        indentation_of = min(0, len(source))
    end function indentation_of

    subroutine format_all(source, lines, ok)
        character(*), intent(in) :: source
        character(len=:), allocatable, intent(out) :: lines
        logical, intent(out) :: ok
        lines = source
        ok = .false.
    end subroutine format_all

end module fortedit_format
