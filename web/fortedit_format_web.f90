module fortedit_format
    !! fortedit_format in a browser: no formatting.
    implicit none
    private

    public :: format_end, format_all, LINE_LENGTH
    integer, parameter :: LINE_LENGTH = 88

contains

    subroutine format_end(source, first, lines, next_lead, ok, continue_open)
        character(*), intent(in) :: source
        integer, intent(inout) :: first
        character(len=:), allocatable, intent(out) :: lines
        integer, intent(out) :: next_lead
        logical, intent(out) :: ok
        logical, intent(in) :: continue_open
        lines = source
        next_lead = 0
        ok = .false.
        if (continue_open) first = max(1, first)
    end subroutine format_end

    subroutine format_all(source, lines, ok)
        character(*), intent(in) :: source
        character(len=:), allocatable, intent(out) :: lines
        logical, intent(out) :: ok
        lines = source
        ok = .false.
    end subroutine format_all

end module fortedit_format
