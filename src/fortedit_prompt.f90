module fortedit_prompt
    !! The form in which a model is asked for the text at the cursor. llama.cpp
    !! builds it for models whose marks it knows (/infill). The others get
    !! their prompt from here (/completion).
    implicit none
    private

    public :: model_form, build_prompt
    integer, parameter, public :: FORM_INFILL = 0, FORM_SEED = 1, FORM_MELLUM = 2, &
        FORM_CODESTRAL = 3

contains

    pure integer function model_form(file) result(form)
        !! By the name of the model's file.
        character(*), intent(in) :: file
        character(len=len(file)) :: name
        integer :: k
        do k = 1, len(file)
            name(k:k) = file(k:k)
            if (name(k:k) >= "A" .and. name(k:k) <= "Z") name(k:k) = achar(iachar(name(k:k)) + 32)
        end do
        name = name(index(name, "/", back=.true.) + 1:)
        form = FORM_INFILL
        if (index(name, "seed-coder") > 0) form = FORM_SEED
        if (index(name, "mellum") > 0) form = FORM_MELLUM
        if (index(name, "codestral") > 0) form = FORM_CODESTRAL
    end function model_form

    pure subroutine build_prompt(form, before, behind, prompt, typed)
        !! `typed` is the end of `before` that the prompt leaves out and the
        !! answer has to begin with. Codestral only continues the text before
        !! the cursor and knows no piece of text that begins within a word or
        !! behind a blank: of such places in 900 lines of code it got 5 to 16 %
        !! right, elsewhere 66 %.
        integer, intent(in) :: form
        character(*), intent(in) :: before, behind
        character(len=:), allocatable, intent(out) :: prompt, typed
        integer :: k
        typed = ""
        select case (form)
        case (FORM_SEED)
            prompt = "<[fim-suffix]>" // behind // "<[fim-prefix]>" // before // "<[fim-middle]>"
        case (FORM_MELLUM)
            prompt = "<fim_suffix>" // behind // "<fim_prefix>" // before // "<fim_middle>"
        case (FORM_CODESTRAL)
            k = len(before)
            do while (k > 0)
                if (.not. in_word(before(k:k))) exit
                k = k - 1
            end do
            if (k > 0) then
                if (before(k:k) == "\") k = k - 1
            end if
            do while (k > 0)
                if (scan(before(k:k), " " // achar(9)) == 0) exit
                k = k - 1
            end do
            typed = before(k + 1:)
            prompt = "[SUFFIX]" // behind // "[PREFIX]" // before(:k)
        case default
            prompt = ""
        end select
    end subroutine build_prompt

    pure logical function in_word(ch)
        character(len=1), intent(in) :: ch
        in_word = (ch >= "0" .and. ch <= "9") .or. (ch >= "A" .and. ch <= "Z") .or. &
            (ch >= "a" .and. ch <= "z") .or. ch == "_" .or. iachar(ch) >= 128
    end function in_word
end module fortedit_prompt
