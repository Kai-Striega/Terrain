module io
    ! Reads and validates user input and output.
    use constants, only: wp
    implicit none
    private

    public :: read_int_in_range, read_real

contains

    subroutine read_int_in_range(label, lo, hi, value)
        ! Prompt for `label` and read an integer, re-prompting until it is a whole
        ! number in lo..hi. Non-numeric input is rejected rather than crashing.
        character(len=*), intent(in) :: label
        integer, intent(in) :: lo, hi
        integer, intent(out) :: value
        integer :: ios

        do
            write (*, '(A,I0,A,I0,A)', advance='no') &
                'Enter '//label//' (', lo, '-', hi, '): '
            read (*, *, iostat=ios) value
            if (is_iostat_end(ios)) error stop 'End of input; nothing more to read.'
            if (ios /= 0) then
                print '(A)', 'Please enter a whole number.'
                cycle
            end if
            if (value < lo .or. value > hi) then
                print '(A,I0,A,I0,A)', 'Value must be between ', lo, ' and ', hi, '.'
                cycle
            end if
            exit
        end do
    end subroutine read_int_in_range

    subroutine read_real(label, value)
        ! Prompt for `label` and read a real number, re-prompting on non-numeric
        ! input. Any finite value is accepted (the noise field is unbounded).
        character(len=*), intent(in) :: label
        real(wp), intent(out) :: value
        integer :: ios

        do
            write (*, '(A)', advance='no') 'Enter '//label//': '
            read (*, *, iostat=ios) value
            if (is_iostat_end(ios)) error stop 'End of input; nothing more to read.'
            if (ios /= 0) then
                print '(A)', 'Please enter a number.'
                cycle
            end if
            exit
        end do
    end subroutine read_real

end module io
