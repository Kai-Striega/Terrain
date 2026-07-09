module io
    ! Parses and validates command-line arguments, and writes terrain output.
    use constants, only: wp
    implicit none
    private

    public :: read_int_arg, read_real_arg, write_binary

    ! Write a generated terrain to a self-describing binary file.
    !
    ! Uses unformatted stream I/O, so the file is a flat byte sequence with no
    ! compiler-specific record markers. Layout:
    !
    !   int32   rank            (1 for a line, 2 for a grid)
    !   int32   extent(1..rank)  array extents, one per rank
    !   real32  data(...)        heights, in Fortran column-major element order
    !
    ! `data` is written as `wp` (real32); a reader reconstructs the shape from the
    ! header extents. The bytes are native endianness (little-endian on x86).
    interface write_binary
        module procedure write_binary_line
        module procedure write_binary_grid
    end interface write_binary

contains

    subroutine read_int_arg(pos, label, lo, hi, value)
        ! Parse command-line argument `pos` as a whole number in lo..hi. Unlike the
        ! interactive readers, a bad argument cannot be re-prompted, so anything
        ! invalid aborts with a message naming `label` and the allowed range.
        integer, intent(in) :: pos, lo, hi
        character(len=*), intent(in) :: label
        integer, intent(out) :: value
        character(len=64) :: buf, rng
        integer :: ios

        call get_command_argument(pos, buf)
        read (buf, *, iostat=ios) value
        if (ios /= 0) error stop 'Invalid '//label//': expected a whole number.'
        if (value < lo .or. value > hi) then
            write (rng, '(I0,A,I0)') lo, '-', hi
            error stop label//' must be in '//trim(rng)//'.'
        end if
    end subroutine read_int_arg

    subroutine read_real_arg(pos, label, value)
        ! Parse command-line argument `pos` as a real number. Any finite value is
        ! accepted (the noise field is unbounded); non-numeric input aborts with a
        ! message naming `label`.
        integer, intent(in) :: pos
        character(len=*), intent(in) :: label
        real(wp), intent(out) :: value
        character(len=64) :: buf
        integer :: ios

        call get_command_argument(pos, buf)
        read (buf, *, iostat=ios) value
        if (ios /= 0) error stop 'Invalid '//label//': expected a number.'
    end subroutine read_real_arg

    subroutine write_binary_line(filename, heights)
        ! Write a 1D terrain as rank=1, its extent, then the raw height data.
        character(len=*), intent(in) :: filename
        real(wp), intent(in) :: heights(:)
        integer :: unit, ios

        call open_output(filename, unit)
        write (unit) 1
        write (unit) size(heights)
        write (unit) heights
        close (unit, iostat=ios)
    end subroutine write_binary_line

    subroutine write_binary_grid(filename, heights)
        ! Write a 2D terrain as rank=2, both extents, then the raw height data
        ! (column-major, matching Fortran array element order).
        character(len=*), intent(in) :: filename
        real(wp), intent(in) :: heights(:, :)
        integer :: unit, ios

        call open_output(filename, unit)
        write (unit) 2
        write (unit) size(heights, 1), size(heights, 2)
        write (unit) heights
        close (unit, iostat=ios)
    end subroutine write_binary_grid

    subroutine open_output(filename, unit)
        ! Open `filename` for unformatted stream writing, replacing any existing
        ! file. Aborts rather than returning a partial file on failure.
        character(len=*), intent(in) :: filename
        integer, intent(out) :: unit
        integer :: ios

        open (newunit=unit, file=filename, access='stream', form='unformatted', &
              status='replace', action='write', iostat=ios)
        if (ios /= 0) error stop 'Could not open output file: '//filename
    end subroutine open_output

end module io
