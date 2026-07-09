program main
    ! Composition root: the one place that knows about all the concrete pieces and
    ! wires them together. Fully non-interactive: it reads the noise dimension
    ! count, grid size, and a fixed offset for each axis beyond the two shown from
    ! the command line, injects the N-dimensional Perlin function into the generic
    ! terrain generator, and writes the resulting 1D line or 2D slice to a binary
    ! file. Argument layout:
    !
    !   terrain <output-file> <dims> <width> <height> [offset_axis3 ... offset_axisN]
    !
    ! The file comes first; one offset is required per axis above 2 (none for
    ! 1D/2D), trailing at the end. For 1D output width is the line length and height
    ! is ignored.
    use constants, only: wp, DEFAULT_SCALE, MAX_EXTENT, MAX_DIMENSIONS
    use io, only: read_int_arg, read_real_arg, write_binary
    use perlin_noise, only: perlin
    use terrain, only: generate
    implicit none

    integer :: width, height, dims, k, noff, arg_len
    real(wp), allocatable :: grid(:, :), line(:), template(:)
    character(len=32) :: label
    character(len=:), allocatable :: outfile

    ! Read the fixed leading arguments, then work out how many offsets (and thus
    ! total arguments) this dimension count needs, so we fail fast on misuse.
    if (command_argument_count() < 4) then
        error stop 'Usage: terrain <output-file> <dims> <width> <height> [offsets...]'
    end if
    call get_command_argument(1, length=arg_len)
    allocate (character(len=arg_len) :: outfile)
    call get_command_argument(1, outfile)
    call read_int_arg(2, 'dimensions', 1, MAX_DIMENSIONS, dims)
    call read_int_arg(3, 'width', 1, MAX_EXTENT, width)
    call read_int_arg(4, 'height', 1, MAX_EXTENT, height)

    noff = max(0, dims - 2)
    if (command_argument_count() /= 4 + noff) then
        error stop 'Wrong argument count; expected one offset per axis above 2.'
    end if

    ! Axes 1 and 2 track the output; axes 3..d are held at a fixed offset taken from
    ! the command line, so raising d selects different slices of the field. The
    ! offset for axis k sits at argument k+2 (axis 3 -> arg 5, and so on).
    allocate (template(dims))
    template = 0.0_wp
    do k = 3, dims
        write (label, '(A,I0)') 'offset for axis ', k
        call read_real_arg(k + 2, trim(label), template(k))
    end do

    if (dims == 1) then
        ! 1D noise: a single line of values, so the output is a 1D array. Only the
        ! width (line length) is used here; the height argument is ignored.
        allocate (line(width))
        call generate(line, DEFAULT_SCALE, template, perlin)
        call write_binary(outfile, line)
    else
        ! 2D or higher: a grid slice, so the output is a 2D array.
        allocate (grid(width, height))
        call generate(grid, DEFAULT_SCALE, template, perlin)
        call write_binary(outfile, grid)
    end if
end program main
