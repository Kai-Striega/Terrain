program main
    ! Composition root: the one place that knows about all the concrete pieces and
    ! wires them together. It reads the number of noise dimensions, the grid size,
    ! and a fixed offset for each axis beyond the two shown, then injects the
    ! N-dimensional Perlin function into the generic terrain generator and renders
    ! the 2D slice that results.
    use constants, only: wp, DEFAULT_SCALE, MAX_EXTENT, MAX_DIMENSIONS
    use io, only: read_int_in_range, read_real
    use perlin_noise, only: perlin
    use terrain, only: generate
    implicit none

    integer :: width, height, dims, k
    real(wp), allocatable :: grid(:, :), line(:), template(:)
    character(len=32) :: label

    print '(A)', 'Perlin-noise terrain generator'
    call read_int_in_range('dimensions', 1, MAX_DIMENSIONS, dims)

    ! Axes 1 and 2 track the output; axes 3..d are held at a user-supplied offset,
    ! so raising d lets you view different slices of the higher-dimensional field.
    allocate (template(dims))
    template = 0.0_wp
    do k = 3, dims
        write (label, '(A,I0)') 'offset for axis ', k
        call read_real(trim(label), template(k))
    end do

    if (dims == 1) then
        ! 1D noise: a single line of values, so the output is a 1D array.
        call read_int_in_range('length', 1, MAX_EXTENT, width)
        allocate (line(width))
        call generate(line, DEFAULT_SCALE, template, perlin)
    else
        ! 2D or higher: a grid slice, so the output is a 2D array.
        call read_int_in_range('width', 1, MAX_EXTENT, width)
        call read_int_in_range('height', 1, MAX_EXTENT, height)
        allocate (grid(width, height))
        call generate(grid, DEFAULT_SCALE, template, perlin)
    end if
end program main
