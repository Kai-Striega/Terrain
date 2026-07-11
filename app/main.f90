program main
    ! Composition root: the one place that knows about all the concrete pieces and
    ! wires them together. It reads a namelist config file describing the noise
    ! dimension count, grid size, fBm settings, and a fixed offset for each axis
    ! beyond the two shown, injects the N-dimensional fBm function into the generic
    ! terrain generator, and writes the resulting 1D line or 2D slice to a binary
    ! file. Argument layout:
    !
    !   terrain <config-file> <output-file>
    !
    ! The config file holds every generation parameter (see io's terrain_config and
    ! the sample example.nml); the output path stays on the command line so one
    ! config can drive several runs. For 1D output width is the line length and
    ! height is ignored.
    use constants, only: wp
    use io, only: terrain_config, read_config, write_binary
    use fbm_noise, only: fbm, set_fbm_params
    use terrain, only: generate
    implicit none

    integer :: arg_len
    type(terrain_config) :: cfg
    real(wp), allocatable :: grid(:, :), line(:), template(:)
    character(len=:), allocatable :: configfile, outfile

    if (command_argument_count() /= 2) then
        error stop 'Usage: terrain <config-file> <output-file>'
    end if

    call get_command_argument(1, length=arg_len)
    allocate (character(len=arg_len) :: configfile)
    call get_command_argument(1, configfile)
    call get_command_argument(2, length=arg_len)
    allocate (character(len=arg_len) :: outfile)
    call get_command_argument(2, outfile)

    call read_config(configfile, cfg)
    call set_fbm_params(cfg%octaves, cfg%persistence, cfg%lacunarity)

    ! offsets(k) is the base coordinate for axis k, with no special-casing: the
    ! output axes (1 and 2) sweep from their base and the rest stay fixed, so
    ! raising d selects different slices of the field and offsetting any axis shifts
    ! where sampling begins.
    allocate (template(cfg%dims))
    template = cfg%offsets(1:cfg%dims)

    if (cfg%dims == 1) then
        ! 1D noise: a single line of values, so the output is a 1D array. Only the
        ! width (line length) is used here; the height is ignored.
        allocate (line(cfg%width))
        call generate(line, cfg%scale, template, fbm)
        call write_binary(outfile, line)
    else
        ! 2D or higher: a grid slice, so the output is a 2D array.
        allocate (grid(cfg%width, cfg%height))
        call generate(grid, cfg%scale, template, fbm)
        call write_binary(outfile, grid)
    end if
end program main
