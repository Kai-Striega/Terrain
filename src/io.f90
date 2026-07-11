module io
    ! Reads and validates the run configuration from a namelist file, and writes
    ! terrain output.
    use constants, only: wp, MAX_EXTENT, MAX_DIMENSIONS, &
                         DEFAULT_SCALE, DEFAULT_OCTAVES, DEFAULT_PERSISTENCE, DEFAULT_LACUNARITY
    use, intrinsic :: iso_fortran_env, only: int32
    implicit none
    private

    public :: terrain_config, read_config, write_binary

    ! Everything needed to generate one terrain, read from a &terrain namelist.
    ! `offsets(k)` is the base coordinate of axis k, treated uniformly: the output
    ! axes (1 and 2) sweep from their base, axes 3.. stay fixed at theirs.
    type :: terrain_config
        integer :: dims, width, height, octaves
        real(wp) :: scale, persistence, lacunarity
        real(wp) :: offsets(MAX_DIMENSIONS)
    end type terrain_config

    ! Write a generated terrain to a self-describing binary file.
    !
    ! Uses unformatted stream I/O, so the file is a flat byte sequence with no
    ! compiler-specific record markers. Layout:
    !
    !   int32   rank            (1 for a line, 2 for a grid)
    !   int32   extent(1..rank)  array extents, one per rank
    !   real32  data(...)        heights, in Fortran column-major element order
    !
    ! The header fields are written as `int32` explicitly (not default integer),
    ! and `data` as `wp` (real32); a reader reconstructs the shape from the header
    ! extents. The whole file is little-endian on every host: `open_output` forces
    ! the byte order, so the format is a stable contract independent of the build.
    interface write_binary
        module procedure write_binary_line
        module procedure write_binary_grid
    end interface write_binary

contains

    subroutine read_config(filename, cfg)
        ! Read a &terrain namelist from `filename` into `cfg`. Every key defaults
        ! to a sensible value, so a minimal file just works and omitted keys keep
        ! their default. A missing file or malformed namelist aborts with a message,
        ! as does any out-of-range value, since bad input cannot be re-prompted.
        character(len=*), intent(in) :: filename
        type(terrain_config), intent(out) :: cfg
        integer :: unit, ios
        character(len=256) :: msg

        ! Namelist variables, pre-seeded with defaults before the read overrides
        ! whatever the file specifies.
        integer :: dims, width, height, octaves
        real(wp) :: scale, persistence, lacunarity
        real(wp) :: offsets(MAX_DIMENSIONS)
        namelist /terrain/ dims, width, height, scale, octaves, persistence, lacunarity, offsets

        dims = 2
        width = 64
        height = 64
        scale = DEFAULT_SCALE
        octaves = DEFAULT_OCTAVES
        persistence = DEFAULT_PERSISTENCE
        lacunarity = DEFAULT_LACUNARITY
        offsets = 0.0_wp

        open (newunit=unit, file=filename, status='old', action='read', iostat=ios)
        if (ios /= 0) error stop 'Could not open config file: '//filename
        read (unit, nml=terrain, iostat=ios, iomsg=msg)
        close (unit)
        if (ios /= 0) error stop 'Invalid config file: '//trim(msg)

        if (dims < 1 .or. dims > MAX_DIMENSIONS) error stop 'dims out of range.'
        if (width < 1 .or. width > MAX_EXTENT) error stop 'width out of range.'
        if (height < 1 .or. height > MAX_EXTENT) error stop 'height out of range.'
        if (octaves < 1) error stop 'octaves must be at least 1.'
        if (lacunarity < 1.0_wp) error stop 'lacunarity must be at least 1.'
        if (persistence <= 0.0_wp) error stop 'persistence must be positive.'

        cfg%dims = dims
        cfg%width = width
        cfg%height = height
        cfg%octaves = octaves
        cfg%scale = scale
        cfg%persistence = persistence
        cfg%lacunarity = lacunarity
        cfg%offsets = offsets
    end subroutine read_config

    subroutine write_binary_line(filename, heights)
        ! Write a 1D terrain as rank=1, its extent, then the raw height data.
        character(len=*), intent(in) :: filename
        real(wp), intent(in) :: heights(:)
        integer :: unit, ios

        call open_output(filename, unit)
        write (unit) 1_int32
        write (unit) int(size(heights), int32)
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
        write (unit) 2_int32
        write (unit) int(size(heights, 1), int32), int(size(heights, 2), int32)
        write (unit) heights
        close (unit, iostat=ios)
    end subroutine write_binary_grid

    subroutine open_output(filename, unit)
        ! Open `filename` for unformatted stream writing, replacing any existing
        ! file. Aborts rather than returning a partial file on failure. `convert`
        ! forces little-endian bytes regardless of host byte order, so the format
        ! stays a stable contract; it is a widely supported gfortran/Intel
        ! extension (the rest of the I/O is standard stream access).
        character(len=*), intent(in) :: filename
        integer, intent(out) :: unit
        integer :: ios

        open (newunit=unit, file=filename, access='stream', form='unformatted', &
              status='replace', action='write', convert='little_endian', iostat=ios)
        if (ios /= 0) error stop 'Could not open output file: '//filename
    end subroutine open_output

end module io
