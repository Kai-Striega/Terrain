program check
    ! Simple assertion-based tests. Any failure calls error stop, which fpm
    ! reports as a failing test.
    use constants, only: wp, DEFAULT_SCALE, DEFAULT_OCTAVES, DEFAULT_PERSISTENCE, &
                         DEFAULT_LACUNARITY
    use perlin_noise, only: perlin
    use fbm_noise, only: fbm, fractal, set_fbm_params
    use io, only: terrain_config, read_config
    use terrain, only: generate
    implicit none

    real(wp), parameter :: TOL = 1.0e-9_wp
    ! The regression pin below compares against a specific computed noise value, so
    ! its tolerance must live in real32's resolution (epsilon ~ 1.2e-7), not TOL,
    ! which suits the exact-zero and range checks. A few epsilons is loose enough to
    ! survive rounding yet far tighter than the O(0.1) shift a real drift would cause.
    real(wp), parameter :: REG_TOL = 1.0e-6_wp
    real(wp), allocatable :: heights(:, :)
    real(wp) :: v
    integer :: i, j, k, d

    ! Perlin noise is exactly 0 at integer lattice points, in any dimension.
    if (abs(perlin([0.0_wp, 0.0_wp])) > TOL) error stop 'perlin(0,0) should be 0'
    if (abs(perlin([3.0_wp, 7.0_wp])) > TOL) error stop 'perlin(3,7) should be 0'
    if (abs(perlin([1.0_wp, 2.0_wp, 3.0_wp, 4.0_wp])) > TOL) &
        error stop 'perlin at an integer 4D point should be 0'

    ! Normalisation keeps values within ~[-1, 1] for every dimension count 1..14.
    do d = 1, 14
        do k = 0, 300
            ! A pseudo-scattered point in d dimensions (varies each coordinate).
            v = perlin([(0.13_wp*real(k, wp) + 0.31_wp*real(i, wp), i=1, d)])
            if (v < -1.0_wp - TOL .or. v > 1.0_wp + TOL) error stop 'noise out of [-1,1]'
        end do
    end do

    ! Deterministic regression: with the fixed permutation table this value must
    ! never change. It pins the whole pipeline's reproducibility. The literal is the
    ! real32 result of the computation, checked to REG_TOL (see above).
    if (abs(perlin([1.7_wp, 2.3_wp]) - (-0.110058397_wp)) > REG_TOL) &
        error stop 'perlin value drifted; noise is no longer reproducible'

    ! fBm stays within the same ~[-1, 1] range as perlin: the octave amplitudes
    ! sum to `norm` and the result is divided by it, so scattered points in any
    ! dimension cannot exceed the bound perlin already respects.
    do d = 1, 14
        do k = 0, 300
            v = fbm([(0.13_wp*real(k, wp) + 0.31_wp*real(i, wp), i=1, d)])
            if (v < -1.0_wp - TOL .or. v > 1.0_wp + TOL) error stop 'fbm out of [-1,1]'
        end do
    end do

    ! A single octave of fBm is exactly plain perlin: with octaves=1 the loop runs
    ! once at frequency 1 and amplitude 1, and dividing by norm (= 1) is a no-op.
    ! This pins the normalisation and the octave loop together.
    if (abs(fractal([1.7_wp, 2.3_wp], 1, 0.5_wp, 2.0_wp) - perlin([1.7_wp, 2.3_wp])) > REG_TOL) &
        error stop 'single-octave fBm should equal perlin'

    ! Deterministic regression for the default multi-octave fBm, pinned the same
    ! way as perlin above so a change to the octave maths is caught.
    if (abs(fbm([1.7_wp, 2.3_wp]) - (-0.174661189_wp)) > REG_TOL) &
        error stop 'fbm value drifted; fractal noise is no longer reproducible'

    ! generate fills a rank-1 array for a 1D field (output shape follows d)...
    block
        real(wp), allocatable :: line(:)
        allocate (line(7))
        call generate(line, DEFAULT_SCALE, [0.0_wp], perlin)
        if (size(line) /= 7) error stop 'wrong line length'
        do i = 1, size(line)
            if (line(i) < -1.0_wp - TOL .or. line(i) > 1.0_wp + TOL) &
                error stop '1D line value out of range'
        end do
    end block

    ! ...and a grid of the requested shape for a 2D field...
    allocate (heights(4, 6))
    call generate(heights, DEFAULT_SCALE, [0.0_wp, 0.0_wp], perlin)
    if (size(heights, 1) /= 4 .or. size(heights, 2) /= 6) error stop 'wrong grid shape'
    deallocate (heights)

    ! ...and for a higher-dimensional field sampled on a 2D slice.
    allocate (heights(5, 5))
    call generate(heights, DEFAULT_SCALE, [0.0_wp, 0.0_wp, 0.5_wp, 0.5_wp], perlin)
    do j = 1, size(heights, 2)
        do i = 1, size(heights, 1)
            if (heights(i, j) < -1.0_wp - TOL .or. heights(i, j) > 1.0_wp + TOL) &
                error stop '4D-slice grid value out of range'
        end do
    end do

    ! The output axes get no special treatment: their offset is the base the sweep
    ! starts from. With a base of 0.2 and scale 0.1 (two steps), a line must match
    ! the zero-base line shifted by two cells: lb(i) == l0(i+2).
    block
        real(wp) :: l0(8), lb(6)
        call generate(l0, 0.1_wp, [0.0_wp], perlin)
        call generate(lb, 0.1_wp, [0.2_wp], perlin)
        do i = 1, size(lb)
            if (abs(lb(i) - l0(i + 2)) > REG_TOL) error stop 'axis-1 offset not applied uniformly'
        end do
    end block

    ! Config round-trip: a namelist file parses into terrain_config, and a key
    ! omitted from the file keeps its default.
    block
        type(terrain_config) :: cfg
        integer :: u
        open (newunit=u, file='test_config.nml', status='replace', action='write')
        write (u, '(A)') '&terrain'
        write (u, '(A)') '  dims = 3'
        write (u, '(A)') '  width = 32'
        write (u, '(A)') '  height = 16'
        write (u, '(A)') '  scale = 0.05'
        write (u, '(A)') '  octaves = 3'
        write (u, '(A)') '  offsets = 0.25, 0.75'
        write (u, '(A)') '/'
        close (u)
        call read_config('test_config.nml', cfg)
        open (newunit=u, file='test_config.nml', status='old')
        close (u, status='delete')

        if (cfg%dims /= 3) error stop 'config dims not parsed'
        if (cfg%width /= 32 .or. cfg%height /= 16) error stop 'config extents not parsed'
        if (abs(cfg%scale - 0.05_wp) > REG_TOL) error stop 'config scale not parsed'
        if (cfg%octaves /= 3) error stop 'config octaves not parsed'
        if (abs(cfg%offsets(1) - 0.25_wp) > REG_TOL) error stop 'config offsets not parsed'
        ! persistence omitted from the file, so it must keep its default.
        if (abs(cfg%persistence - DEFAULT_PERSISTENCE) > REG_TOL) &
            error stop 'omitted config key should keep its default'
    end block

    ! set_fbm_params threads through to bare fbm: with a single octave fbm reduces
    ! to plain perlin. Reset to defaults afterwards so the module state is clean.
    call set_fbm_params(1, 0.5_wp, 2.0_wp)
    if (abs(fbm([1.7_wp, 2.3_wp]) - perlin([1.7_wp, 2.3_wp])) > REG_TOL) &
        error stop 'set_fbm_params did not reach fbm'
    call set_fbm_params(DEFAULT_OCTAVES, DEFAULT_PERSISTENCE, DEFAULT_LACUNARITY)

    print '(A)', 'All tests passed.'
end program check
