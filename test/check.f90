program check
    ! Simple assertion-based tests. Any failure calls error stop, which fpm
    ! reports as a failing test.
    use constants, only: wp, DEFAULT_SCALE
    use perlin_noise, only: perlin
    use terrain, only: generate
    use renderer, only: to_level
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

    ! to_level maps the extremes and clamps out-of-range input.
    if (to_level(-1.0_wp) /= 0) error stop 'to_level(-1) should be 0'
    if (to_level(1.0_wp) /= 9) error stop 'to_level(1) should be 9'
    if (to_level(-5.0_wp) /= 0) error stop 'to_level should clamp low'
    if (to_level(5.0_wp) /= 9) error stop 'to_level should clamp high'

    ! Deterministic regression: with the fixed permutation table this value must
    ! never change. It pins the whole pipeline's reproducibility. The literal is the
    ! real32 result of the computation, checked to REG_TOL (see above).
    if (abs(perlin([1.7_wp, 2.3_wp]) - (-0.110058397_wp)) > REG_TOL) &
        error stop 'perlin value drifted; noise is no longer reproducible'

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

    print '(A)', 'All tests passed.'
end program check
