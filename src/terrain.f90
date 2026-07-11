module terrain
    ! Samples a noise function onto a terrain array. This is the high-level policy,
    ! and it depends only on the abstract noise_fn interface, never on the concrete
    ! Perlin module (Dependency Inversion). The actual noise routine is injected by
    ! the caller as a dummy procedure argument.
    !
    ! `generate` is a generic interface: pass a rank-1 array to sample a line
    ! (natural for 1D noise) or a rank-2 array to sample a grid. The compiler
    ! selects the right routine by the rank of the output array.
    use constants, only: wp
    use noise_interface, only: noise_fn
    implicit none
    private

    public :: generate

    interface generate
        module procedure generate_line
        module procedure generate_grid
    end interface generate

contains

    subroutine generate_line(heights, scale, template, noise)
        ! Fill the 1D array heights(:) by sampling `noise` along axis 1. `template`
        ! is the base coordinate of length d; cell i sweeps axis 1 from its base by
        ! (i-1)*scale and leaves axes 2..d fixed at their template values.
        real(wp), intent(out) :: heights(:)
        real(wp), intent(in) :: scale
        real(wp), intent(in) :: template(:)
        procedure(noise_fn) :: noise
        integer :: i
        real(wp), allocatable :: coords(:)

        coords = template
        do i = 1, size(heights)
            coords(1) = template(1) + real(i - 1, wp)*scale
            heights(i) = noise(coords)
        end do
    end subroutine generate_line

    subroutine generate_grid(heights, scale, template, noise)
        ! Fill the 2D array heights(:,:) by sampling `noise` at each grid cell. The
        ! grid spans a 2D slice of d-dimensional space: `template` holds the base
        ! coordinate of length d, and for each cell (i, j) axis 1 sweeps from its
        ! base by (i-1)*scale and axis 2 by (j-1)*scale, leaving axes 3..d fixed at
        ! their template values. Sampling at a fractional `scale` (rather than
        ! integer lattice points) is what makes the terrain vary.
        real(wp), intent(out) :: heights(:, :)
        real(wp), intent(in) :: scale
        real(wp), intent(in) :: template(:)
        procedure(noise_fn) :: noise
        integer :: i, j, d
        real(wp), allocatable :: coords(:)

        d = size(template)
        coords = template
        do j = 1, size(heights, 2)
            do i = 1, size(heights, 1)
                coords(1) = template(1) + real(i - 1, wp)*scale
                if (d >= 2) coords(2) = template(2) + real(j - 1, wp)*scale
                heights(i, j) = noise(coords)
            end do
        end do
    end subroutine generate_grid
end module terrain
