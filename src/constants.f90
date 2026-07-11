module constants
    ! Shared constants: one source of truth for the working precision, the
    ! terminal-friendly grid cap, and the default noise sampling frequency.
    use, intrinsic :: iso_fortran_env, only: real32
    implicit none
    private

    public :: wp, MAX_EXTENT, MAX_DIMENSIONS, DEFAULT_SCALE

    ! Working precision used throughout the program.
    integer, parameter :: wp = real32

    ! Largest grid width/height we allow.
    integer, parameter :: MAX_EXTENT = 2**14

    ! Largest number of noise dimensions we allow. Fortran caps array rank at 15;
    integer, parameter :: MAX_DIMENSIONS = 15

    ! How far apart, in noise space, adjacent grid cells are sampled. Perlin
    ! noise is 0 at integer coordinates, so a fractional step is what makes the
    ! terrain vary across a small grid. Larger = more rugged, smaller = smoother.
    real(wp), parameter :: DEFAULT_SCALE = 0.06_wp
end module constants
