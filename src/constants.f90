module constants
    ! Shared constants: one source of truth for the working precision, the
    ! terminal-friendly grid cap, and the default noise sampling frequency.
    use, intrinsic :: iso_fortran_env, only: real32
    implicit none
    private

    public :: wp, MAX_EXTENT, MAX_DIMENSIONS, DEFAULT_SCALE
    public :: DEFAULT_OCTAVES, DEFAULT_PERSISTENCE, DEFAULT_LACUNARITY

    ! Working precision used throughout the program.
    integer, parameter :: wp = real32

    ! Largest grid width/height we allow.
    integer, parameter :: MAX_EXTENT = 2**14

    ! Largest number of noise dimensions we allow. Fortran caps array rank at 15;
    integer, parameter :: MAX_DIMENSIONS = 15

    ! How far apart, in noise space, adjacent grid cells are sampled. Perlin
    ! noise is 0 at integer coordinates, so a fractional step is what makes the
    ! terrain vary across a small grid. Larger = more rugged, smaller = smoother.
    real(wp), parameter :: DEFAULT_SCALE = 0.01_wp

    ! Fractal Brownian motion controls (see fbm_noise). Octaves is how many layers
    ! of noise are summed; persistence is the per-octave amplitude falloff;
    ! lacunarity is the per-octave frequency growth. The standard choices give
    ! large landforms with progressively finer, fainter detail on top.
    integer, parameter :: DEFAULT_OCTAVES = 5
    real(wp), parameter :: DEFAULT_PERSISTENCE = 0.5_wp
    real(wp), parameter :: DEFAULT_LACUNARITY = 2.0_wp
end module constants
