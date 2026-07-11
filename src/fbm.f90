module fbm_noise
    ! Fractal Brownian motion built on top of Perlin noise. A single octave of
    ! noise gives features of one size, which reads as artificial; fBm sums several
    ! octaves, each at a higher frequency (x lacunarity) and lower amplitude
    ! (x persistence), so large landforms carry finer ridges and bumps.
    !
    ! `fbm` matches the noise_fn interface, so the composition root injects it into
    ! `generate` exactly where `perlin` used to go. `fractal` exposes the octave
    ! parameters directly for tuning and testing.
    use constants, only: wp, DEFAULT_OCTAVES, DEFAULT_PERSISTENCE, DEFAULT_LACUNARITY
    use perlin_noise, only: perlin
    implicit none
    private

    public :: fbm, fractal

contains

    pure function fbm(coords) result(val)
        ! Perlin-based fBm at the d-dimensional point coords(:), using the default
        ! octave settings. This is the noise_fn plugged into `generate`.
        real(wp), intent(in) :: coords(:)
        real(wp) :: val
        val = fractal(coords, DEFAULT_OCTAVES, DEFAULT_PERSISTENCE, DEFAULT_LACUNARITY)
    end function fbm

    pure function fractal(coords, octaves, persistence, lacunarity) result(val)
        ! Sum `octaves` layers of Perlin noise. Each octave samples the field at a
        ! frequency `lacunarity` times the last and contributes `persistence` times
        ! the amplitude. Dividing by the total amplitude keeps the result in the
        ! same ~[-1, 1] range as `perlin`, so a single octave reproduces it exactly.
        real(wp), intent(in) :: coords(:)
        integer, intent(in) :: octaves
        real(wp), intent(in) :: persistence, lacunarity
        real(wp) :: val
        real(wp) :: amp, freq, norm
        integer :: o

        val = 0.0_wp
        amp = 1.0_wp
        freq = 1.0_wp
        norm = 0.0_wp
        do o = 1, octaves
            val = val + amp*perlin(coords*freq)
            norm = norm + amp
            freq = freq*lacunarity
            amp = amp*persistence
        end do
        val = val/norm
    end function fractal
end module fbm_noise
