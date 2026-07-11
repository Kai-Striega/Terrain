module fbm_noise
    ! Fractal Brownian motion built on top of Perlin noise. A single octave of
    ! noise gives features of one size, which reads as artificial; fBm sums several
    ! octaves, each at a higher frequency (x lacunarity) and lower amplitude
    ! (x persistence), so large landforms carry finer ridges and bumps.
    !
    ! `fbm` matches the noise_fn interface, so the composition root injects it into
    ! `generate` exactly where `perlin` used to go. `fractal` exposes the octave
    ! parameters directly for tuning and testing.
    !
    ! `fbm` takes no parameters (the interface fixes its shape), so the tuning
    ! values live as protected module state, configured once at startup via
    ! `set_fbm_params`. `fbm` only reads them, which a pure function may do; the
    ! setter is the sole writer. They default to the DEFAULT_* constants, so a
    ! program that never calls the setter behaves exactly as before.
    use constants, only: wp, DEFAULT_OCTAVES, DEFAULT_PERSISTENCE, DEFAULT_LACUNARITY
    use perlin_noise, only: perlin
    implicit none
    private

    public :: fbm, fractal, set_fbm_params

    integer, protected :: cfg_octaves = DEFAULT_OCTAVES
    real(wp), protected :: cfg_persistence = DEFAULT_PERSISTENCE
    real(wp), protected :: cfg_lacunarity = DEFAULT_LACUNARITY

contains

    subroutine set_fbm_params(octaves, persistence, lacunarity)
        ! Configure the octave settings that bare `fbm` uses. Meant to be called
        ! once at startup, before any terrain is generated.
        integer, intent(in) :: octaves
        real(wp), intent(in) :: persistence, lacunarity
        cfg_octaves = octaves
        cfg_persistence = persistence
        cfg_lacunarity = lacunarity
    end subroutine set_fbm_params

    pure function fbm(coords) result(val)
        ! Perlin-based fBm at the d-dimensional point coords(:), using the octave
        ! settings held in module state. This is the noise_fn plugged into
        ! `generate`.
        real(wp), intent(in) :: coords(:)
        real(wp) :: val
        val = fractal(coords, cfg_octaves, cfg_persistence, cfg_lacunarity)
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
