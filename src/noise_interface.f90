module noise_interface
    ! The abstraction the terrain generator depends on (Dependency Inversion).
    ! Any 2D noise function with this shape can be plugged in; the generator
    ! never needs to know it is Perlin noise specifically.
    use constants, only: wp
    implicit none
    private

    public :: noise_fn

    abstract interface
        pure function noise_fn(coords) result(val)
            import :: wp
            ! coords(:) is a point in d-dimensional space; d = size(coords).
            real(wp), intent(in) :: coords(:)
            real(wp) :: val
        end function noise_fn
    end interface
end module noise_interface
