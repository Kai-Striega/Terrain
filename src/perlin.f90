module perlin_noise
    ! A concrete N-dimensional Perlin-noise implementation. It matches the
    ! noise_fn shape from noise_interface, so it can be injected wherever a noise
    ! function is expected. Uses Ken Perlin's classic fixed permutation table, so
    ! the output is fully deterministic and the terrain is reproducible run to run.
    !
    ! The algorithm is the standard one, generalised to d = size(coords) axes:
    !   * the point sits in an integer lattice cell with 2**d corners;
    !   * each corner's coordinates are hashed through the permutation table once
    !     per axis (a fold) to select a gradient;
    !   * the 2**d corner contributions are interpolated together, collapsing one
    !     dimension at a time until a single value remains.
    ! Output is normalised into roughly [-1, 1] for any d, and is exactly 0 at
    ! integer lattice points.
    use constants, only: wp
    implicit none
    private

    public :: perlin

    ! Ken Perlin's reference 256-entry permutation table. We mask lookups with
    ! iand(i, 255) instead of doubling the table, which keeps every index in range.
    !&<
    integer, parameter :: PERM(0:255) = [ &
        151, 160, 137, 91, 90, 15, 131, 13, 201, 95, 96, 53, 194, 233, 7, 225, &
        140, 36, 103, 30, 69, 142, 8, 99, 37, 240, 21, 10, 23, 190, 6, 148, &
        247, 120, 234, 75, 0, 26, 197, 62, 94, 252, 219, 203, 117, 35, 11, 32, &
        57, 177, 33, 88, 237, 149, 56, 87, 174, 20, 125, 136, 171, 168, 68, 175, &
        74, 165, 71, 134, 139, 48, 27, 166, 77, 146, 158, 231, 83, 111, 229, 122, &
        60, 211, 133, 230, 220, 105, 92, 41, 55, 46, 245, 40, 244, 102, 143, 54, &
        65, 25, 63, 161, 1, 216, 80, 73, 209, 76, 132, 187, 208, 89, 18, 169, &
        200, 196, 135, 130, 116, 188, 159, 86, 164, 100, 109, 198, 173, 186, 3, 64, &
        52, 217, 226, 250, 124, 123, 5, 202, 38, 147, 118, 126, 255, 82, 85, 212, &
        207, 206, 59, 227, 47, 16, 58, 17, 182, 189, 28, 42, 223, 183, 170, 213, &
        119, 248, 152, 2, 44, 154, 163, 70, 221, 153, 101, 155, 167, 43, 172, 9, &
        129, 22, 39, 253, 19, 98, 108, 110, 79, 113, 224, 232, 178, 185, 112, 104, &
        218, 246, 97, 228, 251, 34, 242, 193, 238, 210, 144, 12, 191, 179, 162, 241, &
        81, 51, 145, 235, 249, 14, 239, 107, 49, 192, 214, 31, 181, 199, 106, 157, &
        184, 84, 204, 176, 115, 121, 50, 45, 127, 4, 150, 254, 138, 236, 205, 93, &
        222, 114, 67, 29, 24, 72, 243, 141, 128, 195, 78, 66, 215, 61, 156, 180 &
    ]
    !&>

contains

    pure function perlin(coords) result(val)
        ! Perlin noise at the d-dimensional point coords(:). d = size(coords).
        real(wp), intent(in) :: coords(:)
        real(wp) :: val
        integer :: n, ncorners, c, k, half, m, idx, o
        integer, allocatable :: xi(:)
        real(wp), allocatable :: xf(:), u(:), disp(:), corner(:)

        n = size(coords)
        allocate (xi(n), xf(n), u(n), disp(n))

        do k = 1, n
            ! Integer lattice coordinate (wrapped into the table's range) and the
            ! fractional position within the cell, then Perlin's ease curve on it.
            xi(k) = iand(floor(coords(k)), 255)
            xf(k) = coords(k) - real(floor(coords(k)), wp)
            u(k) = fade(xf(k))
        end do

        ! Evaluate the gradient contribution at every corner of the cell. Corner c
        ! has offset ibits(c, k-1, 1) in axis k, so c ranges over all 2**n corners.
        ncorners = 2**n
        allocate (corner(0:ncorners - 1))
        do c = 0, ncorners - 1
            idx = 0
            do k = 1, n
                o = ibits(c, k - 1, 1)
                idx = p(idx + xi(k) + o)          ! fold this axis into the corner hash
                disp(k) = xf(k) - real(o, wp)     ! displacement from corner to point
            end do
            corner(c) = grad(idx, disp)
        end do

        ! Collapse the 2**n corner values one axis at a time. At step k, adjacent
        ! pairs differ only in axis k, so we interpolate them with u(k).
        m = ncorners
        do k = 1, n
            half = m/2
            do c = 0, half - 1
                corner(c) = lerp(u(k), corner(2*c), corner(2*c + 1))
            end do
            m = half
        end do

        ! Normalise into ~[-1, 1]. With +/-1 gradient components the theoretical
        ! bound is n/2, so scaling by 2/n keeps every dimension in range (higher d
        ! simply looks flatter, which is a genuine property of Perlin noise).
        val = corner(0)*(2.0_wp/real(n, wp))
    end function perlin

    pure function p(i) result(h)
        ! Permutation lookup with wrap-around, so callers never index out of range.
        integer, intent(in) :: i
        integer :: h
        h = PERM(iand(i, 255))
    end function p

    pure function fade(t) result(f)
        ! Perlin's ease curve 6t^5 - 15t^4 + 10t^3, with zero 1st/2nd derivatives
        ! at t = 0 and t = 1 for smooth transitions between cells.
        real(wp), intent(in) :: t
        real(wp) :: f
        f = t*t*t*(t*(t*6.0_wp - 15.0_wp) + 10.0_wp)
    end function fade

    pure function lerp(t, a, b) result(r)
        ! Linear interpolation from a to b by fraction t.
        real(wp), intent(in) :: t, a, b
        real(wp) :: r
        r = a + t*(b - a)
    end function lerp

    pure function grad(hash, disp) result(g)
        ! Dot product of the displacement vector with a gradient whose components
        ! are each +/-1: bit i-1 of the hash flips the sign along axis i. Axes past
        ! the hash's 8 bits draw a fresh byte of entropy from the table so higher
        ! dimensions are not biased toward one direction.
        integer, intent(in) :: hash
        real(wp), intent(in) :: disp(:)
        real(wp) :: g
        integer :: i, h
        g = 0.0_wp
        do i = 1, size(disp)
            if (i <= 8) then
                h = hash
            else
                h = p(hash + i)
            end if

            if (btest(h, mod(i - 1, 8))) then
                g = g - disp(i)
            else
                g = g + disp(i)
            end if

        end do
    end function grad
end module perlin_noise
