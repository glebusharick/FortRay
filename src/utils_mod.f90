module utils_mod
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private

    public :: degrees_to_radians, random_double

    ! real kind precision
    integer, parameter, public :: rk = real64

    ! general constants
    real(rk), parameter, public :: pi = 4.0_rk * atan(1.0_rk)
    real(rk), parameter, public :: infinity = huge(0.0_rk)

contains

    elemental function degrees_to_radians(degrees) result(radians)
        real(rk), intent(in) :: degrees
        real(rk) :: radians

        radians = degrees * pi / 180.0_rk
    end function


    function random_double(dmin, dmax)
        real(rk), intent(in), optional :: dmin, dmax
        real(rk) :: random_double

        call random_number(random_double)    ! [0, 1)
        ! if only one of the arguments present stick to [0, 1)
        if (present(dmin) .and. present(dmax)) then
            random_double = dmin + (dmax - dmin) * random_double
        end if
    end function
end module
