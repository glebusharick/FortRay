module interval_mod
    use :: utils_mod, only: rk, infinity
    implicit none
    private

    public :: interval_t, interval

    ! all fields are public
    type :: interval_t
        real(rk) :: min = +infinity
        real(rk) :: max = -infinity
    contains
        procedure :: size      => interval_size
        procedure :: contains  => interval_contains
        procedure :: surrounds => interval_surrounds
        procedure :: clamp     => interval_clamp
    end type

    interface interval
        module procedure :: interval_from_reals
    end interface

    ! common intervals
    type(interval_t), parameter, public :: empty    = interval_t(+infinity, -infinity)
    type(interval_t), parameter, public :: universe = interval_t(-infinity, +infinity)
 
contains

    pure function interval_from_reals(left, right) result(res)
        real(rk), intent(in) :: left, right
        type(interval_t) :: res

        res%min = left
        res%max = right
    end function


    pure function interval_size(self) result(inter_size)
        class(interval_t), intent(in) :: self
        real(rk) :: inter_size

        inter_size = self%max - self%min
    end function


    pure logical function interval_contains(self, x) result(res)
        class(interval_t), intent(in) :: self
        real(rk), intent(in) :: x

        res = self%min <= x .and. x <= self%max  
    end function


    pure logical function interval_surrounds(self, x) result(res)
        class(interval_t), intent(in) :: self
        real(rk), intent(in) :: x

        res = self%min < x .and. x < self%max
    end function


    pure function interval_clamp(self, x) result(res)
        class(interval_t), intent(in) :: self
        real(rk), intent(in) :: x
        real(rk) :: res

        if (x < self%min) then
            res = self%min
        else if (x > self%max) then
            res = self%max
        else
            res = x
        end if
    end function
end module