module ray_mod
    use :: utils_mod, only: rk
    use :: vec3_mod,  only: vec3_t, operator(*), operator(+)
    implicit none
    private

    public :: ray_t, ray

    type :: ray_t
        ! R = O + D * t, where R - ray vector, O - ray origin, D - ray direction, t - parameter
        private
        type(vec3_t) :: orig
        type(vec3_t) :: dir
        real(rk)     :: tm    ! time
    contains
        private
        procedure, public :: origin    => ray_origin
        procedure, public :: direction => ray_direction
        procedure, public :: time      => ray_time
        procedure, public :: at        => ray_at
    end type

    interface ray
        module procedure :: ray_from_vec3
    end interface

contains

    pure function ray_from_vec3(orig, dir, time) result(res)
        type(vec3_t), intent(in) :: orig, dir
        real(rk), intent(in), optional :: time
        type(ray_t) :: res

        res%orig = orig
        res%dir  = dir
        if (present(time)) then
            res%tm = time
        else
            res%tm = 0.0_rk
        end if
    end function


    pure function ray_origin(self) result(res)
        class(ray_t), intent(in) :: self
        type(vec3_t) :: res

        res = self%orig
    end function


    pure function ray_direction(self) result(res)
        class(ray_t), intent(in) :: self
        type(vec3_t) :: res

        res = self%dir
    end function

    pure function ray_time(self) result(res)
        class(ray_t), intent(in) :: self
        real(rk) :: res

        res = self%tm
    end function

    pure function ray_at(self, t) result(res)
        class(ray_t), intent(in) :: self
        real(rk),     intent(in) :: t
        type(vec3_t) :: res

        res = self%orig + (t * self%dir)
    end function
end module
