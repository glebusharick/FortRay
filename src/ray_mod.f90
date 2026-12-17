module ray_mod
    use :: utils_mod, only: rk
    use :: vec3_mod,  only: vec3_t, operator(*), operator(+)
    implicit none
    private

    public :: ray_t, ray

    type :: ray_t
        ! R = O + D * t, where R - ray vector, O - ray origin, D - ray direction, t - time
        private
        type(vec3_t) :: orig    ! ray origin
        type(vec3_t) :: dir     ! ray direction
    contains
        private
        procedure, public :: origin
        procedure, public :: direction
        procedure, public :: at
    end type

    interface ray
        module procedure :: ray_from_vec3
    end interface

contains

    pure function ray_from_vec3(orig, dir) result(res)
        type(vec3_t), intent(in) :: orig, dir
        type(ray_t) :: res

        res%orig = orig
        res%dir  = dir
    end function


    pure function origin(self) result(res)
        class(ray_t), intent(in) :: self
        type(vec3_t) :: res

        res = self%orig
    end function


    pure function direction(self) result(res)
        class(ray_t), intent(in) :: self
        type(vec3_t) :: res

        res = self%dir
    end function


    pure function at(self, t) result(res)
        class(ray_t), intent(in) :: self
        real(rk), intent(in) :: t
        type(vec3_t) :: res

        res = self%orig + (t * self%dir)
    end function
end module