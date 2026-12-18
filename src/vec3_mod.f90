module vec3_mod
    use :: utils_mod, only: rk, random_double
    implicit none
    private

    public :: vec3_t, vec3
    public :: operator(+), operator(-), operator(*), operator(/)
    public :: dot, cross, unit_vector, reflect, refract
    public :: random_vector, random_unit_vector, random_on_hemisphere, random_in_unit_disk

    ! vector in 3D
    type :: vec3_t
        private
        real(rk), dimension(3) :: e = 0.0_rk
    contains
        private
        procedure, public :: x, y, z
        procedure, public :: length
        procedure, public :: length_squared
        procedure, public :: near_zero
    end type

    ! vec3_t constructor
    interface vec3
        module procedure :: vec_from_array
        module procedure :: vec_from_reals
    end interface

    ! operator overloadings

    interface operator(+)
        module procedure :: vec_add_vec
    end interface

    interface operator(-)
        module procedure :: vec_sub_vec
        module procedure :: vec_neg
    end interface

    interface operator(*)
        module procedure :: vec_mul_vec
        module procedure :: vec_mul_real, real_mul_vec
    end interface

    interface operator(/)
        module procedure :: vec_div_real
    end interface

contains

    ! vec3_t constructors

    pure function vec_from_array(q) result(res)
        real(rk), dimension(3), intent(in) :: q
        type(vec3_t) :: res

        res%e = q
    end function


    pure function vec_from_reals(ex, ey, ez) result(res)
        real(rk), intent(in) :: ex, ey, ez
        type(vec3_t) :: res

        res%e = [ex, ey, ez]
    end function


    ! vec3_t-bound procedures

    pure real(rk) function x(self)
        class(vec3_t), intent(in) :: self

        x = self%e(1)
    end function


    pure real(rk) function y(self)
        class(vec3_t), intent(in) :: self

        y = self%e(2)
    end function


    pure real(rk) function z(self)
        class(vec3_t), intent(in) :: self

        z = self%e(3)
    end function


    pure real(rk) function length(self)
        class(vec3_t), intent(in) :: self

        !TODO compare with sqrt(self%length_squared())
        length = norm2(self%e)
    end function


    pure real(rk) function length_squared(self)
        class(vec3_t), intent(in) :: self

        length_squared = dot_product(self%e, self%e)
    end function


    pure logical function near_zero(self)
        class(vec3_t), intent(in) :: self
        real(rk), parameter :: tol = 1.0e-8_rk

        near_zero = all(abs(self%e) < tol)
    end function


    ! vector utility functions

    pure function vec_add_vec(vector1, vector2) result(res)
        type(vec3_t), intent(in) :: vector1, vector2
        type(vec3_t) :: res

        res%e = vector1%e + vector2%e
    end function


    pure function vec_sub_vec(vector1, vector2) result(res)
        type(vec3_t), intent(in) :: vector1, vector2
        type(vec3_t) :: res

        res%e = vector1%e - vector2%e
    end function


    pure function vec_neg(vector) result(res)
        type(vec3_t), intent(in) :: vector
        type(vec3_t) :: res

        res%e = -vector%e
    end function


    ! component-wise multiplication 
    pure function vec_mul_vec(vector1, vector2) result(res)
        type(vec3_t), intent(in) :: vector1, vector2
        type(vec3_t) :: res

        res%e = vector1%e * vector2%e
    end function


    pure function vec_mul_real(vector, scalar) result(res)
        type(vec3_t), intent(in) :: vector
        real(rk), intent(in) :: scalar
        type(vec3_t) :: res

        res%e = scalar * vector%e
    end function


    pure function real_mul_vec(scalar, vector) result(res)
        type(vec3_t), intent(in) :: vector
        real(rk), intent(in) :: scalar
        type(vec3_t) :: res

        res%e = scalar * vector%e
    end function


    pure function vec_div_real(vector, scalar) result(res)
        type(vec3_t), intent(in) :: vector
        real(rk), intent(in) :: scalar
        type(vec3_t) :: res

        res%e = vector%e / scalar
    end function


    pure real(rk) function dot(vector1, vector2) result(res)
        type(vec3_t), intent(in) :: vector1, vector2

        res = dot_product(vector1%e, vector2%e)
    end function


    pure function cross(vector1, vector2) result(res)
        type(vec3_t), intent(in) :: vector1, vector2
        type(vec3_t) :: res

        res%e = [vector1%e(2)*vector2%e(3) - vector1%e(3)*vector2%e(2), &
                 vector1%e(3)*vector2%e(1) - vector1%e(1)*vector2%e(3), &
                 vector1%e(1)*vector2%e(2) - vector1%e(2)*vector2%e(1) ]
    end function


    pure function reflect(v, n) result(res)
        type(vec3_t), intent(in) :: v, n
        type(vec3_t) :: res

        ! reverse normal component of vector v
        res = v - 2.0_rk * dot(v, n) * n
    end function


    function refract(v, n, etai_over_etat)
        type(vec3_t), intent(in) :: v, n
        real(rk), intent(in) :: etai_over_etat    ! ratio of refractive indeces (eta1/eta2), Snell's law
        type(vec3_t) :: refract, r_out_perp, r_out_paral
        real(rk) :: cos_theta

        cos_theta = min(dot(-v, n), 1.0_rk)
        r_out_perp = etai_over_etat * (v + cos_theta*n)
        r_out_paral = -sqrt(abs(1.0_rk - r_out_perp%length_squared())) * n

        refract = r_out_perp + r_out_paral
    end function


    pure function unit_vector(vector) result(res)
        type(vec3_t), intent(in) :: vector
        type(vec3_t) :: res

        !! implies that vector is non-zero
        res = vector / vector%length()
    end function

    function random_vector(dmin, dmax) result(vector)
        real(rk), intent(in), optional :: dmin, dmax
        type(vec3_t) :: vector

        call random_number(vector%e)
        if (present(dmin) .and. present(dmax)) then
            vector%e = dmin + (dmax - dmin) * vector%e
        end if
    end function


    function random_unit_vector() result(vector)
        type(vec3_t) :: vector, p
        real(rk) :: lensq

        do
            ! random vector from a center of a cube
            p = random_vector(-1.0_rk, 1.0_rk)
            lensq = p%length_squared()
            ! take first vector which is inside unit sphere
            ! and non-zero (lensq doesn't underflow)
            if (lensq <= 1.0_rk .and. lensq > tiny(0.0_rk)) then
                vector = p / sqrt(lensq)
                return
            end if
        end do
    end function


    function random_on_hemisphere(normal) result(vector)
        type(vec3_t), intent(in) :: normal
        type(vec3_t) :: vector

        vector = random_unit_vector()
        ! if vector is on the opposite side of the sphere (cos < 0) invert it
        if (dot(vector, normal) < 0.0_rk) vector = -vector
    end function


    function random_in_unit_disk() result(p)
        type(vec3_t) :: p

        do
            p = vec3(random_double(-1.0_rk, 1.0_rk), random_double(-1.0_rk, 1.0_rk), 0.0_rk)
            if (p%length_squared() < 1.0_rk) exit
        end do
    end function
end module