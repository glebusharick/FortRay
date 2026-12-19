module sphere_mod
    use :: utils_mod,    only: rk
    use :: vec3_mod,     only: vec3_t, vec3, dot, operator(-), operator(/)
    use :: interval_mod, only: interval_t
    use :: ray_mod,      only: ray_t, ray
    use :: hittable_mod, only: hittable_t
    use :: material_mod, only: hit_record_t, material_t
    implicit none
    private

    public :: sphere_t, sphere

    type, extends(hittable_t) :: sphere_t
        private
        type(ray_t) :: center
        real(rk)    :: radius
        class(material_t), allocatable :: mat
    contains
        private
        procedure, public :: hit => hit_sphere
    end type

    interface sphere
        module procedure :: make_stationary_sphere
        module procedure :: make_moving_sphere
    end interface

contains

    pure function make_stationary_sphere(center, radius, mat) result(sph)
        type(vec3_t),      intent(in) :: center
        real(rk),          intent(in) :: radius
        class(material_t), intent(in) :: mat
        type(sphere_t) :: sph

        sph%center = ray(center, vec3(0.0_rk, 0.0_rk, 0.0_rk))
        sph%radius = max(0.0_rk, radius)
        allocate(sph%mat, source=mat)
    end function


    pure function make_moving_sphere(center1, center2, radius, mat) result(sph)
        type(vec3_t),      intent(in) :: center1, center2
        real(rk),          intent(in) :: radius
        class(material_t), intent(in) :: mat
        type(sphere_t) :: sph

        sph%center = ray(center1, center2 - center1)
        sph%radius = max(0.0_rk, radius)
        allocate(sph%mat, source=mat)
    end function


    function hit_sphere(self, r, t_range, rec) result(is_hit)
        class(sphere_t), target, intent(in)    :: self
        type(ray_t),             intent(in)    :: r
        type(interval_t),        intent(in)    :: t_range
        type(hit_record_t),      intent(inout) :: rec
        logical :: is_hit

        type(vec3_t) :: current_center, co, dir, outward_normal
        real(rk)     :: a, h, c, discriminant, sqrtd, root

        ! to find t solve quadratic equation:
        ! (x - xc)**2 + (y - yc)**2 + (z - zc)**2 == r**2
        ! (R - C)**2 == r**2, R - ray vector, C - sphere center
        ! (O + t * D - C)**2 == r**2
        ! (t * D + (O - C))**2 == r**2
        ! D**2 * t**2  + 2 * D * (O - C) * t + (O - C)**2 == r**2
        ! a * t**2 + b * t + c == 0, where
        ! a = D**2, b = 2 * D * (O - C), c = (O - C)**2 - r**2
        ! b is even (h = b / 2), so simplified formula can be used
        current_center = self%center%at(r%time())    ! for parabolic motion: r%time() * (2.0_rk - r%time())
        co  = r%origin() - current_center    ! (O - C)
        dir = r%direction()                  ! D

        a = dir%length_squared()
        h = dot(dir, co)
        c = co%length_squared() - self%radius**2

        discriminant = h**2 - a * c

        if (discriminant < 0.0_rk) then
            ! no intersection
            is_hit = .false.
        else
            ! find the nearest root that lies within interval t_range
            sqrtd = sqrt(discriminant)
            root = (-h - sqrtd) / a
            if (.not. t_range%surrounds(root)) then
                root = (-h + sqrtd) / a
                if (.not. t_range%surrounds(root)) then
                    is_hit = .false.
                    return
                end if
            end if
            is_hit = .true.
            ! save hit parameters
            rec%t = root
            rec%p = r%at(root)
            outward_normal = (rec%p - current_center) / self%radius
            call rec%set_face_normal(r, outward_normal)
            rec%mat => self%mat
        end if
    end function
end module
