module hittable_mod
    use :: utils_mod, only: rk
    use :: vec3_mod,      only: vec3_t, dot, operator(-)
    use :: interval_mod,  only: interval_t
    use :: ray_mod,       only: ray_t
    implicit none
    private

    public :: hit_record_t, hittable_t

    ! all fields of this type are public
    type :: hit_record_t
        type(vec3_t) :: p    ! hit point
        real(rk)     :: t    ! ray parameter at hit
        type(vec3_t) :: normal
        logical      :: front_face
    contains
        procedure :: set_face_normal
    end type

    type, abstract :: hittable_t
    contains
        private
        procedure(hit_interface), deferred, public :: hit
    end type

    abstract interface
        logical function hit_interface(self, r, t_range, rec)
            import :: hittable_t, ray_t, interval_t, hit_record_t
            class(hittable_t),  intent(in)  :: self
            type(ray_t),        intent(in)  :: r
            type(interval_t),   intent(in)  :: t_range
            type(hit_record_t), intent(out) :: rec
        end function
    end interface

contains

    pure subroutine set_face_normal(self, r, outward_normal)
        class(hit_record_t), intent(inout) :: self
        type(ray_t),  intent(in) :: r
        !! parameter outward_normal is assumed to have unit length
        type(vec3_t), intent(in) :: outward_normal

        ! surface normal points always against the ray (angle > 90°)
        self%front_face = dot(r%direction(), outward_normal) < 0.0_rk
        if (self%front_face) then
            ! ray is outside the object
            self%normal = outward_normal
        else
            ! ray is inside the object
            self%normal = -outward_normal
        end if
    end subroutine
end module