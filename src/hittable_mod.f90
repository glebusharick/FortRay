module hittable_mod
    use :: interval_mod,  only: interval_t
    use :: ray_mod,       only: ray_t
    use :: material_mod,  only: hit_record_t
    implicit none
    private

    public :: hittable_t

    type, abstract :: hittable_t
    contains
        private
        procedure(hit_interface), deferred, public :: hit
    end type

    abstract interface
        logical function hit_interface(self, r, t_range, rec)
            import :: hittable_t, ray_t, interval_t, hit_record_t
            class(hittable_t), target, intent(in)    :: self
            type(ray_t),               intent(in)    :: r
            type(interval_t),          intent(in)    :: t_range
            type(hit_record_t),        intent(inout) :: rec
        end function
    end interface
end module
