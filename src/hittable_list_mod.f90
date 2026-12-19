module hittable_list_mod
    use :: utils_mod,    only: rk
    use :: interval_mod, only: interval_t, interval
    use :: ray_mod,      only: ray_t
    use :: hittable_mod, only: hittable_t
    use :: material_mod, only: hit_record_t
    implicit none
    private

    public :: hittable_list_t

    ! helper wrapper type
    type :: hittable_item_t
        private
        class(hittable_t), allocatable :: obj
    end type

    type :: hittable_list_t
        private
        type(hittable_item_t), dimension(:), allocatable :: objects
    contains
        procedure :: add   => add_list
        procedure :: clear => clear_list
        procedure :: hit   => hit_list
    end type

contains

    subroutine clear_list(self)
        class(hittable_list_t), intent(inout) :: self

        if (allocated(self%objects)) deallocate(self%objects)
    end subroutine


    subroutine add_list(self, object)
        class(hittable_list_t), intent(inout) :: self
        class(hittable_t),      intent(in)    :: object
        type(hittable_item_t), dimension(:), allocatable :: temp
        integer :: nobj, i

        ! every addition reallocates new array
        ! not optimal, but good enough for scene creation (happens only once)
        nobj = 0
        if (allocated(self%objects)) nobj = size(self%objects)
        allocate(temp(nobj + 1))
        do i = 1, nobj
            call move_alloc(self%objects(i)%obj, temp(i)%obj)
        end do
        allocate(temp(nobj + 1)%obj, source=object)
        call move_alloc(temp, self%objects)
    end subroutine


    function hit_list(self, r, t_range, rec) result(hit_anything)
        class(hittable_list_t), target, intent(in)    :: self
        type(ray_t),                    intent(in)    :: r
        type(interval_t),               intent(in)    :: t_range
        type(hit_record_t),             intent(inout) :: rec
        logical :: hit_anything

        type(hit_record_t) :: temp_rec
        real(rk) :: closest_so_far
        integer  :: i

        hit_anything = .false.
        closest_so_far = t_range%max

        ! empty scene
        if (.not. allocated(self%objects)) return

        ! check hit with every object, updating hit record with the closest hit
        do i = 1, size(self%objects)
            if (self%objects(i)%obj%hit(r, interval(t_range%min, closest_so_far), temp_rec)) then
                hit_anything = .true.
                closest_so_far = temp_rec%t
                rec = temp_rec
            end if
        end do
    end function
end module
