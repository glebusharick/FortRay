module color_mod
    use :: utils_mod, only: rk
    use :: vec3_mod, only: color_t => vec3_t
    implicit none
    private

    public :: write_color

contains

    subroutine write_color(pxl_color, unit)
        type(color_t), intent(in) :: pxl_color
        integer, intent(in) :: unit
        integer :: ir, ig, ib

        ! calculate RGB values in range [0..255]
        ir = int(255.999_rk * pxl_color%x())
        ig = int(255.999_rk * pxl_color%y())
        ib = int(255.999_rk * pxl_color%z())

        ! write out pixel color
        write(unit, '(i3,1x,i3,1x,i3)') ir, ig, ib
    end subroutine
end module