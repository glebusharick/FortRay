module color_mod
    use :: utils_mod, only: rk
    use :: vec3_mod, only: color_t => vec3_t
    use :: interval_mod, only: interval_t
    implicit none
    private

    public :: write_color

    type(interval_t), parameter :: intensity = interval_t(0.000_rk, 0.999_rk)

contains

    ! converts color value from linear space to gamma one
    function linear_to_gamma(linear_component)
        real(rk), intent(in) :: linear_component
        real(rk) :: linear_to_gamma

        ! use gamma = 2.2, used by the majority of displays
        if (linear_component > 0.0_rk) then
            linear_to_gamma = linear_component ** (1.0_rk / 2.2_rk)
        else
            linear_to_gamma = 0.0_rk
        end if
    end function


    subroutine write_color(pxl_color, unit)
        type(color_t), intent(in) :: pxl_color
        integer, intent(in) :: unit
        integer :: ir, ig, ib

        ! calculate RGB values in range [0..255]
        ir = int(256 * linear_to_gamma(intensity%clamp(pxl_color%x())))
        ig = int(256 * linear_to_gamma(intensity%clamp(pxl_color%y())))
        ib = int(256 * linear_to_gamma(intensity%clamp(pxl_color%z())))

        ! write out pixel color
        write(unit, '(i3,1x,i3,1x,i3)') ir, ig, ib
    end subroutine
end module