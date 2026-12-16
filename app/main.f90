program main
    use, intrinsic :: iso_fortran_env, only: error_unit
    use :: utils_mod, only: rk
    implicit none

    ! image settings
    integer, parameter :: image_width  = 256
    integer, parameter :: image_height = 256

    integer  :: i, j
    integer  :: ir, ig, ib
    real(rk) :: r, g, b
    integer  :: out_unit

    ! PPM image generation
    open(newunit=out_unit, file='image.ppm', status='replace', action='write')

    ! header of PPM P3 format
    write(out_unit, '(a)') 'P3'
    write(out_unit, '(i0,1x,i0)') image_width, image_height
    write(out_unit, '(a)') '255'    ! color range [0..255]

    ! rendering loop
    do j = 1, image_height

        ! progress bar
        write(error_unit, '(a,i3,a)', advance='no') &
            achar(13) // 'Rendering progress: ', j * 100 / image_height, '%'    ! achar(13) = '\r'
        
        do i = 1, image_width
            ! calculate RGB values in range [0..255]
            r = real(i, rk) / image_width
            g = real(j, rk) / image_height
            b = 0.0_rk
            ir = int(255.999_rk * r)
            ig = int(255.999_rk * g)
            ib = int(255.999_rk * b)
            ! write pixel
            write(out_unit, '(i3,1x,i3,1x,i3)') ir, ig, ib
        end do
    end do

    ! update progress bar
    write(error_unit, '(a)') achar(13) // 'Rendering progress: done'
    close(out_unit)
end program
