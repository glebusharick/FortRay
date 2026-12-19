program main
    use, intrinsic :: iso_fortran_env, only: error_unit
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: camera_mod,        only: camera_t
    use :: hittable_list_mod, only: hittable_list_t
    use :: scenes_mod,        only: setup_book1_cover, &
                                    setup_bouncing_spheres
    implicit none

    ! output image file
    character(*), parameter :: filename = 'image.ppm'

    ! to measure rendering time
    integer(int64) :: start_tick, end_tick, rate
    real(real64)   :: rendering_time

    type(camera_t) :: cam
    type(hittable_list_t), target :: world

    ! make scene
    select case (2)
    case (1)
        call setup_book1_cover(cam, world)
    case (2)
        call setup_bouncing_spheres(cam, world)
    case default
        call setup_book1_cover(cam, world)
    end select

    !TODO command line arg parser
    cam%image_width       = 800
    cam%samples_per_pixel = 500

    ! render
    call system_clock(start_tick, count_rate=rate)
    call cam%render(world)
    call system_clock(end_tick)

    ! rendering time
    rendering_time = real(end_tick - start_tick, real64) / real(rate, real64)
    write(error_unit, '(a,f10.3,a)') 'Rendering time: ', rendering_time, ' s'

    ! output file
    open(newunit=cam%unit, file=filename, status='replace', action='write')
    call cam%save_image()
    write(error_unit, '(a)') 'Image saved to ' // filename
    close(cam%unit)
end program
