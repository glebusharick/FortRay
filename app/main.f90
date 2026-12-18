program main
    use, intrinsic :: iso_fortran_env, only: error_unit
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: utils_mod,         only: rk
    use :: vec3_mod,          only: vec3
    use :: hittable_list_mod, only: hittable_list_t
    use :: sphere_mod,        only: sphere
    use :: camera_mod,        only: camera_t
    use :: material_mod,      only: lambertian, metal, dielectric
    implicit none

    ! output image file
    character(*), parameter :: filename = 'image.ppm'

    ! to measure rendering time
    integer(int64) :: start_tick, end_tick, rate
    real(real64)   :: rendering_time

    ! scene
    type(hittable_list_t), target :: world
    type(camera_t) :: cam

    !! scene set up
    ! 3 spheres
    call world%add(sphere(vec3(0.0_rk, 0.0_rk, -1.2_rk), 0.5_rk, lambertian(vec3(0.1_rk, 0.2_rk, 0.5_rk))))
    call world%add(sphere(vec3(-1.0_rk, 0.0_rk, -1.0_rk), 0.5_rk, dielectric(1.52_rk)))              ! glass ball
    call world%add(sphere(vec3(-1.0_rk, 0.0_rk, -1.0_rk), 0.4_rk, dielectric(1.0_rk / 1.52_rk)))     ! air bubble
    call world%add(sphere(vec3(1.0_rk, 0.0_rk, -1.0_rk), 0.5_rk, metal(vec3(0.8_rk, 0.6_rk, 0.2_rk), 1.0_rk)))
    ! ground sphere
    call world%add(sphere(vec3(0.0_rk, -100.5_rk, -1.0_rk), 100.0_rk, lambertian(vec3(0.8_rk, 0.8_rk, 0.0_rk))))

    ! camera parameters
    cam%aspect_ratio = 16.0_rk / 9.0_rk
    cam%image_width  = 400
    cam%samples_per_pixel = 100
    cam%max_depth = 50
    cam%vfov = 20.0_rk
    cam%lookfrom = vec3(-2.0_rk, 2.0_rk, 1.0_rk)
    cam%lookat = vec3(0.0_rk, 0.0_rk, -1.0_rk)
    cam%vup = vec3(0.0_rk, 1.0_rk, 0.0_rk)
    cam%defocus_angle = 10.0_rk
    cam%focus_dist = 3.4_rk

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
