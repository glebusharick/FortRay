program main
    use, intrinsic :: iso_fortran_env, only: error_unit
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: utils_mod,         only: rk
    use :: vec3_mod,          only: vec3
    use :: hittable_list_mod, only: hittable_list_t
    use :: sphere_mod,        only: sphere
    use :: camera_mod,        only: camera_t
    implicit none

    ! to measure rendering time
    integer(int64) :: start_tick, end_tick, rate
    real(real64)   :: rendering_time

    ! scene
    type(hittable_list_t) :: world
    type(camera_t) :: cam

    !! scene set up
    ! main sphere
    call world%add(sphere(vec3(0.0_rk, 0.0_rk, -1.0_rk), 0.5_rk))
    ! ground sphere
    call world%add(sphere(vec3(0.0_rk, -100.5_rk, -1.0_rk), 100.0_rk))

    ! camera parameters
    cam%aspect_ratio = 16.0_rk / 9.0_rk
    cam%image_width  = 400
    cam%samples_per_pixel = 100
    cam%max_depth = 50

    ! output file
    open(newunit=cam%unit, file='image.ppm', status='replace', action='write')

    ! render
    call system_clock(start_tick, count_rate=rate)
    call cam%render(world)
    call system_clock(end_tick)

    ! rendering time
    rendering_time = real(end_tick - start_tick, real64) / real(rate, real64)
    write(error_unit, '(a,f10.3,a)') 'Rendering time: ', rendering_time, ' s'

    close(cam%unit)
end program
