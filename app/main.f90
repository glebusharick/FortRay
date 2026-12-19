program main
    use, intrinsic :: iso_fortran_env, only: error_unit
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: utils_mod,         only: rk, random_double
    use :: vec3_mod,          only: vec3, vec3_t, operator(-), operator(+), operator(*), random_vector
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

    integer :: a, b
    real(rk) :: choose_mat, fuzz
    type(vec3_t) :: center, offset, albedo

    !! scene set up
    ! 3 spheres
    call world%add(sphere(vec3(0.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, dielectric(1.52_rk)))
    call world%add(sphere(vec3(-4.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, lambertian(vec3(0.4_rk, 0.2_rk, 0.1_rk))))
    call world%add(sphere(vec3(+4.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, metal(vec3(0.7_rk, 0.6_rk, 0.5_rk), 0.0_rk)))
    ! ground sphere
    call world%add(sphere(vec3(0.0_rk, -1000.0_rk, 0.0_rk), 1000.0_rk, lambertian(vec3(0.5_rk, 0.5_rk, 0.5_rk))))

    ! small spheres
    do a = -11, 10
        do b = -11, 10
            choose_mat = random_double()
            center = vec3(real(a, rk) + 0.9_rk * random_double(), 0.2_rk, real(b, rk) + 0.9_rk * random_double())
            offset = center - vec3(4.0_rk, 0.2_rk, 0.0_rk)
            if (offset%length() > 0.9_rk) then
                if (choose_mat < 0.8_rk) then
                    ! diffuse
                    albedo = random_vector() * random_vector()
                    call world%add(sphere(center, 0.2_rk, lambertian(albedo)))
                elseif (choose_mat < 0.95_rk) then
                    ! metal
                    albedo = random_vector(0.5_rk, 1.0_rk)
                    fuzz = random_double(0.0_rk, 0.5_rk)
                    call world%add(sphere(center, 0.2_rk, metal(albedo, fuzz)))
                else
                    ! glass
                    call world%add(sphere(center, 0.2_rk, dielectric(1.52_rk)))
                end if
            end if
        end do
    end do

    ! camera parameters
    cam%aspect_ratio = 16.0_rk / 9.0_rk
    cam%image_width  = 1200
    cam%samples_per_pixel = 500
    cam%max_depth = 50
    cam%vfov = 20.0_rk
    cam%lookfrom = vec3(13.0_rk, 2.0_rk, 3.0_rk)
    cam%lookat = vec3(0.0_rk, 0.0_rk, 0.0_rk)
    cam%vup = vec3(0.0_rk, 1.0_rk, 0.0_rk)
    cam%defocus_angle = 0.6_rk
    cam%focus_dist = 10.0_rk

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
