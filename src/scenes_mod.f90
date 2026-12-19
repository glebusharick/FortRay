module scenes_mod
    use :: utils_mod,         only: rk, random_double
    use :: vec3_mod,          only: vec3, vec3_t, operator(-), operator(+), operator(*), random_vector
    use :: hittable_list_mod, only: hittable_list_t
    use :: sphere_mod,        only: sphere
    use :: camera_mod,        only: camera_t
    use :: material_mod,      only: lambertian, metal, dielectric
    implicit none
    private

    public :: setup_book1_cover, setup_bouncing_spheres

contains

    subroutine setup_book1_cover(camera, world)
        type(camera_t),        intent(out) :: camera
        type(hittable_list_t), intent(out) :: world

        integer      :: a, b
        real(rk)     :: choose_mat, fuzz
        type(vec3_t) :: center, offset, albedo

        ! camera set up
        camera%aspect_ratio      = 16.0_rk / 9.0_rk
        camera%image_width       = 1200
        camera%samples_per_pixel = 500
        camera%max_depth         = 50
        camera%vfov              = 20.0_rk
        camera%lookfrom          = vec3(13.0_rk, 2.0_rk, 3.0_rk)
        camera%lookat            = vec3( 0.0_rk, 0.0_rk, 0.0_rk)
        camera%vup               = vec3( 0.0_rk, 1.0_rk, 0.0_rk)
        camera%defocus_angle     = 0.6_rk
        camera%focus_dist        = 10.0_rk

        ! scene set up
        call world%add(sphere(vec3( 0.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, dielectric(1.52_rk)))
        call world%add(sphere(vec3(-4.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, lambertian(vec3(0.4_rk, 0.2_rk, 0.1_rk))))
        call world%add(sphere(vec3( 4.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, metal(vec3(0.7_rk, 0.6_rk, 0.5_rk), 0.0_rk)))
        call world%add(sphere(vec3( 0.0_rk, -1000.0_rk, 0.0_rk), 1000.0_rk, lambertian(vec3(0.5_rk, 0.5_rk, 0.5_rk))))

        ! small spheres
        do a = -11, 10
            do b = -11, 10
                choose_mat = random_double()
                center = vec3(real(a, rk) + 0.9_rk * random_double(), &
                              0.2_rk, &
                              real(b, rk) + 0.9_rk * random_double())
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
    end subroutine


    subroutine setup_bouncing_spheres(camera, world)
        type(camera_t),        intent(out) :: camera
        type(hittable_list_t), intent(out) :: world

        integer      :: a, b
        real(rk)     :: choose_mat, fuzz
        type(vec3_t) :: center, center2, offset, albedo

        ! camera set up
        camera%aspect_ratio      = 16.0_rk / 9.0_rk
        camera%image_width       = 400
        camera%samples_per_pixel = 100
        camera%max_depth         = 50
        camera%vfov              = 20.0_rk
        camera%lookfrom          = vec3(13.0_rk, 2.0_rk, 3.0_rk)
        camera%lookat            = vec3( 0.0_rk, 0.0_rk, 0.0_rk)
        camera%vup               = vec3( 0.0_rk, 1.0_rk, 0.0_rk)
        camera%defocus_angle     = 0.6_rk
        camera%focus_dist        = 10.0_rk

        ! scene set up
        call world%add(sphere(vec3( 0.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, dielectric(1.52_rk)))
        call world%add(sphere(vec3(-4.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, lambertian(vec3(0.4_rk, 0.2_rk, 0.1_rk))))
        call world%add(sphere(vec3( 4.0_rk, 1.0_rk, 0.0_rk), 1.0_rk, metal(vec3(0.7_rk, 0.6_rk, 0.5_rk), 0.0_rk)))
        call world%add(sphere(vec3( 0.0_rk, -1000.0_rk, 0.0_rk), 1000.0_rk, lambertian(vec3(0.5_rk, 0.5_rk, 0.5_rk))))

        ! small spheres
        do a = -11, 10
            do b = -11, 10
                choose_mat = random_double()
                center = vec3(real(a, rk) + 0.9_rk * random_double(), &
                              0.2_rk, &
                              real(b, rk) + 0.9_rk * random_double())
                offset = center - vec3(4.0_rk, 0.2_rk, 0.0_rk)
                if (offset%length() > 0.9_rk) then
                    if (choose_mat < 0.8_rk) then
                        ! diffuse
                        albedo = random_vector() * random_vector()
                        ! vertical move by up to 0.5 (2.5 radii)
                        center2 = center + vec3(0.0_rk, random_double(0.0_rk, 0.5_rk), 0.0_rk)
                        call world%add(sphere(center, center2, 0.2_rk, lambertian(albedo)))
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
    end subroutine
end module