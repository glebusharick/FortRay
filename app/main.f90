program main
    use, intrinsic :: iso_fortran_env, only: error_unit
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: utils_mod,         only: rk, infinity
    use :: vec3_mod,          only: vec3_t, vec3, unit_vector
    use :: vec3_mod,          only: operator(+), operator(-), operator(*), operator(/)
    use :: color_mod,         only: write_color
    use :: ray_mod,           only: ray_t, ray
    use :: interval_mod,      only: interval
    use :: hittable_mod,      only: hit_record_t
    use :: hittable_list_mod, only: hittable_list_t
    use :: sphere_mod,        only: sphere
    implicit none

    integer :: out_unit

    ! to measure rendering time
    integer(int64) :: start_tick, end_tick, rate
    real(real64)   :: rendering_time

    ! image settings
    real(rk), parameter :: aspect_ratio = 16.0_rk / 9.0_rk    ! width / height
    integer, parameter  :: image_width  = 400
    integer, parameter  :: image_height = max(nint(real(image_width, rk) / aspect_ratio), 1)

    ! viewport parameters
    ! height of the 'looking window', arbitrary chosen
    real(rk), parameter :: viewport_height = 2.0_rk
    real(rk), parameter :: viewport_width = viewport_height * (real(image_width, rk) / real(image_height, rk))
   
    type(vec3_t) :: camera_center    ! assume at (0, 0, 0)
    ! distance between camera and viewport center, viewport center is at (0, 0, -focal_length)
    ! arbitrary chosen, scene is in negative z direction
    real(rk), parameter :: focal_length = 1.0_rk
    
    ! position of upper left corner of the viewport
    type(vec3_t) :: viewport_upper_left

    ! position of upper left pixel
    type(vec3_t) :: pixel00_loc
    
    ! horizontal (u) and vertical (v) vectors
    ! to go from upper left corner to bottom right one of the viewport
    type(vec3_t) :: viewport_u, viewport_v
    
    ! corresponding distances between pixels in horizontal (u) and vertical (v) directions
    type(vec3_t) :: pixel_delta_u, pixel_delta_v

    ! scene
    type(hittable_list_t) :: world

    ! cycle counters
    integer :: i, j

    
    ! define necessary vectors and positions

    ! camera is at origin (0, 0, 0)
    camera_center = vec3(0.0_rk, 0.0_rk, 0.0_rk)

    ! vectors across the horizontal (+x) and down the vertical (-y) viewport edges
    viewport_u = vec3(viewport_width, 0.0_rk, 0.0_rk)
    viewport_v = vec3(0.0_rk, -viewport_height, 0.0_rk)

    ! horizontal and vertical delta vectors from pixel to pixel
    pixel_delta_u = viewport_u / real(image_width, rk)
    pixel_delta_v = viewport_v / real(image_height, rk)

    ! location of the upper left corner and pixel
    viewport_upper_left = camera_center + vec3(0.0_rk, 0.0_rk, -focal_length) - 0.5_rk * (viewport_u + viewport_v)
    pixel00_loc         = viewport_upper_left + 0.5_rk * (pixel_delta_u + pixel_delta_v)

    !! scene set up
    ! main sphere
    call world%add(sphere(vec3(0.0_rk, 0.0_rk, -1.0_rk), 0.5_rk))
    ! ground sphere
    call world%add(sphere(vec3(0.0_rk, -100.5_rk, -1.0_rk), 100.0_rk))


    ! PPM image generation
    open(newunit=out_unit, file='image.ppm', status='replace', action='write')

    ! header of PPM P3 format
    write(out_unit, '(a)') 'P3'
    write(out_unit, '(i0,1x,i0)') image_width, image_height
    write(out_unit, '(a)') '255'    ! color range [0..255]

    ! start tick
    call system_clock(start_tick, count_rate=rate)

    ! rendering loop
    do j = 1, image_height
        do i = 1, image_width
            block
                type(vec3_t) :: pixel_center
                type(vec3_t) :: ray_direction
                type(vec3_t) :: pixel_color

                ! calculate pixel color
                pixel_center = pixel00_loc + real(i - 1, rk) * pixel_delta_u + real(j - 1, rk) * pixel_delta_v
                ray_direction = pixel_center - camera_center
                pixel_color = ray_color(ray(camera_center, ray_direction), world)

                ! write out pixel
                call write_color(pixel_color, out_unit)
            end block
        end do

        ! progress bar
        write(error_unit, '(a,i3,a)', advance='no') &
            achar(13) // 'Rendering progress: ', j * 100 / image_height, '%'    ! achar(13) = '\r'
    end do

    ! end tick
    call system_clock(end_tick)

    ! update progress bar
    write(error_unit, '(a)') achar(13) // 'Rendering progress: done'

    ! rendering time
    rendering_time = real(end_tick - start_tick, real64) / real(rate, real64)
    write(error_unit, '(a,f10.3,a)') 'Rendering time: ', rendering_time, ' s'

    close(out_unit)

contains

    function ray_color(r, wrld)
        type(ray_t), intent(in) :: r
        type(hittable_list_t), intent(in) :: wrld
        type(vec3_t) :: ray_color
        type(hit_record_t) :: rec
        type(vec3_t) :: unit_direction

        real(rk)     :: alpha
        type(vec3_t) :: color_top, color_bottom

        ! gradient colors
        color_top    = vec3(0.5_rk, 0.7_rk, 1.0_rk)    ! light blue
        color_bottom = vec3(1.0_rk, 1.0_rk, 1.0_rk)    ! white
        ! find if ray hits anything
        if (wrld%hit(r, interval(0.0_rk, infinity), rec)) then
            ! color according to the normal values, scaled to [0, 1]
            ray_color = 0.5_rk * (rec%normal + vec3(1.0_rk, 1.0_rk, 1.0_rk))
        else
            ! if ray doesn't intersect sphere color the pixel according to the background
            unit_direction = unit_vector(r%direction())
            ! normalization to [0, 1]
            alpha = 0.5_rk * (unit_direction%y() + 1.0_rk)
            ! linear interpolation (linear blend or LERP) of colors
            ray_color = (1.0_rk - alpha) * color_bottom + alpha * color_top
        end if
    end function
end program
