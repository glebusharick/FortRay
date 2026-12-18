module camera_mod
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use :: utils_mod,         only: rk, infinity, random_double, degrees_to_radians
    use :: vec3_mod,          only: vec3_t, vec3, unit_vector, random_unit_vector, cross, random_in_unit_disk
    use :: vec3_mod,          only: operator(+), operator(-), operator(*), operator(/)
    use :: color_mod,         only: write_color
    use :: ray_mod,           only: ray_t, ray
    use :: interval_mod,      only: interval
    use :: hittable_list_mod, only: hittable_list_t
    use :: material_mod,      only: hit_record_t
    implicit none
    private

    public :: camera_t

    type :: camera_t
        private
        integer,  public :: unit = output_unit
        real(rk), public :: aspect_ratio      = 1.0_rk
        ! number of sample rays for pixel
        integer,  public :: samples_per_pixel = 10
        integer,  public :: max_depth         = 10
        integer,  public :: image_width       = 200
        integer          :: image_height
        ! vertical field of view (fov)
        real(rk),   public :: vfov = 90.0_rk
        type(vec3_t), public :: lookfrom    ! point camera is looking from
        type(vec3_t), public :: lookat      ! point camera is looking at
        type(vec3_t), public :: vup           ! camera-relative up direction
        real(rk), public :: defocus_angle = 0.0_rk           ! variation angle of rays through each pixel
        real(rk), public :: focus_dist = 10.0_rk             ! distance from camera lookfrom point to plane of perfect focus
        real(rk)         :: pixel_samples_scale
        type(vec3_t) :: center
        ! position of upper left pixel
        type(vec3_t) :: pixel00_loc
        ! corresponding distances between pixels in horizontal (u) and vertical (v) directions
        type(vec3_t) :: pixel_delta_u, pixel_delta_v
        type(vec3_t) :: u, v, w
        type(vec3_t) :: defocus_disk_u                  ! defocus disk horizontal radius
        type(vec3_t) :: defocus_disk_v                  ! defocus disk vertical radius
        type(vec3_t), dimension(:,:), allocatable :: framebuffer
    contains
        private
        procedure, public :: render     => camera_render
        procedure         :: initialize => camera_initialize
        procedure         :: get_ray    => camera_get_ray
        procedure, public :: save_image => camera_save_image
        procedure         :: defocus_disk_sample => camera_defocus_disk_sample
    end type

contains

    subroutine camera_initialize(self)
        class(camera_t), intent(inout) :: self
        real(rk) :: viewport_height             ! height of the 'looking window'
        real(rk) :: viewport_width, h, defocus_radius
        type(vec3_t) :: viewport_u, viewport_v   ! horizontal (u) and vertical (v) vectors
        type(vec3_t) :: viewport_upper_left, to_camera

        self%image_height = max(nint(real(self%image_width, rk) / self%aspect_ratio), 1)

        if (allocated(self%framebuffer)) then
            deallocate(self%framebuffer)
        end if
        allocate(self%framebuffer(self%image_width, self%image_height))

        !! camera and viewport settings
        self%center = self%lookfrom
        to_camera = self%lookfrom - self%lookat    ! from target to camera (opposite to view direction)
        h = tan(degrees_to_radians(self%vfov)/2.0_rk)
        viewport_height = 2.0_rk * h * self%focus_dist
        viewport_width  = viewport_height * (real(self%image_width, rk) / real(self%image_height, rk))
        self%pixel_samples_scale = 1.0_rk / real(max(self%samples_per_pixel, 1), rk)    ! to avoid /0

        ! camera frame orts
        self%w = unit_vector(to_camera)    ! scene is along -w direction
        self%u = unit_vector(cross(self%vup, self%w))
        self%v = cross(self%w, self%u)
        viewport_u = viewport_width * self%u
        viewport_v = viewport_height * (-self%v)

        ! horizontal and vertical delta vectors from pixel to pixel
        self%pixel_delta_u = viewport_u / real(self%image_width, rk)
        self%pixel_delta_v = viewport_v / real(self%image_height, rk)

        ! location of the upper left corner and pixel
        viewport_upper_left = self%center - self%focus_dist*self%w - 0.5_rk * (viewport_u + viewport_v)
        self%pixel00_loc    = viewport_upper_left + 0.5_rk * (self%pixel_delta_u + self%pixel_delta_v)

        ! camera defocus disk orts
        defocus_radius = self%focus_dist * tan(degrees_to_radians(self%defocus_angle/2.0_rk))
        self%defocus_disk_u = self%u * defocus_radius
        self%defocus_disk_v = self%v * defocus_radius
    end subroutine

    subroutine camera_render(self, world)
        class(camera_t), intent(inout) :: self
        type(hittable_list_t), target, intent(in) :: world
        integer :: i, j    ! cycle counters

        ! initialize camera
        call self%initialize()
       
        ! rendering
        !$omp parallel default(none) shared(self, world) private(j)
        do j = 1, self%image_height
            ! parallelize pixel row rendering
            !$omp do schedule(dynamic)
            do i = 1, self%image_width
                block
                    type(vec3_t) :: pixel_color
                    type(ray_t) :: r
                    integer :: sample

                    ! sample pixel with random rays within unit square and get average color
                    pixel_color = vec3(0.0_rk, 0.0_rk, 0.0_rk)    ! black
                    do sample = 1, self%samples_per_pixel
                        r = self%get_ray(i, j)
                        pixel_color = pixel_color + ray_color(r, self%max_depth, world)
                    end do
                    
                    ! save pixel
                    self%framebuffer(i,j) = self%pixel_samples_scale * pixel_color
                end block
            end do
            !$omp end do

            ! progress bar, achar(13) = '\r'
            !$omp single
            write(error_unit, '(a,i3,a)', advance='no') &
                achar(13) // 'Rendering progress: ', j * 100 / self%image_height, '%'
            !$omp end single
        end do
        !$omp end parallel

        ! update progress bar
        write(error_unit, '(a)') achar(13) // 'Rendering progress: done'
    end subroutine


    ! construct a ray originating from the defocus disk and directed at randomly sampled
    ! point around the pixel i, j within unit square
    function camera_get_ray(self, i, j) result(r)
        class(camera_t), intent(in) :: self
        integer, intent(in) :: i, j
        type(ray_t)  :: r
        type(vec3_t) :: offset
        type(vec3_t) :: pixel_sample, ray_origin
        type(vec3_t) :: ray_direction

        offset = sample_square()
        pixel_sample = self%pixel00_loc &
                     + ((real(i - 1, rk) + offset%x()) * self%pixel_delta_u) &
                     + ((real(j - 1, rk) + offset%y()) * self%pixel_delta_v)
        if (self%defocus_angle <= 0.0_rk) then
            ray_origin = self%center
        else
            ray_origin = self%defocus_disk_sample()
        end if
        ray_direction = pixel_sample - ray_origin
        r = ray(ray_origin, ray_direction)
    end function


    subroutine camera_save_image(self)
        class(camera_t), intent(in) :: self
        integer :: i, j

        ! PPM image generation
        ! header of PPM format
        write(self%unit, '(a)') 'P3'
        write(self%unit, '(i0,1x,i0)') self%image_width, self%image_height
        write(self%unit, '(a)') '255' ! color range [0..255]
        ! pixel data
        do j = 1, self%image_height
            do i = 1, self%image_width
                call write_color(self%framebuffer(i,j), self%unit)
            end do
        end do
    end subroutine


    function camera_defocus_disk_sample(self)
        class(camera_t), intent(in) :: self
        type(vec3_t) :: camera_defocus_disk_sample
        type(vec3_t) :: p

        p = random_in_unit_disk()
        camera_defocus_disk_sample = self%center + (p%x() * self%defocus_disk_u) + (p%y() * self%defocus_disk_v)
    end function


    ! returns a vector to a random point in the [-.5,-.5, 0]-[+.5,+.5, 0] unit square
    function sample_square()
        type(vec3_t) :: sample_square

        sample_square = vec3(random_double() - 0.5_rk, random_double() - 0.5_rk, 0.0_rk)
    end function


    recursive function ray_color(r, depth, world) result(rcolor)
        type(ray_t), intent(in) :: r
        integer, intent(in) :: depth
        type(hittable_list_t), target, intent(in) :: world
        type(vec3_t) :: rcolor, attenuation
        type(hit_record_t) :: rec
        type(vec3_t) :: unit_direction
        type(ray_t)  :: scattered

        real(rk)     :: alpha
        type(vec3_t) :: color_top, color_bottom

        ! recursion base (never reached light)
        if (depth <= 0) then
            rcolor = vec3(0.0_rk, 0.0_rk, 0.0_rk)    ! black
            return
        end if

        ! gradient colors
        color_top    = vec3(0.5_rk, 0.7_rk, 1.0_rk)    ! light blue
        color_bottom = vec3(1.0_rk, 1.0_rk, 1.0_rk)    ! white
        ! find if ray hits anything
        !! 0.001 to fix shadow acne, depends on scene scale
        if (world%hit(r, interval(0.001_rk, infinity), rec)) then
            if (rec%mat%scatter(r, rec, attenuation, scattered)) then
                rcolor = attenuation * ray_color(scattered, depth - 1, world)
            else
                rcolor = vec3(0.0_rk, 0.0_rk, 0.0_rk)    ! absorbed
            end if
        else
            ! if ray doesn't intersect anything color the pixel according to the background
            unit_direction = unit_vector(r%direction())
            ! normalization to [0, 1]
            alpha = 0.5_rk * (unit_direction%y() + 1.0_rk)
            ! linear interpolation (linear blend or LERP) of colors
            rcolor = (1.0_rk - alpha) * color_bottom + alpha * color_top
        end if
    end function
end module