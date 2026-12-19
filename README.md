# FortRay: Ray Tracer in Modern Fortran

A ray tracer (aka Monte Carlo path tracer) implemented in modern Fortran, following Peter Shirley's ***Ray Tracing*** book series:

* [In One Weekend](https://raytracing.github.io/books/RayTracingInOneWeekend.html)
* [The Next Week](https://raytracing.github.io/books/RayTracingTheNextWeek.html) (WIP)
* [The Rest of Your Life](https://raytracing.github.io/books/RayTracingTheRestOfYourLife.html)

## Build and run

Building the project requires **gfortran** (13.3.0 or newer) and **fpm** ([Fortran Package Manager](https://fpm.fortran-lang.org/), 0.13 or newer):

```bash
# Linux, macOS, or Git Bash (Windows)
export OMP_NUM_THREADS=8    # adjust to your machine or skip
fpm run
```

or, to keep executable only:

```bash
# Linux, macOS, or Git Bash (Windows)
export OMP_NUM_THREADS=8    # adjust to your machine or skip
fpm install --prefix "$PWD" --bindir bin
fpm clean --all
bin/raytracer
```

The program writes the rendered image to `image.ppm` in the current directory.
To open .ppm files I used [qView](https://interversehq.com/qview/), to convert to .png - [ImageMagick](https://imagemagick.org/).

## Notes

### In One Weekend

* Fortran has no type aliases, so `vec3_t` type was used instead of both `point3` and `color` class aliases.
* Fortran doesn't support arrays of pointers, so a common trick of wrapping a class(*) pointer (or a polymorphic object) in a helper type was used:

```fortran
type :: hittable_item_t
    class(hittable_t), allocatable :: obj
end type

type :: hittable_list_t
    type(hittable_item_t), dimension(:), allocatable :: objects
end type
```

* For gamma correction, a value of `2.2` (instead of `2` in the book) was used, as it's [the most common](https://en.wikipedia.org/wiki/Gamma_correction) value in displays.

* Rendering was parallelized with OpenMP. Pixel colors were stored in a framebuffer and written to the file once rendering was done:

```fortran
!$omp parallel default(none) shared(self, world) private(j)
do j = 1, self%image_height
    !$omp do schedule(dynamic)
    do i = 1, self%image_width
        ...
    end do
    !$omp end do
end do
!$omp end parallel
```

* Type `hit_record_t` was moved from `hittable_mod` to `material_mod` to solve a circular dependency.
* Materials are owned by objects in the scene, not shared (`shared_ptr` in the book).
* Also implemented [Fresnel equations](https://en.wikipedia.org/wiki/Fresnel_equations) for comparison with Schlick approximation (switch `use_schlick` constant off in `material_mod`). They give a brighter rim on the glass ball, which also picks up colors from the opposite side:

| Schlick approximation                               | Exact Fresnel                                       |
|:---------------------------------------------------:|:---------------------------------------------------:|
| ![Schlick](images/15_hollow_glass_ball_schlick.png) | ![Fresnel](images/16_hollow_glass_ball_fresnel.png) |

* Final scene rendering (1200x675, SPP 10, max depth 50, serial) took 52-54 s on my machine (i9-10900K), which is ca. 1.6x slower than the reference C++ implementation from the book (both compiled with `-O3 -march=native -ffast-math` flags). This is probably due to the overhead of polymorphic `hit` calls. Rendering of the final scene with SPP 500 took 5 min on 20 threads.

![Book 1 cover](images/22_book_cover_1_fresnel_w1200_spp500_d50.png)

### The Next Week

* Motion blur was straightforward to implement. In the book, the spheres move linearly, while a really bouncing ball moves along a parabola and slows down near the top. So I also tried parabolic motion, with the ball reaching the top at t = 1, by mapping time t in [0, 1) to t(2 − t):

```fortran
! uniform
current_center = self%center%at(r%time())
! parabolic
current_center = self%center%at(r%time() * (2.0_rk - r%time()))
```

| Uniform motion                             | Parabolic motion                                       |
|:------------------------------------------:|:------------------------------------------------------:|
| ![Uniform](images/23_bouncing_spheres.png) | ![Parabolic](images/24_bouncing_spheres_parabolic.png) |
