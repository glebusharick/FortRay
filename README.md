# FortRay: Ray Tracer in Modern Fortran

A ray tracer (aka Monte Carlo path tracer) implemented in modern Fortran, based on Peter Shirley's ***Ray Tracing*** book series:

* [In One Weekend](https://raytracing.github.io/books/RayTracingInOneWeekend.html)
* [The Next Week](https://raytracing.github.io/books/RayTracingTheNextWeek.html)
* [The Rest of Your Life](https://raytracing.github.io/books/RayTracingTheRestOfYourLife.html)

## Build and run

Building the project requires **gfortran** (13.3.0 or newer) and **fpm** ([Fortran Package Manager](https://fpm.fortran-lang.org/), 0.13 or newer):

```bash
fpm build
fpm run
```

The program writes the rendered image to `image.ppm` in the current directory.
To open .ppm files I used [qView](https://interversehq.com/qview/), to convert to .png - [ImageMagick](https://imagemagick.org/).

## Notes

### In One Weekend

* Fortran has no type aliases, so `vec3_t` type was used instead of both `point3` and `color`.
