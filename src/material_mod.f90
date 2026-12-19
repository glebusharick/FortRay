module material_mod
    use :: utils_mod, only: rk, random_double
    use :: vec3_mod,  only: dot, reflect, refract, random_unit_vector, unit_vector
    use :: vec3_mod,  only: vec3_t, vec3, operator(-), operator(+), operator(*)
    use :: ray_mod,   only: ray_t, ray
    implicit none
    private

    public :: material_t, hit_record_t
    public :: lambertian_t, lambertian, metal_t, metal, dielectric_t, dielectric

    ! parameter to switch between Schlick and Fresnel reflectance
    logical, parameter :: use_schlick = .false.

    type, abstract :: material_t
    contains
        private
        procedure(scatter_interface), deferred, public :: scatter
    end type

    type :: hit_record_t
        type(vec3_t) :: p    ! hit point
        real(rk)     :: t    ! ray parameter at hit
        type(vec3_t) :: normal
        logical      :: front_face
        class(material_t), pointer :: mat => null()
    contains
        procedure :: set_face_normal
    end type

    abstract interface
        function scatter_interface(self, r_in, rec, attenuation, scattered) result(is_scattered)
            import :: rk, material_t, ray_t, hit_record_t, vec3_t
            class(material_t),  intent(in)  :: self
            type(ray_t),        intent(in)  :: r_in
            type(hit_record_t), intent(in)  :: rec
            type(vec3_t),       intent(out) :: attenuation
            type(ray_t),        intent(out) :: scattered
            logical :: is_scattered
        end function
    end interface

    type, extends(material_t) :: lambertian_t
        private
        type(vec3_t) :: albedo    ! essentially color
    contains
        private
        procedure, public :: scatter => scatter_lambertian
    end type

    interface lambertian
        module procedure :: make_lambertian
    end interface

    type, extends(material_t) :: metal_t
        private
        type(vec3_t) :: albedo
        real(rk)     :: fuzz
    contains
        private
        procedure, public :: scatter => scatter_metal
    end type

    interface metal
        module procedure :: make_metal
    end interface

    type, extends(material_t) :: dielectric_t
        private
        real(rk) :: refraction_index    ! eta_material / eta_outside
    contains
        private
        procedure, public :: scatter => scatter_dielectric
    end type

    interface dielectric
        module procedure :: make_dielectric
    end interface

contains

    pure subroutine set_face_normal(self, r, outward_normal)
        class(hit_record_t), intent(inout) :: self
        type(ray_t),         intent(in)    :: r
        type(vec3_t),        intent(in)    :: outward_normal    ! must be of unit length

        ! surface normal points always against the ray (angle > 90°)
        self%front_face = dot(r%direction(), outward_normal) < 0.0_rk
        if (self%front_face) then
            ! ray is outside the object
            self%normal = outward_normal
        else
            ! ray is inside the object
            self%normal = -outward_normal
        end if
    end subroutine


    function make_lambertian(albedo) result(mat)
        type(vec3_t), intent(in) :: albedo
        type(lambertian_t) :: mat

        mat%albedo = albedo
    end function


    function scatter_lambertian(self, r_in, rec, attenuation, scattered) result(is_scattered)
        class(lambertian_t), intent(in)  :: self
        type(ray_t),         intent(in)  :: r_in
        type(hit_record_t),  intent(in)  :: rec
        type(vec3_t),        intent(out) :: attenuation
        type(ray_t),         intent(out) :: scattered
        logical      :: is_scattered
        type(vec3_t) :: scatter_direction

        ! to avoid warning about dummy argument
        associate(unused => r_in)
        end associate

        ! Lambertian reflection (proportional to cos(theta), theta - angle to normal)
        scatter_direction = rec%normal + random_unit_vector()
        ! check for degeneracy of scatter direction
        if (scatter_direction%near_zero()) scatter_direction = rec%normal

        scattered = ray(rec%p, scatter_direction, r_in%time())
        attenuation = self%albedo
        is_scattered = .true.
    end function


    function make_metal(albedo, fuzz) result(mat)
        type(vec3_t), intent(in) :: albedo
        real(rk), intent(in)     :: fuzz
        type(metal_t) :: mat

        mat%albedo = albedo
        mat%fuzz   = min(max(fuzz, 0.0_rk), 1.0_rk)
    end function


    function scatter_metal(self, r_in, rec, attenuation, scattered) result(is_scattered)
        class(metal_t),     intent(in)  :: self
        type(ray_t),        intent(in)  :: r_in
        type(hit_record_t), intent(in)  :: rec
        type(vec3_t),       intent(out) :: attenuation
        type(ray_t),        intent(out) :: scattered
        logical      :: is_scattered
        type(vec3_t) :: reflected

        ! metal/mirror reflection
        reflected = reflect(r_in%direction(), rec%normal)
        ! apply fuzziness
        reflected = unit_vector(reflected) + (self%fuzz * random_unit_vector())

        scattered = ray(rec%p, reflected, r_in%time())
        attenuation = self%albedo
        ! scatter only if above the surface
        is_scattered = dot(reflected, rec%normal) > 0
    end function


    function make_dielectric(refraction_index) result(mat)
        real(rk), intent(in) :: refraction_index
        type(dielectric_t) :: mat

        mat%refraction_index = refraction_index
    end function


    function scatter_dielectric(self, r_in, rec, attenuation, scattered) result(is_scattered)
        class(dielectric_t), intent(in)  :: self
        type(ray_t),         intent(in)  :: r_in
        type(hit_record_t),  intent(in)  :: rec
        type(vec3_t),        intent(out) :: attenuation
        type(ray_t),         intent(out) :: scattered
        logical      :: is_scattered
        type(vec3_t) :: unit_direction, direction
        real(rk)     :: refr_ind, sin_theta, cos_theta, reflect_lvl, reflectance
        logical      :: cannot_refract

        attenuation = vec3(1.0_rk, 1.0_rk, 1.0_rk)    ! colorless non-absorbing material, like glass
        refr_ind = merge(1.0_rk/self%refraction_index, self%refraction_index, rec%front_face)
        unit_direction = unit_vector(r_in%direction())

        cos_theta = min(dot(-unit_direction, rec%normal), 1.0_rk)
        sin_theta = sqrt(1.0_rk - cos_theta*cos_theta)

        cannot_refract = refr_ind * sin_theta > 1.0_rk    ! total internal reflection

        reflect_lvl = random_double()
        ! choose reflectance formula
        if (use_schlick) then
            reflectance = reflectance_schlick(cos_theta, refr_ind)
        else
            reflectance = reflectance_fresnel(cos_theta, refr_ind)
        end if

        if (cannot_refract .or. reflectance > reflect_lvl) then
            direction = reflect(unit_direction, rec%normal)
        else
            direction = refract(unit_direction, rec%normal, refr_ind)
        end if

        scattered = ray(rec%p, direction, r_in%time())
        is_scattered = .true.
    end function


    pure function reflectance_schlick(cosine, refr_ind) result(reflectance)
        ! Schlick's approximation for reflectance
        real(rk), intent(in) :: cosine, refr_ind
        real(rk) :: reflectance, r0

        r0 = (1.0_rk - refr_ind) / (1.0_rk + refr_ind)
        r0 = r0 * r0
        reflectance = r0 + (1.0_rk - r0) * (1.0_rk - cosine)**5
    end function


    pure function reflectance_fresnel(cos_i, refr_ind) result(reff)
        ! Fresnel reflectance coefficient, refr_ind = eta_i / eta_t
        real(rk), intent(in) :: cos_i, refr_ind
        real(rk) :: reff, sin2_t, cos_t, rs, rp

        sin2_t = refr_ind*refr_ind * (1.0_rk - cos_i*cos_i)    ! Snell's law
        if (sin2_t >= 1.0_rk) then
            ! total internal reflection, cos_t not defined
            reff = 1.0_rk
        else
            cos_t = sqrt(1.0_rk - sin2_t)
            rs = (refr_ind * cos_i - cos_t) / (refr_ind * cos_i + cos_t)
            rp = (refr_ind * cos_t - cos_i) / (refr_ind * cos_t + cos_i)
            reff = 0.5_rk * (rs*rs + rp*rp)
        end if
    end function
end module
