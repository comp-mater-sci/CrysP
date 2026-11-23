module dsh_loop
    use base_defs
    use math_utils
    use dsh
    use crysp_model
    use slip_systems
    use crysp_constitutive_model
    use crysp_parameters
    use crysp_status

    implicit none

    private
    public:: ConstitutiveModelDSHLoop

    !Dislocation substructural hardening (DSH) model assuming slip is carried by dislocation loops with equal slip realized by edge and screw segments.
    type, extends(ConstitutiveModelDSH):: ConstitutiveModelDSHLoop
    contains
        procedure:: describe => dsh_loop_describe
        procedure:: init => dsh_loop_init
    end type

contains
    function dsh_loop_describe(this) result(desc)
        class(ConstitutiveModelDSHLoop), intent(in):: this
        type(ModelDescriptor):: desc

        desc = this%ConstitutiveModelDSH%describe()
        desc%name = "Dislocation Substructural Hardening (loop variant)"
        desc%description = "Physics-based hardening model mapping the movement of (clusters of) dislocations. " // &
                           "First formulated and documented in Bart Peeters's PhD thesis: " // &
                           "'Multiscale modelling of the induced plastic anisotropy in IF steel during sheet forming'. " // &
                           "This variant of the model assumes slip is carried by dislocation loops with equal slip " // &
                           "realized by edge and screw segments."
    end function

    function dsh_loop_init(this, miller_indices, params) result(stat)
        class(ConstitutiveModelDSHLoop), intent(inout):: this
        integer, dimension(:,:,:), intent(in):: miller_indices
        type(Parameter), dimension(:), intent(in):: params
        type(Status):: stat

        integer:: s, i
        real(DP):: normdir(24, 3), &
                   eff(24, 6), &
                   coeff

        normdir = transpose(normalize(BCC24(:,1, :)))

        !Calculate "Wall-effectivity"-matrix
        do s = 1, 24
            do i = 1, 6
                coeff = NormDir(s, :) .dot. CBBnormal(i, :)

                !If coeff is almost +/-1, treat it as 1.
                eff(s, i) = merge(sqrt(1._DP-coeff**2), &
                                  0._DP, &
                                  abs(coeff) < 1-TOLERANCE)
            end do
        end do

        stat = this%init_common(miller_indices, params, eff)
    end function
end module
