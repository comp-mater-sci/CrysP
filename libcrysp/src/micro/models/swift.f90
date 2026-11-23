!> Implementation of the isotropic phenomenological SWIFT hardening law.

module swift
    use base_defs
    use crysp_constitutive_model
    use crysp_status
    use crysp_parameters
    use crysp_input
    use conversions
    use crysp_model
    use crysp_isotropic_state

    implicit none

    private
    public:: ConstitutiveModelSwift

    integer, parameter:: STATE_SIZE = 3

    !> Classic isotropic SWIFT hardening model.
    type, extends(ConstitutiveModel):: ConstitutiveModelSwift
        real(DP):: k      !! Scaling factor
        real(DP):: gamma0 !! Initial sum of slip across all slip systems
        real(DP):: n      !! Exponent
    contains
        procedure:: describe => swift_describe
        procedure:: init                   => swift_init                !! Inherited from [[ConstitutiveModel]]
        procedure:: get_crss => swift_get_crss
        procedure:: deform                 => swift_deform              !! Inherited from [[ConstitutiveModel]]
        procedure, nopass:: make_hardening_state => swift_make_state
        procedure:: init_hardening_state => swift_init_state
        procedure:: serialize => swift_serialize
        procedure:: deserialize => swift_deserialize
    end type

contains

    function swift_describe(this) result(desc)
        class(ConstitutiveModelSwift), intent(in):: this
        type(ModelDescriptor):: desc

        desc = this%ConstitutiveModel%describe()
        desc%name = "Swift"
        desc%description = "Swift hardening model."
        desc%inputs = [Input('crss0', &
                             "Critical resolved shear stress on all slip systems in undeformed state.", &
                             INPUT_REAL, &
                             lower_bound = serialize(0._DP)),  &
                       Input('gamma0', &
                              "Pre-existing accumulated slip over all slip systems", &
                              INPUT_REAL, &
                              lower_bound = serialize(0._DP)), &
                       Input('n', &
                             "Hardening exponent", &
                             INPUT_REAL, &
                             lower_bound = serialize(0._DP))]
        desc%model_state = [desc%model_state, &
                            StateDescriptor("k", &
                                            "Scaling factor", &
                                            TYPE_REAL, 0), &
                            StateDescriptor("gammma_0", &
                                            "Pre-existing accumulated slip over all slip systems", &
                                            TYPE_REAL, 0), &
                            StateDescriptor("n", &
                                            "Hardening exponent", &
                                            TYPE_REAL, 0)]
        desc%element_state = [desc%element_state, &
                              StateDescriptor("Total slip", &
                                              "Sum of total slip across all slip systems", &
                                              TYPE_REAL, 0), &
                              StateDescriptor("CRSS", &
                                              "Critical resolved shear stress applied to all slip systems", &
                                              TYPE_REAL, 0)]

    end function

    !> See [[ConstitutiveModel:init]]
    function swift_init(this, miller_indices, params) result(stat)
        class(ConstitutiveModelSwift), intent(inout):: this
        integer, dimension(:,:,:), intent(in):: miller_indices
        type(Parameter), dimension(:), intent(in):: params
        type(Status):: stat

        real(DP):: crss0

        stat = this%ConstitutiveModel%init(miller_indices, params)
        if (failed(stat)) return

        crss0       = params(1)
        this%gamma0 = params(2)
        this%n      = params(3)
        this%k = crss0 / (this%gamma0**this%n)
    end function

    !> See [[ConstitutiveModel:get_crss]]
    function swift_get_crss(this, hard_stat, crss) result(stat)
        class(ConstitutiveModelSwift), intent(in):: this
        class(HardeningState), target, intent(in):: hard_stat
        real(DP), dimension(2, size(this%taylor_coeffs, 2)), intent(out):: crss
        type(Status):: stat

        type(IsotropicState), pointer:: state_ptr

        stat = to_isotropic_state(hard_stat, state_ptr)
        if (failed(stat)) return

        crss = state_ptr%crss
    end function

    !> See [[ConstitutiveModel:deform]]
    function swift_deform(this, state, time, slip_rates) result(stat)
        class(ConstitutiveModelSwift), intent(inout)::               this
        class(HardeningState), target, intent(inout)::               state
        real(DP), intent(in)::                                       time
        real(DP), dimension(size(this%taylor_coeffs, 2)), intent(in):: slip_rates
        type(Status):: stat

        type(IsotropicState), pointer:: state_ptr

        stat = to_isotropic_state(state, state_ptr)
        if (failed(stat)) return

        state_ptr%total_slip = state_ptr%total_slip+sum(abs(slip_rates)) * time

        state_ptr%crss = this%k * (state_ptr%total_slip+this%gamma0)**(this%n)
    end function

    function swift_make_state() result(state)
        class(HardeningState), allocatable:: state

        allocate(IsotropicState::state)
    end function

    !> See [[ConstitutiveModel:init_hardening_state]]
    function swift_init_state(this, state) result(stat)
        class(ConstitutiveModelSwift), intent(in):: this
        class(HardeningState), target, intent(out):: state
        type(Status):: stat

        type(IsotropicState), pointer:: state_ptr

        stat = to_isotropic_state(state, state_ptr)
        if (failed(stat)) return

        state_ptr%crss = this%k * (this%gamma0**this%n)
    end function

    function swift_serialize(this) result(params)
        class(ConstitutiveModelSwift), target, intent(in):: this
        type(Parameter), dimension(:), allocatable:: params

        integer:: offset
        type(Parameter), dimension(:), allocatable:: base

        base = this%ConstitutiveModel%serialize()
        offset = size(base)

        allocate(params(offset+STATE_SIZE))
        params(:offset) = base

        params(offset+1) = this%k
        params(offset+2) = this%gamma0
        params(offset+3) = this%n
    end function

    subroutine swift_deserialize(this, params)
        class(ConstitutiveModelSwift), target, intent(inout):: this
        type(Parameter), dimension(:), intent(in):: params

        integer:: offset

        offset = size(params)-STATE_SIZE
        call this%ConstitutiveModel%deserialize(params(:offset))

        this%k = params(offset+1)
        this%gamma0 = params(offset+2)
        this%n = params(offset+3)
    end subroutine
end module swift
