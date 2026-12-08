!> This module implements a two-stage isotropic Voce hardening law.

module voce
    use base_defs, only: dp
    use crysp_constitutive_model
    use crysp_status
    use crysp_parameters
    use crysp_input
    use conversions
    use crysp_model
    use crysp_isotropic_state

    implicit none

    private
    public:: ConstitutiveModelVoce

    integer, parameter:: STATE_SIZE = 7 !! transition_slip + 3 per stage

    !> Type wrapping parameters associated to a particular stage of the Voce hardening law.
    type:: Stage
        real(DP):: TS !! Saturation flow stress
        real(DP):: T1 !! Initial flow stress
        real(DP):: TH !! Initial hardening rate
    end type

    !> Voce hardening model
    type, extends(ConstitutiveModel):: ConstitutiveModelVoce
        real(DP)   ::  transition_slip = 0._DP !! Value for total slip at which to transition from stage 1 to stage 2.
        type(Stage), dimension(2):: stages
    contains
        procedure:: describe => voce_describe
        procedure:: init                    => voce_init                    !! Inherited from [[ConstitutiveModel]]
        procedure:: get_crss => voce_get_crss
        procedure:: deform                  => voce_deform                  !! Inherited from [[ConstitutiveModel]]
        procedure, nopass:: make_hardening_state => voce_make_state
        procedure:: init_hardening_state => voce_init_state
        procedure:: serialize => voce_serialize
        procedure:: deserialize => voce_deserialize
    end type

contains

    function voce_describe(this) result(desc)
        class(ConstitutiveModelVoce), intent(in):: this
        type(ModelDescriptor):: desc

        desc = this%ConstitutiveModel%describe()
        desc%name = "Voce"
        desc%description = "2-stage Voce hardening law. Can also be used as single-stage by setting the stage 1 saturation CRSS equal to the stage 2 initial CRSS."
        desc%inputs = [Input("Initial CRSS", &
                             "Critical resolved shear stress on all slip systems before deformation", &
                             INPUT_REAL, &
                             lower_bound=serialize(0._DP), &
                             upper_bound=serialize("TIIIS")), &
                       Input("Stage 1 saturation CRSS", &
                             "Maximum critical resolved shear stress on the slip systems in the first hardening stage.", &
                             INPUT_REAL, &
                             upper_bound=serialize("TIVS"), &
                             upper_bound_inclusive=.true.), &
                       Input('Saturation CRSS',  &
                             "Maximum critical resolved shear stress the slip systems can reach.", &
                             INPUT_REAL, &
                             lower_bound=serialize("TIIIS"), &
                             lower_bound_inclusive=.true.), &
                       Input("Initial hardening rate", &
                              type=INPUT_REAL), &
                       Input('Transition hardening rate', &
                             "Hardening rate at which to transition between stage 1 and stage 2.", &
                             INPUT_REAL, &
                             lower_bound=serialize(0._DP), &
                             upper_bound=serialize("THIII1"))]
       desc%model_state = [desc%model_state, &
                           StateDescriptor("Transition slip", &
                                           "Total accumulated slip at which the hardening regime transitions between stage 1 and 2.", &
                                           TYPE_REAL, 0), &
                           StateDescriptor("Stage 1 saturation CRSS", &
                                           "Maximum critical resolved shear stress for all systems at stage 1.", &
                                           TYPE_REAL, 0), &
                           StateDescriptor("Stage 1 initial CRSS", &
                                           "Critcal resolved shear stress for all systems in undeformed state.", &
                                           TYPE_REAL, 0), &
                           StateDescriptor("Stage 1 initial hardening rate", &
                                           "Initial hardening rate for all systems.", &
                                           TYPE_REAL, 0), &
                           StateDescriptor("Stage 2 saturation CRSS", &
                                           "Maximum critical resolved shear stress for all systems.", &
                                           TYPE_REAL, 0), &
                           StateDescriptor("Stage 2 initial CRSS", &
                                           "Critcal resolved shear stress for all systems at the transition between stage 1 and 2.", &
                                           TYPE_REAL, 0), &
                           StateDescriptor("Stage 2 initial hardening rate", &
                                           "Hardening rate for all systems at the transition between stage 1 and 2.", &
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
    function voce_init(this, miller_indices, params) result(stat)
        class(ConstitutiveModelVoce), intent(inout):: this
        integer, dimension(:,:,:), intent(in):: miller_indices
        type(Parameter), dimension(:), intent(in):: params
        type(Status):: stat

        !Local variables
        real(DP):: THT, &
                   ETA, &
                   TAUT, &
                   THIII1

        stat = this%ConstitutiveModel%init(miller_indices, params)
        if (failed(stat)) return

        !Parse the hardening parameters
        this%stages(1)%T1 = params(1)
        this%stages(1)%TS = params(2)
        this%stages(2)%TS = params(3)
        THIII1          = params(4)
        THT             = params(5)

        this%stages(1)%TH = THIII1 / (1.D0-this%stages(1)%T1/this%stages(1)%TS)
        ETA = THT/this%stages(1)%TH
        this%transition_slip = -this%stages(1)%TS*log(ETA*this%stages(1)%TS / (this%stages(1)%TS-this%stages(1)%T1)) / this%stages(1)%TH
        TAUT = this%stages(1)%TS - (this%stages(1)%TS-this%stages(1)%T1) * exp(-this%stages(1)%TH*this%transition_slip/this%stages(1)%TS)
        this%stages(2)%TH = THT / (1.D0-TAUT/this%stages(2)%TS)
        this%stages(2)%T1 = this%stages(2)%TS + (TAUT-this%stages(2)%TS) * exp(this%stages(2)%TH*this%transition_slip/this%stages(2)%TS)
    end function

    !> See [[ConstitutiveModel:get_crss]]
    function voce_get_crss(this, hard_stat, crss) result(stat)
        class(ConstitutiveModelVoce), intent(in):: this
        class(HardeningState), target, intent(in):: hard_stat
        real(DP), dimension(2, size(this%taylor_coeffs, 2)), intent(out):: crss
        type(Status):: stat

        type(IsotropicState), pointer:: state_ptr

        stat = to_isotropic_state(hard_stat, state_ptr)
        if (failed(stat)) return

        crss = state_ptr%crss
    end function

    !> See [[ConstitutiveModel:deform]]
    function voce_deform(this, state, time, slip_rates) result(stat)
        class(ConstitutiveModelVoce),  intent(inout):: this
        class(HardeningState), target, intent(inout):: state
        real(DP),                      intent(in)::    time
        real(DP), dimension(size(this%taylor_coeffs, 2)), intent(in)::    slip_rates
        type(Status):: stat

        type(Stage):: current_stage          !Current stage in the Voce hardening process
        type(IsotropicState), pointer:: state_ptr !Pointer to hardening_state of type VoceState for easy access to model-specific fields

        stat = to_isotropic_state(state, state_ptr)
        if (failed(stat)) return


        state_ptr%total_slip = state_ptr%total_slip+sum(abs(slip_rates)) * time

        current_stage = merge(this%stages(1), &
                              this%stages(2), &
                              state_ptr%total_slip <= this%transition_slip)

        state_ptr%crss = current_stage%TS - (current_stage%TS-current_stage%T1) * exp(-current_stage%TH*state_ptr%total_slip/current_stage%TS)
    end function

    function voce_make_state() result(state)
        class(HardeningState), allocatable:: state

        allocate(IsotropicState::state)
    end function

    !> See [[ConstitutiveModel:init_hardening_state]]
    function voce_init_state(this, state) result(stat)
        class(ConstitutiveModelVoce), intent(in):: this
        class(HardeningState), target, intent(out):: state
        type(Status):: stat

        type(IsotropicState), pointer:: state_ptr

        stat = to_isotropic_state(state, state_ptr)
        if (failed(stat)) return

        state_ptr%crss = this%stages(1)%T1
    end function

    function voce_serialize(this) result(params)
        class(ConstitutiveModelVoce), target, intent(in):: this
        type(Parameter), dimension(:), allocatable:: params

        integer:: i, &
                  offset
        type(Parameter), dimension(:), allocatable:: base

        base = this%ConstitutiveModel%serialize()
        offset = size(base)

        allocate(params(offset+STATE_SIZE))
        params(:offset) = base

        params(offset+1) = this%transition_slip
        offset = offset+1
        do i=1,2
            params(offset+1) = this%stages(i)%TS
            params(offset+2) = this%stages(i)%T1
            params(offset+3) = this%stages(i)%TH
            offset = offset + 3
        end do
    end function

    subroutine voce_deserialize(this, params)
        class(ConstitutiveModelVoce), target, intent(inout):: this
        type(Parameter), dimension(:), intent(in):: params

        integer:: i, &
                  offset

        offset = size(params)-STATE_SIZE
        call this%ConstitutiveModel%deserialize(params(:offset))

        this%transition_slip = params(offset+1)
        offset = offset+1
        do i=1,2
            this%stages(i)%TS = params(offset+1)
            this%stages(i)%T1 = params(offset+2)
            this%stages(i)%TH = params(offset+3)
            offset = offset + 3
        end do
    end subroutine
end module voce
