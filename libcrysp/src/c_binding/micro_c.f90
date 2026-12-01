module crysp_micro_c
    use iso_c_binding
    use crysp_utils_c
    use crysp_micro
    use crysp_constitutive_model
    use crysp_grain
    use conversions, only: euler_to_rotation_matrix, rotation_matrix_to_euler

    implicit none

    !> C-compatible counterpart of [[SlipSystemDescriptor]].
    type, bind(C):: SlipSystemDescriptor_C
        integer(C_INT):: id
        character(C_CHAR), dimension(NAME_LEN):: name
        character(C_CHAR), dimension(DESC_LEN):: description
    end type

    !> C-compatible counterpart of [[HardeningState]]. `params` holds the state added by the concrete hardening state, as produced
    !> by its `serialize`.
    type, bind(C):: HardeningState_C
        integer(C_INT):: n_params
        type(C_PTR):: params !! n_params * type(Parameter_C)
    end type

    !> C-compatible counterpart of [[Grain]]. `phase` points into the material's C-side phase list, as [[Grain]] points to its
    !> [[Phase]].
    type, bind(C):: Grain_C
        type(C_PTR):: phase !! type(Phase_C).
        real(C_DOUBLE), dimension(3):: orientation !! Euler angles in Bunge convention
                                                   !! Slight cheat because on the Fortran side we store rotation matrices instead.
                                                   !! However, for callers, Euler angles are more useful and we need to doa full
                                                   !! conversion step for C callers anyway.
        real(C_DOUBLE):: stress_increment
        type(HardeningState_C):: hardening_state
    end type

    !> C-compatible counterpart of [[PhaseData]].
    type, bind(C):: PhaseData_C
        type(ModelData_C):: model
        integer(C_INT):: deformation_mechanism
        integer(C_INT):: n_orientations
        type(C_PTR):: orientations  !! n_orientations * real(C_DOUBLE) * 3
    end type


    !> C-compatible counterpart of [[Phase]]. `hardening_model_state` holds the model ID and the state specific to the
    !> concrete model, as produced by its `serialize`. The Taylor and spin coefficients are not stored: they are rebuilt from
    !> `deformation_mechanism` on conversion back.
    type, bind(C):: Phase_C
        integer(C_INT):: deformation_mechanism !!Little cheat because C interface deviates from Fortran interface here. Useful
                                               !!because it reduces data size and the deformation_mechanism ID is more informative that the full coefficient matrices to
                                               !!callers. Ideally, a Fortran wrapper interface type should be provided as well that mirrors this C binding but that is
                                               !!deemed overkill at the moment.
        type(ModelData_C):: hardening_model_state
    end type

    !> See [[crysp_utils_c]].
    interface assignment(=)
        module procedure phase_data_from_c, &
                         phase_to_c, phase_from_c, &
                         hard_stat_to_c, hard_stat_from_c, &
                         grain_to_c, grain_from_c, &
                         slip_system_descriptor_to_c
    end interface

    !> See [[crysp_utils_c:destroy]].
    interface destroy
        module procedure hard_stat_c_destroy, &
                         grain_c_destroy, &
                         phase_data_c_destroy, &
                         phase_c_destroy
    end interface
contains

    !> Convert a slip system descriptor to its C-compatible counterpart. Strings are truncated to fit.
    subroutine slip_system_descriptor_to_c(desc_c, desc)
        type(SlipSystemDescriptor_C), intent(out):: desc_c
        type(SlipSystemDescriptor), intent(in):: desc

        desc_c%id = int(desc%id, C_INT)
        desc_c%name = string_to_chars(desc%name, size(desc_c%name))
        desc_c%description = string_to_chars(desc%description, size(desc_c%description))
    end subroutine

    !> Convert a grain to its C-compatible counterpart. The phase pointer is left null: it is resolved at material level.
    subroutine grain_to_c(gr_c, gr)
        type(Grain_C), intent(out):: gr_c
        type(Grain), intent(in):: gr

        gr_c%phase = C_NULL_PTR !Resolved at material level.
        gr_c%orientation = real(rotation_matrix_to_euler(gr%orientation),C_DOUBLE)
        gr_c%stress_increment = real(gr%stress_increment, C_DOUBLE)
        gr_c%hardening_state = gr%hardening_state
    end subroutine

    !> Restore a grain from its C-compatible counterpart. Its phase must already be set: it is resolved at material level.
    subroutine grain_from_c(gr, gr_c)
        type(Grain), intent(inout):: gr
        type(Grain_C), intent(in):: gr_c

        gr%orientation = real(euler_to_rotation_matrix(gr_c%orientation), DP)
        gr%stress_increment = real(gr_c%stress_increment, DP)
        gr%hardening_state = gr%phase%model%make_hardening_state()
        gr%hardening_state = gr_c%hardening_state
    end subroutine

    !> Convert C-compatible phase data to phase data.
    subroutine phase_data_from_c(phase_data, phase_data_c)
        type(PhaseData), intent(out):: phase_data
        type(PhaseData_C), intent(in):: phase_data_c

        real(C_DOUBLE), dimension(:,:), pointer:: orientations

        phase_data%model = phase_data_c%model
        phase_data%deformation_mechanism = int(phase_data_c%deformation_mechanism)

        call c_f_pointer(phase_data_c%orientations, orientations, [3, int(phase_data_c%n_orientations)])
        phase_data%orientations = real(orientations, DP)
    end subroutine

    !> Convert a phase to its C-compatible counterpart.
    !>
    !> Not `pure`: the serialized state is malloc'ed.
    subroutine phase_to_c(ph_c, ph)
        type(Phase_C), intent(out):: ph_c
        type(Phase), intent(in):: ph

        ph_c%deformation_mechanism = int(ph%deformation_mechanism, C_INT)
        ph_c%hardening_model_state = ModelData(ph%model%id, ph%model%serialize())
    end subroutine

    !> Restore a phase from its C-compatible counterpart. The concrete model is allocated from the ID in
    !> `ph_c%hardening_model_state`, its coefficients are rebuilt from `ph_c%deformation_mechanism` and its state is deserialized.
    subroutine phase_from_c(ph, ph_c)
        type(Phase), intent(out):: ph
        type(Phase_C), intent(in):: ph_c

        integer, allocatable:: miller_indices(:,:,:)
        type(Status):: stat
        type(ModelData):: model_data

        !`ph_c` is assumed to be valid, so the lookups cannot fail and their status is ignored.
        stat = micro_get_miller_indices(int(ph_c%deformation_mechanism), miller_indices)
        ph%deformation_mechanism = int(ph_c%deformation_mechanism)
        model_data = ph_c%hardening_model_state
        stat = micro_get_model(model_data%id, ph%model)
        !Rebuild only the coefficients: the concrete init would parse hardening parameters, whose state deserialize restores.
        call ph%model%init_slip_systems(miller_indices)
        call ph%model%deserialize(model_data%parameters)
    end subroutine

    !> Convert a hardening state to its C-compatible counterpart.
    subroutine hard_stat_to_c(hard_stat_c, hard_stat)
        type(HardeningState_C), intent(out):: hard_stat_c
        class(HardeningState), intent(in):: hard_stat

        integer:: i
        type(Parameter), dimension(:), allocatable:: params
        type(Parameter_C):: mold
        type(Parameter_C), dimension(:), pointer:: params_c

        params = hard_stat%serialize()
        hard_stat_c%n_params = int(size(params), C_INT)
        hard_stat_c%params = malloc(int(size(params), C_SIZE_T) * c_sizeof(mold))
        call c_f_pointer(hard_stat_c%params, params_c, [size(params)])
        do i = 1, size(params)
            params_c(i) = params(i)
        end do
    end subroutine

    !> Restore a hardening state from its C-compatible counterpart.
    subroutine hard_stat_from_c(hard_stat, hard_stat_c)
        class(HardeningState), intent(inout):: hard_stat
        type(HardeningState_C), intent(in):: hard_stat_c

        integer:: i
        type(Parameter), dimension(:), allocatable:: params
        type(Parameter_C), dimension(:), pointer:: params_c

        allocate(params(hard_stat_c%n_params))
        call c_f_pointer(hard_stat_c%params, params_c, [int(hard_stat_c%n_params)])
        do i = 1, size(params)
            params(i) = params_c(i)
        end do
        call hard_stat%deserialize(params)
    end subroutine

    !> Release the parameters of a C-compatible hardening state.
    subroutine hard_stat_c_destroy(hard_stat_c) bind(C, name='crysp_destroy_hardening_state')
        type(HardeningState_C), intent(in):: hard_stat_c

        integer:: i
        type(Parameter_C), dimension(:), pointer:: params

        call c_f_pointer(hard_stat_c%params, params, [int(hard_stat_c%n_params)])
        do i = 1, size(params)
            call parameter_c_destroy(params(i))
        end do
        call free(hard_stat_c%params)
    end subroutine

    !> Release the hardening state of a C-compatible grain.
    subroutine grain_c_destroy(gr_c) bind(C, name='crysp_destroy_grain')
        type(Grain_C), intent(in):: gr_c

        call hard_stat_c_destroy(gr_c%hardening_state)
    end subroutine


    !> Release the model data and orientations of C-compatible phase data.
    subroutine phase_data_c_destroy(phase_data_c) bind(C, name='crysp_destroy_phase_data')
        type(PhaseData_C), intent(in):: phase_data_c

        call model_data_c_destroy(phase_data_c%model)
        call free(phase_data_c%orientations)
    end subroutine

    !> Release the model state of a C-compatible phase.
    subroutine phase_c_destroy(ph_c) bind(C, name='crysp_destroy_phase')
        type(Phase_C), intent(in):: ph_c

        call model_data_c_destroy(ph_c%hardening_model_state)
    end subroutine
end module
