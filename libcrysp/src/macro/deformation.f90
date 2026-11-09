module deformation
    use base_defs
    use conversions
    use omp_lib
    use crysp_material
    use incrementation
    use crysp_status

    implicit none

    private
    public:: deform
contains

    function deform(mat, velocity_gradient, target_vm_strain, increments, target_stress_mode, reference_texture) result(stat)
        type(Material), target, intent(inout)::        mat
        real(DP), dimension(3,3), intent(in)::         velocity_gradient
        real(DP), intent(in)::                         target_vm_strain
        type(Increment), dimension(:), allocatable, intent(out):: increments
        real(DP), dimension(5), intent(in), optional:: target_stress_mode
        real(DP), dimension(:,:,:), intent(inout), optional:: reference_texture !! Stress driven deformations may call deform many
                                                                                 !! times with small total increments.
                                                                                 !! Therefore, the reference texture
                                                                                 !! for calculating texture evolution may drift
                                                                                 !! significantly from the current material texture.
                                                                                 !! Easiest solution is to track the reference texture
                                                                                 !! separately from the material texture.
        type(Status):: stat                            !! `CRYSP_OK`, or the first failure reported by any cluster.

        real(DP), parameter:: MAX_MISORIENTATION = 1._DP * PI / 180._DP  !! Misorientation in radians that triggers a report.
        real(DP), parameter:: MIN_T_INC =  10 * TOLERANCE !! Minimal time increment. As small as possible because hardening can be very
                                                          !! fast at low strains but still far enough from TOLERANCE to avoid roundoff problems in the constitutive models

        integer:: i, j, &
                  prob_rem_incs, &
                  n_grains
        integer, allocatable:: ind_texture_updates(:)
        logical:: any_failed
        type(Status):: first_failure, &
                       cluster_stat
        real(DP):: total_weight, &
                   homogenized_stress(3, 3), &
                   stress_cluster(3, 3), &
                   slip_cluster, &
                   weight_cluster, &
                   t_inc, &
                   cur_vm_strain, &
                   def_grad(3,3), &
                   def_grad_inc(3,3), &
                   vm_strain_inc, &
                   next_vm_strain, &
                   next_def_grad(3,3), &
                   taylor_factor, &
                   stress_mode(5), &
                   max_stress_inc, &
                   inc_corr, &                   !Correction on the increment to get the desired accuarcy
                   max_t_inc, &
                   stress_mode_deviation(5)
        real(DP), allocatable:: ref_texture(:,:,:), &
                                cur_texture(:,:,:)
        type(TextureUpdate), dimension(:), allocatable:: texture_updates
        type(IncrementFactory):: incs

        !Limit time increment so that maximum change in deformation gradient per time step is approx. ACCURACY
        !Since this should always be in the small strain regime, linear approximation will do.
        max_t_inc = ACCURACY / norm2(velocity_gradient)
        !Pick tiny inital time interval because hardening can be very rapid for small strains.
        t_inc =  MIN_T_INC
        def_grad = UNIT_MATRIX_3X3
        cur_vm_strain = 0._DP
        any_failed = .false.
        if (present(reference_texture)) then
            ref_texture = reference_texture
        else
            ref_texture = mat%get_texture()
        end if
        n_grains = size(ref_texture,3)

        do while (cur_vm_strain < target_vm_strain - TOLERANCE)
            !Determine strain at the end of the increment if we keep the current time step
            def_grad_inc = matrix_exponential(velocity_gradient*t_inc)
            next_def_grad = matmul(def_grad_inc, def_grad)
            next_vm_strain = deformation_gradient_to_von_mises_true_strain(next_def_grad)

            !If we are very close to target strain, we can linearly approximate the last step.
            if (next_vm_strain > target_vm_strain) then
                t_inc = t_inc * (target_vm_strain - cur_vm_strain) / (next_vm_strain - cur_vm_strain)
                def_grad_inc = matrix_exponential(velocity_gradient * t_inc)
                next_def_grad = matmul(def_grad_inc, def_grad)
                next_vm_strain = deformation_gradient_to_von_mises_true_strain(next_def_grad)
            end if

            !Set model state variables to correspond to end of time step so clusters can use this state to update their own state.
            call mat%meso_model%update(velocity_gradient, t_inc)
            total_weight = 0._DP
            homogenized_stress = 0._DP
            taylor_factor = 0._DP
            max_stress_inc = 0._DP

            !A worker thread cannot branch out of an !$OMP DO, so the first failure is recorded under a critical section and the
            !remaining iterations short-circuit. See the note on [[mode:simulate_strain_mode]].
            !$OMP PARALLEL SHARED(mat, velocity_gradient, t_inc, max_stress_inc, any_failed, first_failure) &
            !$OMP          PRIVATE(j, stress_cluster, slip_cluster, weight_cluster, cluster_stat)
                !$OMP DO SCHEDULE(GUIDED) REDUCTION(+:total_weight, homogenized_stress, taylor_factor)
                    do i = 1, size(mat%clusters)
                        if (any_failed) cycle

                        cluster_stat = mat%meso_model%apply_step(mat%clusters(i), velocity_gradient, t_inc, stress_cluster, slip_cluster)
                        if (failed(cluster_stat)) then
                            !$OMP CRITICAL (crysp_first_failure)
                                if (.not. any_failed) then
                                    any_failed = .true.
                                    first_failure = cluster_stat
                                end if
                            !$OMP END CRITICAL (crysp_first_failure)
                            cycle
                        end if

                        weight_cluster = mat%clusters(i)%weight
                        total_weight = total_weight+weight_cluster
                        homogenized_stress = homogenized_stress+stress_cluster*weight_cluster
                        taylor_factor = taylor_factor + slip_cluster * weight_cluster
                        !$OMP CRITICAL
                            do j=1,size(mat%clusters(i)%grains)
                                if (mat%clusters(i)%grains(j)%stress_increment > max_stress_inc) &
                                    max_stress_inc = mat%clusters(i)%grains(j)%stress_increment
                            end do
                        !$OMP END CRITICAL
                    end do
                !$OMP END DO
            !$OMP END PARALLEL

            if (any_failed) then
                stat = first_failure
                return
            end if

            !Scale increment such that the expected maximum stress change for any grain in the next iteration is ACCURACY.
            !Linear approximation is used here due to expected small time steps and large number of grains.
            !Bound such that the next time interval is in [MIN_T_INC, max_t_inc]
            inc_corr = min(max_t_inc / t_inc, max(MIN_T_INC / t_inc, ACCURACY / max_stress_inc))
            vm_strain_inc = next_vm_strain - cur_vm_strain
            def_grad = next_def_grad
            homogenized_stress = homogenized_stress / total_weight
            taylor_factor = taylor_factor * t_inc / total_weight / vm_strain_inc
            cur_vm_strain = next_vm_strain

            if (present(target_stress_mode)) then
                stress_mode = tensor_to_deviatoric(homogenized_stress)
                stress_mode = stress_mode / norm2(stress_mode)
                stress_mode_deviation = target_stress_mode - stress_mode
            else
                stress_mode_deviation = 0._DP
            end if

            !Calculate the texture increments
            cur_texture = mat%get_texture()
            ind_texture_updates = pack([(i,i=1,n_grains)],  &
                                       [(misorientation(ref_texture(:,:,i), cur_texture(:,:,i)) > MAX_MISORIENTATION, i = 1, n_grains)])
            texture_updates = [(TextureUpdate(ind_texture_updates(i), &
                                              rad_to_deg(rotation_matrix_to_euler(cur_texture(:,:,ind_texture_updates(i))))), &
                               i = 1, size(ind_texture_updates))]
            ref_texture(:,:,ind_texture_updates) = cur_texture(:,:,ind_texture_updates)

            !Fix minimum estimated remaining increment size to 0.1% because interval likely grows due to hardening
            !Add 1 for current increment. Also makes sure we always have positive padding.
            prob_rem_incs = ceiling((target_vm_strain - cur_vm_strain) / max(.001_DP, vm_strain_inc * inc_corr)) + 1
            call incs%add([Increment(velocity_gradient, &
                                     norm2(stress_mode_deviation), &
                                     t_inc, &
                                     def_grad, &
                                     cur_vm_strain, &
                                     homogenized_stress, &
                                     taylor_factor, &
                                     texture_updates)], &
                           prob_rem_incs)

            !Force minimal amount of deformation before checking the stress mode because it is possible that the target stress mode
            !deviates quite a bit from the actual stress mode for the applied strain mode if the trust region solver gets stuck. In
            !that case, we want at least some deformation to happen so that the solver can recover.
            !After testing, the exit condition triggers roughly every 0.06 VM_strain in the non-degenerate case. This makes ACCURACY
            !a good bound.
            if (cur_vm_strain > ACCURACY .and. norm2(stress_mode_deviation) > ACCURACY) exit

            t_inc = t_inc * inc_corr
        end do

        if (present(reference_texture)) &
            reference_texture = ref_texture
        increments = incs%get()
    end function
end module
