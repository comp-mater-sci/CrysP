module crysp_macro_c
    use iso_c_binding
    use base_defs
    use crysp_status
    use crysp_constitutive_model
    use crysp_micro
    use meso
    use crysp_material
    use incrementation
    use crysp_utils_c
    use crysp_micro_c
    use crysp_meso_c

    implicit none

    public

    !> C-compatible counterpart of [[Material]].
    type, bind(C):: Material_C
        type(ModelData_C):: meso_model
        integer(C_INT):: n_phases
        type(C_PTR):: phases  !! n_phases * type(ConstitutiveModel_C)
        integer(C_INT):: n_clusters
        type(C_PTR):: clusters  !! n_clusters * type(Cluster_C)
    end type

    !> C-compatible counterpart of [[TextureUpdate]].
    type, bind(C):: TextureUpdate_C
        integer(C_INT):: grain_index                !! 0-based index of the grain in the material, in [[material_get_texture]] order.
        real(C_DOUBLE), dimension(3):: orientation  !! New Euler angles in Bunge convention, in degrees.
    end type

    !> C-compatible counterpart of [[Increment]].
    type, bind(C):: Increment_C
        real(C_DOUBLE), dimension(3,3):: velocity_gradient
        real(C_DOUBLE):: stress_mode_deviation
        real(C_DOUBLE):: duration
        real(C_DOUBLE), dimension(3,3):: deformation_gradient
        real(C_DOUBLE):: vm_strain
        real(C_DOUBLE), dimension(3,3):: stress
        real(C_DOUBLE):: taylor_factor
        integer(C_INT):: n_texture_updates
        type(C_PTR):: texture_updates            !! `n_texture_updates * type(TextureUpdate_C)`, or null if there are none.
    end type

    !> See [[crysp_utils_c]].
    interface assignment(=)
        module procedure material_to_c, material_from_c, &
                         increment_to_c
    end interface

    !> See [[crysp_utils_c:destroy]].
    interface destroy
        module procedure material_c_destroy, &
                         increment_c_destroy
    end interface

contains

    !> Convert a material to its C-compatible counterpart, resolving the phase pointer of each grain to an element of
    !> `mat_c%phases`.
    subroutine material_to_c(mat_c, mat)
        type(Material_C), intent(out):: mat_c
        type(Material), target, intent(in):: mat

        integer:: i, j, k, &
                  n_phases, &
                  n_clusters
        type(ConstitutiveModel_C):: mold_phase
        type(Cluster_C):: mold_cluster
        type(ConstitutiveModel_C), dimension(:), pointer:: phases_ptr
        type(Cluster_C), dimension(:), pointer:: clusters_ptr
        type(Grain_C), dimension(:), pointer:: grains_ptr

        mat_c%meso_model = ModelData(mat%meso_model%id, mat%meso_model%serialize())

        n_phases = size(mat%phases)
        mat_c%n_phases = int(n_phases, C_INT)
        mat_c%phases = malloc(int(n_phases, C_SIZE_T) * c_sizeof(mold_phase))
        call c_f_pointer(mat_c%phases, phases_ptr, [n_phases])
        do i = 1, n_phases
            phases_ptr(i) = mat%phases(i)%model
        end do

        n_clusters = size(mat%clusters)
        mat_c%n_clusters = int(n_clusters, C_INT)
        mat_c%clusters = malloc(int(n_clusters, C_SIZE_T) * c_sizeof(mold_cluster))
        call c_f_pointer(mat_c%clusters, clusters_ptr, [n_clusters])
        do i = 1, n_clusters
            clusters_ptr(i) = mat%clusters(i)

            call c_f_pointer(clusters_ptr(i)%grains, grains_ptr, [int(clusters_ptr(i)%n_grains)])
            do j = 1, size(grains_ptr)
                do k = 1, n_phases
                    if (associated(mat%clusters(i)%grains(j)%phase, mat%phases(k))) then
                        grains_ptr(j)%phase = c_loc(phases_ptr(k))
                        exit
                    end if
                end do
            end do
        end do
    end subroutine

    !> Restore a material from its C-compatible counterpart, resolving the phase of each grain.
    subroutine material_from_c(mat, mat_c)
        type(Material), target, intent(out):: mat
        type(Material_C), intent(in):: mat_c

        integer:: i, j, k
        type(Status):: stat
        type(ModelData):: meso_model
        type(ConstitutiveModel_C), dimension(:), pointer:: phases_ptr
        type(Cluster_C), dimension(:), pointer:: clusters_ptr
        type(Grain_C), dimension(:), pointer:: grains_ptr

        call c_f_pointer(mat_c%phases, phases_ptr, [int(mat_c%n_phases)])
        call c_f_pointer(mat_c%clusters, clusters_ptr, [int(mat_c%n_clusters)])

        !`mat_c` is assumed to be valid, so the model lookups cannot fail and their status is ignored.
        stat = meso_get_model(int(mat_c%meso_model%id), mat%meso_model)
        meso_model = mat_c%meso_model
        call mat%meso_model%deserialize(meso_model%parameters)

        allocate(mat%phases(size(phases_ptr)))
        do i = 1, size(phases_ptr)
            stat = micro_get_model(int(phases_ptr(i)%hardening_model_state%id), mat%phases(i)%model)
            mat%phases(i)%model = phases_ptr(i)
        end do

        !Sourced rather than molded, so every cluster comes out of make_cluster pointing at mat%meso_model.
        allocate(mat%clusters(size(clusters_ptr)), source=mat%meso_model%make_cluster())
        do i = 1, size(clusters_ptr)
            call c_f_pointer(clusters_ptr(i)%grains, grains_ptr, [int(clusters_ptr(i)%n_grains)])
            allocate(mat%clusters(i)%grains(size(grains_ptr)))
            do j = 1, size(grains_ptr)
                do k = 1, size(phases_ptr)
                    if (c_associated(grains_ptr(j)%phase, c_loc(phases_ptr(k)))) then
                        mat%clusters(i)%grains(j)%phase => mat%phases(k)
                        exit
                    end if
                end do
            end do

            mat%clusters(i) = clusters_ptr(i)
        end do
    end subroutine

    !> Convert an increment to its C-compatible counterpart.
    subroutine increment_to_c(inc_c, inc)
        type(Increment_C), intent(out):: inc_c
        type(Increment), intent(in):: inc

        integer:: i, &
                  n_updates
        type(TextureUpdate_C):: mold
        type(TextureUpdate_C), dimension(:), pointer:: updates

        inc_c%velocity_gradient = real(inc%velocity_gradient, C_DOUBLE)
        inc_c%stress_mode_deviation = real(inc%stress_mode_deviation, C_DOUBLE)
        inc_c%duration = real(inc%duration, C_DOUBLE)
        inc_c%deformation_gradient = real(inc%deformation_gradient, C_DOUBLE)
        inc_c%vm_strain = real(inc%vm_strain, C_DOUBLE)
        inc_c%stress = real(inc%stress, C_DOUBLE)
        inc_c%taylor_factor = real(inc%taylor_factor, C_DOUBLE)

        n_updates = size(inc%texture_evolution)
        inc_c%n_texture_updates = int(n_updates, C_INT)

        !Most increments rotate no grain past the reporting threshold, so an empty list is the common case. Report it as a null
        !pointer rather than relying on what malloc(0) returns.
        if (n_updates == 0) then
            inc_c%texture_updates = C_NULL_PTR
            return
        end if

        inc_c%texture_updates = malloc(int(n_updates, C_SIZE_T) * c_sizeof(mold))
        call c_f_pointer(inc_c%texture_updates, updates, [n_updates])
        do i = 1, n_updates
            updates(i)%grain_index = int(inc%texture_evolution(i)%grain_index - 1, C_INT) !0-based on the C side.
            updates(i)%orientation = real(inc%texture_evolution(i)%orientation, C_DOUBLE)
        end do
    end subroutine

    !> Release the meso model state, phases and clusters of a C-compatible material, including everything they own.
    subroutine material_c_destroy(mat_c) bind(C, name='crysp_destroy_material')
        type(Material_C), intent(in):: mat_c

        integer:: i
        type(ConstitutiveModel_C), dimension(:), pointer:: phases_ptr
        type(Cluster_C), dimension(:), pointer:: clusters_ptr

        call model_data_c_destroy(mat_c%meso_model)

        call c_f_pointer(mat_c%clusters, clusters_ptr, [int(mat_c%n_clusters)])
        do i = 1, size(clusters_ptr)
            call cluster_c_destroy(clusters_ptr(i))
        end do
        call free(mat_c%clusters)

        call c_f_pointer(mat_c%phases, phases_ptr, [int(mat_c%n_phases)])
        do i = 1, size(phases_ptr)
            call cm_c_destroy(phases_ptr(i))
        end do
        call free(mat_c%phases)
    end subroutine

    !> Release the texture of a C-compatible increment.
    subroutine increment_c_destroy(inc_c) bind(C, name='crysp_destroy_increment')
        type(Increment_C), intent(in):: inc_c

        call free(inc_c%texture_updates)
    end subroutine
end module
