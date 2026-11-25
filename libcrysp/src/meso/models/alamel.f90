!> Implementation of the ALAMEL model developed at KU Leuven.
!>
!> See "Deformation texture prediction: from the Taylor model to the advanced Lamel model"
!> by Van Houtte et. al. published in the International Journal of Plasticity 21 for details.

module alamel
    use base_defs
    use conversions
    use crysp_grain
    use crysp_status
    use taylor_ambiguity
    use crysp_micro
    use simplex
    use crysp_meso_model
    use crysp_model
    use crysp_parameters
    use crysp_input

    implicit none

    private
    public:: AlamelModel

    character(*), parameter:: MOD_NAME = 'alamel'   !! Module name for easy logging.

    integer, parameter:: MODEL_STATE_SIZE = 1   !! deformation_gradient
    integer, parameter:: CLUSTER_STATE_SIZE = 2 !! ind_basis_systems, initial_boundary_normal; relaxations are derived on deserialize

    !Definition of relaxations in boundary frame
    integer, dimension(3, 3, 2), parameter:: RELAXATIONS = reshape([0, 0, 0, &
                                                                    0, 0, 0, &
                                                                    1, 0, 0, &
                                                                    0, 0, 0, &
                                                                    0, 0, 0, &
                                                                    0, 1, 0], shape(RELAXATIONS))

    !> Taylor and spin coefficients corresponding to a relaxation
    !>
    !> Taylor coefficients are 10D vector because the basis matrix they will be used in has 10 rows (5 per grain)
    !> Elements 1:5 represent the relaxation in the frame of grain 1, elements 6:10 represent it in the frame of grain 2.
    !> Spin coefficients are defined in a similar manner for consistency.
    type:: Relaxation
        real(DP), dimension(10):: taylor_coeffs
        real(DP), dimension(6):: spin_coeffs
    end type



    !> Cluster used by the ALAMEL model.
    type, extends(Cluster):: AlamelCluster
        integer, dimension(10):: ind_basis_systems                  !! Indices of the currently active slip systems
        real(DP), dimension(3):: initial_boundary_normal            !! Inital direction of the normal to the boundary plane.
        real(DP), dimension(10, 10):: inverse_basis = 0._DP         !! Inverse of the matrix formed by selecting the active slip
                                                                    !! systems. Buffering this quantity greatly improves the performance.
        type(Relaxation), dimension(2):: relaxations                !! ALAMEL clusters contain 2 relaxations which act as slip
                                                                    !! systems with 0 critical resolved shear stress.
    contains
        procedure:: serialize => alamel_cluster_serialize
        procedure:: deserialize => alamel_cluster_deserialize
        procedure:: update_relaxations => alamel_cluster_update
    end type

    !> Implementation of the ALAMEL model
    type, extends(MesoModel):: AlamelModel
        real(DP), dimension(3, 3):: deformation_gradient                    !! Description of the current grain shape (at the beginning of the current time step). Considered identical for all grains.
    contains
        procedure:: describe               => alamel_describe
        procedure:: make_cluster => alamel_make_cluster
        procedure:: init                   => alamel_init                   !! Inherited from [[MesoModel]]
        procedure:: get_stress             => alamel_get_stress             !! Inherited from [[MesoModel]]
        procedure:: apply_step             => alamel_deform                 !! Inherited from [[MesoModel]]
        procedure:: update                 => alamel_update                 !! Inherited from [[MesoModel]]
        procedure:: serialize => alamel_serialize
        procedure:: deserialize => alamel_deserialize
    end type

contains

    function alamel_describe(this) result(desc)
        class(AlamelModel), intent(in):: this
        type(ModelDescriptor):: desc

        desc = this%MesoModel%Model%describe()
        desc%name = "ALAMEL"
        desc%description = "Applies the global velocity gradient to clusters of 2 grains. 2 of the shear components " // &
                           "along their boundary plane are relaxed such that the grains may deform independently, " // &
                           "but the cluster as a whole still follows the imposed deformation. " // &
                           "This implements partial stress equilibrium at the grain boundaries. " // &
                           "The boundary orientation evolution is tracked during deformation."
        desc%inputs = [Input("Boundaries", &
                             "List of Euler angles in Bunge convention denoting the orientation of the grain " // &
                             "boundary plane normals.", &
                             INPUT_ANGLES_LIST)]

        !Mirrors alamel_serialize.
        desc%model_state = [desc%model_state, &
                            StateDescriptor("Deformation gradient", &
                                            "Current cluster shape at the start of the time step, taken to be identical " // &
                                            "for all clusters.", &
                                            TYPE_REAL, 2)]
    end function

    function alamel_make_cluster(this) result(clstr)
        class(AlamelModel), target, intent(in):: this
        class(Cluster), allocatable:: clstr

        allocate(AlamelCluster:: clstr)
        clstr%model => this
    end function

    !> Convert the type of a provided generic cluster to AlamelCluster
    !>
    !> This is the closest Fortran can get to proper type casting.
    !> Useful for accessing AlamelCluster-specific fields without the boilerplate of type selection and error handling in each calling procedure.
    !> A cluster of any other dynamic type means the model and the cluster list disagree, which is a defect in libCrysP rather than
    !> caller error. It is still reported rather than fatal, so that an embedding host survives it.
    function to_alamel_cluster(cluster_, ptr) result(stat)
        class(Cluster), target, intent(in):: cluster_   !! Generic input cluster
        type(AlamelCluster), pointer, intent(out):: ptr !! Pointer to input cluster of type AlamelCluster
        type(Status):: stat                             !! `CRYSP_OK`, or `CRYSP_ERR_TYPE` if the cluster is not an `AlamelCluster`.

        select type (cluster_)
            type is (AlamelCluster)
                ptr => cluster_
            class default
                ptr => null()
                stat = fail(MOD_NAME, 'to_alamel_cluster', CRYSP_ERR_TYPE, 'Cluster is not an AlamelCluster')
        end select
    end function

    !> See [[MesoModel:init]]
    subroutine alamel_init(this, grains, params, clusters)
        class(AlamelModel), target, intent(inout):: this
        type(Grain), dimension(:), intent(in):: grains
        type(Parameter), dimension(:), intent(in):: params
        class(Cluster), dimension(:), allocatable, intent(out):: clusters

        integer:: i, j, k, &
                  ind_basis_systems_grain(5), &
                  n_systems_first_grain
        real(DP), dimension(:,:), allocatable:: boundaries
        integer, dimension(2):: s

        s = shape_of(params(1))
        allocate(boundaries(s(1), s(2)))
        boundaries = params(1)

        this%deformation_gradient = UNIT_MATRIX_3X3

        allocate(AlamelCluster:: clusters(size(grains)/2))

        !Must check type even though we just allocated due to Fortran semantics.
        select type(clusters)
        type is (AlamelCluster)
            j = 1
            do i = 1, size(clusters)
                clusters(i)%model => this
                clusters(i)%grains = grains(2*(i-1)+1:2*i)
                clusters(i)%initial_boundary_normal = spherical_to_cartesian(boundaries(:,j))
                n_systems_first_grain = size(clusters(i)%grains(1)%phase%model%taylor_coeffs, 2)
                do k = 1, 2
                    ind_basis_systems_grain = clusters(i)%grains(k)%phase%model%basis
                    clusters(i)%ind_basis_systems((k-1)*5+1:k*5) = ind_basis_systems_grain + (k-1)*n_systems_first_grain
                end do
                call clusters(i)%update_relaxations()
                clusters(i)%inverse_basis = invert(get_basis(clusters(i)))
                clusters(i)%weight = cluster_weight(clusters(i), this%deformation_gradient)
                j = merge(1, j+1, j == size(boundaries, 2))
            end do
        end select
    end subroutine

    !> Get the number of slip systems of each grain in the cluster.
    !>
    !> Returns an array with the following structure: [number of systems for first grain, number of systems for second grain].
    pure function get_n_systems(cluster_) result(n_systems)
        class(Cluster), intent(in):: cluster_
        integer, dimension(2):: n_systems

        integer:: i

        do i = 1, size(cluster_%grains)
            n_systems(i) = size(cluster_%grains(i)%phase%model%taylor_coeffs, 2)
        end do
    end function

    !> Get the total number of slip systems in the cluster.
    !>
    !> Simply the sum of the slip systems of the first and second grain and the 2 relaxations.
    pure function total_systems(cluster_) result(n_systems)
        class(Cluster), intent(in):: cluster_
        integer:: n_systems

        n_systems = size(cluster_%grains(1)%phase%model%taylor_coeffs, 2) + size(cluster_%grains(2)%phase%model%taylor_coeffs, 2) + 2
    end function


    !> Calculate the imposed strain rate vector corresponding to a certain velocity gradient for a cluster
    !>
    !> Projects the velocity gradient onto the crystal frames of the grains comprising the cluster.
    function calc_imposed_strain_rate(alamel_cluster, v_grad) result(imposed_strain_rate)
        type(AlamelCluster), intent(in):: alamel_cluster    !! The cluster.
        real(DP), dimension(3, 3), intent(in):: v_grad      !! Velocity gradient to project onto the cluster.
        real(DP), dimension(10):: imposed_strain_rate

        integer:: i

        do i = 1, 2
            imposed_strain_rate(5*(i-1)+1:5*i) = tensor_to_deviatoric(v_grad .toframe. alamel_cluster%grains(i)%orientation)
        end do
    end function

    !> Homogenize the stress state of the cluster.
    !>
    !> Weighted average of the stress states of the individual grains converted to the global frame.
    pure function homogenize_stress_state(alamel_cluster, stress_cluster) result(homogenized_stress)
        type(AlamelCluster), intent(in):: alamel_cluster
        real(DP), dimension(10), intent(in):: stress_cluster    !! Stress state as calculated by simplex.
                                                                !! I.e. a 10D vector representing the stress state of both grains in their respective reference frames.
        real(DP), dimension(3, 3):: homogenized_stress

        homogenized_stress = ((deviatoric_to_tensor(stress_cluster(1:5)) .fromframe. alamel_cluster%grains(1)%orientation) &
                             + (deviatoric_to_tensor(stress_cluster(6:10)) .fromframe. alamel_cluster%grains(2)%orientation)) &
                             / 2._DP
    end function

    !> Assemble the Taylor coefficients of the individual grains and relaxations into a single matrix.
    pure function get_taylor_coeffs(alamel_cluster) result(coeffs)
        type(AlamelCluster), intent(in):: alamel_cluster
        real(DP), dimension(10, total_systems(alamel_cluster)):: coeffs

        integer:: i, &
                  n_systems(2)

        n_systems = get_n_systems(alamel_cluster)

        coeffs(1:5, 1:n_systems(1))                 = alamel_cluster%grains(1)%phase%model%taylor_coeffs
        coeffs(6:10, 1:n_systems(1))                = 0._DP
        coeffs(1:5, n_systems(1)+1:sum(n_systems))  = 0._DP
        coeffs(6:10, n_systems(1)+1:sum(n_systems)) = alamel_cluster%grains(2)%phase%model%taylor_coeffs
        coeffs(:,sum(n_systems)+1)                  = alamel_cluster%relaxations(1)%taylor_coeffs
        coeffs(:,sum(n_systems)+2)                  = alamel_cluster%relaxations(2)%taylor_coeffs
    end function

    !> Assemble the CRSS of the individual grains and relaxations into a single matrix.
    !> Not pure: the CRSS getters of the constitutive models are dynamically dispatched and not pure.
    function get_crss(alamel_cluster, crss) result(stat)
        type(AlamelCluster), intent(in):: alamel_cluster
        real(DP), dimension(2, total_systems(alamel_cluster)), intent(out):: crss
        type(Status):: stat

        integer:: n_systems(2), &
                  i, &
                  offset

        n_systems = get_n_systems(alamel_cluster)

        do i=1,2
            offset = n_systems(1) * (i-1)
            associate (gr => alamel_cluster%grains(i))
                stat = gr%phase%model%get_crss(gr%hardening_state, crss(:,offset+1:offset+n_systems(i)))
            end associate
            if (failed(stat)) return
        end do
        crss(:, sum(n_systems)+1:) = 0._DP
    end function

    !> See [[MesoModel:get_stress]]
    function alamel_get_stress(this, cluster_, v_grad, stress) result(stat)
        class(AlamelModel), target, intent(in):: this
        class(Cluster), target, intent(inout):: cluster_
        real(DP), dimension(3, 3), intent(in):: v_grad
        real(DP), dimension(3, 3), intent(out):: stress
        type(Status):: stat

        real(DP), dimension(total_systems(cluster_)):: slip_rates, &
                                                       rss
        real(DP):: stress_cluster(10), &
                   crss(2,total_systems(cluster_))
        type(AlamelCluster), pointer:: cluster_ptr

        stress = 0._DP

        !Convert to type AlamelCluster to gain access to model-specific fields
        stat = to_alamel_cluster(cluster_, cluster_ptr)
        if (failed(stat)) return
        stat = get_crss(cluster_ptr, crss)
        if (failed(stat)) return

        stat = simplex_solve(get_taylor_coeffs(cluster_ptr), &
                             calc_imposed_strain_rate(cluster_ptr, v_grad), &
                             crss, &
                             cluster_ptr%inverse_basis, &
                             cluster_ptr%ind_basis_systems, &
                             slip_rates, &
                             stress_cluster, &
                             rss)
        if (failed(stat)) return

        stress = homogenize_stress_state(cluster_ptr, stress_cluster)
    end function

    !> See [[MesoModel:update]]
    subroutine alamel_update(this, velocity_gradient, time)
        class(AlamelModel), intent(inout):: this
        real(DP), dimension(3,3), intent(in):: velocity_gradient
        real(DP), intent(in):: time

        !F(t+1) = e^(Ldt) * F(t)
        this%deformation_gradient = matmul(matrix_exponential(time*velocity_gradient), this%deformation_gradient)
    end subroutine

    !> See [[MesoModel:apply_step]]
    function alamel_deform(this, cluster_, velocity_gradient, time, stress, slip) result(stat)
        class(AlamelModel), target, intent(in):: this
        class(Cluster), target,   intent(inout):: cluster_
        real(DP), dimension(3,3), intent(in):: velocity_gradient
        real(DP),                 intent(in):: time
        real(DP), dimension(3,3), intent(out):: stress
        real(DP),                 intent(out):: slip
        type(Status):: stat

        real(DP):: basis(10,10), &
                   strain_grain(5), &
                   strain_relaxations(5), &
                   slip_grain, &
                   spin_coeffs_relaxations(3, 2), &
                   taylor_coeffs_relaxations(5,2), &
                   taylor_coeffs(10, total_systems(cluster_)), &
                   stress_cluster(10), &
                   imposed_strain_rate(10), &
                   spin_relax(3), &
                   deformation_relax(5), &
                   v_grad_relax(3,3), &
                   v_grad_grain(3,3), &
                   stress_grain(3,3), &
                   new_vec(10), &
                   dummy(10), &
                   crss(2,total_systems(cluster_))
        integer::  i, j, &
                   n_systems(2), &
                   n_active_simplex, &
                   offset_grain, &
                   offset_systems, &
                   offset_relaxations
        integer, dimension(:), allocatable:: ind_overstressed_slip_systems
        real(DP), dimension(total_systems(cluster_)):: slip_rates, &
                                                       rss
        type(AlamelCluster), pointer:: cluster_ptr

        stress = 0._DP
        slip = 0._DP

        stat = to_alamel_cluster(cluster_, cluster_ptr)
        if (failed(stat)) return
        stat = get_crss(cluster_ptr, crss)
        if (failed(stat)) return

        n_systems = get_n_systems(cluster_)
        offset_relaxations = sum(n_systems)

        imposed_strain_rate = calc_imposed_strain_rate(cluster_ptr, velocity_gradient)

        taylor_coeffs = get_taylor_coeffs(cluster_ptr)

        stat = simplex_solve(taylor_coeffs, &
                             imposed_strain_rate, &
                             crss, &
                             cluster_ptr%inverse_basis, &
                             cluster_ptr%ind_basis_systems, &
                             slip_rates, &
                             stress_cluster, &
                             rss)
        if (failed(stat)) return

        stress = homogenize_stress_state(cluster_ptr, stress_cluster)

        slip = 0._DP
        do j = 1, 2
            offset_grain = (j-1)*5
            offset_systems = (j-1)*n_systems(1)

            associate (grain_ => cluster_ptr%grains(j), &
                       slip_rates_grain=>slip_rates(offset_systems+1:offset_systems+n_systems(j)), &
                       slip_rates_relaxations=>slip_rates(offset_relaxations+1:), &
                       taylor_coeffs_relaxations=>taylor_coeffs(offset_grain+1:offset_grain+5, offset_relaxations+1:))

                stat = assess_slip_system_activity(cluster_ptr%grains(j), &
                                                   rss(offset_systems+1:offset_systems+n_systems(j)), &
                                                   slip_rates_grain, &
                                                   n_active_simplex, &
                                                   ind_overstressed_slip_systems)
                if (failed(stat)) return

                if (allocated(ind_overstressed_slip_systems)) then
                    !Determine strain absorbed by slip systems (imposed strain-relaxations)
                    strain_relaxations = matmul(taylor_coeffs_relaxations, slip_rates_relaxations)
                    strain_grain = imposed_strain_rate(offset_grain+1:offset_grain+5)-strain_relaxations

                    stat = resolve_taylor_ambiguity(ind_overstressed_slip_systems, &
                        rss(ind_overstressed_slip_systems+offset_systems), &
                        strain_grain, &
                        grain_%phase%model%taylor_coeffs, &
                        n_active_simplex, &
                        slip_rates_grain)
                    if (failed(stat)) return
                end if

                slip_grain = sum(abs(slip_rates_grain))
                slip = slip+slip_grain / 2._DP


                !Get spin coefficients of the relaxations corresponding to the current grain
                do i = 1, 2
                    spin_coeffs_relaxations(:,i) = cluster_ptr%relaxations(i)%spin_coeffs((j-1)*3+1:j*3)
                end do

                deformation_relax = matmul(taylor_coeffs_relaxations, slip_rates_relaxations)
                spin_relax = matmul(spin_coeffs_relaxations, slip_rates_relaxations)

                v_grad_relax = (deviatoric_to_tensor(deformation_relax) + spin_to_tensor(spin_relax)) .fromframe. grain_%orientation
                v_grad_grain = velocity_gradient - v_grad_relax
                stress_grain = deviatoric_to_tensor(stress_cluster(offset_grain+1:offset_grain+5)) .fromframe. grain_%orientation

                stat = grain_%deform(v_grad_grain, time, slip_rates_grain, stress_grain)
                if (failed(stat)) return
            end associate
        end do

        !Update cluster state to be consistent with the end of the time step.
        call cluster_ptr%update_relaxations()
        !For ALAMEL we may assume that the relaxations are part of the basis and they change with every time step. Therefore we
        !must always recalculate the inverse basis.
        basis = get_basis(cluster_ptr)
        do i = 1, 10
            if (cluster_ptr%ind_basis_systems(i) > sum(get_n_systems(cluster_ptr)))then
                new_vec = matmul(cluster_ptr%inverse_basis, basis(:,i))
                call update_inverse_basis(cluster_ptr%inverse_basis, new_vec, i, dummy)
            end if
        end do

        cluster_ptr%weight = cluster_weight(cluster_ptr, this%deformation_gradient)
    end function


    !> Get the direction of a surface normal after application of a deformation gradient.
    !>
    !> Based on Nanson's formula.
    !> Input and output are NOT normalized.
    !> Deformation is assumed isochoric so det(F) == 1
    function deform_normal_direction(normal, deformation_gradient) result(new_normal)
        real(DP), dimension(3), intent(in):: normal                 !! Surface normal in the reference configuration
        real(DP), dimension(3,3), intent(in):: deformation_gradient !! Maps reference to deformed configuration
        real(DP), dimension(3):: new_normal                         !! Surface normal in the deformed configuration

        new_normal = matmul(invert(transpose(deformation_gradient)), normal)
    end function

    !> Determine the weight of a cluster
    !>
    !> The boundary influence zone is assumed to be proportional to the surface area of the boundary.
    !> Using Nanson's formula we can calculate the area of a deformed boundary.
    !> The area of the boundary in the undeformed (equiaxed) configuration is considered 1.
    !> Replaces the approach from Van Houtte et. al., 2004: Appendix A
    function cluster_weight(alamel_cluster, def_grad) result(weight)
        type(AlamelCluster), intent(in):: alamel_cluster
        real(DP), intent(in):: def_grad(3, 3)
        real(DP):: weight

        real(DP):: boundary_normal(3), &
                   oriented_area(3)

        oriented_area = det(def_grad) * deform_normal_direction(alamel_cluster%initial_boundary_normal, def_grad)
        weight = norm2(oriented_area)
    end function

    !> Get the basis matrix of a cluster.
    function get_basis(alamel_cluster) result(basis)
        type(AlamelCluster), intent(in):: alamel_cluster
        real(DP), dimension(10, 10):: basis

        integer:: i, &
                  n_systems(2), &
                  ind_basis_system

        n_systems = get_n_systems(alamel_cluster)

        do i = 1, 10
            ind_basis_system = alamel_cluster%ind_basis_systems(i)
            if (ind_basis_system <= n_systems(1)) then
                basis(1:5, i) = alamel_cluster%grains(1)%phase%model%taylor_coeffs(:,ind_basis_system)
                basis(6:10, i) = 0._DP
            else if (ind_basis_system <= sum(n_systems)) then
                basis(1:5, i) = 0._DP
                basis(6:10, i) = alamel_cluster%grains(2)%phase%model%taylor_coeffs(:,ind_basis_system-n_systems(1))
            else
                basis(:,i) = alamel_cluster%relaxations(ind_basis_system-sum(n_systems))%taylor_coeffs
            end if
        end do
    end function

    !> Update the orientation of the relaxation after deformation.
    subroutine alamel_cluster_update(this)
        class(AlamelCluster), intent(inout):: this

        real(DP):: boundary_to_crystal(3, 3), &
                   relaxation_crystal_frame(3,3), &
                   new_boundary_frame(3, 3), &
                   basis(10, 10), &
                   vec(3)
        integer:: i,j

        !Construct current boundary frame from the initial normal and deformation gradient:

        select type (model => this%model)
            type is (AlamelModel)
                !We can use nanson's formula to map the reference boundary normal to the current one:
                new_boundary_frame(:,3) = deform_normal_direction(this%initial_boundary_normal, model%deformation_gradient)
        end select
        !The second vector is orthogonal to the normal, so take cross product with arbitrary vector
        !Make sure the arbitrary vector is not pointing in the same direction as the reference vector.
        vec = 0.0
        vec(minloc(abs(new_boundary_frame(:,3)))) = 1.0
        new_boundary_frame(:,2) = new_boundary_frame(:,3) .cross. vec
        !Final vector must be orthogonal to both existing vectors:
        new_boundary_frame(:,1) = new_boundary_frame(:,2) .cross. new_boundary_frame(:,3)
        !Normalize everything at once
        new_boundary_frame = normalize(new_boundary_frame)

        !Transform relaxation from boundary frame to crystal frame
        !Composed of rotation from boundary to global frame and then from global to crystal frame.
        do i = 1, 2
            boundary_to_crystal = transformation_matrix(new_boundary_frame, this%grains(i)%orientation)
            do j=1,2

                relaxation_crystal_frame = real(RELAXATIONS(:,:,j), DP) .toframe. boundary_to_crystal
                !Invert direction of relaxations for second grain
                if (i == 2) relaxation_crystal_frame = -relaxation_crystal_frame
                !Rotational component of relaxation
                this%relaxations(j)%spin_coeffs(3*(i-1)+1:3*i) = tensor_to_spin(relaxation_crystal_frame)
                !Deviatoric component of relaxation
                this%relaxations(j)%taylor_coeffs(5*(i-1)+1:5*i) = tensor_to_deviatoric(relaxation_crystal_frame)
            end do
        end do
    end subroutine

    !> [[MesoModel]] is abstract and contributes no state, so there is no parent to serialize.
    function alamel_serialize(this) result(params)
        class(AlamelModel), target, intent(in):: this
        type(Parameter), dimension(:), allocatable:: params

        allocate(params(MODEL_STATE_SIZE))

        params(1) = this%deformation_gradient
    end function

    subroutine alamel_deserialize(this, params)
        class(AlamelModel), target, intent(inout):: this
        type(Parameter), dimension(:), intent(in):: params

        this%deformation_gradient = params(1)
    end subroutine

    function alamel_cluster_serialize(this) result(params)
        class(AlamelCluster), target, intent(in):: this
        type(Parameter), dimension(:), allocatable:: params

        integer:: offset
        type(Parameter), dimension(:), allocatable:: sub

        sub = this%Cluster%serialize()
        offset = size(sub)

        allocate(params(offset+CLUSTER_STATE_SIZE))
        params(:offset) = sub

        params(offset+1) = this%ind_basis_systems
        params(offset+2) = this%initial_boundary_normal
    end function

    !> Deserialize the cluster.
    !>
    !> Model pointer must be set.
    subroutine alamel_cluster_deserialize(this, params)
        class(AlamelCluster), target, intent(inout):: this
        type(Parameter), dimension(:), intent(in):: params

        integer:: offset

        offset = size(params)-CLUSTER_STATE_SIZE
        call this%Cluster%deserialize(params(:offset))

        this%ind_basis_systems = params(offset+1)
        this%initial_boundary_normal = params(offset+2)

        call this%update_relaxations()
        this%inverse_basis = invert(get_basis(this))
    end subroutine
end module
