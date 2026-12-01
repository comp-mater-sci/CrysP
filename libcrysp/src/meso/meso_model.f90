!> This module defines the interface every mesoscopic model must implement and the unit of data it operates on: a local cluster of
!> several grains.

module crysp_meso_model
    use base_defs
    use conversions
    use crysp_grain
    use crysp_model
    use crysp_status

    implicit none

    private
    public:: Cluster, &
             MesoModel

    !> Unit of abstraction at the mesoscopic level.
    !>
    !> The cluster can be seen as the atomistic material unit with respect to the response to an applied deformation.
    !> Mesoscopic models extend this type and add fields for any cluster-specific state they need.
    !> @note
    !> Not abstract because clusters call their parent's procedures via `this%Cluster%...`, and the Fortran standard only permits such a type-bound
    !> procedure reference when the parent part-name is not of abstract type (F2018 19.4.5).
    !> @endnote
    type, extends(State):: Cluster
        class(MesoModel), pointer:: model !! Useful for serialization as cluster state may depend on model
        type(Grain), dimension(:), allocatable:: grains !! List of grains making up this cluster.
        real(DP):: weight !! Measure of importance of the cluster with respect to the whole microstructure
    contains
        procedure:: serialize => cluster_serialize
        procedure:: deserialize => cluster_deserialize
    end type

    !> Base type for mesoscopic models.
    !>
    !> Declares common properties of all mesoscopic models.
    !> Concrete mesoscopic models must extend this base type.
    type, extends(Model), abstract:: MesoModel
    contains
        procedure(cp_model_make_cluster), deferred:: make_cluster
        procedure(cp_model_init), deferred:: init
        procedure(cp_model_get_stress), deferred:: get_stress
        procedure(cp_model_apply_step), deferred:: apply_step
        procedure(cp_model_update), deferred:: update
    end type

    abstract interface
        function cp_model_make_cluster(this) result(clstr)
            import MesoModel
            import Cluster

            class(MesoModel), target, intent(in):: this
            class(Cluster), allocatable:: clstr
        end function

        !> Initialize the mesoscopic model.
        !>
        !> Initializes the mesoscopic model based on a list of initialized grains.
        !> These grains are arranged into clusters, which also get initialized.
        !> @note
        !> We must make this a subroutine to avoid IFX copying the cluster list through the stack, leading to stack overflow/segfault.
        !> @endnote
        subroutine cp_model_init(this, grains, params, clusters)
            import MesoModel
            import Cluster
            import DP
            import Grain
            import Parameter

            class(MesoModel), target, intent(inout):: this                              !! Model instance
            type(Grain), dimension(:), intent(in):: grains                      !! List of initialized grains to be arranged into clusters.
            type(Parameter), dimension(:), intent(in):: params
            class(Cluster), dimension(:), allocatable, intent(out):: clusters   !! List of initialized clusters.
        end subroutine

        !> Get the stress state for a cluster under a certain strain condition.
        !>
        !> Returns the homogenized stress state over all of the grains of the cluster.
        function cp_model_get_stress(this, cluster_, v_grad, stress) result(stat)
            import MesoModel
            import Cluster
            import DP
            import Status

            class(MesoModel), target, intent(in):: this                !! Model instance
            class(Cluster), target, intent(inout):: cluster_   !! The cluster for which to calculate the homogenized stress state
            real(DP), dimension(3, 3), intent(in):: v_grad     !! Velocity gradient representing the strain condition for which to calculate the stress.
            real(DP), dimension(3, 3), intent(out):: stress    !! Homogenized stress response of the cluster
            type(Status):: stat                                !! Status of execution
        end function

        !> Apply a deformation step to a cluster.
        !>
        !> Returns some statistics of the deformation to the caller.
        !> The cluster state is updated to the state after the deformation step.
        function cp_model_apply_step(this, cluster_, velocity_gradient, time, stress, slip) result(stat)
            import MesoModel
            import Cluster
            import DP
            import Status

            class(MesoModel), target, intent(in):: this                 !! Model instance
            class(Cluster), target, intent(inout):: cluster_    !! The cluster to apply the deformation step to.
                                                                !! Upon entry, the cluster state must be consistent with the beginning of the time step.
                                                                !! Upon exit, the cluster state corresponds to the end of the time step.
            real(DP), dimension(3,3), intent(in):: velocity_gradient !! Velocity gradient to apply to the cluster
            real(DP), intent(in):: time                         !! Duration of the time step
            real(DP), dimension(3, 3), intent(out):: stress     !! Homogenized stress state of the cluster during the time step.
            real(DP), intent(out):: slip                        !! Homogenized slip that occured in the cluster to realize the deformation during this time step.
            type(Status):: stat                                 !! Status of execution
        end function

        !> Update the mesoscopic model.
        subroutine cp_model_update(this, velocity_gradient, time)
            import MesoModel
            import DP

            class(MesoModel), intent(inout):: this  !! Model instance
            real(DP), dimension(3,3), intent(in):: velocity_gradient !! Velocity gradient during the time step. Assumed constant.
            real(DP), intent(in):: time                              !! Duration of the time step.
        end subroutine
    end interface
contains

    !> Base of the serialization chain for clusters. Serialization only covers state added by concrete clusters; the grains and
    !> weight are common to all clusters, so there is nothing to serialize here.
    !>
    !> The result is allocated empty rather than left unallocated so that extensions can append to it unconditionally.
    function cluster_serialize(this) result(params)
        class(Cluster), target, intent(in):: this
        type(Parameter), dimension(:), allocatable:: params

        allocate(params(0))
    end function

    !> Counterpart of [[cluster_serialize]]: there is nothing to restore here.
    subroutine cluster_deserialize(this, params)
        class(Cluster), target, intent(inout):: this
        type(Parameter), dimension(:), intent(in):: params
    end subroutine

end module
