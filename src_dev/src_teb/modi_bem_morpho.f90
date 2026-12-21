!auto_modi:spll_bem_morpho.D
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Update the explicit BEM_MORPHO interface for separate static-parameter
!!        and prognostic-state containers.
!!      12/2026 -- mvarentsov
!!        Accept both parameter containers directly for building geometry.
!!------------------------------------------------------------------------------
MODULE MODI_BEM_MORPHO
INTERFACE
SUBROUTINE BEM_MORPHO(TPARAMS, BPARAMS)
USE MODD_TEB_PARAMS_n, ONLY : TEB_PARAMS_t
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_t
IMPLICIT NONE
TYPE(TEB_PARAMS_t), INTENT(INOUT) :: TPARAMS  ! Set opaque wall area per unit footprint
TYPE(BEM_PARAMS_t), INTENT(INOUT) :: BPARAMS  ! Set indoor geometry and view factors
END SUBROUTINE BEM_MORPHO
END INTERFACE
END MODULE MODI_BEM_MORPHO
