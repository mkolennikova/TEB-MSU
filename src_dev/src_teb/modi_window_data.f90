!auto_modi:spll_window_data.D
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Update the explicit WINDOW_DATA interface for separate
!!        static-parameter and prognostic-state containers.
!!      12/2026 -- mvarentsov
!!        Declare BPARAMS read-only in the WINDOW_DATA interface.
!!------------------------------------------------------------------------------
MODULE MODI_WINDOW_DATA
INTERFACE
SUBROUTINE WINDOW_DATA(KI, BSTATE, BPARAMS)
USE MODD_BEM_n, ONLY : BEM_t
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_t
IMPLICIT NONE
TYPE(BEM_PARAMS_t), INTENT(IN) :: BPARAMS  ! Window U-factor and solar heat gain coefficient
INTEGER,             INTENT(IN)  :: KI  ! number of points
TYPE(BEM_t), INTENT(INOUT) :: BSTATE  ! Update only glass conductance and window optics
END SUBROUTINE WINDOW_DATA
END INTERFACE
END MODULE MODI_WINDOW_DATA
