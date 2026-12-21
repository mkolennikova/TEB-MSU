!auto_modi:spll_bld_occ_calendar.D
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Update the explicit BLD_OCC_CALENDAR interface for separate
!!        static-parameter and prognostic-state containers.
!!      12/2026 -- mvarentsov
!!        Declare BPARAMS read-only in the BLD_OCC_CALENDAR interface.
!!------------------------------------------------------------------------------
MODULE MODI_BLD_OCC_CALENDAR
INTERFACE
SUBROUTINE BLD_OCC_CALENDAR(TPTIME, PTSUN, TSTATE, BSTATE, PQIN_FRAC, PTCOOL_TARGET, PTHEAT_TARGET, PQIN, TPARAMS, BPARAMS)
USE MODD_TEB_n, ONLY : TEB_t
USE MODD_BEM_n, ONLY : BEM_t
USE MODD_TYPE_DATE_SURF, ONLY : DATE_TIME
USE MODD_TEB_PARAMS_n, ONLY : TEB_PARAMS_t
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_t
IMPLICIT NONE
TYPE(TEB_PARAMS_t), INTENT(IN) :: TPARAMS
TYPE(BEM_PARAMS_t), INTENT(IN) :: BPARAMS  ! Building inputs and indoor geometry

TYPE(DATE_TIME), INTENT(IN) :: TPTIME
REAL,   DIMENSION(:) , INTENT(IN) :: PTSUN          ! current solar time  (s, UTC)
TYPE(TEB_t), INTENT(INOUT) :: TSTATE
TYPE(BEM_t), INTENT(INOUT) :: BSTATE
REAL,                INTENT(IN)  :: PQIN_FRAC       ! Fraction of internal gains when unoccupied (-)
REAL, DIMENSION(:) , INTENT(OUT)  :: PTCOOL_TARGET  ! Cooling setpoint of HVAC system [K]
REAL, DIMENSION(:) , INTENT(OUT)  :: PTHEAT_TARGET  ! Heating setpoint of HVAC system [K]
REAL, DIMENSION(:) , INTENT(OUT)  :: PQIN           ! Internal heat gains [W m-2(floor)]
END SUBROUTINE BLD_OCC_CALENDAR
END INTERFACE
END MODULE MODI_BLD_OCC_CALENDAR
