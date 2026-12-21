!auto_modi:spll_teb_irrig.D
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Pass the UTC timestamp for solar-time integration.
MODULE MODI_TEB_IRRIG
INTERFACE
    SUBROUTINE TEB_IRRIG(OIRRIG, PTSTEP, TTIME, PSOLAR_TIME,            &
                         PSTART_MONTH, PEND_MONTH, PSTART_HOUR, PEND_HOUR,&
                         P24H_IRRIG, PIRRIG                               )
USE MODD_TYPE_DATE_SURF, ONLY : DATE_TIME
IMPLICIT NONE
LOGICAL,            INTENT(IN)  :: OIRRIG        ! Enable road watering
REAL,               INTENT(IN)  :: PTSTEP        ! Model step (s)
TYPE(DATE_TIME),    INTENT(IN)  :: TTIME         ! UTC timestamp at the end of the step
REAL, DIMENSION(:), INTENT(IN)  :: PSOLAR_TIME   ! SUNPOS solar time at the end of the step (s)
REAL, DIMENSION(:), INTENT(IN)  :: PSTART_MONTH  ! First UTC month (included)
REAL, DIMENSION(:), INTENT(IN)  :: PEND_MONTH    ! Last UTC month (included)
REAL, DIMENSION(:), INTENT(IN)  :: PSTART_HOUR   ! First solar hour (included)
REAL, DIMENSION(:), INTENT(IN)  :: PEND_HOUR     ! Last solar hour (excluded)
REAL, DIMENSION(:), INTENT(IN)  :: P24H_IRRIG    ! Daily water depth per road area (kg m-2)
REAL, DIMENSION(:), INTENT(OUT) :: PIRRIG        ! Step-mean water flux (kg m-2 s-1)
END SUBROUTINE TEB_IRRIG
END INTERFACE
END MODULE MODI_TEB_IRRIG
