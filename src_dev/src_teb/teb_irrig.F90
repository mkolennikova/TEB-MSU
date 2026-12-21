!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt  
!SFX_LIC for details. version 1.
!     #########
    SUBROUTINE TEB_IRRIG(OIRRIG, PTSTEP, TTIME, PSOLAR_TIME,            &
                         PSTART_MONTH, PEND_MONTH, PSTART_HOUR, PEND_HOUR,&
                         P24H_IRRIG, PIRRIG                               )
!   ##########################################################################
!
!!****  *TEB_IRRIG*  
!!
!!    PURPOSE
!!    -------
!
! Computes the amount of water for irrigation
!         
!     
!!**  METHOD
!     ------
!     Difference the cumulative delivery at the two solar endpoints, then
!     convert the depth delivered into a flux per second of model time.
!
!!    EXTERNAL
!!    --------
!!
!!
!!    IMPLICIT ARGUMENTS
!!    ------------------
!!
!!      
!!    REFERENCE
!!    ---------
!!
!!      
!!    AUTHOR
!!    ------
!!
!!      C. DeMunck & V. Masson           * Meteo-France *
!!
!!    MODIFICATIONS
!!    -------------
!!      Original    05/2013
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Integrate the daily water depth over the solar time spanned by
!!        each step. Retain the inherited whole-step mask for comparisons.
!-------------------------------------------------------------------------------
!
!*       0.     DECLARATIONS
!               ------------
!
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
USE MODD_TYPE_DATE_SURF, ONLY : DATE_TIME
#ifndef TEB_UPSTREAM_CONS_BUGS
USE MODD_CSTS,   ONLY : XDAY
USE MODI_SUNPOS, ONLY : DAYS_IN_YEAR, SOLAR_DAY, SOLAR_TIME_LAG
#endif
IMPLICIT NONE
!
!*      0.1    declarations of arguments
!
!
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
!
REAL(KIND=JPRB) :: ZHOOK_HANDLE
!
!*      0.2    declarations of local variables
!
INTEGER                          :: KMONTH      ! UTC month at the end of the step
LOGICAL, DIMENSION(SIZE(PIRRIG)) :: GMONTH      ! Active season for each road
#ifdef TEB_UPSTREAM_CONS_BUGS
LOGICAL, DIMENSION(SIZE(PIRRIG)) :: GHOUR       ! Inherited whole-step mask
REAL,    DIMENSION(SIZE(PIRRIG)) :: ZDURATION   ! Daily duration, at least one step (s)
#else
INTEGER :: JI         ! Road index
REAL    :: ZDATE      ! Fractional UTC day since 1 January
REAL    :: ZLAG       ! SUNPOS time correction at the end of the step (s)
REAL    :: ZLAG_END   ! Correction used by the watering clock (s)
REAL    :: ZSPAN      ! Elapsed solar time over the model step (s)
REAL    :: ZEND       ! Solar time relative to the start of watering (s)
REAL    :: ZDURATION  ! Duration of a daily watering window (s)
REAL    :: ZFRACTION  ! Daily doses delivered during the step
#endif
!
!-------------------------------------------------------------------------------
IF (LHOOK) CALL DR_HOOK('TEB_IRRIG',0,ZHOOK_HANDLE)
!
!*      1.     Default
!              -------
!
PIRRIG = 0.
!
IF (.NOT. OIRRIG) THEN
  IF (LHOOK) CALL DR_HOOK('TEB_IRRIG',1,ZHOOK_HANDLE)
  RETURN
END IF
!
!-------------------------------------------------------------------------------
!
!*      2.     Is present month irrigated ?
!              ----------------------------
!
KMONTH = TTIME%TDATE%MONTH
WHERE (PSTART_MONTH <= PEND_MONTH)   ! for summer in North hemisphere
  GMONTH = KMONTH>=PSTART_MONTH .AND. KMONTH<= PEND_MONTH
ELSEWHERE                            ! for summer in South hemisphere
  ! change of year during irrigation period
  GMONTH = KMONTH>=PSTART_MONTH .OR.  KMONTH<= PEND_MONTH
END WHERE
!
!-------------------------------------------------------------------------------
!
!*      3.     Is present time irrigated (for each location) ?
!              -----------------------------------------------
!
#ifdef TEB_UPSTREAM_CONS_BUGS
! D11. Preserve the original look-ahead, endpoint tests and full-step rate.
GHOUR = .FALSE.
ZDURATION = 0.
!
WHERE (PSTART_HOUR  <= PEND_HOUR)      ! typically irrigation during day
  GHOUR     = PSOLAR_TIME+PTSTEP>=PSTART_HOUR*3600. .AND. PSOLAR_TIME<=PEND_HOUR*3600.
  ZDURATION = 3600.* (PEND_HOUR-PSTART_HOUR)
ELSE WHERE                             ! typically irrigation during night
  ! midnight is during irrigation period
  GHOUR     = PSOLAR_TIME+PTSTEP>=PSTART_HOUR*3600. .OR.  PSOLAR_TIME< PEND_HOUR*3600.
  ZDURATION = 3600.* (PEND_HOUR + 24.-PSTART_HOUR)
END WHERE
!
!-------------------------------------------------------------------------------
!
!*      4.     Computes irrigation
!              -------------------
!
!* if duration is very short, all water is irrigated during the timestep
ZDURATION = MAX(ZDURATION, PTSTEP)
!
!* Concentration of the total 24h irrigation during the period of irrigation
WHERE(GMONTH(:) .AND. GHOUR(:)) PIRRIG(:) = P24H_IRRIG(:) / ZDURATION(:)
#else
! The longitude term cancels between endpoints. The equation of time does
! not, so consecutive steps must use the correction at their common boundary.
IF (ANY(GMONTH)) THEN
  ZDATE = SOLAR_DAY(TTIME%TDATE%YEAR, KMONTH, TTIME%TDATE%DAY, TTIME%TIME)
  ZLAG = SOLAR_TIME_LAG(ZDATE)*3600.
  ZLAG_END = ZLAG
  IF (ZDATE < 1.) ZLAG_END = WATERING_LAG(ZDATE)
  ZSPAN = MAX(0., PTSTEP + WATERING_LAG(ZDATE - PTSTEP/XDAY) - ZLAG_END)
  DO JI = 1, SIZE(PIRRIG)
    IF (.NOT. GMONTH(JI)) CYCLE
    ZDURATION = (PEND_HOUR(JI) - PSTART_HOUR(JI))*3600.
    IF (ZDURATION < 0.) ZDURATION = ZDURATION + XDAY
    ZEND = PSOLAR_TIME(JI) + (ZLAG - ZLAG_END) - PSTART_HOUR(JI)*3600.
    ZFRACTION = DOSES(ZEND, ZDURATION) - DOSES(ZEND - ZSPAN, ZDURATION)
    PIRRIG(JI) = P24H_IRRIG(JI)*ZFRACTION/PTSTEP
  END DO
END IF
#endif
!
!-------------------------------------------------------------------------------
IF (LHOOK) CALL DR_HOOK('TEB_IRRIG',1,ZHOOK_HANDLE)
!
!-------------------------------------------------------------------------------
!
#ifndef TEB_UPSTREAM_CONS_BUGS
CONTAINS
!
PURE REAL FUNCTION WATERING_LAG(PDATE)
REAL, INTENT(IN) :: PDATE     ! UTC day relative to 1 January of the end year
REAL             :: ZPREV     ! Length of the preceding year (days)
!
! The SUNPOS harmonics reset each January and can turn the solar clock
! back briefly. Hold it at the December limit until it catches up, so
! short steps cannot water the same interval twice.
IF (PDATE < 1.) THEN
  ZPREV = REAL(DAYS_IN_YEAR(TTIME%TDATE%YEAR - 1))
  IF (PDATE < 0.) THEN
    WATERING_LAG = SOLAR_TIME_LAG(ZPREV + PDATE)*3600.
  ELSE
    WATERING_LAG = MIN(SOLAR_TIME_LAG(PDATE)*3600., SOLAR_TIME_LAG(ZPREV)*3600. + PDATE*XDAY)
  END IF
ELSE
  WATERING_LAG = SOLAR_TIME_LAG(PDATE)*3600.
END IF
END FUNCTION WATERING_LAG
!
PURE REAL FUNCTION DOSES(PTIME, PDURATION)
REAL, INTENT(IN) :: PTIME      ! Solar seconds relative to a daily start
REAL, INTENT(IN) :: PDURATION  ! Solar seconds per window
!
! One unit per complete day, plus the part of the current window already
! delivered. FLOOR and MODULO also cover negative times and overnight runs.
! A zero-length window delivers one pulse on (step start, step end].
IF (PDURATION > 0.) THEN
  DOSES = REAL(FLOOR(PTIME/XDAY)) + MIN(1., MODULO(PTIME, XDAY)/PDURATION)
ELSE
  ! Roundoff in the reconstructed start must not repeat an endpoint pulse.
  DOSES = REAL(FLOOR((PTIME + 4.*SPACING(XDAY))/XDAY))
END IF
END FUNCTION DOSES
#endif
END SUBROUTINE TEB_IRRIG
