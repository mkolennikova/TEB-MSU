!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt  
!SFX_LIC for details. version 1.
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!     ##################
      MODULE MODI_SUNPOS
!     ##################
!
INTERFACE
!
      SUBROUTINE SUNPOS (KYEAR, KMONTH, KDAY, PTIME, PLON, PLAT, PTSUN, PZENITH, PAZIMSOL)
!
INTEGER,                      INTENT(IN)   :: KYEAR   ! current year                        
INTEGER,                      INTENT(IN)   :: KMONTH  ! current month                        
INTEGER,                      INTENT(IN)   :: KDAY    ! current day                        
REAL,                         INTENT(IN)   :: PTIME   ! current time                        
REAL, DIMENSION(:),           INTENT(IN)   :: PLON    ! longitude
REAL, DIMENSION(:),           INTENT(IN)   :: PLAT    ! latitude

REAL, DIMENSION(:),           INTENT(OUT)  :: PZENITH   ! Solar zenithal angle
REAL, DIMENSION(:),           INTENT(OUT)  :: PAZIMSOL  ! Solar azimuthal angle
REAL, DIMENSION(:),           INTENT(OUT)  :: PTSUN     ! Solar time
!
END SUBROUTINE SUNPOS
!
END INTERFACE
!
CONTAINS
!
PURE INTEGER FUNCTION DAYS_IN_YEAR(KYEAR)
INTEGER, INTENT(IN) :: KYEAR  ! Gregorian calendar year
!
DAYS_IN_YEAR = 365
IF (MOD(KYEAR,4)==0 .AND. (MOD(KYEAR,100)/=0 .OR. MOD(KYEAR,400)==0)) DAYS_IN_YEAR = 366
END FUNCTION DAYS_IN_YEAR
!
PURE REAL FUNCTION SOLAR_DAY(KYEAR, KMONTH, KDAY, PTIME)
! Fractional UTC day used by the solar ephemeris, zero at 1 January 00 UTC.
USE MODD_CSTS, ONLY : XDAY
INTEGER, INTENT(IN) :: KYEAR   ! UTC year
INTEGER, INTENT(IN) :: KMONTH  ! UTC month
INTEGER, INTENT(IN) :: KDAY    ! Day of month
REAL,    INTENT(IN) :: PTIME   ! Seconds since UTC midnight
INTEGER, PARAMETER  :: IMONTH(12) = (/0,31,59,90,120,151,181,212,243,273,304,334/)
INTEGER             :: IDAY    ! Calendar day, including 29 February
!
IDAY = KDAY + IMONTH(KMONTH)
IF (KMONTH > 2 .AND. DAYS_IN_YEAR(KYEAR) == 366) IDAY = IDAY + 1
SOLAR_DAY = FLOAT(IDAY) - 1 + PTIME/XDAY
END FUNCTION SOLAR_DAY
!
PURE REAL FUNCTION SOLAR_TIME_LAG(PDATE)
! Hours subtracted from local mean time to obtain apparent solar time.
USE MODD_CSTS, ONLY : XPI
REAL, INTENT(IN) :: PDATE  ! Fractional UTC day since 1 January
REAL             :: ZA1    ! First harmonic argument (rad)
REAL             :: ZA2    ! Second harmonic argument (rad)
!
ZA1 = (1.00554*PDATE- 6.28306)*(XPI/180.0)
ZA2 = (1.93946*PDATE+23.35089)*(XPI/180.0)
SOLAR_TIME_LAG = (7.67825*SIN(ZA1)+10.09176*SIN(ZA2)) / 60.0
END FUNCTION SOLAR_TIME_LAG
!
END MODULE MODI_SUNPOS
!
!     #########
      SUBROUTINE SUNPOS (KYEAR, KMONTH, KDAY, PTIME, &
                         PLON, PLAT, PTSUN, PZENITH, PAZIMSOL)
!     ####################################################################################
!
!!****  *SUNPOS * - routine to compute the position of the sun
!!
!!    PURPOSE
!!    -------
!!      The purpose of this routine is to compute the cosine and sinus of the 
!!    solar zenithal angle (angle defined by the local vertical at the position
!!    XLAT, XLON and the direction of the sun) and the azimuthal solar
!!    angle (angle between an horizontal direction (south or north according
!!    to the terrestrial hemisphere) and the horizontal projection of the
!!    direction of the sun.
!!
!!**  METHOD
!!    ------
!!      The cosine and sinus of the zenithal solar angle  and the azimuthal 
!!    solar angle are computed from the true universal time, valid for the (XLAT,
!!    XLON) location, and from the solar declination angle of the day. There
!!    is a special convention to define the azimuthal solar angle.
!!     
!!    EXTERNAL
!!    --------
!!      NONE
!!
!!    IMPLICIT ARGUMENTS
!!    ------------------
!!
!!    REFERENCE
!!    ---------
!!      "Radiative Processes in Meteorology and Climatology"  
!!                          (1976)   Paltridge and Platt 
!!
!!    AUTHOR
!!    ------
!!      J.-P. Pinty      * Laboratoire d'Aerologie*
!!
!!    MODIFICATIONS
!!    -------------
!!      Original             16/10/94 
!!      Revised              12/09/95
!!      (J.Stein)            01:04/96  bug correction for ZZEANG     
!!      (K. Suhre)           14/02/97  bug correction for ZLON0     
!!      (V. Masson)          01/03/03  add zenithal angle output
!!      (V. Masson)          14/03/14  avoid discontinuous declination at 00UTC each day
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Share the calendar and solar time correction with road watering.
!-------------------------------------------------------------------------------
!
!*       0.    DECLARATIONS
!              ------------
!
USE MODD_CSTS,          ONLY : XPI, XDAY
USE MODI_SUNPOS,        ONLY : DAYS_IN_YEAR, SOLAR_DAY, SOLAR_TIME_LAG
!
IMPLICIT NONE
!
!
!*       0.1   Declarations of dummy arguments :
!
INTEGER,                      INTENT(IN)   :: KYEAR   ! current year                        
INTEGER,                      INTENT(IN)   :: KMONTH  ! current month                        
INTEGER,                      INTENT(IN)   :: KDAY    ! current day                        
REAL,                         INTENT(IN)   :: PTIME   ! current time                        
REAL, DIMENSION(:),           INTENT(IN)   :: PLON    ! longitude
REAL, DIMENSION(:),           INTENT(IN)   :: PLAT    ! latutude
!
REAL, DIMENSION(:),           INTENT(OUT)  :: PZENITH   ! Solar zenithal angle
REAL, DIMENSION(:),           INTENT(OUT)  :: PAZIMSOL  ! Solar azimuthal angle
REAL, DIMENSION(:),           INTENT(OUT)  :: PTSUN     ! Solar time
!
!*       0.2   declarations of local variables
!
!
REAL                                       :: ZUT  ! Universal time
!
REAL, DIMENSION(SIZE(PLON))                :: ZTUT    ,&  ! True (absolute) Universal Time
  ZSOLANG ,&                                              ! Hourly solar angle
  ZSINAZI ,&                                              ! Sine of the solar azimuthal angle
  ZCOSAZI ,&                                              ! Cosine of the solar azimuthal angle
  ZLAT,    &
  ZLON,    &                                              ! Array of latitudes and longitudes
  ZSINZEN, &                                              !Sine of zenithal angle
  ZCOSZEN                                                 !Cosine of zenithal angle  
REAL                                       :: ZDATE         ! Julian day of the year
REAL                                       :: ZAD           ! Angular Julian day of the year
REAL                                       :: ZDECSOL       ! Daily solar declination angle 
REAL                                       :: ZTSIDER, &
  ZSINDEL, &                                              !azimuthal angle
  ZCOSDEL                                               !azimuthal angle  
!                                            
INTEGER                                    :: JJ
INTEGER    :: IINDX1, IINDX2
!
!-------------------------------------------------------------------------------
!
!*       1.    TO COMPUTE THE TRUE SOLAR TIME
!              -------------------------------
!
ZUT  = MOD( 24.0+MOD(PTIME/3600.,24.0),24.0 )

ZDATE = SOLAR_DAY(KYEAR, KMONTH, KDAY, PTIME)
ZAD = 2.0*XPI*ZDATE/REAL(DAYS_IN_YEAR(KYEAR))
ZTSIDER = SOLAR_TIME_LAG(ZDATE)
!
!-------------------------------------------------------------------------------
!
!*       2.     COMPUTE THE SOLAR DECLINATION ANGLE
!               -----------------------------------
!
ZDECSOL = 0.006918-0.399912*COS(ZAD)   +0.070257*SIN(ZAD)    &
  -0.006758*COS(2.*ZAD)+0.000907*SIN(2.*ZAD) &
  -0.002697*COS(3.*ZAD)+0.00148 *SIN(3.*ZAD)  
ZSINDEL = SIN(ZDECSOL)
ZCOSDEL = COS(ZDECSOL)
!-------------------------------------------------------------------------------
!
IINDX1 = 1
IINDX2 = SIZE(PLON)
!
DO JJ = IINDX1,IINDX2
!
!*       3.    LOADS THE ZLAT, ZLON ARRAYS
!              ---------------------------
!
  ZLAT(JJ) = PLAT(JJ)*(XPI/180.)
  ZLON(JJ) = PLON(JJ)*(XPI/180.)
!
!-------------------------------------------------------------------------------
!
!*       4.    COMPUTE THE TRUE SOLAR TIME
!              ----------------------------
!
  ZTUT(JJ) = ZUT - ZTSIDER + ZLON(JJ)*((180./XPI)/15.0)
!
  PTSUN(JJ) = MOD(PTIME -ZTSIDER*3600. +PLON(JJ)*240., XDAY)
!
!-------------------------------------------------------------------------------
!*       3.    COMPUTES THE COSINE AND SINUS OF THE ZENITHAL SOLAR ANGLE
!              ---------------------------------------------------------
!
  ZSOLANG(JJ) = (ZTUT(JJ)-12.0)*15.0*(XPI/180.)          ! hour angle in radians
!
  ZCOSZEN(JJ) = SIN(ZLAT(JJ))*ZSINDEL +                 &  ! Cosine of the zenithal
    COS(ZLAT(JJ))*ZCOSDEL*COS(ZSOLANG(JJ))               !       solar angle  
!
  ZSINZEN(JJ)  = SQRT( 1. - ZCOSZEN(JJ)*ZCOSZEN(JJ) )
!
!-------------------------------------------------------------------------------
!
!*       5.    ZENITHAL SOLAR ANGLE
!              --------------------
!
  PZENITH(JJ) = ACOS(ZCOSZEN(JJ))
!
!-------------------------------------------------------------------------------
!
!*       6.    COMPUTE THE AZIMUTHAL SOLAR ANGLE (PAZIMSOL)
!              --------------------------------------------
!
  IF (ZSINZEN(JJ)/=0.) THEN
    !Azimuth is measured clockwise from north
    ZSINAZI(JJ)  = - ZCOSDEL * SIN(ZSOLANG(JJ)) / ZSINZEN(JJ)
    ZCOSAZI(JJ)  = (-SIN(ZLAT(JJ))*ZCOSDEL*COS(ZSOLANG(JJ))      &
                    +COS(ZLAT(JJ))*ZSINDEL                       &
                    ) / ZSINZEN(JJ)  
    PAZIMSOL(JJ) = ATAN2(ZSINAZI(JJ),ZCOSAZI(JJ))
  ELSE
    PAZIMSOL(JJ) = XPI
  ENDIF
!
ENDDO
!
!-------------------------------------------------------------------------------
!
END SUBROUTINE SUNPOS
