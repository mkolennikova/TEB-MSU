!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt
!SFX_LIC for details. version 1.
!     #######################
      MODULE MODD_TEB_FORCING_n
!     #######################
!
!!****  *MODD_TEB_FORCING_n - atmospheric forcing of one sub-step
!!
!!    PURPOSE
!!    -------
!!    Keep atmospheric inputs for a host block independent of the column
!!    prepared by TEB_FILL_FORCING. The physics reads the working column.
!!    The offline ASCII interpolator owns a separate MODD_FORC_ATM workspace.
!!
!!    REFERENCE
!!    ---------
!!    TEB-MSU: TEB_MSU_containers.md, section 5.10
!!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Create the explicit atmospheric-forcing container for each physical
!!        sub-step.
!!      12/2026 -- mvarentsov
!!        Validate a single UTC timestamp for the block and derive the
!!        whole-second clock used by traffic and the offline host.
!!        Retain the wind components and diagnose speed in CALL_DRIVER.
!!        Separate host inputs from the independently owned working column
!!        and copy one cell at a time, including missing values.
!!        Share clock validation between the setters and the block API.
!!------------------------------------------------------------------------------
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY : IEEE_IS_FINITE
USE MODD_TYPE_DATE_SURF, ONLY : DATE, DATE_TIME
USE MODD_SURF_PAR,       ONLY : XUNDEF
USE TEB_NAMELIST_IO,     ONLY : days_in_month
IMPLICIT NONE
PRIVATE
!
PUBLIC :: TEB_FORCING_INP_t, ALLOC_TEB_FORCING_INP, DEALLOC_TEB_FORCING_INP
PUBLIC :: TEB_FORCING_COPY_COLUMN
PUBLIC :: TEB_FORCING_t, ALLOC_TEB_FORCING, DEALLOC_TEB_FORCING
PUBLIC :: DATE_TIME, TEB_SET_TIME, TEB_CHECK_TIME, TEB_TIME_HMS
!
!* Set one UTC timestamp from a DATE_TIME or the seven host arguments.
!* Both forms preserve fractional seconds, without advancing the clock
!* or applying a local offset. Invalid or inconsistent inputs stop the run.
INTERFACE TEB_SET_TIME
  MODULE PROCEDURE TEB_SET_TIME_FROM_STAMP, TEB_SET_TIME_FROM_PARTS
END INTERFACE TEB_SET_TIME
!
!* Arrays use the host cell as the first index. The second shortwave
!* index is the single spectral band. The host keeps the incident beams
!* unchanged while TEB repartitions the copy in its working column.
!
TYPE TEB_FORCING_INP_t
  TYPE(DATE_TIME)                     :: TTIME    ! Block date and seconds since midnight UTC
  REAL, ALLOCATABLE, DIMENSION(:)     :: XLON     ! Longitude, positive east (degrees)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XLAT     ! Latitude, positive north (degrees)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XZREF    ! Height of air and wind forcing above the surface (m)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XU       ! Eastward wind (m/s)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XV       ! Northward wind (m/s)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XTA      ! Air temperature at XZREF (K)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XQA      ! Specific humidity at XZREF (kg/kg)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XPS      ! Surface pressure (Pa)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XRHOA    ! Air density at XZREF (kg/m3) or XUNDEF
  REAL, ALLOCATABLE, DIMENSION(:)     :: XPA      ! Air pressure at XZREF (Pa) or XUNDEF
  REAL, ALLOCATABLE, DIMENSION(:)     :: XRAIN    ! Liquid precipitation rate (kg/m2/s)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XSNOW    ! Solid precipitation rate including graupel (kg/m2/s)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XLW      ! Downward longwave radiation (W/m2)
  REAL, ALLOCATABLE, DIMENSION(:,:)   :: XDIR_SW  ! Direct shortwave radiation (W/m2)
  REAL, ALLOCATABLE, DIMENSION(:,:)   :: XSCA_SW  ! Diffuse shortwave radiation (W/m2)
END TYPE TEB_FORCING_INP_t
!
!* The inherited XRHOA and XPA store the values used by the physics.
!* XDIR_SW and XSCA_SW hold the beams after the circumsolar correction.
!
TYPE, EXTENDS(TEB_FORCING_INP_t) :: TEB_FORCING_t
  REAL, ALLOCATABLE, DIMENSION(:)     :: XUREF    ! Height of wind forcing, set from XZREF (m)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XZS      ! Orography, unavailable in the current adapter (m)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XCO2     ! CO2 concentration, fixed at zero (kg/kg)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XEXNS    ! Exner function at the surface (-)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XEXNA    ! Exner function at XZREF (-)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XTSUN    ! Solar time (s)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XZENITH  ! Solar zenith angle (rad)
  REAL, ALLOCATABLE, DIMENSION(:)     :: XAZIM    ! Solar azimuth angle (rad)
END TYPE TEB_FORCING_t
!
CONTAINS
!
!------------------------------------------------------------------------------
!*      1.   ALLOCATE THE HOST BLOCK AND THE PHYSICS WORKSPACE
!------------------------------------------------------------------------------
SUBROUTINE ALLOC_TEB_FORCING_INP(YTEB_FORCING, KNVEC)
!! Allocate a fresh block. INTENT(OUT) releases previously owned arrays.
!! The host supplies all mandatory fields before the first column copy.
TYPE(TEB_FORCING_INP_t), INTENT(OUT) :: YTEB_FORCING  ! New inputs with level density and pressure absent
INTEGER,                 INTENT(IN)  :: KNVEC         ! Number of cells in the block
!
IF (KNVEC < 1) ERROR STOP 'ALLOC_TEB_FORCING_INP: expected at least one cell'
ALLOCATE(YTEB_FORCING%XLON(KNVEC))
ALLOCATE(YTEB_FORCING%XLAT(KNVEC))
ALLOCATE(YTEB_FORCING%XZREF(KNVEC))
ALLOCATE(YTEB_FORCING%XU(KNVEC))
ALLOCATE(YTEB_FORCING%XV(KNVEC))
ALLOCATE(YTEB_FORCING%XTA(KNVEC))
ALLOCATE(YTEB_FORCING%XQA(KNVEC))
ALLOCATE(YTEB_FORCING%XPS(KNVEC))
ALLOCATE(YTEB_FORCING%XRHOA(KNVEC))
ALLOCATE(YTEB_FORCING%XPA(KNVEC))
ALLOCATE(YTEB_FORCING%XRAIN(KNVEC))
ALLOCATE(YTEB_FORCING%XSNOW(KNVEC))
ALLOCATE(YTEB_FORCING%XLW(KNVEC))
ALLOCATE(YTEB_FORCING%XDIR_SW(KNVEC,1))
ALLOCATE(YTEB_FORCING%XSCA_SW(KNVEC,1))
YTEB_FORCING%XRHOA(:) = XUNDEF
YTEB_FORCING%XPA(:)   = XUNDEF
END SUBROUTINE ALLOC_TEB_FORCING_INP
!
SUBROUTINE ALLOC_TEB_FORCING(YTEB_FORCING, KNVEC)
!! Allocate independent storage for all inputs and derived fields.
TYPE(TEB_FORCING_t), INTENT(OUT) :: YTEB_FORCING  ! New physics workspace
INTEGER,             INTENT(IN)  :: KNVEC         ! Workspace size (one in TEB_HOST)
!
CALL ALLOC_TEB_FORCING_INP(YTEB_FORCING%TEB_FORCING_INP_t, KNVEC)
ALLOCATE(YTEB_FORCING%XUREF(KNVEC))
ALLOCATE(YTEB_FORCING%XZS(KNVEC))
ALLOCATE(YTEB_FORCING%XCO2(KNVEC))
ALLOCATE(YTEB_FORCING%XEXNS(KNVEC))
ALLOCATE(YTEB_FORCING%XEXNA(KNVEC))
ALLOCATE(YTEB_FORCING%XTSUN(KNVEC))
ALLOCATE(YTEB_FORCING%XZENITH(KNVEC))
ALLOCATE(YTEB_FORCING%XAZIM(KNVEC))
END SUBROUTINE ALLOC_TEB_FORCING
!
!------------------------------------------------------------------------------
!*      2.   COPY ONE CELL BETWEEN INDEPENDENT BLOCKS
!------------------------------------------------------------------------------
SUBROUTINE TEB_FORCING_COPY_COLUMN(YDEST, KDEST, YSRC, KSRC)
!! Copy all inputs, including XUNDEF and the shared timestamp. The time
!! applies to the entire destination block. No array is reallocated.
TYPE(TEB_FORCING_INP_t), INTENT(INOUT) :: YDEST  ! Allocated destination, other cells retained
INTEGER,                 INTENT(IN)    :: KDEST  ! Destination cell (1 in a single column)
TYPE(TEB_FORCING_INP_t), INTENT(IN)    :: YSRC   ! Read-only host inputs
INTEGER,                 INTENT(IN)    :: KSRC   ! Source cell in the current storage order
!
YDEST%TTIME             = YSRC%TTIME
YDEST%XLON(KDEST)       = YSRC%XLON(KSRC)
YDEST%XLAT(KDEST)       = YSRC%XLAT(KSRC)
YDEST%XZREF(KDEST)      = YSRC%XZREF(KSRC)
YDEST%XU(KDEST)         = YSRC%XU(KSRC)
YDEST%XV(KDEST)         = YSRC%XV(KSRC)
YDEST%XTA(KDEST)        = YSRC%XTA(KSRC)
YDEST%XQA(KDEST)        = YSRC%XQA(KSRC)
YDEST%XPS(KDEST)        = YSRC%XPS(KSRC)
YDEST%XRHOA(KDEST)      = YSRC%XRHOA(KSRC)
YDEST%XPA(KDEST)        = YSRC%XPA(KSRC)
YDEST%XRAIN(KDEST)      = YSRC%XRAIN(KSRC)
YDEST%XSNOW(KDEST)      = YSRC%XSNOW(KSRC)
YDEST%XLW(KDEST)        = YSRC%XLW(KSRC)
YDEST%XDIR_SW(KDEST,:)  = YSRC%XDIR_SW(KSRC,:)
YDEST%XSCA_SW(KDEST,:)  = YSRC%XSCA_SW(KSRC,:)
END SUBROUTINE TEB_FORCING_COPY_COLUMN
!
!------------------------------------------------------------------------------
!*      3.   RELEASE THE STORAGE OWNED BY EACH TYPE
!------------------------------------------------------------------------------
SUBROUTINE DEALLOC_TEB_FORCING_INP(YTEB_FORCING)
!! Release any allocated inputs and reset the block clock.
TYPE(TEB_FORCING_INP_t), INTENT(INOUT) :: YTEB_FORCING  ! Host block, empty on return
!
YTEB_FORCING = TEB_FORCING_INP_t()
END SUBROUTINE DEALLOC_TEB_FORCING_INP
!
SUBROUTINE DEALLOC_TEB_FORCING(YTEB_FORCING)
!! Release inherited and local arrays, including a partially allocated column.
TYPE(TEB_FORCING_t), INTENT(INOUT) :: YTEB_FORCING  ! Physics workspace, empty on return
!
YTEB_FORCING = TEB_FORCING_t()
END SUBROUTINE DEALLOC_TEB_FORCING
!
!------------------------------------------------------------------------------
!*      4.   SET AND DECODE THE BLOCK CLOCK
!------------------------------------------------------------------------------
SUBROUTINE TEB_SET_TIME_FROM_STAMP(TTIME, STAMP)
!! Assign a validated UTC timestamp, preserving fractional seconds.
TYPE(DATE_TIME), INTENT(OUT) :: TTIME  ! Validated block time (UTC)
TYPE(DATE_TIME), INTENT(IN)  :: STAMP  ! Supplied date and seconds since midnight UTC
!
CALL TEB_CHECK_TIME(STAMP)
TTIME = STAMP
END SUBROUTINE TEB_SET_TIME_FROM_STAMP
!
SUBROUTINE TEB_CHECK_TIME(STAMP)
!! Reject invalid UTC dates and times before processing the first active cell.
TYPE(DATE_TIME), INTENT(IN) :: STAMP  ! Block date and seconds since midnight
!
IF (STAMP%TDATE%YEAR < 1) ERROR STOP 'TEB_SET_TIME: teb_year must be positive'
IF (STAMP%TDATE%MONTH < 1 .OR. STAMP%TDATE%MONTH > 12) &
  ERROR STOP 'TEB_SET_TIME: teb_month must be in 1..12'
IF (STAMP%TDATE%DAY < 1 .OR. STAMP%TDATE%DAY > days_in_month(STAMP%TDATE%YEAR, STAMP%TDATE%MONTH)) &
  ERROR STOP 'TEB_SET_TIME: invalid teb_day for teb_year and teb_month'
IF (.NOT. IEEE_IS_FINITE(STAMP%TIME)) ERROR STOP 'TEB_SET_TIME: teb_hour_seconds must be finite'
IF (STAMP%TIME < 0. .OR. STAMP%TIME >= 86400.) &
  ERROR STOP 'TEB_SET_TIME: teb_hour_seconds must be in [0, 86400)'
END SUBROUTINE TEB_CHECK_TIME
!
SUBROUTINE TEB_SET_TIME_FROM_PARTS(TTIME, TEB_YEAR, TEB_MONTH, TEB_DAY, TEB_HOUR, TEB_MIN, TEB_SEC, TEB_HOUR_SECONDS)
!! The integer clock must agree with the whole seconds of the supplied time.
TYPE(DATE_TIME), INTENT(OUT) :: TTIME                ! Validated block time (UTC)
INTEGER,         INTENT(IN)  :: TEB_YEAR             ! Gregorian year
INTEGER,         INTENT(IN)  :: TEB_MONTH            ! Month (1 to 12)
INTEGER,         INTENT(IN)  :: TEB_DAY              ! Day of the month
INTEGER,         INTENT(IN)  :: TEB_HOUR             ! UTC hour (0 to 23)
INTEGER,         INTENT(IN)  :: TEB_MIN              ! Minute within the hour (0 to 59)
INTEGER,         INTENT(IN)  :: TEB_SEC              ! Whole seconds within the minute (0 to 59)
REAL,            INTENT(IN)  :: TEB_HOUR_SECONDS(1)  ! Seconds since midnight UTC, including fractions
!
CALL TEB_SET_TIME_FROM_STAMP(TTIME, DATE_TIME(DATE(TEB_YEAR, TEB_MONTH, TEB_DAY), TEB_HOUR_SECONDS(1)))
IF (TEB_HOUR < 0 .OR. TEB_HOUR > 23) ERROR STOP 'TEB_SET_TIME: teb_hour must be in 0..23'
IF (TEB_MIN < 0 .OR. TEB_MIN > 59) ERROR STOP 'TEB_SET_TIME: teb_min must be in 0..59'
IF (TEB_SEC < 0 .OR. TEB_SEC > 59) ERROR STOP 'TEB_SET_TIME: teb_sec must be in 0..59'
IF (INT(TTIME%TIME) /= 3600*TEB_HOUR + 60*TEB_MIN + TEB_SEC) &
  ERROR STOP 'TEB_SET_TIME: teb_hour, teb_min and teb_sec disagree with teb_hour_seconds'
END SUBROUTINE TEB_SET_TIME_FROM_PARTS
!
PURE FUNCTION TEB_TIME_HMS(TTIME) RESULT(IHMS)
!! Decode the integer clock without rounding the time used by the physics.
TYPE(DATE_TIME), INTENT(IN) :: TTIME    ! Block timestamp (UTC)
INTEGER                     :: IHMS(3)  ! Hour, minute and whole second, in that order
!
IHMS(1) = INT(TTIME%TIME / 3600.)
IHMS(2) = INT(MOD(TTIME%TIME, 3600.) / 60.)
IHMS(3) = INT(MOD(TTIME%TIME, 60.))
END FUNCTION TEB_TIME_HMS
!
END MODULE MODD_TEB_FORCING_n
