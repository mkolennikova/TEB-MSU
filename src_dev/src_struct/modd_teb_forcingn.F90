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
!!        Carry the UTC timestamp with the forcing.
!!        Retain the wind components and diagnose speed in CALL_DRIVER.
!!        Separate host inputs from the independently owned working column
!!        and copy one cell at a time, including missing values.
!!------------------------------------------------------------------------------
USE MODD_TYPE_DATE_SURF, ONLY : DATE_TIME
USE MODD_SURF_PAR,       ONLY : XUNDEF
IMPLICIT NONE
PRIVATE
!
PUBLIC :: TEB_FORCING_INP_t, ALLOC_TEB_FORCING_INP, DEALLOC_TEB_FORCING_INP
PUBLIC :: TEB_FORCING_COPY_COLUMN
PUBLIC :: TEB_FORCING_t, ALLOC_TEB_FORCING, DEALLOC_TEB_FORCING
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
END MODULE MODD_TEB_FORCING_n
