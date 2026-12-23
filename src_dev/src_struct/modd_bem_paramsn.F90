!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt
!SFX_LIC for details. version 1.
!     ######################
      MODULE MODD_BEM_PARAMS_n
!     ######################
!
!!****  *MODD_BEM_PARAMS_n - static parameters of the building (BEM)
!!
!!    PURPOSE
!!    -------
!!    BEM_PARAMS_INP_t holds supplied and defaulted building inputs for
!!    a block. BEM_PARAMS_t adds indoor geometry and view factors.
!!    Physics reads both sets through BPARAMS. Indoor state and window
!!    optics remain in BEM_t.
!!
!!    REFERENCE
!!    ---------
!!    TEB_MSU_containers.md, section 5.6
!!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Create the static BEM parameter container and its allocation/lifecycle
!!        routines, separate from prognostic state.
!!      12/2026 -- mvarentsov
!!        Move the ventilation mode to the shared building options.
!!        Separate building inputs from indoor geometry and view factors.
!!        Share input defaults with the offline material metadata.
!!        Own building inputs by block and copy them by column.
!!        Store cold-start values separately from evolving indoor state.
!!------------------------------------------------------------------------------
USE MODD_SURF_PAR, ONLY : XUNDEF
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
IMPLICIT NONE
PRIVATE :: XUNDEF
!--------------------------------------------------------------------------

TYPE BEM_PARAMS_INP_t
! The first index selects the block cell. The second selects a material
! layer. A physics column has a first dimension of one.
!
! Setpoints, glazing and air exchange
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XTCOOL_TARGET   ! Indoor cooling setpoint (K)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XTHEAT_TARGET   ! Indoor heating setpoint (K)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XGR             ! Glazed fraction of the facade (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XINF            ! Infiltration rate (air changes per hour)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XV_VENT         ! Ventilation rate (air changes per hour)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XCAP_SYS_HEAT   ! Heating capacity per unit building footprint (W m-2)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XCOP_RAT        ! Rated coefficient of performance for cooling (-)
!
! Cold-start inputs by cell. XUNDEF requests the cooling setpoint for
! temperature or 50% relative humidity at the first forcing pressure.
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XTI_BLD_INIT      ! Initial indoor temperature (K)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XQI_BLD_INIT      ! Initial indoor specific humidity (kg kg-1)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XCAP_SYS_RAT_INIT ! Rated cooling capacity per floor area (W m-2)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XM_SYS_RAT_INIT   ! Rated airflow per building footprint (kg m-2 s-1)
!
! Floor and internal mass properties (column, layer)
!
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XHC_FLOOR       ! Volumetric heat capacity of floor layers (J m-3 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XTC_FLOOR       ! Thermal conductivity of floor layers (W m-1 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XD_FLOOR        ! Thickness of floor layers (m)
!
! Internal heat gains, glazing and HVAC coefficients
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XQIN            ! Base internal heat gains per unit floor area (W m-2)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XQIN_FRAD       ! Radiant fraction of internal heat gains (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XQIN_FLAT       ! Latent fraction of internal heat gains (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XSHGC           ! Solar heat gain coefficient of windows (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XSHGC_SH        ! Solar heat gain coefficient with shading (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XF_WASTE_CAN    ! Fraction of waste heat released into the canyon (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XF_WATER_COND   ! Evaporative fraction of condenser heat (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XEFF_HEAT       ! Heating system efficiency (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XHR_TARGET      ! Indoor relative humidity setpoint (-)
!
! Storey height and window thermal properties
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XFLOOR_HEIGHT   ! Nominal storey height (m)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XU_WIN          ! Window U-factor (W m-2 K-1)
!
END TYPE BEM_PARAMS_INP_t

TYPE, EXTENDS(BEM_PARAMS_INP_t) :: BEM_PARAMS_t
!
! Indoor geometry and view factors computed by BEM_MORPHO
!
  REAL, POINTER, DIMENSION(:)      :: XN_FLOOR        ! Number of floors (-)
  REAL, POINTER, DIMENSION(:)      :: XGLAZ_O_BLD     ! Window area per unit building footprint (-)
  REAL, POINTER, DIMENSION(:)      :: XMASS_O_BLD     ! Internal mass area per unit building footprint (-)
  REAL, POINTER, DIMENSION(:)      :: XFLOOR_HW_RATIO ! Height-to-width ratio of one storey (-)
  REAL, POINTER, DIMENSION(:)      :: XF_FLOOR_MASS   ! Floor to internal mass (-)
  REAL, POINTER, DIMENSION(:)      :: XF_FLOOR_WALL   ! Floor to wall (-)
  REAL, POINTER, DIMENSION(:)      :: XF_FLOOR_WIN    ! Floor to window (-)
  REAL, POINTER, DIMENSION(:)      :: XF_FLOOR_ROOF   ! Floor to roof (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WALL_FLOOR   ! Wall to floor (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WALL_MASS    ! Wall to internal mass (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WALL_WIN     ! Wall to window (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WIN_FLOOR    ! Window to floor (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WIN_MASS     ! Window to internal mass (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WIN_WALL     ! Window to wall (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WIN_WIN      ! Window to window (-)
  REAL, POINTER, DIMENSION(:)      :: XF_MASS_FLOOR   ! Internal mass to floor (-)
  REAL, POINTER, DIMENSION(:)      :: XF_MASS_WALL    ! Internal mass to wall (-)
  REAL, POINTER, DIMENSION(:)      :: XF_MASS_WIN     ! Internal mass to window (-)
!
END TYPE BEM_PARAMS_t

CONTAINS
!------------------------------------------------------------------------------
!*      1.   INITIALIZE UNALLOCATED CONTAINERS
!------------------------------------------------------------------------------
! Initialize the extension before allocating selected workspace fields.
SUBROUTINE BEM_PARAMS_INIT(YBEM_PARAMS)
TYPE(BEM_PARAMS_t), INTENT(OUT)   :: YBEM_PARAMS   ! Unallocated column
REAL(KIND=JPRB)                   :: ZHOOK_HANDLE  ! Profiling handle
!
IF (LHOOK) CALL DR_HOOK("MODD_BEM_PARAMS_n:BEM_PARAMS_INIT",0,ZHOOK_HANDLE)
NULLIFY(YBEM_PARAMS%XN_FLOOR)
NULLIFY(YBEM_PARAMS%XGLAZ_O_BLD)
NULLIFY(YBEM_PARAMS%XMASS_O_BLD)
NULLIFY(YBEM_PARAMS%XFLOOR_HW_RATIO)
NULLIFY(YBEM_PARAMS%XF_FLOOR_MASS)
NULLIFY(YBEM_PARAMS%XF_FLOOR_WALL)
NULLIFY(YBEM_PARAMS%XF_FLOOR_WIN)
NULLIFY(YBEM_PARAMS%XF_FLOOR_ROOF)
NULLIFY(YBEM_PARAMS%XF_WALL_FLOOR)
NULLIFY(YBEM_PARAMS%XF_WALL_MASS)
NULLIFY(YBEM_PARAMS%XF_WALL_WIN)
NULLIFY(YBEM_PARAMS%XF_WIN_FLOOR)
NULLIFY(YBEM_PARAMS%XF_WIN_MASS)
NULLIFY(YBEM_PARAMS%XF_WIN_WALL)
NULLIFY(YBEM_PARAMS%XF_WIN_WIN)
NULLIFY(YBEM_PARAMS%XF_MASS_FLOOR)
NULLIFY(YBEM_PARAMS%XF_MASS_WALL)
NULLIFY(YBEM_PARAMS%XF_MASS_WIN)
IF (LHOOK) CALL DR_HOOK("MODD_BEM_PARAMS_n:BEM_PARAMS_INIT",1,ZHOOK_HANDLE)
END SUBROUTINE BEM_PARAMS_INIT

!------------------------------------------------------------------------------
!*      2.   ALLOCATE INPUTS OR A COMPLETE PHYSICS COLUMN
!------------------------------------------------------------------------------

SUBROUTINE ALLOC_BEM_PARAMS_INP(YBEM_PARAMS, KNVEC, KFLOOR_LAYER)
!! Allocate independent block storage. INTENT(OUT) releases any old arrays.
TYPE(BEM_PARAMS_INP_t), INTENT(OUT)   :: YBEM_PARAMS  ! Inputs for the host block or a single workspace column
INTEGER, INTENT(IN)                   :: KNVEC        ! Number of cells in the block
INTEGER, OPTIONAL, INTENT(IN)         :: KFLOOR_LAYER ! Floor layer count (five if omitted)
INTEGER                               :: ILAYERS      ! Floor and internal mass layers
!
ILAYERS = 5
IF (PRESENT(KFLOOR_LAYER)) ILAYERS = KFLOOR_LAYER
IF (KNVEC < 1) ERROR STOP 'ALLOC_BEM_PARAMS_INP: block size must be positive'
IF (ILAYERS /= 5) ERROR STOP 'ALLOC_BEM_PARAMS_INP: floor requires five layers'
ALLOCATE(YBEM_PARAMS%XTCOOL_TARGET(KNVEC))
ALLOCATE(YBEM_PARAMS%XTHEAT_TARGET(KNVEC))
ALLOCATE(YBEM_PARAMS%XGR(KNVEC))
ALLOCATE(YBEM_PARAMS%XINF(KNVEC))
ALLOCATE(YBEM_PARAMS%XV_VENT(KNVEC))
ALLOCATE(YBEM_PARAMS%XCAP_SYS_HEAT(KNVEC))
ALLOCATE(YBEM_PARAMS%XCOP_RAT(KNVEC))
ALLOCATE(YBEM_PARAMS%XTI_BLD_INIT(KNVEC))
ALLOCATE(YBEM_PARAMS%XQI_BLD_INIT(KNVEC))
ALLOCATE(YBEM_PARAMS%XCAP_SYS_RAT_INIT(KNVEC))
ALLOCATE(YBEM_PARAMS%XM_SYS_RAT_INIT(KNVEC))
ALLOCATE(YBEM_PARAMS%XHC_FLOOR(KNVEC,ILAYERS))
ALLOCATE(YBEM_PARAMS%XTC_FLOOR(KNVEC,ILAYERS))
ALLOCATE(YBEM_PARAMS%XD_FLOOR(KNVEC,ILAYERS))
ALLOCATE(YBEM_PARAMS%XQIN(KNVEC))
ALLOCATE(YBEM_PARAMS%XQIN_FRAD(KNVEC))
ALLOCATE(YBEM_PARAMS%XQIN_FLAT(KNVEC))
ALLOCATE(YBEM_PARAMS%XSHGC(KNVEC))
ALLOCATE(YBEM_PARAMS%XSHGC_SH(KNVEC))
ALLOCATE(YBEM_PARAMS%XF_WASTE_CAN(KNVEC))
ALLOCATE(YBEM_PARAMS%XF_WATER_COND(KNVEC))
ALLOCATE(YBEM_PARAMS%XEFF_HEAT(KNVEC))
ALLOCATE(YBEM_PARAMS%XHR_TARGET(KNVEC))
ALLOCATE(YBEM_PARAMS%XFLOOR_HEIGHT(KNVEC))
ALLOCATE(YBEM_PARAMS%XU_WIN(KNVEC))
YBEM_PARAMS%XTI_BLD_INIT(:)      = XUNDEF
YBEM_PARAMS%XQI_BLD_INIT(:)      = XUNDEF
YBEM_PARAMS%XCAP_SYS_RAT_INIT(:) = 100.
YBEM_PARAMS%XM_SYS_RAT_INIT(:)   = 0.0067
CALL BEM_PARAMS_SET_DEFAULTS(YBEM_PARAMS)
END SUBROUTINE ALLOC_BEM_PARAMS_INP

SUBROUTINE ALLOC_BEM_PARAMS(YBEM_PARAMS, KFLOOR_LAYER)
TYPE(BEM_PARAMS_t), INTENT(INOUT) :: YBEM_PARAMS   ! Full column parameters
INTEGER, INTENT(IN)               :: KFLOOR_LAYER  ! Number of floor and internal mass layers
!
CALL ALLOC_BEM_PARAMS_INP(YBEM_PARAMS%BEM_PARAMS_INP_t, 1, KFLOOR_LAYER)
ALLOCATE(YBEM_PARAMS%XN_FLOOR(1))
ALLOCATE(YBEM_PARAMS%XGLAZ_O_BLD(1))
ALLOCATE(YBEM_PARAMS%XMASS_O_BLD(1))
ALLOCATE(YBEM_PARAMS%XFLOOR_HW_RATIO(1))
ALLOCATE(YBEM_PARAMS%XF_FLOOR_MASS(1))
ALLOCATE(YBEM_PARAMS%XF_FLOOR_WALL(1))
ALLOCATE(YBEM_PARAMS%XF_FLOOR_WIN(1))
ALLOCATE(YBEM_PARAMS%XF_FLOOR_ROOF(1))
ALLOCATE(YBEM_PARAMS%XF_WALL_FLOOR(1))
ALLOCATE(YBEM_PARAMS%XF_WALL_MASS(1))
ALLOCATE(YBEM_PARAMS%XF_WALL_WIN(1))
ALLOCATE(YBEM_PARAMS%XF_WIN_FLOOR(1))
ALLOCATE(YBEM_PARAMS%XF_WIN_MASS(1))
ALLOCATE(YBEM_PARAMS%XF_WIN_WALL(1))
ALLOCATE(YBEM_PARAMS%XF_WIN_WIN(1))
ALLOCATE(YBEM_PARAMS%XF_MASS_FLOOR(1))
ALLOCATE(YBEM_PARAMS%XF_MASS_WALL(1))
ALLOCATE(YBEM_PARAMS%XF_MASS_WIN(1))
END SUBROUTINE ALLOC_BEM_PARAMS

!------------------------------------------------------------------------------
!*      3.   RESTORE DEFAULTS FOR INPUTS WITHOUT NAMELIST KEYS
!------------------------------------------------------------------------------

SUBROUTINE BEM_PARAMS_SET_DEFAULTS(YBEM_PARAMS)
! Use the same five-layer floor for the physics and the offline metadata.
! Preserve host setpoints, glazing fraction, air exchange and HVAC inputs.
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: YBEM_PARAMS  ! Allocated block inputs
INTEGER                               :: J            ! Column index
!
IF (SIZE(YBEM_PARAMS%XD_FLOOR,2) /= 5) ERROR STOP 'BEM_PARAMS_SET_DEFAULTS: floor requires five layers'
YBEM_PARAMS%XFLOOR_HEIGHT(:) = 3.0
YBEM_PARAMS%XHC_FLOOR(:,:)   = 2016000.
YBEM_PARAMS%XTC_FLOOR(:,:)   = 1.95
DO J = 1, SIZE(YBEM_PARAMS%XD_FLOOR,1)
  YBEM_PARAMS%XD_FLOOR(J,:) = [0.001, 0.0064074074, 0.014814815, 0.044444444, 0.13333333]
END DO
!
YBEM_PARAMS%XQIN(:)          = 5.8
YBEM_PARAMS%XQIN_FRAD(:)     = 0.2
YBEM_PARAMS%XQIN_FLAT(:)     = 0.2
YBEM_PARAMS%XU_WIN(:)        = 2.716
YBEM_PARAMS%XSHGC(:)         = 0.763
YBEM_PARAMS%XSHGC_SH(:)      = 0.025
YBEM_PARAMS%XF_WATER_COND(:) = 0.
YBEM_PARAMS%XF_WASTE_CAN(:)  = 1.0
YBEM_PARAMS%XEFF_HEAT(:)     = 0.9
YBEM_PARAMS%XHR_TARGET(:)    = 0.5
END SUBROUTINE BEM_PARAMS_SET_DEFAULTS

!------------------------------------------------------------------------------
!*      4.   COPY ONE CELL BETWEEN INDEPENDENT, CONFORMABLE BLOCKS
!------------------------------------------------------------------------------

SUBROUTINE BEM_PARAMS_COPY_COLUMN(YDEST, KDEST, YSRC, KSRC)
!! Copy inputs only. Array sections keep the destination allocation intact.
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: YDEST  ! Replace cell KDEST and retain all other cells
INTEGER, INTENT(IN)                   :: KDEST  ! Destination cell (one in the physics workspace)
TYPE(BEM_PARAMS_INP_t), INTENT(IN)    :: YSRC   ! Source block with matching layer counts
INTEGER, INTENT(IN)                   :: KSRC   ! Source cell
!
YDEST%XTCOOL_TARGET(KDEST)      = YSRC%XTCOOL_TARGET(KSRC)
YDEST%XTHEAT_TARGET(KDEST)      = YSRC%XTHEAT_TARGET(KSRC)
YDEST%XGR(KDEST)                = YSRC%XGR(KSRC)
YDEST%XINF(KDEST)               = YSRC%XINF(KSRC)
YDEST%XV_VENT(KDEST)            = YSRC%XV_VENT(KSRC)
YDEST%XCAP_SYS_HEAT(KDEST)      = YSRC%XCAP_SYS_HEAT(KSRC)
YDEST%XCOP_RAT(KDEST)           = YSRC%XCOP_RAT(KSRC)
YDEST%XTI_BLD_INIT(KDEST)       = YSRC%XTI_BLD_INIT(KSRC)
YDEST%XQI_BLD_INIT(KDEST)       = YSRC%XQI_BLD_INIT(KSRC)
YDEST%XCAP_SYS_RAT_INIT(KDEST)  = YSRC%XCAP_SYS_RAT_INIT(KSRC)
YDEST%XM_SYS_RAT_INIT(KDEST)    = YSRC%XM_SYS_RAT_INIT(KSRC)
YDEST%XHC_FLOOR(KDEST,:)        = YSRC%XHC_FLOOR(KSRC,:)
YDEST%XTC_FLOOR(KDEST,:)        = YSRC%XTC_FLOOR(KSRC,:)
YDEST%XD_FLOOR(KDEST,:)         = YSRC%XD_FLOOR(KSRC,:)
YDEST%XQIN(KDEST)               = YSRC%XQIN(KSRC)
YDEST%XQIN_FRAD(KDEST)          = YSRC%XQIN_FRAD(KSRC)
YDEST%XQIN_FLAT(KDEST)          = YSRC%XQIN_FLAT(KSRC)
YDEST%XSHGC(KDEST)              = YSRC%XSHGC(KSRC)
YDEST%XSHGC_SH(KDEST)           = YSRC%XSHGC_SH(KSRC)
YDEST%XF_WASTE_CAN(KDEST)       = YSRC%XF_WASTE_CAN(KSRC)
YDEST%XF_WATER_COND(KDEST)      = YSRC%XF_WATER_COND(KSRC)
YDEST%XEFF_HEAT(KDEST)          = YSRC%XEFF_HEAT(KSRC)
YDEST%XHR_TARGET(KDEST)         = YSRC%XHR_TARGET(KSRC)
YDEST%XFLOOR_HEIGHT(KDEST)      = YSRC%XFLOOR_HEIGHT(KSRC)
YDEST%XU_WIN(KDEST)             = YSRC%XU_WIN(KSRC)
END SUBROUTINE BEM_PARAMS_COPY_COLUMN

!------------------------------------------------------------------------------
!*      5.   RELEASE THE STORAGE OWNED BY EACH TYPE
!------------------------------------------------------------------------------

SUBROUTINE DEALLOC_BEM_PARAMS_INP(YBEM_PARAMS)
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: YBEM_PARAMS  ! Reset all allocatable inputs, including partially filled blocks
!
YBEM_PARAMS = BEM_PARAMS_INP_t()
END SUBROUTINE DEALLOC_BEM_PARAMS_INP

SUBROUTINE DEALLOC_BEM_PARAMS(YBEM_PARAMS)
TYPE(BEM_PARAMS_t), INTENT(INOUT) :: YBEM_PARAMS  ! Full column parameters
!
DEALLOCATE(YBEM_PARAMS%XN_FLOOR)
DEALLOCATE(YBEM_PARAMS%XGLAZ_O_BLD)
DEALLOCATE(YBEM_PARAMS%XMASS_O_BLD)
DEALLOCATE(YBEM_PARAMS%XFLOOR_HW_RATIO)
DEALLOCATE(YBEM_PARAMS%XF_FLOOR_MASS)
DEALLOCATE(YBEM_PARAMS%XF_FLOOR_WALL)
DEALLOCATE(YBEM_PARAMS%XF_FLOOR_WIN)
DEALLOCATE(YBEM_PARAMS%XF_FLOOR_ROOF)
DEALLOCATE(YBEM_PARAMS%XF_WALL_FLOOR)
DEALLOCATE(YBEM_PARAMS%XF_WALL_MASS)
DEALLOCATE(YBEM_PARAMS%XF_WALL_WIN)
DEALLOCATE(YBEM_PARAMS%XF_WIN_FLOOR)
DEALLOCATE(YBEM_PARAMS%XF_WIN_MASS)
DEALLOCATE(YBEM_PARAMS%XF_WIN_WALL)
DEALLOCATE(YBEM_PARAMS%XF_WIN_WIN)
DEALLOCATE(YBEM_PARAMS%XF_MASS_FLOOR)
DEALLOCATE(YBEM_PARAMS%XF_MASS_WALL)
DEALLOCATE(YBEM_PARAMS%XF_MASS_WIN)
CALL DEALLOC_BEM_PARAMS_INP(YBEM_PARAMS%BEM_PARAMS_INP_t)
END SUBROUTINE DEALLOC_BEM_PARAMS

END MODULE MODD_BEM_PARAMS_n
