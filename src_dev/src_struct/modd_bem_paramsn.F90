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
!!    one column. BEM_PARAMS_t adds indoor geometry and view factors.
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
!!------------------------------------------------------------------------------
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
IMPLICIT NONE
!--------------------------------------------------------------------------

TYPE BEM_PARAMS_INP_t
!
! Setpoints, glazing and air exchange
!
  REAL, POINTER, DIMENSION(:)      :: XTCOOL_TARGET   ! Indoor cooling setpoint (K)
  REAL, POINTER, DIMENSION(:)      :: XTHEAT_TARGET   ! Indoor heating setpoint (K)
  REAL, POINTER, DIMENSION(:)      :: XGR             ! Glazed fraction of the facade (-)
  REAL, POINTER, DIMENSION(:)      :: XINF            ! Infiltration rate (air changes per hour)
  REAL, POINTER, DIMENSION(:)      :: XV_VENT         ! Ventilation rate (air changes per hour)
  REAL, POINTER, DIMENSION(:)      :: XCAP_SYS_HEAT   ! Heating capacity per unit building footprint (W m-2)
  REAL, POINTER, DIMENSION(:)      :: XCOP_RAT        ! Rated coefficient of performance for cooling (-)
!
! Floor and internal mass properties (column, layer)
!
  REAL, POINTER, DIMENSION(:,:)    :: XHC_FLOOR       ! Volumetric heat capacity of floor layers (J m-3 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XTC_FLOOR       ! Thermal conductivity of floor layers (W m-1 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XD_FLOOR        ! Thickness of floor layers (m)
!
! Internal heat gains, glazing and HVAC coefficients
!
  REAL, POINTER, DIMENSION(:)      :: XQIN            ! Base internal heat gains per unit floor area (W m-2)
  REAL, POINTER, DIMENSION(:)      :: XQIN_FRAD       ! Radiant fraction of internal heat gains (-)
  REAL, POINTER, DIMENSION(:)      :: XQIN_FLAT       ! Latent fraction of internal heat gains (-)
  REAL, POINTER, DIMENSION(:)      :: XSHGC           ! Solar heat gain coefficient of windows (-)
  REAL, POINTER, DIMENSION(:)      :: XSHGC_SH        ! Solar heat gain coefficient with shading (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WASTE_CAN    ! Fraction of waste heat released into the canyon (-)
  REAL, POINTER, DIMENSION(:)      :: XF_WATER_COND   ! Evaporative fraction of condenser heat (-)
  REAL, POINTER, DIMENSION(:)      :: XEFF_HEAT       ! Heating system efficiency (-)
  REAL, POINTER, DIMENSION(:)      :: XHR_TARGET      ! Indoor relative humidity setpoint (-)
!
! Storey height and window thermal properties
!
  REAL, POINTER, DIMENSION(:)      :: XFLOOR_HEIGHT   ! Nominal storey height (m)
  REAL, POINTER, DIMENSION(:)      :: XU_WIN          ! Window U-factor (W m-2 K-1)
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
! Use INIT before allocating selected components of a local workspace.
! The full allocator below supplies storage for every pointer component.

SUBROUTINE BEM_PARAMS_INP_INIT(YBEM_PARAMS)
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: YBEM_PARAMS  ! Column inputs
!
NULLIFY(YBEM_PARAMS%XTCOOL_TARGET)
NULLIFY(YBEM_PARAMS%XTHEAT_TARGET)
NULLIFY(YBEM_PARAMS%XGR)
NULLIFY(YBEM_PARAMS%XINF)
NULLIFY(YBEM_PARAMS%XV_VENT)
NULLIFY(YBEM_PARAMS%XCAP_SYS_HEAT)
NULLIFY(YBEM_PARAMS%XCOP_RAT)
NULLIFY(YBEM_PARAMS%XHC_FLOOR)
NULLIFY(YBEM_PARAMS%XTC_FLOOR)
NULLIFY(YBEM_PARAMS%XD_FLOOR)
NULLIFY(YBEM_PARAMS%XQIN)
NULLIFY(YBEM_PARAMS%XQIN_FRAD)
NULLIFY(YBEM_PARAMS%XQIN_FLAT)
NULLIFY(YBEM_PARAMS%XSHGC)
NULLIFY(YBEM_PARAMS%XSHGC_SH)
NULLIFY(YBEM_PARAMS%XF_WASTE_CAN)
NULLIFY(YBEM_PARAMS%XF_WATER_COND)
NULLIFY(YBEM_PARAMS%XEFF_HEAT)
NULLIFY(YBEM_PARAMS%XHR_TARGET)
NULLIFY(YBEM_PARAMS%XFLOOR_HEIGHT)
NULLIFY(YBEM_PARAMS%XU_WIN)
END SUBROUTINE BEM_PARAMS_INP_INIT

SUBROUTINE BEM_PARAMS_INIT(YBEM_PARAMS)
TYPE(BEM_PARAMS_t), INTENT(INOUT) :: YBEM_PARAMS   ! Full column parameters
REAL(KIND=JPRB)                   :: ZHOOK_HANDLE  ! Profiling handle
!
IF (LHOOK) CALL DR_HOOK("MODD_BEM_PARAMS_n:BEM_PARAMS_INIT",0,ZHOOK_HANDLE)
CALL BEM_PARAMS_INP_INIT(YBEM_PARAMS%BEM_PARAMS_INP_t)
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

SUBROUTINE ALLOC_BEM_PARAMS_INP(YBEM_PARAMS, KFLOOR_LAYER)
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: YBEM_PARAMS  ! Column inputs
INTEGER, OPTIONAL, INTENT(IN)         :: KFLOOR_LAYER ! Floor layer count (five if omitted)
INTEGER                               :: ILAYERS      ! Floor and internal mass layers
!
ILAYERS = 5
IF (PRESENT(KFLOOR_LAYER)) ILAYERS = KFLOOR_LAYER
CALL BEM_PARAMS_INP_INIT(YBEM_PARAMS)
ALLOCATE(YBEM_PARAMS%XTCOOL_TARGET(1))
ALLOCATE(YBEM_PARAMS%XTHEAT_TARGET(1))
ALLOCATE(YBEM_PARAMS%XGR(1))
ALLOCATE(YBEM_PARAMS%XINF(1))
ALLOCATE(YBEM_PARAMS%XV_VENT(1))
ALLOCATE(YBEM_PARAMS%XCAP_SYS_HEAT(1))
ALLOCATE(YBEM_PARAMS%XCOP_RAT(1))
ALLOCATE(YBEM_PARAMS%XHC_FLOOR(1,ILAYERS))
ALLOCATE(YBEM_PARAMS%XTC_FLOOR(1,ILAYERS))
ALLOCATE(YBEM_PARAMS%XD_FLOOR(1,ILAYERS))
ALLOCATE(YBEM_PARAMS%XQIN(1))
ALLOCATE(YBEM_PARAMS%XQIN_FRAD(1))
ALLOCATE(YBEM_PARAMS%XQIN_FLAT(1))
ALLOCATE(YBEM_PARAMS%XSHGC(1))
ALLOCATE(YBEM_PARAMS%XSHGC_SH(1))
ALLOCATE(YBEM_PARAMS%XF_WASTE_CAN(1))
ALLOCATE(YBEM_PARAMS%XF_WATER_COND(1))
ALLOCATE(YBEM_PARAMS%XEFF_HEAT(1))
ALLOCATE(YBEM_PARAMS%XHR_TARGET(1))
ALLOCATE(YBEM_PARAMS%XFLOOR_HEIGHT(1))
ALLOCATE(YBEM_PARAMS%XU_WIN(1))
END SUBROUTINE ALLOC_BEM_PARAMS_INP

SUBROUTINE ALLOC_BEM_PARAMS(YBEM_PARAMS, KFLOOR_LAYER)
TYPE(BEM_PARAMS_t), INTENT(INOUT) :: YBEM_PARAMS   ! Full column parameters
INTEGER, INTENT(IN)               :: KFLOOR_LAYER  ! Number of floor and internal mass layers
!
CALL ALLOC_BEM_PARAMS_INP(YBEM_PARAMS%BEM_PARAMS_INP_t, KFLOOR_LAYER)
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
!*      3.   RESTORE INPUTS WITHOUT HOST ARGUMENTS
!------------------------------------------------------------------------------

SUBROUTINE BEM_PARAMS_SET_DEFAULTS(YBEM_PARAMS)
! Use the same five-layer floor for the physics and the offline metadata.
! Preserve host setpoints, glazing fraction, air exchange and HVAC inputs.
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: YBEM_PARAMS  ! Allocated column inputs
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
!*      4.   RELEASE THE STORAGE OWNED BY EACH TYPE
!------------------------------------------------------------------------------

SUBROUTINE DEALLOC_BEM_PARAMS_INP(YBEM_PARAMS)
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: YBEM_PARAMS  ! Column inputs
!
DEALLOCATE(YBEM_PARAMS%XTCOOL_TARGET)
DEALLOCATE(YBEM_PARAMS%XTHEAT_TARGET)
DEALLOCATE(YBEM_PARAMS%XGR)
DEALLOCATE(YBEM_PARAMS%XINF)
DEALLOCATE(YBEM_PARAMS%XV_VENT)
DEALLOCATE(YBEM_PARAMS%XCAP_SYS_HEAT)
DEALLOCATE(YBEM_PARAMS%XCOP_RAT)
DEALLOCATE(YBEM_PARAMS%XHC_FLOOR)
DEALLOCATE(YBEM_PARAMS%XTC_FLOOR)
DEALLOCATE(YBEM_PARAMS%XD_FLOOR)
DEALLOCATE(YBEM_PARAMS%XQIN)
DEALLOCATE(YBEM_PARAMS%XQIN_FRAD)
DEALLOCATE(YBEM_PARAMS%XQIN_FLAT)
DEALLOCATE(YBEM_PARAMS%XSHGC)
DEALLOCATE(YBEM_PARAMS%XSHGC_SH)
DEALLOCATE(YBEM_PARAMS%XF_WASTE_CAN)
DEALLOCATE(YBEM_PARAMS%XF_WATER_COND)
DEALLOCATE(YBEM_PARAMS%XEFF_HEAT)
DEALLOCATE(YBEM_PARAMS%XHR_TARGET)
DEALLOCATE(YBEM_PARAMS%XFLOOR_HEIGHT)
DEALLOCATE(YBEM_PARAMS%XU_WIN)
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
