!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt
!SFX_LIC for details. version 1.
!     ######################
      MODULE MODD_TEB_PARAMS_n
!     ######################
!
!!****  *MODD_TEB_PARAMS_n - static parameters of the urban surface
!!
!!    PURPOSE
!!    -------
!!    TEB_PARAMS_INP_t holds the geometry, materials, building use and
!!    anthropogenic fluxes supplied or defaulted for one urban column.
!!    TEB_PARAMS_t adds calculated geometry and neutral aerodynamic
!!    lengths. Physics reads both sets through the same TPARAMS argument.
!!
!!    REFERENCE
!!    ---------
!!    TEB_MSU_containers.md, section 5.3
!!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Create the static TEB parameter container and its allocation/lifecycle
!!        routines, separate from prognostic state.
!!      11/2026 -- mvarentsov
!!        Carry the road, roof and snow momentum roughness with the parameters.
!!      12/2026 -- mvarentsov
!!        Define host profiles for layer thickness, capacity and conductivity.
!!        Store momentum roughness alongside other surface properties.
!!        Keep the traffic UTC offset with the column parameters.
!!        Separate inputs from derived geometry and neutral town lengths.
!!        Set DOE-2 multipliers and latent heat fluxes with the inputs.
!!------------------------------------------------------------------------------
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
IMPLICIT NONE
!--------------------------------------------------------------------------

TYPE TEB_MATERIAL_PROFILES_t
  REAL, ALLOCATABLE :: HCAP_RF(:,:), HCON_RF(:,:)
  REAL, ALLOCATABLE :: HCAP_RD(:,:), HCON_RD(:,:)
  REAL, ALLOCATABLE :: HCAP_WL(:,:), HCON_WL(:,:)
  ! Append depths to preserve positional constructors with six properties.
  REAL, ALLOCATABLE :: D_RF(:,:), D_RD(:,:), D_WL(:,:)
END TYPE TEB_MATERIAL_PROFILES_t

TYPE TEB_PARAMS_INP_t
!
! Canyon geometry, vegetation and frontal area
!
  REAL, POINTER, DIMENSION(:)      :: XROAD_DIR       ! Road azimuth clockwise from north (deg)
  REAL, POINTER, DIMENSION(:)      :: XGARDEN         ! Garden fraction of the urban area (-)
  REAL, POINTER, DIMENSION(:)      :: XGREENROOF      ! Green roof fraction of the roof area (-)
  REAL, POINTER, DIMENSION(:)      :: XBLD            ! Building plan area fraction (-)
  REAL, POINTER, DIMENSION(:)      :: XCAN_HW_RATIO   ! Canyon height-to-width ratio (-)
  REAL, POINTER, DIMENSION(:)      :: XBLD_HEIGHT     ! Building height (m)
  REAL, POINTER, DIMENSION(:,:)    :: XFAI            ! Frontal area index in eight directions (-)
!
! Roof materials and momentum roughness
!
  REAL, POINTER, DIMENSION(:)      :: XALB_ROOF       ! Roof albedo (-)
  REAL, POINTER, DIMENSION(:)      :: XEMIS_ROOF      ! Roof emissivity (-)
  REAL, POINTER, DIMENSION(:)      :: XZ0_ROOF        ! Roof momentum roughness length (m)
  REAL, POINTER, DIMENSION(:,:)    :: XHC_ROOF        ! Volumetric heat capacity of roof layers (J m-3 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XTC_ROOF        ! Thermal conductivity of roof layers (W m-1 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XD_ROOF         ! Thickness of roof layers (m)
!
! Road materials and momentum roughness
!
  REAL, POINTER, DIMENSION(:)      :: XALB_ROAD       ! Road albedo (-)
  REAL, POINTER, DIMENSION(:)      :: XEMIS_ROAD      ! Road emissivity (-)
  REAL, POINTER, DIMENSION(:)      :: XZ0_ROAD        ! Nominal road momentum roughness length (m)
  REAL, POINTER, DIMENSION(:,:)    :: XHC_ROAD        ! Volumetric heat capacity of road layers (J m-3 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XTC_ROAD        ! Thermal conductivity of road layers (W m-1 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XD_ROAD         ! Thickness of road layers (m)
!
! Wall materials and snow on roads and roofs
!
  REAL, POINTER, DIMENSION(:)      :: XALB_WALL       ! Wall albedo (-)
  REAL, POINTER, DIMENSION(:)      :: XEMIS_WALL      ! Wall emissivity (-)
  REAL, POINTER, DIMENSION(:,:)    :: XHC_WALL        ! Volumetric heat capacity of wall layers (J m-3 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XTC_WALL        ! Thermal conductivity of wall layers (W m-1 K-1)
  REAL, POINTER, DIMENSION(:,:)    :: XD_WALL         ! Thickness of wall layers (m)
  REAL, POINTER, DIMENSION(:)      :: XZ0_SNOW        ! Snow momentum roughness length (m)
!
! Building use and unoccupied temperature offsets
!
  REAL, POINTER, DIMENSION(:)      :: XRESIDENTIAL    ! Residential fraction of building use (-)
  REAL                             :: XDT_RES         ! Residential temperature offset (K)
  REAL                             :: XDT_OFF         ! Office temperature offset (K)
!
! Anthropogenic heat fluxes and traffic timing
!
  REAL, POINTER, DIMENSION(:)      :: XH_TRAFFIC_MEAN ! Annual mean traffic sensible heat flux (W m-2)
  REAL, POINTER, DIMENSION(:)      :: XLE_TRAFFIC     ! Traffic latent heat flux (W m-2)
  REAL, POINTER, DIMENSION(:)      :: XH_INDUSTRY     ! Industrial sensible heat flux (W m-2)
  REAL, POINTER, DIMENSION(:)      :: XLE_INDUSTRY    ! Industrial latent heat flux (W m-2)
  INTEGER, POINTER, DIMENSION(:)   :: NUTC_HOUR       ! Local time offset from UTC for traffic (h)
!
! Surface multipliers for the DOE-2 convection scheme
!
  REAL, POINTER, DIMENSION(:)      :: XROUGH_DOE_ROOF ! Roof convection multiplier (-)
  REAL, POINTER, DIMENSION(:)      :: XROUGH_DOE_WALL ! Wall convection multiplier (-)
!
END TYPE TEB_PARAMS_INP_t

TYPE, EXTENDS(TEB_PARAMS_INP_t) :: TEB_PARAMS_t
!
! Geometry and sky view factors computed for the current column
!
  REAL, POINTER, DIMENSION(:)      :: XROAD           ! Road fraction of the urban area (-)
  REAL, POINTER, DIMENSION(:)      :: XWALL_O_HOR     ! Wall area per unit horizontal area (-)
  REAL, POINTER, DIMENSION(:)      :: XROAD_O_GRND    ! Road fraction of the canyon floor (-)
  REAL, POINTER, DIMENSION(:)      :: XGARDEN_O_GRND  ! Garden fraction of the canyon floor (-)
  REAL, POINTER, DIMENSION(:)      :: XWALL_O_GRND    ! Wall area per unit canyon floor area (-)
  REAL, POINTER, DIMENSION(:)      :: XWALL_O_BLD     ! Opaque wall area per unit building footprint (-)
  REAL, POINTER, DIMENSION(:)      :: XSVF_ROAD       ! Road sky view factor (-)
  REAL, POINTER, DIMENSION(:)      :: XSVF_GARDEN     ! Garden sky view factor (-)
  REAL, POINTER, DIMENSION(:)      :: XSVF_WALL       ! Wall sky view factor (-)
!
! Neutral aerodynamic lengths before any stability correction
!
  REAL, POINTER, DIMENSION(:)      :: XZ0_TOWN_NEUTRAL ! Neutral town momentum roughness length (m)
  REAL, POINTER, DIMENSION(:)      :: XZD_TOWN_NEUTRAL ! Neutral town displacement height (m)
!
END TYPE TEB_PARAMS_t

CONTAINS
!------------------------------------------------------------------------------
!*      1.   INITIALIZE UNALLOCATED CONTAINERS
!------------------------------------------------------------------------------
! Use INIT before allocating selected components of a local workspace.
! The full allocator below supplies storage for every pointer component.

SUBROUTINE TEB_PARAMS_INP_INIT(YTEB_PARAMS)
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: YTEB_PARAMS  ! Column inputs
!
NULLIFY(YTEB_PARAMS%XROAD_DIR)
NULLIFY(YTEB_PARAMS%XGARDEN)
NULLIFY(YTEB_PARAMS%XGREENROOF)
NULLIFY(YTEB_PARAMS%XBLD)
NULLIFY(YTEB_PARAMS%XCAN_HW_RATIO)
NULLIFY(YTEB_PARAMS%XBLD_HEIGHT)
NULLIFY(YTEB_PARAMS%XFAI)
NULLIFY(YTEB_PARAMS%XALB_ROOF)
NULLIFY(YTEB_PARAMS%XEMIS_ROOF)
NULLIFY(YTEB_PARAMS%XZ0_ROOF)
NULLIFY(YTEB_PARAMS%XHC_ROOF)
NULLIFY(YTEB_PARAMS%XTC_ROOF)
NULLIFY(YTEB_PARAMS%XD_ROOF)
NULLIFY(YTEB_PARAMS%XALB_ROAD)
NULLIFY(YTEB_PARAMS%XEMIS_ROAD)
NULLIFY(YTEB_PARAMS%XZ0_ROAD)
NULLIFY(YTEB_PARAMS%XHC_ROAD)
NULLIFY(YTEB_PARAMS%XTC_ROAD)
NULLIFY(YTEB_PARAMS%XD_ROAD)
NULLIFY(YTEB_PARAMS%XALB_WALL)
NULLIFY(YTEB_PARAMS%XEMIS_WALL)
NULLIFY(YTEB_PARAMS%XHC_WALL)
NULLIFY(YTEB_PARAMS%XTC_WALL)
NULLIFY(YTEB_PARAMS%XD_WALL)
NULLIFY(YTEB_PARAMS%XZ0_SNOW)
NULLIFY(YTEB_PARAMS%XRESIDENTIAL)
NULLIFY(YTEB_PARAMS%XH_TRAFFIC_MEAN)
NULLIFY(YTEB_PARAMS%XLE_TRAFFIC)
NULLIFY(YTEB_PARAMS%XH_INDUSTRY)
NULLIFY(YTEB_PARAMS%XLE_INDUSTRY)
NULLIFY(YTEB_PARAMS%XROUGH_DOE_ROOF)
NULLIFY(YTEB_PARAMS%XROUGH_DOE_WALL)
NULLIFY(YTEB_PARAMS%NUTC_HOUR)
YTEB_PARAMS%XDT_RES = 0.
YTEB_PARAMS%XDT_OFF = 0.
END SUBROUTINE TEB_PARAMS_INP_INIT

SUBROUTINE TEB_PARAMS_INIT(YTEB_PARAMS)
TYPE(TEB_PARAMS_t), INTENT(INOUT) :: YTEB_PARAMS   ! Full column parameters
REAL(KIND=JPRB)                   :: ZHOOK_HANDLE  ! Profiling handle
!
IF (LHOOK) CALL DR_HOOK("MODD_TEB_PARAMS_n:TEB_PARAMS_INIT",0,ZHOOK_HANDLE)
CALL TEB_PARAMS_INP_INIT(YTEB_PARAMS%TEB_PARAMS_INP_t)
NULLIFY(YTEB_PARAMS%XROAD)
NULLIFY(YTEB_PARAMS%XWALL_O_HOR)
NULLIFY(YTEB_PARAMS%XROAD_O_GRND)
NULLIFY(YTEB_PARAMS%XGARDEN_O_GRND)
NULLIFY(YTEB_PARAMS%XWALL_O_GRND)
NULLIFY(YTEB_PARAMS%XWALL_O_BLD)
NULLIFY(YTEB_PARAMS%XSVF_ROAD)
NULLIFY(YTEB_PARAMS%XSVF_GARDEN)
NULLIFY(YTEB_PARAMS%XSVF_WALL)
NULLIFY(YTEB_PARAMS%XZ0_TOWN_NEUTRAL)
NULLIFY(YTEB_PARAMS%XZD_TOWN_NEUTRAL)
IF (LHOOK) CALL DR_HOOK("MODD_TEB_PARAMS_n:TEB_PARAMS_INIT",1,ZHOOK_HANDLE)
END SUBROUTINE TEB_PARAMS_INIT

!------------------------------------------------------------------------------
!*      2.   ALLOCATE INPUTS OR A COMPLETE PHYSICS COLUMN
!------------------------------------------------------------------------------

SUBROUTINE ALLOC_TEB_PARAMS_INP(YTEB_PARAMS, KROOF_LAYER, KROAD_LAYER, KWALL_LAYER)
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: YTEB_PARAMS  ! Column inputs
INTEGER, INTENT(IN)                   :: KROOF_LAYER  ! Number of roof layers
INTEGER, INTENT(IN)                   :: KROAD_LAYER  ! Number of road layers
INTEGER, INTENT(IN)                   :: KWALL_LAYER  ! Number of wall layers
!
CALL TEB_PARAMS_INP_INIT(YTEB_PARAMS)
ALLOCATE(YTEB_PARAMS%XROAD_DIR(1))
ALLOCATE(YTEB_PARAMS%XGARDEN(1))
ALLOCATE(YTEB_PARAMS%XGREENROOF(1))
ALLOCATE(YTEB_PARAMS%XBLD(1))
ALLOCATE(YTEB_PARAMS%XCAN_HW_RATIO(1))
ALLOCATE(YTEB_PARAMS%XBLD_HEIGHT(1))
ALLOCATE(YTEB_PARAMS%XFAI(1,8))
ALLOCATE(YTEB_PARAMS%XALB_ROOF(1))
ALLOCATE(YTEB_PARAMS%XEMIS_ROOF(1))
ALLOCATE(YTEB_PARAMS%XZ0_ROOF(1))
ALLOCATE(YTEB_PARAMS%XHC_ROOF(1,KROOF_LAYER))
ALLOCATE(YTEB_PARAMS%XTC_ROOF(1,KROOF_LAYER))
ALLOCATE(YTEB_PARAMS%XD_ROOF(1,KROOF_LAYER))
ALLOCATE(YTEB_PARAMS%XALB_ROAD(1))
ALLOCATE(YTEB_PARAMS%XEMIS_ROAD(1))
ALLOCATE(YTEB_PARAMS%XZ0_ROAD(1))
ALLOCATE(YTEB_PARAMS%XHC_ROAD(1,KROAD_LAYER))
ALLOCATE(YTEB_PARAMS%XTC_ROAD(1,KROAD_LAYER))
ALLOCATE(YTEB_PARAMS%XD_ROAD(1,KROAD_LAYER))
ALLOCATE(YTEB_PARAMS%XALB_WALL(1))
ALLOCATE(YTEB_PARAMS%XEMIS_WALL(1))
ALLOCATE(YTEB_PARAMS%XHC_WALL(1,KWALL_LAYER))
ALLOCATE(YTEB_PARAMS%XTC_WALL(1,KWALL_LAYER))
ALLOCATE(YTEB_PARAMS%XD_WALL(1,KWALL_LAYER))
ALLOCATE(YTEB_PARAMS%XZ0_SNOW(1))
ALLOCATE(YTEB_PARAMS%XRESIDENTIAL(1))
ALLOCATE(YTEB_PARAMS%XH_TRAFFIC_MEAN(1))
ALLOCATE(YTEB_PARAMS%XLE_TRAFFIC(1))
ALLOCATE(YTEB_PARAMS%XH_INDUSTRY(1))
ALLOCATE(YTEB_PARAMS%XLE_INDUSTRY(1))
ALLOCATE(YTEB_PARAMS%XROUGH_DOE_ROOF(1))
ALLOCATE(YTEB_PARAMS%XROUGH_DOE_WALL(1))
ALLOCATE(YTEB_PARAMS%NUTC_HOUR(1))
CALL TEB_PARAMS_SET_DEFAULTS(YTEB_PARAMS)
END SUBROUTINE ALLOC_TEB_PARAMS_INP

SUBROUTINE ALLOC_TEB_PARAMS(YTEB_PARAMS, KROOF_LAYER, KROAD_LAYER, KWALL_LAYER)
TYPE(TEB_PARAMS_t), INTENT(INOUT) :: YTEB_PARAMS  ! Full column parameters
INTEGER, INTENT(IN)               :: KROOF_LAYER  ! Number of roof layers
INTEGER, INTENT(IN)               :: KROAD_LAYER  ! Number of road layers
INTEGER, INTENT(IN)               :: KWALL_LAYER  ! Number of wall layers
!
CALL ALLOC_TEB_PARAMS_INP(YTEB_PARAMS%TEB_PARAMS_INP_t, KROOF_LAYER, KROAD_LAYER, KWALL_LAYER)
ALLOCATE(YTEB_PARAMS%XROAD(1))
ALLOCATE(YTEB_PARAMS%XWALL_O_HOR(1))
ALLOCATE(YTEB_PARAMS%XROAD_O_GRND(1))
ALLOCATE(YTEB_PARAMS%XGARDEN_O_GRND(1))
ALLOCATE(YTEB_PARAMS%XWALL_O_GRND(1))
ALLOCATE(YTEB_PARAMS%XWALL_O_BLD(1))
ALLOCATE(YTEB_PARAMS%XSVF_ROAD(1))
ALLOCATE(YTEB_PARAMS%XSVF_GARDEN(1))
ALLOCATE(YTEB_PARAMS%XSVF_WALL(1))
ALLOCATE(YTEB_PARAMS%XZ0_TOWN_NEUTRAL(1))
ALLOCATE(YTEB_PARAMS%XZD_TOWN_NEUTRAL(1))
END SUBROUTINE ALLOC_TEB_PARAMS

!------------------------------------------------------------------------------
!*      3.   RESTORE INPUTS WITHOUT HOST ARGUMENTS
!------------------------------------------------------------------------------

SUBROUTINE TEB_PARAMS_SET_DEFAULTS(YTEB_PARAMS)
! Restore the defaults on allocation and before loading each active column.
! Leave the host-supplied geometry, material properties and fluxes intact.
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: YTEB_PARAMS  ! Allocated column inputs
!
YTEB_PARAMS%XROUGH_DOE_ROOF(:) = 1.52
YTEB_PARAMS%XROUGH_DOE_WALL(:) = 1.52
YTEB_PARAMS%XLE_TRAFFIC(:)     = 0.
YTEB_PARAMS%XLE_INDUSTRY(:)    = 0.
END SUBROUTINE TEB_PARAMS_SET_DEFAULTS

!------------------------------------------------------------------------------
!*      4.   RELEASE THE STORAGE OWNED BY EACH TYPE
!------------------------------------------------------------------------------

SUBROUTINE DEALLOC_TEB_PARAMS_INP(YTEB_PARAMS)
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: YTEB_PARAMS  ! Column inputs
!
DEALLOCATE(YTEB_PARAMS%XROAD_DIR)
DEALLOCATE(YTEB_PARAMS%XGARDEN)
DEALLOCATE(YTEB_PARAMS%XGREENROOF)
DEALLOCATE(YTEB_PARAMS%XBLD)
DEALLOCATE(YTEB_PARAMS%XCAN_HW_RATIO)
DEALLOCATE(YTEB_PARAMS%XBLD_HEIGHT)
DEALLOCATE(YTEB_PARAMS%XFAI)
DEALLOCATE(YTEB_PARAMS%XALB_ROOF)
DEALLOCATE(YTEB_PARAMS%XEMIS_ROOF)
DEALLOCATE(YTEB_PARAMS%XZ0_ROOF)
DEALLOCATE(YTEB_PARAMS%XHC_ROOF)
DEALLOCATE(YTEB_PARAMS%XTC_ROOF)
DEALLOCATE(YTEB_PARAMS%XD_ROOF)
DEALLOCATE(YTEB_PARAMS%XALB_ROAD)
DEALLOCATE(YTEB_PARAMS%XEMIS_ROAD)
DEALLOCATE(YTEB_PARAMS%XZ0_ROAD)
DEALLOCATE(YTEB_PARAMS%XHC_ROAD)
DEALLOCATE(YTEB_PARAMS%XTC_ROAD)
DEALLOCATE(YTEB_PARAMS%XD_ROAD)
DEALLOCATE(YTEB_PARAMS%XALB_WALL)
DEALLOCATE(YTEB_PARAMS%XEMIS_WALL)
DEALLOCATE(YTEB_PARAMS%XHC_WALL)
DEALLOCATE(YTEB_PARAMS%XTC_WALL)
DEALLOCATE(YTEB_PARAMS%XD_WALL)
DEALLOCATE(YTEB_PARAMS%XZ0_SNOW)
DEALLOCATE(YTEB_PARAMS%XRESIDENTIAL)
DEALLOCATE(YTEB_PARAMS%XH_TRAFFIC_MEAN)
DEALLOCATE(YTEB_PARAMS%XLE_TRAFFIC)
DEALLOCATE(YTEB_PARAMS%XH_INDUSTRY)
DEALLOCATE(YTEB_PARAMS%XLE_INDUSTRY)
DEALLOCATE(YTEB_PARAMS%XROUGH_DOE_ROOF)
DEALLOCATE(YTEB_PARAMS%XROUGH_DOE_WALL)
DEALLOCATE(YTEB_PARAMS%NUTC_HOUR)
END SUBROUTINE DEALLOC_TEB_PARAMS_INP

SUBROUTINE DEALLOC_TEB_PARAMS(YTEB_PARAMS)
TYPE(TEB_PARAMS_t), INTENT(INOUT) :: YTEB_PARAMS  ! Full column parameters
!
DEALLOCATE(YTEB_PARAMS%XROAD)
DEALLOCATE(YTEB_PARAMS%XWALL_O_HOR)
DEALLOCATE(YTEB_PARAMS%XROAD_O_GRND)
DEALLOCATE(YTEB_PARAMS%XGARDEN_O_GRND)
DEALLOCATE(YTEB_PARAMS%XWALL_O_GRND)
DEALLOCATE(YTEB_PARAMS%XWALL_O_BLD)
DEALLOCATE(YTEB_PARAMS%XSVF_ROAD)
DEALLOCATE(YTEB_PARAMS%XSVF_GARDEN)
DEALLOCATE(YTEB_PARAMS%XSVF_WALL)
DEALLOCATE(YTEB_PARAMS%XZ0_TOWN_NEUTRAL)
DEALLOCATE(YTEB_PARAMS%XZD_TOWN_NEUTRAL)
CALL DEALLOC_TEB_PARAMS_INP(YTEB_PARAMS%TEB_PARAMS_INP_t)
END SUBROUTINE DEALLOC_TEB_PARAMS

END MODULE MODD_TEB_PARAMS_n
