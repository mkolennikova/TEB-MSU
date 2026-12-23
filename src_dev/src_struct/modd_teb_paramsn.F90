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
!!    anthropogenic fluxes supplied or defaulted for an urban block.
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
!!        Own block inputs and copy a full cell profile into the column.
!!        Carry vegetation, panel and road watering inputs with each block.
!!        Distinguish vegetation source requests from resolved properties.
!!------------------------------------------------------------------------------
USE MODD_SURF_PAR, ONLY : XUNDEF
USE MODD_PROXI_SVAT_PAR, ONLY : XZ0_GD, XZ0_GR
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
IMPLICIT NONE
!--------------------------------------------------------------------------

PRIVATE :: XZ0_GD, XZ0_GR, XUNDEF, TEB_DEFAULT_D_RF, TEB_DEFAULT_D_RD, TEB_DEFAULT_D_WL

! Shared depth profiles when the host supplies no layer thicknesses.
REAL, PARAMETER :: TEB_DEFAULT_D_RF(5) = [0.001, 0.098, 0.132, 0.098, 0.001]
REAL, PARAMETER :: TEB_DEFAULT_D_WL(5) = TEB_DEFAULT_D_RF
REAL, PARAMETER :: TEB_DEFAULT_D_RD(5) = &
  [0.001, 0.045296296, 0.092592593, 0.27777778, 0.83333333]

TYPE TEB_PARAMS_INP_t
! The first index selects the block cell. The second selects a material
! layer or an FAI direction. A physics column has a first dimension of one.
!
! Canyon geometry, vegetation and frontal area
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XROAD_DIR       ! Road azimuth clockwise from north (deg)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XGARDEN         ! Garden fraction of the urban area (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XGREENROOF      ! Green roof fraction of the roof area (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XBLD            ! Building plan area fraction (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XCAN_HW_RATIO   ! Canyon height-to-width ratio (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XBLD_HEIGHT     ! Building height (m)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XFAI            ! Frontal area index in eight directions (-)
!
! Roof materials and momentum roughness
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XALB_ROOF       ! Roof albedo (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XEMIS_ROOF      ! Roof emissivity (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XZ0_ROOF        ! Roof momentum roughness length (m)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XHC_ROOF        ! Volumetric heat capacity of roof layers (J m-3 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XTC_ROOF        ! Thermal conductivity of roof layers (W m-1 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XD_ROOF         ! Thickness of roof layers (m)
!
! Road materials and momentum roughness
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XALB_ROAD       ! Road albedo (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XEMIS_ROAD      ! Road emissivity (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XZ0_ROAD        ! Nominal road momentum roughness length (m)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XHC_ROAD        ! Volumetric heat capacity of road layers (J m-3 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XTC_ROAD        ! Thermal conductivity of road layers (W m-1 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XD_ROAD         ! Thickness of road layers (m)
!
! Wall materials and snow on roads and roofs
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XALB_WALL       ! Wall albedo (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XEMIS_WALL      ! Wall emissivity (-)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XHC_WALL        ! Volumetric heat capacity of wall layers (J m-3 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XTC_WALL        ! Thermal conductivity of wall layers (W m-1 K-1)
  REAL, ALLOCATABLE, DIMENSION(:,:)  :: XD_WALL         ! Thickness of wall layers (m)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XZ0_SNOW        ! Snow momentum roughness length (m)
!
! Garden and green roof properties by cell. Each proxy uses one humidity
! for the entire block, including the offline external-surface emulator.
!
  ! These six inputs accept -1 for an enabled external surface. The
  ! working column always contains the physical values selected this step.
  REAL, ALLOCATABLE, DIMENSION(:)    :: XZ0_GD          ! Garden momentum roughness length (m)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XALB_GD         ! Garden shortwave albedo (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XEMIS_GD        ! Garden longwave emissivity (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XZ0_GR          ! Green roof momentum roughness length (m)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XALB_GR         ! Green roof shortwave albedo (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XEMIS_GR        ! Green roof longwave emissivity (-)
  REAL                               :: XPROXY_PHU_GDN = 0.7 ! Garden surface relative humidity (-)
  REAL                               :: XPROXY_PHU_GRF = 0.7 ! Green roof surface relative humidity (-)
!
! Solar panel cover and road watering schedule
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XFRAC_PANEL     ! Panel fraction of the roof (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XRD_START_MONTH ! First watering month in UTC (1-12)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XRD_END_MONTH   ! Last watering month in UTC (1-12)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XRD_START_HOUR  ! Start of watering in local solar time (h)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XRD_END_HOUR    ! End of watering in local solar time (h)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XRD_24H_IRRIG   ! Daily water per unit road area (L m-2)
!
! Building use and unoccupied temperature offsets
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XRESIDENTIAL    ! Residential fraction of building use (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XDT_RES         ! Residential temperature offset (K)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XDT_OFF         ! Office temperature offset (K)
!
! Anthropogenic heat fluxes and traffic timing
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XH_TRAFFIC_MEAN ! Annual mean traffic sensible heat flux (W m-2)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XLE_TRAFFIC     ! Traffic latent heat flux (W m-2)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XH_INDUSTRY     ! Industrial sensible heat flux (W m-2)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XLE_INDUSTRY    ! Industrial latent heat flux (W m-2)
  INTEGER, ALLOCATABLE, DIMENSION(:) :: NUTC_HOUR       ! Local time offset from UTC for traffic (h)
!
! Surface multipliers for the DOE-2 convection scheme
!
  REAL, ALLOCATABLE, DIMENSION(:)    :: XROUGH_DOE_ROOF ! Roof convection multiplier (-)
  REAL, ALLOCATABLE, DIMENSION(:)    :: XROUGH_DOE_WALL ! Wall convection multiplier (-)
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
! Initialize the extension before allocating selected workspace fields.
SUBROUTINE TEB_PARAMS_INIT(YTEB_PARAMS)
TYPE(TEB_PARAMS_t), INTENT(OUT)   :: YTEB_PARAMS   ! Unallocated column
REAL(KIND=JPRB)                   :: ZHOOK_HANDLE  ! Profiling handle
!
IF (LHOOK) CALL DR_HOOK("MODD_TEB_PARAMS_n:TEB_PARAMS_INIT",0,ZHOOK_HANDLE)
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

SUBROUTINE ALLOC_TEB_PARAMS_INP(YTEB_PARAMS, KNVEC, KROOF_LAYER, KROAD_LAYER, KWALL_LAYER)
!! Allocate independent block storage. INTENT(OUT) releases any old arrays.
TYPE(TEB_PARAMS_INP_t), INTENT(OUT)   :: YTEB_PARAMS  ! Inputs for the host block or a single workspace column
INTEGER, INTENT(IN)                   :: KNVEC        ! Number of cells in the block
INTEGER, INTENT(IN)                   :: KROOF_LAYER  ! Number of roof layers
INTEGER, INTENT(IN)                   :: KROAD_LAYER  ! Number of road layers
INTEGER, INTENT(IN)                   :: KWALL_LAYER  ! Number of wall layers
!
IF (MIN(KNVEC,KROOF_LAYER,KROAD_LAYER,KWALL_LAYER) < 1) &
  ERROR STOP 'ALLOC_TEB_PARAMS_INP: block and layer counts must be positive'
ALLOCATE(YTEB_PARAMS%XROAD_DIR(KNVEC))
ALLOCATE(YTEB_PARAMS%XGARDEN(KNVEC))
ALLOCATE(YTEB_PARAMS%XGREENROOF(KNVEC))
ALLOCATE(YTEB_PARAMS%XBLD(KNVEC))
ALLOCATE(YTEB_PARAMS%XCAN_HW_RATIO(KNVEC))
ALLOCATE(YTEB_PARAMS%XBLD_HEIGHT(KNVEC))
ALLOCATE(YTEB_PARAMS%XFAI(KNVEC,8))
ALLOCATE(YTEB_PARAMS%XALB_ROOF(KNVEC))
ALLOCATE(YTEB_PARAMS%XEMIS_ROOF(KNVEC))
ALLOCATE(YTEB_PARAMS%XZ0_ROOF(KNVEC))
ALLOCATE(YTEB_PARAMS%XHC_ROOF(KNVEC,KROOF_LAYER))
ALLOCATE(YTEB_PARAMS%XTC_ROOF(KNVEC,KROOF_LAYER))
ALLOCATE(YTEB_PARAMS%XD_ROOF(KNVEC,KROOF_LAYER))
ALLOCATE(YTEB_PARAMS%XALB_ROAD(KNVEC))
ALLOCATE(YTEB_PARAMS%XEMIS_ROAD(KNVEC))
ALLOCATE(YTEB_PARAMS%XZ0_ROAD(KNVEC))
ALLOCATE(YTEB_PARAMS%XHC_ROAD(KNVEC,KROAD_LAYER))
ALLOCATE(YTEB_PARAMS%XTC_ROAD(KNVEC,KROAD_LAYER))
ALLOCATE(YTEB_PARAMS%XD_ROAD(KNVEC,KROAD_LAYER))
ALLOCATE(YTEB_PARAMS%XALB_WALL(KNVEC))
ALLOCATE(YTEB_PARAMS%XEMIS_WALL(KNVEC))
ALLOCATE(YTEB_PARAMS%XHC_WALL(KNVEC,KWALL_LAYER))
ALLOCATE(YTEB_PARAMS%XTC_WALL(KNVEC,KWALL_LAYER))
ALLOCATE(YTEB_PARAMS%XD_WALL(KNVEC,KWALL_LAYER))
ALLOCATE(YTEB_PARAMS%XZ0_SNOW(KNVEC))
ALLOCATE(YTEB_PARAMS%XZ0_GD(KNVEC))
ALLOCATE(YTEB_PARAMS%XALB_GD(KNVEC))
ALLOCATE(YTEB_PARAMS%XEMIS_GD(KNVEC))
ALLOCATE(YTEB_PARAMS%XZ0_GR(KNVEC))
ALLOCATE(YTEB_PARAMS%XALB_GR(KNVEC))
ALLOCATE(YTEB_PARAMS%XEMIS_GR(KNVEC))
ALLOCATE(YTEB_PARAMS%XFRAC_PANEL(KNVEC))
ALLOCATE(YTEB_PARAMS%XRD_START_MONTH(KNVEC))
ALLOCATE(YTEB_PARAMS%XRD_END_MONTH(KNVEC))
ALLOCATE(YTEB_PARAMS%XRD_START_HOUR(KNVEC))
ALLOCATE(YTEB_PARAMS%XRD_END_HOUR(KNVEC))
ALLOCATE(YTEB_PARAMS%XRD_24H_IRRIG(KNVEC))
ALLOCATE(YTEB_PARAMS%XRESIDENTIAL(KNVEC))
ALLOCATE(YTEB_PARAMS%XDT_RES(KNVEC))
ALLOCATE(YTEB_PARAMS%XDT_OFF(KNVEC))
ALLOCATE(YTEB_PARAMS%XH_TRAFFIC_MEAN(KNVEC))
ALLOCATE(YTEB_PARAMS%XLE_TRAFFIC(KNVEC))
ALLOCATE(YTEB_PARAMS%XH_INDUSTRY(KNVEC))
ALLOCATE(YTEB_PARAMS%XLE_INDUSTRY(KNVEC))
ALLOCATE(YTEB_PARAMS%NUTC_HOUR(KNVEC))
ALLOCATE(YTEB_PARAMS%XROUGH_DOE_ROOF(KNVEC))
ALLOCATE(YTEB_PARAMS%XROUGH_DOE_WALL(KNVEC))
!
! Only five-layer surfaces have a default depth profile. The host must
! supply the full array for each other layer count before the first call.
YTEB_PARAMS%XD_ROOF(:,:) = XUNDEF
YTEB_PARAMS%XD_ROAD(:,:) = XUNDEF
YTEB_PARAMS%XD_WALL(:,:) = XUNDEF
IF (KROOF_LAYER == 5) YTEB_PARAMS%XD_ROOF(:,:) = SPREAD(TEB_DEFAULT_D_RF,1,KNVEC)
IF (KROAD_LAYER == 5) YTEB_PARAMS%XD_ROAD(:,:) = SPREAD(TEB_DEFAULT_D_RD,1,KNVEC)
IF (KWALL_LAYER == 5) YTEB_PARAMS%XD_WALL(:,:) = SPREAD(TEB_DEFAULT_D_WL,1,KNVEC)
YTEB_PARAMS%XDT_RES(:) = 0.
YTEB_PARAMS%XDT_OFF(:) = 0.
YTEB_PARAMS%XZ0_GD(:)           = XZ0_GD
YTEB_PARAMS%XALB_GD(:)          = 0.15
YTEB_PARAMS%XEMIS_GD(:)         = 0.98
YTEB_PARAMS%XZ0_GR(:)           = XZ0_GR
YTEB_PARAMS%XALB_GR(:)          = 0.15
YTEB_PARAMS%XEMIS_GR(:)         = 0.98
YTEB_PARAMS%XFRAC_PANEL(:)      = 0.
YTEB_PARAMS%XRD_START_MONTH(:)  = 6.
YTEB_PARAMS%XRD_END_MONTH(:)    = 8.
YTEB_PARAMS%XRD_START_HOUR(:)   = 6.
YTEB_PARAMS%XRD_END_HOUR(:)     = 9.
YTEB_PARAMS%XRD_24H_IRRIG(:)    = 1.
CALL TEB_PARAMS_SET_DEFAULTS(YTEB_PARAMS)
END SUBROUTINE ALLOC_TEB_PARAMS_INP

SUBROUTINE ALLOC_TEB_PARAMS(YTEB_PARAMS, KROOF_LAYER, KROAD_LAYER, KWALL_LAYER)
TYPE(TEB_PARAMS_t), INTENT(INOUT) :: YTEB_PARAMS  ! Full column parameters
INTEGER, INTENT(IN)               :: KROOF_LAYER  ! Number of roof layers
INTEGER, INTENT(IN)               :: KROAD_LAYER  ! Number of road layers
INTEGER, INTENT(IN)               :: KWALL_LAYER  ! Number of wall layers
!
CALL ALLOC_TEB_PARAMS_INP(YTEB_PARAMS%TEB_PARAMS_INP_t, 1, KROOF_LAYER, KROAD_LAYER, KWALL_LAYER)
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
!*      3.   RESTORE DEFAULTS FOR INPUTS WITHOUT NAMELIST KEYS
!------------------------------------------------------------------------------

SUBROUTINE TEB_PARAMS_SET_DEFAULTS(YTEB_PARAMS)
! Apply defaults to the allocated block before the host supplies overrides.
! Retain geometry, material properties and the two sensible heat fluxes.
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: YTEB_PARAMS  ! Allocated block inputs
!
YTEB_PARAMS%XROUGH_DOE_ROOF(:) = 1.52
YTEB_PARAMS%XROUGH_DOE_WALL(:) = 1.52
YTEB_PARAMS%XLE_TRAFFIC(:)     = 0.
YTEB_PARAMS%XLE_INDUSTRY(:)    = 0.
END SUBROUTINE TEB_PARAMS_SET_DEFAULTS

!------------------------------------------------------------------------------
!*      4.   COPY ONE CELL BETWEEN INDEPENDENT, CONFORMABLE BLOCKS
!------------------------------------------------------------------------------

SUBROUTINE TEB_PARAMS_COPY_COLUMN(YDEST, KDEST, YSRC, KSRC)
!! Copy inputs only. Array sections keep the destination allocation intact.
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: YDEST  ! Replace cell KDEST and the two shared humidities
INTEGER, INTENT(IN)                   :: KDEST  ! Destination cell (one in the physics workspace)
TYPE(TEB_PARAMS_INP_t), INTENT(IN)    :: YSRC   ! Source block with matching layer counts
INTEGER, INTENT(IN)                   :: KSRC   ! Source cell
!
YDEST%XROAD_DIR(KDEST)          = YSRC%XROAD_DIR(KSRC)
YDEST%XGARDEN(KDEST)            = YSRC%XGARDEN(KSRC)
YDEST%XGREENROOF(KDEST)         = YSRC%XGREENROOF(KSRC)
YDEST%XBLD(KDEST)               = YSRC%XBLD(KSRC)
YDEST%XCAN_HW_RATIO(KDEST)      = YSRC%XCAN_HW_RATIO(KSRC)
YDEST%XBLD_HEIGHT(KDEST)        = YSRC%XBLD_HEIGHT(KSRC)
YDEST%XFAI(KDEST,:)             = YSRC%XFAI(KSRC,:)
YDEST%XALB_ROOF(KDEST)          = YSRC%XALB_ROOF(KSRC)
YDEST%XEMIS_ROOF(KDEST)         = YSRC%XEMIS_ROOF(KSRC)
YDEST%XZ0_ROOF(KDEST)           = YSRC%XZ0_ROOF(KSRC)
YDEST%XHC_ROOF(KDEST,:)         = YSRC%XHC_ROOF(KSRC,:)
YDEST%XTC_ROOF(KDEST,:)         = YSRC%XTC_ROOF(KSRC,:)
YDEST%XD_ROOF(KDEST,:)          = YSRC%XD_ROOF(KSRC,:)
YDEST%XALB_ROAD(KDEST)          = YSRC%XALB_ROAD(KSRC)
YDEST%XEMIS_ROAD(KDEST)         = YSRC%XEMIS_ROAD(KSRC)
YDEST%XZ0_ROAD(KDEST)           = YSRC%XZ0_ROAD(KSRC)
YDEST%XHC_ROAD(KDEST,:)         = YSRC%XHC_ROAD(KSRC,:)
YDEST%XTC_ROAD(KDEST,:)         = YSRC%XTC_ROAD(KSRC,:)
YDEST%XD_ROAD(KDEST,:)          = YSRC%XD_ROAD(KSRC,:)
YDEST%XALB_WALL(KDEST)          = YSRC%XALB_WALL(KSRC)
YDEST%XEMIS_WALL(KDEST)         = YSRC%XEMIS_WALL(KSRC)
YDEST%XHC_WALL(KDEST,:)         = YSRC%XHC_WALL(KSRC,:)
YDEST%XTC_WALL(KDEST,:)         = YSRC%XTC_WALL(KSRC,:)
YDEST%XD_WALL(KDEST,:)          = YSRC%XD_WALL(KSRC,:)
YDEST%XZ0_SNOW(KDEST)           = YSRC%XZ0_SNOW(KSRC)
YDEST%XZ0_GD(KDEST)             = YSRC%XZ0_GD(KSRC)
YDEST%XALB_GD(KDEST)            = YSRC%XALB_GD(KSRC)
YDEST%XEMIS_GD(KDEST)           = YSRC%XEMIS_GD(KSRC)
YDEST%XZ0_GR(KDEST)             = YSRC%XZ0_GR(KSRC)
YDEST%XALB_GR(KDEST)            = YSRC%XALB_GR(KSRC)
YDEST%XEMIS_GR(KDEST)           = YSRC%XEMIS_GR(KSRC)
! The receiving block shares the source block's proxy settings.
YDEST%XPROXY_PHU_GDN            = YSRC%XPROXY_PHU_GDN
YDEST%XPROXY_PHU_GRF            = YSRC%XPROXY_PHU_GRF
YDEST%XFRAC_PANEL(KDEST)        = YSRC%XFRAC_PANEL(KSRC)
YDEST%XRD_START_MONTH(KDEST)    = YSRC%XRD_START_MONTH(KSRC)
YDEST%XRD_END_MONTH(KDEST)      = YSRC%XRD_END_MONTH(KSRC)
YDEST%XRD_START_HOUR(KDEST)     = YSRC%XRD_START_HOUR(KSRC)
YDEST%XRD_END_HOUR(KDEST)       = YSRC%XRD_END_HOUR(KSRC)
YDEST%XRD_24H_IRRIG(KDEST)      = YSRC%XRD_24H_IRRIG(KSRC)
YDEST%XRESIDENTIAL(KDEST)       = YSRC%XRESIDENTIAL(KSRC)
YDEST%XDT_RES(KDEST)            = YSRC%XDT_RES(KSRC)
YDEST%XDT_OFF(KDEST)            = YSRC%XDT_OFF(KSRC)
YDEST%XH_TRAFFIC_MEAN(KDEST)    = YSRC%XH_TRAFFIC_MEAN(KSRC)
YDEST%XLE_TRAFFIC(KDEST)        = YSRC%XLE_TRAFFIC(KSRC)
YDEST%XH_INDUSTRY(KDEST)        = YSRC%XH_INDUSTRY(KSRC)
YDEST%XLE_INDUSTRY(KDEST)       = YSRC%XLE_INDUSTRY(KSRC)
YDEST%NUTC_HOUR(KDEST)          = YSRC%NUTC_HOUR(KSRC)
YDEST%XROUGH_DOE_ROOF(KDEST)    = YSRC%XROUGH_DOE_ROOF(KSRC)
YDEST%XROUGH_DOE_WALL(KDEST)    = YSRC%XROUGH_DOE_WALL(KSRC)
END SUBROUTINE TEB_PARAMS_COPY_COLUMN

!------------------------------------------------------------------------------
!*      5.   RELEASE THE STORAGE OWNED BY EACH TYPE
!------------------------------------------------------------------------------

SUBROUTINE DEALLOC_TEB_PARAMS_INP(YTEB_PARAMS)
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: YTEB_PARAMS  ! Reset all allocatable inputs, including partially filled blocks
!
YTEB_PARAMS = TEB_PARAMS_INP_t()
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
