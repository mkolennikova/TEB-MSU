!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt
!     #####################
      MODULE TEB_HOST
!     #####################
!!
!!****  *TEB_HOST* - filling of the TEB/BEM parameter containers
!!
!!    PURPOSE
!!    -------
!!    TEB_INTERFACE fills the column parameters, forcing and state in the
!!    workspace before calling the physics. Array fills apply to the window
!!    KSTART:KEND.
!!
!!    AUTHOR
!!    ------
!!      MV   *TEB-MSU*   10/2026
!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Create the workspace lifecycle and parameter/state/forcing bindings
!!        for the container-based host interface.
!!      11/2026 -- mvarentsov
!!        Make cold-start and per-column state transfers explicit and keep
!!        offline forcing outside the common physics workspace.
!!        Bind the resolved exchange algorithms with the column options.
!!        Bind thermal roughness rules and per-column vegetation ratios.
!!        Configure layer depths and homogeneous material profiles, resizing
!!        the workspace and cold-start profiles to the host's layer counts.
!!        Bind the named wind scheme to the column options.
!!        Bind the dynamic town roughness and displacement height schemes.
!!        Share the canyon wall area index with offline FAI initialization.
!!      12/2026 -- mvarentsov
!!        Preserve the host's rated HVAC air flow at cold start.
!!        Load road, roof and snow roughness for each active column.
!!        Pass heat roughness rules explicitly and load external ratios.
!!        Load the traffic UTC offset for each active column.
!!        Initialize the options when allocating the workspace and store
!!        the UTC timestamp with the forcing.
!!        Populate both option containers once per active block call.
!!        Use caller-owned TEB options for deriving column geometry.
!!        Apply resolved town length rules without reading text per column.
!!        Use the shared canyon geometry for the host wall area index.
!!        Leave wind speed and direction to the column driver.
!!        Load column inputs before deriving geometry and neutral lengths.
!!        Reuse the BEM floor count for cold-start cooling capacity.
!!------------------------------------------------------------------------------
!*       0.   DECLARATIONS
!             ------------
!
!
USE TEB_GEOMETRY, ONLY : TEB_WALL_AREA_INDEX
USE MODD_TEB_OPTION_n, ONLY : TEB_OPTIONS_t
USE MODD_TEB_PARAMS_n, ONLY : TEB_PARAMS_t, ALLOC_TEB_PARAMS, DEALLOC_TEB_PARAMS, TEB_PARAMS_SET_DEFAULTS
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_t, ALLOC_BEM_PARAMS, DEALLOC_BEM_PARAMS, BEM_PARAMS_SET_DEFAULTS
USE MODD_TEB_n,           ONLY : TEB_t
USE MODD_BEM_n,           ONLY : BEM_t
USE MODD_TEB_PANEL_n,     ONLY : TEB_PANEL_t
USE MODD_TEB_IRRIG_n,     ONLY : TEB_IRRIG_t
USE MODD_DIAG_MISC_TEB_n, ONLY : DIAG_MISC_TEB_t
USE MODI_ALLOC_TEB_STRUCT,   ONLY : ALLOC_TEB_STRUCT
USE MODI_DEALLOC_TEB_STRUCT, ONLY : DEALLOC_TEB_STRUCT
USE MODI_DIAG_MISC_TEB_UTIL, ONLY : DIAG_MISC_TEB_ALLOC, DIAG_MISC_TEB_DEALLOC
USE MODI_URB_AERO_PARAMS,   ONLY : URB_AERO_PARAMS
USE MODI_BEM_MORPHO,        ONLY : BEM_MORPHO
USE MODD_TEB_FORCING_n,   ONLY : TEB_FORCING_t, ALLOC_TEB_FORCING, DEALLOC_TEB_FORCING
USE MODI_SUNPOS,          ONLY : SUNPOS
USE MODI_CIRCUMSOLAR_RAD, ONLY : CIRCUMSOLAR_RAD
USE MODD_CSTS,            ONLY : XRD, XRV, XCPD, XP00, XG, XPI
USE MODD_SURF_PAR,        ONLY : XUNDEF
USE MODE_THERMOS,         ONLY : QSAT
USE MODD_TEB_EXT_SURF_n,  ONLY : TEB_EXT_SURF_t, ALLOC_TEB_EXT_SURF, DEALLOC_TEB_EXT_SURF
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
IMPLICIT NONE
!
!
!*       0.   MODULE DATA: the containers of the TEB parameters, state
!             and diagnostics. They are declared here, allocated lazily by
!             TEB_HOST_ENSURE on the first call of TEB_INTERFACE (one set per
!             thread), filled per call and passed down the call chain.
!
TYPE(TEB_PARAMS_t),   SAVE :: TPARAMS  ! parameters of TEB
TYPE(TEB_t),          SAVE :: TSTATE   ! state of TEB
TYPE(BEM_PARAMS_t),   SAVE :: BPARAMS  ! parameters of BEM
TYPE(BEM_t),          SAVE :: BSTATE   ! state of BEM
TYPE(TEB_PANEL_t),    SAVE :: TPN      ! solar panels
TYPE(TEB_IRRIG_t),    SAVE :: TIR      ! irrigation
TYPE(DIAG_MISC_TEB_t),SAVE :: DMT      ! diagnostics
TYPE(TEB_FORCING_t),  SAVE :: FORC     ! atmospheric forcing of the sub-step
TYPE(TEB_EXT_SURF_t), SAVE :: EXT      ! external garden / greenroof surface (host -> TEB)
LOGICAL,              SAVE :: LTEB_HOST_ALLOC = .FALSE.
!$OMP THREADPRIVATE(TPARAMS,TSTATE,BPARAMS,BSTATE,FORC,EXT,TPN,TIR,DMT,LTEB_HOST_ALLOC)

! Shared depth profiles when the host supplies no layer thicknesses.
REAL, PARAMETER :: TEB_DEFAULT_D_RF(5) = [0.001, 0.098, 0.132, 0.098, 0.001]
REAL, PARAMETER :: TEB_DEFAULT_D_WL(5) = TEB_DEFAULT_D_RF
REAL, PARAMETER :: TEB_DEFAULT_D_RD(5) = &
  [0.001, 0.045296296, 0.092592593, 0.27777778, 0.83333333]
!
CONTAINS

SUBROUTINE TEB_CHECK_LAYER_DEPTHS(HNAME, KLAYERS, PDEPTH)
CHARACTER(LEN=*), INTENT(IN) :: HNAME
INTEGER, INTENT(IN) :: KLAYERS
REAL, OPTIONAL, INTENT(IN) :: PDEPTH(:)

IF (KLAYERS < 1) ERROR STOP 'TEB: layer counts must be positive'
IF (PRESENT(PDEPTH)) THEN
  IF (SIZE(PDEPTH) /= KLAYERS) THEN
    WRITE(*,'(A)') TRIM(HNAME)
    ERROR STOP 'TEB: expected exactly one depth per layer'
  END IF
  IF (ANY(.NOT. IEEE_IS_FINITE(PDEPTH))) &
    ERROR STOP 'TEB: layer depths must be finite'
  IF (ANY(PDEPTH <= 0.)) ERROR STOP 'TEB: layer depths must be positive'
ELSE IF (KLAYERS /= 5) THEN
  WRITE(*,'(A)') TRIM(HNAME)
  ERROR STOP 'TEB: explicit depths are required for nondefault layer counts'
END IF
END SUBROUTINE TEB_CHECK_LAYER_DEPTHS

!
!------------------------------------------------------------------------------
!*      1.   FILL THE PARAMETER CONTAINERS
!------------------------------------------------------------------------------
!
SUBROUTINE TEB_FILL_PARAMS (KSTART, KEND, &
                            teb_tcool_target, teb_theat_target, teb_frac_gz, teb_bem_inf, &
                            teb_bem_vent, teb_cap_sys_heat, teb_bem_cop, &
                            teb_road_dir, fr_garden, &
                            teb_frac_gr, urb_fr_bld, urb_h2w, urb_h_bld, urb_alb_rf_so, &
                            urb_alb_rd_so, urb_alb_wl_so, urb_alb_rd_th, urb_alb_rf_th, &
                            urb_alb_wl_th, urb_z0_rd, urb_z0_rf, urb_z0_snow, &
                            teb_zresidential, teb_dt_res, teb_dt_off, &
                            ahf_industry, teb_utc_hour, teb_fr_panel, teb_rd_irrig_start_m, &
                            teb_rd_irrig_end_m, teb_rd_irrig_start_h, teb_rd_irrig_end_h, teb_rd_irrig_sum, &
                            urb_hcap_rd, urb_hcap_rf, urb_hcap_wl, urb_hcon_rd, urb_hcon_rf, urb_hcon_wl, &
                            ahf_traffic, fai, urb_d_rf, urb_d_rd, urb_d_wl)
!! Load the active column after resolving its depths. Optional host profiles
!! can still replace the uniform heat capacity and conductivity below.
!
!* Column parameters
INTEGER, INTENT(IN) :: KSTART, KEND
INTEGER, INTENT(IN) :: teb_utc_hour
REAL, DIMENSION(:), INTENT(IN) :: teb_tcool_target, teb_theat_target, teb_frac_gz
REAL, DIMENSION(:), INTENT(IN) :: teb_bem_inf, teb_bem_vent, teb_cap_sys_heat, teb_bem_cop
REAL, DIMENSION(:), INTENT(IN) :: teb_road_dir, fr_garden, teb_frac_gr, urb_fr_bld
REAL, DIMENSION(:), INTENT(IN) :: urb_h2w, urb_h_bld
REAL, DIMENSION(:), INTENT(IN) :: urb_alb_rf_so, urb_alb_rd_so, urb_alb_wl_so
REAL, DIMENSION(:), INTENT(IN) :: urb_alb_rd_th, urb_alb_rf_th, urb_alb_wl_th
REAL, DIMENSION(:), INTENT(IN) :: urb_z0_rd, urb_z0_rf, urb_z0_snow
REAL, DIMENSION(:), INTENT(IN) :: teb_zresidential, teb_dt_res, teb_dt_off, ahf_industry
REAL, DIMENSION(:), INTENT(IN) :: teb_fr_panel, teb_rd_irrig_start_m, teb_rd_irrig_end_m
REAL, DIMENSION(:), INTENT(IN) :: teb_rd_irrig_start_h, teb_rd_irrig_end_h, teb_rd_irrig_sum
REAL, DIMENSION(:), INTENT(IN)   :: urb_hcap_rd  ! Road heat capacity (J m-3 K-1)
REAL, DIMENSION(:), INTENT(IN)   :: urb_hcap_rf  ! Roof heat capacity (J m-3 K-1)
REAL, DIMENSION(:), INTENT(IN)   :: urb_hcap_wl  ! Wall heat capacity (J m-3 K-1)
REAL, DIMENSION(:), INTENT(IN)   :: urb_hcon_rd  ! Road conductivity (W m-1 K-1)
REAL, DIMENSION(:), INTENT(IN)   :: urb_hcon_rf  ! Roof conductivity (W m-1 K-1)
REAL, DIMENSION(:), INTENT(IN)   :: urb_hcon_wl  ! Wall conductivity (W m-1 K-1)
REAL, DIMENSION(:), INTENT(IN)   :: ahf_traffic  ! Annual mean traffic sensible heat (W m-2)
REAL, DIMENSION(:,:), INTENT(IN) :: fai          ! Frontal area index (column, direction)
REAL, DIMENSION(:), INTENT(IN)   :: urb_d_rf     ! Roof thickness by layer (m)
REAL, DIMENSION(:), INTENT(IN)   :: urb_d_rd     ! Road thickness by layer (m)
REAL, DIMENSION(:), INTENT(IN)   :: urb_d_wl     ! Wall thickness by layer (m)
!
INTEGER :: K  ! Column in the physics workspace
!------------------------------------------------------------------------------
!
CALL TEB_PARAMS_SET_DEFAULTS(TPARAMS%TEB_PARAMS_INP_t)
CALL BEM_PARAMS_SET_DEFAULTS(BPARAMS%BEM_PARAMS_INP_t)
!
DO K = KSTART, KEND
!
!* BEM parameters
  BPARAMS%XTCOOL_TARGET(K) = teb_tcool_target(K)
  BPARAMS%XTHEAT_TARGET(K) = teb_theat_target(K)
  BPARAMS%XGR(K)           = teb_frac_gz(K)
  BPARAMS%XINF(K)          = teb_bem_inf(K)
  BPARAMS%XV_VENT(K)       = teb_bem_vent(K)
  BPARAMS%XCAP_SYS_HEAT(K) = teb_cap_sys_heat(K)
  BPARAMS%XCOP_RAT(K)      = teb_bem_cop(K)
!
!* TEB parameters
  TPARAMS%XROAD_DIR(K)     = teb_road_dir(K)
  TPARAMS%XGARDEN(K)       = fr_garden(K)
  TPARAMS%XGREENROOF(K)    = teb_frac_gr(K)
  TPARAMS%XBLD(K)          = urb_fr_bld(K)
  TPARAMS%XCAN_HW_RATIO(K) = urb_h2w(K)
  TPARAMS%XBLD_HEIGHT(K)   = urb_h_bld(K)
  TPARAMS%XALB_ROOF(K)     = urb_alb_rf_so(K)
  TPARAMS%XEMIS_ROOF(K)    = 1. - urb_alb_rf_th(K)
  TPARAMS%XZ0_ROOF(K)      = urb_z0_rf(K)
  TPARAMS%XALB_ROAD(K)     = urb_alb_rd_so(K)
  TPARAMS%XEMIS_ROAD(K)    = 1. - urb_alb_rd_th(K)
  TPARAMS%XZ0_ROAD(K)      = urb_z0_rd(K)
  TPARAMS%XALB_WALL(K)     = urb_alb_wl_so(K)
  TPARAMS%XEMIS_WALL(K)    = 1. - urb_alb_wl_th(K)
  TPARAMS%XZ0_SNOW(K)      = urb_z0_snow(K)
  TPARAMS%XRESIDENTIAL(K)  = teb_zresidential(K)
  TPARAMS%XDT_RES          = teb_dt_res(K)
  TPARAMS%XDT_OFF          = teb_dt_off(K)
  TPARAMS%XH_INDUSTRY(K)   = ahf_industry(K)
  TPARAMS%NUTC_HOUR(K)     = teb_utc_hour
  TPARAMS%XFAI(K,:)        = fai(K,:)
  TPARAMS%XH_TRAFFIC_MEAN(K) = ahf_traffic(K)
!
!* Material inputs in surface-to-interior layer order
  TPARAMS%XHC_ROOF(K,:) = urb_hcap_rf(K)
  TPARAMS%XTC_ROOF(K,:) = urb_hcon_rf(K)
  TPARAMS%XD_ROOF(K,:)  = urb_d_rf
  TPARAMS%XHC_ROAD(K,:) = urb_hcap_rd(K)
  TPARAMS%XTC_ROAD(K,:) = urb_hcon_rd(K)
  TPARAMS%XD_ROAD(K,:)  = urb_d_rd
  TPARAMS%XHC_WALL(K,:) = urb_hcap_wl(K)
  TPARAMS%XTC_WALL(K,:) = urb_hcon_wl(K)
  TPARAMS%XD_WALL(K,:)  = urb_d_wl
!
!* solar panels and road irrigation (P-C4: filled here, not in CALL_DRIVER)
  TPN%XEMIS_PANEL(K)     = 0.9
  TPN%XALB_PANEL(K)      = 0.1
  TPN%XEFF_PANEL(K)      = 0.14
  TPN%XFRAC_PANEL(K)     = teb_fr_panel(K)
  TIR%XRD_START_MONTH(K) = teb_rd_irrig_start_m(K)
  TIR%XRD_END_MONTH(K)   = teb_rd_irrig_end_m(K)
  TIR%XRD_START_HOUR(K)  = teb_rd_irrig_start_h(K)
  TIR%XRD_END_HOUR(K)    = teb_rd_irrig_end_h(K)
  TIR%XRD_24H_IRRIG(K)   = teb_rd_irrig_sum(K)
!
END DO
!
END SUBROUTINE TEB_FILL_PARAMS
!
!------------------------------------------------------------------------------
!*      1.2  DERIVE STATIC PARAMETERS FROM THE COMPLETED INPUTS
!------------------------------------------------------------------------------
SUBROUTINE TEB_COMPUTE_DERIVED(TOPTS, TPARAMS, BPARAMS)
!! Derive outdoor and indoor geometry for both DEF and BEM. Check neutral
!! lengths before the driver applies any stability correction.
!
TYPE(TEB_OPTIONS_t), INTENT(IN)   :: TOPTS    ! Resolved town length rules
TYPE(TEB_PARAMS_t), INTENT(INOUT) :: TPARAMS  ! Retain inputs, update geometry and lengths
TYPE(BEM_PARAMS_t), INTENT(INOUT) :: BPARAMS  ! Retain inputs, update indoor geometry
!
INTEGER :: K             ! Column in the physics workspace
REAL    :: ZROAD         ! Road fraction of the urban area
REAL    :: ZWALL_O_HOR   ! Wall area per unit horizontal area
REAL    :: ZTOTS_O_HORS  ! Total surface area per unit horizontal area
REAL    :: ZROAD_FRAC    ! Road fraction of total surface area
REAL    :: ZWALL_FRAC    ! Wall fraction of total surface area
REAL    :: ZGARDEN_FRAC  ! Garden fraction of total surface area
!------------------------------------------------------------------------------
!
DO K = 1, SIZE(TPARAMS%XBLD)
!* geometry fractions and sky-view factors
  ZROAD                     = 1. - TPARAMS%XBLD(K) - TPARAMS%XGARDEN(K)
  ZWALL_O_HOR               = TEB_WALL_AREA_INDEX(TPARAMS%XCAN_HW_RATIO(K), TPARAMS%XBLD(K))
  TPARAMS%XSVF_ROAD(K)      = SQRT(TPARAMS%XCAN_HW_RATIO(K)**2 + 1.) - TPARAMS%XCAN_HW_RATIO(K)
  TPARAMS%XSVF_GARDEN(K)    = TPARAMS%XSVF_ROAD(K)
  TPARAMS%XSVF_WALL(K)      = 0.5 * (TPARAMS%XCAN_HW_RATIO(K) + 1. - SQRT(TPARAMS%XCAN_HW_RATIO(K)**2 + 1.)) / TPARAMS%XCAN_HW_RATIO(K)
  ZTOTS_O_HORS              = 1. + ZWALL_O_HOR
  ZROAD_FRAC                = ZROAD      / ZTOTS_O_HORS
  ZWALL_FRAC                = ZWALL_O_HOR / ZTOTS_O_HORS
  ZGARDEN_FRAC              = TPARAMS%XGARDEN(K) / ZTOTS_O_HORS
  TPARAMS%XROAD(K)          = ZROAD
  TPARAMS%XWALL_O_HOR(K)    = ZWALL_O_HOR
  TPARAMS%XWALL_O_GRND(K)   = ZWALL_FRAC / (ZROAD_FRAC + ZGARDEN_FRAC)
  TPARAMS%XROAD_O_GRND(K)   = ZROAD / (ZROAD + TPARAMS%XGARDEN(K))
  TPARAMS%XGARDEN_O_GRND(K) = TPARAMS%XGARDEN(K) / (ZROAD + TPARAMS%XGARDEN(K))
!
!* Apply the town rules separately to each column, including its own FAI.
  CALL URB_AERO_PARAMS(TOPTS%TZ0_TOWN, TOPTS%TZD_TOWN, &
                       TPARAMS%XBLD_HEIGHT(K:K), TPARAMS%XBLD(K:K), TPARAMS%XFAI(K:K,:), &
                       TPARAMS%XZ0_TOWN_NEUTRAL(K:K), TPARAMS%XZD_TOWN_NEUTRAL(K:K))
  ASSOCIATE (ZH  => TPARAMS%XBLD_HEIGHT(K), &
             ZZ0 => TPARAMS%XZ0_TOWN_NEUTRAL(K), ZZD => TPARAMS%XZD_TOWN_NEUTRAL(K))
    IF (ZZ0 <= 0. .OR. ZZ0 > 0.5*ZH) THEN
      WRITE(*,*) 'ERROR in TEB_COMPUTE_DERIVED: teb_ctype_z0_town = ', &
        TRIM(TOPTS%TZ0_TOWN%CFORM), ' -> z0 = ', ZZ0, ' m'
      WRITE(*,*) '   z0 must be in (0, 0.5*urb_h_bld], urb_h_bld = ', ZH, ' m'
      STOP
    END IF
    IF (ZZD < 0. .OR. ZZD >= ZH) THEN
      WRITE(*,*) 'ERROR in TEB_COMPUTE_DERIVED: teb_ctype_zd_town = ', &
        TRIM(TOPTS%TZD_TOWN%CFORM), ' -> zd = ', ZZD, ' m'
      WRITE(*,*) '   zd must be in [0, urb_h_bld), urb_h_bld = ', ZH, ' m'
      STOP
    END IF
    ! Keep the roof-level wind logarithm positive beyond round-off.
    IF (ZH - ZZD - ZZ0 <= SPACING(ZH)) THEN
      WRITE(*,*) 'ERROR in TEB_COMPUTE_DERIVED: H - zd must exceed z0 beyond round-off'
      WRITE(*,*) '   H = ', ZH, ' m, zd = ', ZZD, ' m, z0 = ', ZZ0, ' m'
      WRITE(*,*) '   required: zd < H - z0 = ', ZH - ZZ0, ' m'
      STOP 1
    END IF
  END ASSOCIATE
END DO
!
CALL BEM_MORPHO(TPARAMS, BPARAMS)
END SUBROUTINE TEB_COMPUTE_DERIVED
!
!------------------------------------------------------------------------------
!*      1.3  FILL THE FORCING CONTAINER OF THE SUB-STEP
!------------------------------------------------------------------------------
SUBROUTINE TEB_FILL_FORCING (KSTART, KEND, KYEAR, KMONTH, KDAY, PZTIME, &
                             PLON, PLAT, PU, PV, PTA, PQA, PPS, &
                             PRAIN_CONV, PSNOW_CONV, PRAIN_LSP, PSNOW_LSP, PGRAUPEL, &
                             PLW, PDIR_SW, PDIF_SW, PZREF, PUREF)
!!****  *TEB_FILL_FORCING* - fill the forcing container of one sub-step
!!
!!    Copy the atmospheric inputs for KSTART:KEND, including both wind
!!    components. Derive pressure, Exner functions, density, solar time,
!!    sun position (SUNPOS) and the direct/diffuse partition of radiation
!!    (CIRCUMSOLAR_RAD). CALL_DRIVER diagnoses the wind from the components.
!!
INTEGER,            INTENT(IN) :: KSTART, KEND           ! window of the block
INTEGER,            INTENT(IN) :: KYEAR, KMONTH, KDAY    ! date (UTC)
REAL,               INTENT(IN) :: PZTIME                 ! time of the day  (s)
REAL, DIMENSION(:), INTENT(IN) :: PLON, PLAT             ! coordinates      (deg)
REAL, DIMENSION(:), INTENT(IN) :: PU, PV                 ! wind             (m/s)
REAL, DIMENSION(:), INTENT(IN) :: PTA, PQA, PPS          ! T, qv, pressure
REAL, DIMENSION(:), INTENT(IN) :: PRAIN_CONV, PSNOW_CONV, PRAIN_LSP, PSNOW_LSP, PGRAUPEL
REAL, DIMENSION(:), INTENT(IN) :: PLW, PDIR_SW, PDIF_SW  ! radiation        (W/m2)
REAL, DIMENSION(:), INTENT(IN) :: PZREF, PUREF           ! forcing heights  (m)
!
REAL, DIMENSION(SIZE(PTA)) :: ZF1_O_B  ! circumsolar partition coefficient (-)
REAL, DIMENSION(SIZE(PTA)) :: ZCOEF    ! horizon correction of the direct beam (-)
!
FORC%TTIME%TDATE%YEAR  = KYEAR
FORC%TTIME%TDATE%MONTH = KMONTH
FORC%TTIME%TDATE%DAY   = KDAY
FORC%TTIME%TIME        = PZTIME
!
!* the offline host provides no orography: SURFEX initialises it to XUNDEF and
!* the historical fallback of the pressure therefore keeps its behaviour
FORC%XZS(KSTART:KEND) = XUNDEF
!
!* raw forcing, then the density and the pressure of the forcing level (these
!* two do not use the fallback below: the order is the one of the former block)
FORC%XTA  (KSTART:KEND) = PTA(KSTART:KEND)
FORC%XPS  (KSTART:KEND) = PPS(KSTART:KEND)
FORC%XZREF(KSTART:KEND) = PZREF(KSTART:KEND)
FORC%XUREF(KSTART:KEND) = PUREF(KSTART:KEND)
FORC%XQA  (KSTART:KEND) = PQA(KSTART:KEND)
FORC%XRHOA(KSTART:KEND) = FORC%XPS(KSTART:KEND)                                         &
  / ( FORC%XTA(KSTART:KEND)*XRD*(1.+((XRV/XRD)-1.)*PQA(KSTART:KEND))                  &
      + FORC%XZREF(KSTART:KEND)*XG )
!
!* precipitation, pressure, wind and radiation of the forcing level
FORC%XSNOW(KSTART:KEND) = PSNOW_CONV(KSTART:KEND) + PSNOW_LSP(KSTART:KEND) + PGRAUPEL(KSTART:KEND)
FORC%XRAIN(KSTART:KEND) = PRAIN_CONV(KSTART:KEND) + PRAIN_LSP(KSTART:KEND)
FORC%XPA  (KSTART:KEND) = FORC%XPS(KSTART:KEND) - FORC%XRHOA(KSTART:KEND)*XG*FORC%XZREF(KSTART:KEND)
FORC%XCO2 (KSTART:KEND) = 0.
FORC%XU   (KSTART:KEND) = PU(KSTART:KEND)
FORC%XV   (KSTART:KEND) = PV(KSTART:KEND)
FORC%XLW  (KSTART:KEND) = PLW(KSTART:KEND)
FORC%XDIR_SW(KSTART:KEND,1) = PDIR_SW(KSTART:KEND)
FORC%XSCA_SW(KSTART:KEND,1) = PDIF_SW(KSTART:KEND)
!
!* missing-value fallbacks (the same conditions as in CALL_DRIVER: they act on
!* the whole window when any point carries XUNDEF)
IF (MINVAL(FORC%XPS(KSTART:KEND)) == XUNDEF) THEN
  FORC%XPS(KSTART:KEND) = 101325.*(1.-0.0065*FORC%XZS(KSTART:KEND)/288.15)**5.31
END IF
IF (MINVAL(FORC%XDIR_SW(KSTART:KEND,1)) == XUNDEF) FORC%XDIR_SW(KSTART:KEND,1) = 0.
IF (MINVAL(FORC%XSCA_SW(KSTART:KEND,1)) == XUNDEF) FORC%XSCA_SW(KSTART:KEND,1) = 0.
!
!* Exner functions at the surface and the forcing level
FORC%XEXNS(KSTART:KEND) = (FORC%XPS(KSTART:KEND)/XP00)**(XRD/XCPD)
FORC%XEXNA(KSTART:KEND) = (FORC%XPA(KSTART:KEND)/XP00)**(XRD/XCPD)
!
!* sun position
CALL SUNPOS(KYEAR, KMONTH, KDAY, PZTIME, PLON(KSTART:KEND), PLAT(KSTART:KEND), &
            FORC%XTSUN(KSTART:KEND), FORC%XZENITH(KSTART:KEND), FORC%XAZIM(KSTART:KEND))
!
!* coherence between the zenith angle and the radiation: when the sun is close to
!* the horizon the direct beam is transferred to the scattered one
ZCOEF(KSTART:KEND) = (XPI/2. - FORC%XZENITH(KSTART:KEND) - 0.05) / 0.05
ZCOEF(KSTART:KEND) = MAX(MIN(ZCOEF(KSTART:KEND),1.),0.)
FORC%XSCA_SW(KSTART:KEND,1) = FORC%XSCA_SW(KSTART:KEND,1)                               &
  + FORC%XDIR_SW(KSTART:KEND,1) * (1. - ZCOEF(KSTART:KEND))
FORC%XDIR_SW(KSTART:KEND,1) = FORC%XDIR_SW(KSTART:KEND,1) * ZCOEF(KSTART:KEND)
!
!* directional contribution of the scattered radiation (circumsolar model)
CALL CIRCUMSOLAR_RAD(FORC%XDIR_SW(KSTART:KEND,1), FORC%XSCA_SW(KSTART:KEND,1), &
                     FORC%XZENITH(KSTART:KEND), ZF1_O_B(KSTART:KEND))
FORC%XDIR_SW(KSTART:KEND,1) = FORC%XDIR_SW(KSTART:KEND,1)                               &
  + FORC%XSCA_SW(KSTART:KEND,1) * ZF1_O_B(KSTART:KEND)
FORC%XSCA_SW(KSTART:KEND,1) = FORC%XSCA_SW(KSTART:KEND,1) * (1. - ZF1_O_B(KSTART:KEND))
!
END SUBROUTINE TEB_FILL_FORCING
!
!
!
!------------------------------------------------------------------------------
!*      1.4  FILL THE EXTERNAL GARDEN / GREENROOF CONTAINER OF THE SUB-STEP
!------------------------------------------------------------------------------
SUBROUTINE TEB_FILL_EXT (KSTART, KEND, PDT, &
                         PZ0_GR, PALB_GR, PEMIS_GR, PTSRAD_GR, PQV_GR, PH_GR, PLE_GR, PEVAP_GR, PRUNOFF_GR, &
                         PZ0_GD, PALB_GD, PEMIS_GD, PTSRAD_GD, PQV_GD, PH_GD, PLE_GD, PEVAP_GD, PRUNOFF_GD, &
                         PZ0_O_Z0H_GR, PZ0_O_Z0H_GD)
!!****  *TEB_FILL_EXT* - fill the external garden / greenroof container
!!
!!    The surface state and fluxes that the host computed for the external
!!    garden and greenroof are copied into the container once per sub-step,
!!    before the per-cell loop. The two runoffs are converted from the
!!    accumulated amount of the host (kg/m2 over the step) into the flux of the
!!    model (kg/m2/s) with the same division by PDT that CALL_DRIVER used to do;
!!    the container therefore carries the ready-to-use fluxes.
!!
INTEGER,            INTENT(IN) :: KSTART, KEND  ! window of the block
REAL,               INTENT(IN) :: PDT           ! integration time step (s)
REAL, DIMENSION(:), INTENT(IN) :: PZ0_GR, PALB_GR, PEMIS_GR, PTSRAD_GR, PQV_GR
REAL, DIMENSION(:), INTENT(IN) :: PH_GR, PLE_GR, PEVAP_GR, PRUNOFF_GR
REAL, DIMENSION(:), INTENT(IN) :: PZ0_GD, PALB_GD, PEMIS_GD, PTSRAD_GD, PQV_GD
REAL, DIMENSION(:), INTENT(IN) :: PH_GD, PLE_GD, PEVAP_GD, PRUNOFF_GD
REAL, DIMENSION(:), INTENT(IN) :: PZ0_O_Z0H_GR, PZ0_O_Z0H_GD
!
EXT%XZ0_GR(KSTART:KEND)     = PZ0_GR(KSTART:KEND)
EXT%XZ0_O_Z0H_GR(KSTART:KEND) = PZ0_O_Z0H_GR(KSTART:KEND)
EXT%XALB_GR(KSTART:KEND)    = PALB_GR(KSTART:KEND)
EXT%XEMIS_GR(KSTART:KEND)   = PEMIS_GR(KSTART:KEND)
EXT%XTSRAD_GR(KSTART:KEND)  = PTSRAD_GR(KSTART:KEND)
EXT%XQV_GR(KSTART:KEND)     = PQV_GR(KSTART:KEND)
EXT%XH_GR(KSTART:KEND)      = PH_GR(KSTART:KEND)
EXT%XLE_GR(KSTART:KEND)     = PLE_GR(KSTART:KEND)
EXT%XEVAP_GR(KSTART:KEND)   = PEVAP_GR(KSTART:KEND)
EXT%XRUNOFF_GR(KSTART:KEND) = PRUNOFF_GR(KSTART:KEND) / PDT
!
EXT%XZ0_GD(KSTART:KEND)     = PZ0_GD(KSTART:KEND)
EXT%XZ0_O_Z0H_GD(KSTART:KEND) = PZ0_O_Z0H_GD(KSTART:KEND)
EXT%XALB_GD(KSTART:KEND)    = PALB_GD(KSTART:KEND)
EXT%XEMIS_GD(KSTART:KEND)   = PEMIS_GD(KSTART:KEND)
EXT%XTSRAD_GD(KSTART:KEND)  = PTSRAD_GD(KSTART:KEND)
EXT%XQV_GD(KSTART:KEND)     = PQV_GD(KSTART:KEND)
EXT%XH_GD(KSTART:KEND)      = PH_GD(KSTART:KEND)
EXT%XLE_GD(KSTART:KEND)     = PLE_GD(KSTART:KEND)
EXT%XEVAP_GD(KSTART:KEND)   = PEVAP_GD(KSTART:KEND)
EXT%XRUNOFF_GD(KSTART:KEND) = PRUNOFF_GD(KSTART:KEND) / PDT
!
END SUBROUTINE TEB_FILL_EXT
!
!
!
!------------------------------------------------------------------------------
!*      2.   LAZY ALLOCATION OF THE CONTAINERS (first call, per thread)
!------------------------------------------------------------------------------
SUBROUTINE TEB_HOST_ENSURE (KNVEC, KROOF, KROAD, KWALL, KFLOOR)
!
INTEGER, INTENT(IN) :: KNVEC   ! physical workspace size (1), independent of the host block
INTEGER, INTENT(IN) :: KROOF   ! number of roof layers
INTEGER, INTENT(IN) :: KROAD   ! number of road layers
INTEGER, INTENT(IN) :: KWALL   ! number of wall layers
INTEGER, INTENT(IN) :: KFLOOR  ! number of floor layers
!------------------------------------------------------------------------------
!
! The physical workspace has one column; its material layer counts are dynamic.
IF (KNVEC /= 1) ERROR STOP 'TEB_HOST_ENSURE: workspace must have one column'
IF (ANY([KROOF, KROAD, KWALL] < 1)) &
  ERROR STOP 'TEB_HOST_ENSURE: layer counts must be positive'
IF (KFLOOR /= 5) ERROR STOP 'TEB_HOST_ENSURE: floor requires five layers'
IF (LTEB_HOST_ALLOC) THEN
  IF (SIZE(TSTATE%XT_ROOF, 1) /= KNVEC .OR. SIZE(TSTATE%XT_ROOF, 2) /= KROOF .OR. &
      SIZE(TSTATE%XT_ROAD, 2) /= KROAD .OR. SIZE(TSTATE%XT_WALL_A, 2) /= KWALL .OR. &
      SIZE(BSTATE%XT_FLOOR, 2) /= KFLOOR .OR. SIZE(DMT%XUSTAR_TOWN) /= KNVEC .OR. &
      SIZE(FORC%XZREF) /= KNVEC .OR. SIZE(EXT%XZ0_GD) /= KNVEC) &
    CALL TEB_HOST_FINAL
END IF
IF (.NOT. LTEB_HOST_ALLOC) THEN
  CALL ALLOC_TEB_STRUCT(KROOF, KROAD, KWALL, KFLOOR, TSTATE, BSTATE, TPN, TIR)
  CALL ALLOC_TEB_PARAMS(TPARAMS, KROOF, KROAD, KWALL)
  CALL ALLOC_BEM_PARAMS(BPARAMS, KFLOOR)
  CALL DIAG_MISC_TEB_ALLOC(DMT, KNVEC)
  CALL ALLOC_TEB_FORCING(FORC, KNVEC)
  CALL ALLOC_TEB_EXT_SURF(EXT, KNVEC)
  LTEB_HOST_ALLOC = .TRUE.
END IF
!
END SUBROUTINE TEB_HOST_ENSURE
!
!------------------------------------------------------------------------------
!*      3.   FINAL RELEASE OF THE CONTAINERS (end of the run)
!------------------------------------------------------------------------------
SUBROUTINE TEB_HOST_FINAL
!------------------------------------------------------------------------------
!
IF (LTEB_HOST_ALLOC) THEN
  CALL DEALLOC_TEB_STRUCT(TSTATE, BSTATE, TPN, TIR)
  CALL DEALLOC_TEB_PARAMS(TPARAMS)
  CALL DEALLOC_BEM_PARAMS(BPARAMS)
  CALL DIAG_MISC_TEB_DEALLOC(DMT)
  CALL DEALLOC_TEB_FORCING(FORC)
  CALL DEALLOC_TEB_EXT_SURF(EXT)
  LTEB_HOST_ALLOC = .FALSE.
END IF
!
END SUBROUTINE TEB_HOST_FINAL

SUBROUTINE TEB_BIND_STATE (KSTART, KEND, teb_ti_bld, teb_twin2, teb_qi_bld, teb_cap_sys_rat, &
                           teb_m_sys_rat, teb_twin1, teb_shad_day, teb_natvent_night, &
                           teb_ws_roof, teb_troof, teb_troad, teb_twalla, teb_twallb, &
                           teb_wsnow_roof, teb_tsnow_roof, teb_rsnow_roof, &
                           teb_asnow_roof, teb_esnow_roof, teb_tssnow_roof, &
                           teb_wsnow_road, teb_tsnow_road, teb_rsnow_road, &
                           teb_asnow_road, teb_esnow_road, teb_tssnow_road, &
                           teb_tcanyon, teb_qcanyon, teb_ws_road, teb_tfloor, teb_tmass)
!
INTEGER, INTENT(IN) :: KSTART, KEND
REAL, DIMENSION(:), INTENT(IN) :: teb_ti_bld
REAL, DIMENSION(:), INTENT(IN) :: teb_twin2
REAL, DIMENSION(:), INTENT(IN) :: teb_qi_bld
REAL, DIMENSION(:), INTENT(IN) :: teb_cap_sys_rat
REAL, DIMENSION(:), INTENT(IN) :: teb_m_sys_rat
REAL, DIMENSION(:), INTENT(IN) :: teb_twin1
LOGICAL, DIMENSION(:), INTENT(IN) :: teb_shad_day
LOGICAL, DIMENSION(:), INTENT(IN) :: teb_natvent_night
REAL, DIMENSION(:), INTENT(IN) :: teb_ws_roof
REAL, DIMENSION(:,:), INTENT(IN) :: teb_troof
REAL, DIMENSION(:,:), INTENT(IN) :: teb_troad
REAL, DIMENSION(:,:), INTENT(IN) :: teb_twalla
REAL, DIMENSION(:,:), INTENT(IN) :: teb_twallb
REAL, DIMENSION(:,:), INTENT(IN) :: teb_wsnow_roof
REAL, DIMENSION(:,:), INTENT(IN) :: teb_tsnow_roof
REAL, DIMENSION(:,:), INTENT(IN) :: teb_rsnow_roof
REAL, DIMENSION(:), INTENT(IN) :: teb_asnow_roof
REAL, DIMENSION(:), INTENT(IN) :: teb_esnow_roof
REAL, DIMENSION(:), INTENT(IN) :: teb_tssnow_roof
REAL, DIMENSION(:,:), INTENT(IN) :: teb_wsnow_road
REAL, DIMENSION(:,:), INTENT(IN) :: teb_tsnow_road
REAL, DIMENSION(:,:), INTENT(IN) :: teb_rsnow_road
REAL, DIMENSION(:), INTENT(IN) :: teb_asnow_road
REAL, DIMENSION(:), INTENT(IN) :: teb_esnow_road
REAL, DIMENSION(:), INTENT(IN) :: teb_tssnow_road
REAL, DIMENSION(:), INTENT(IN) :: teb_tcanyon
REAL, DIMENSION(:), INTENT(IN) :: teb_qcanyon
REAL, DIMENSION(:), INTENT(IN) :: teb_ws_road
REAL, DIMENSION(:,:), INTENT(IN) :: teb_tfloor
REAL, DIMENSION(:,:), INTENT(IN) :: teb_tmass
!
BSTATE%XTI_BLD(KSTART:KEND)            = teb_ti_bld(KSTART:KEND)
BSTATE%XT_WIN2(KSTART:KEND)            = teb_twin2(KSTART:KEND)
BSTATE%XQI_BLD(KSTART:KEND)            = teb_qi_bld(KSTART:KEND)
BSTATE%XCAP_SYS_RAT(KSTART:KEND)       = teb_cap_sys_rat(KSTART:KEND)
BSTATE%XM_SYS_RAT(KSTART:KEND)         = teb_m_sys_rat(KSTART:KEND)
BSTATE%XT_WIN1(KSTART:KEND)            = teb_twin1(KSTART:KEND)
BSTATE%LSHAD_DAY(KSTART:KEND)          = teb_shad_day(KSTART:KEND)
BSTATE%LNATVENT_NIGHT(KSTART:KEND)     = teb_natvent_night(KSTART:KEND)
TSTATE%XWS_ROOF(KSTART:KEND)           = teb_ws_roof(KSTART:KEND)
TSTATE%XT_ROOF(KSTART:KEND,:)          = teb_troof(KSTART:KEND,:)
TSTATE%XT_ROAD(KSTART:KEND,:)          = teb_troad(KSTART:KEND,:)
TSTATE%XT_WALL_A(KSTART:KEND,:)        = teb_twalla(KSTART:KEND,:)
TSTATE%XT_WALL_B(KSTART:KEND,:)        = teb_twallb(KSTART:KEND,:)
TSTATE%TSNOW_ROOF%WSNOW(KSTART:KEND,:) = teb_wsnow_roof(KSTART:KEND,:)
TSTATE%TSNOW_ROOF%T(KSTART:KEND,:)     = teb_tsnow_roof(KSTART:KEND,:)
TSTATE%TSNOW_ROOF%RHO(KSTART:KEND,:)   = teb_rsnow_roof(KSTART:KEND,:)
TSTATE%TSNOW_ROOF%ALB(KSTART:KEND)     = teb_asnow_roof(KSTART:KEND)
TSTATE%TSNOW_ROOF%EMIS(KSTART:KEND)    = teb_esnow_roof(KSTART:KEND)
TSTATE%TSNOW_ROOF%TS(KSTART:KEND)      = teb_tssnow_roof(KSTART:KEND)
TSTATE%TSNOW_ROAD%WSNOW(KSTART:KEND,:) = teb_wsnow_road(KSTART:KEND,:)
TSTATE%TSNOW_ROAD%T(KSTART:KEND,:)     = teb_tsnow_road(KSTART:KEND,:)
TSTATE%TSNOW_ROAD%RHO(KSTART:KEND,:)   = teb_rsnow_road(KSTART:KEND,:)
TSTATE%TSNOW_ROAD%ALB(KSTART:KEND)     = teb_asnow_road(KSTART:KEND)
TSTATE%TSNOW_ROAD%EMIS(KSTART:KEND)    = teb_esnow_road(KSTART:KEND)
TSTATE%TSNOW_ROAD%TS(KSTART:KEND)      = teb_tssnow_road(KSTART:KEND)
TSTATE%XT_CANYON(KSTART:KEND)          = teb_tcanyon(KSTART:KEND)
TSTATE%XQ_CANYON(KSTART:KEND)          = teb_qcanyon(KSTART:KEND)
TSTATE%XWS_ROAD(KSTART:KEND)           = teb_ws_road(KSTART:KEND)
BSTATE%XT_FLOOR(KSTART:KEND,:)         = teb_tfloor(KSTART:KEND,:)
BSTATE%XT_MASS(KSTART:KEND,:)          = teb_tmass(KSTART:KEND,:)
!
END SUBROUTINE TEB_BIND_STATE
!
!------------------------------------------------------------------------------
!*      2.5  COLD-START STATE OF THE FIRST MODEL STEP
!------------------------------------------------------------------------------
SUBROUTINE TEB_INIT_STATE (KSTART, KEND)
!!****  *TEB_INIT_STATE* - initial state of one window at the first model step
!!
!!    Called from TEB_INTERFACE when ntstep == 0, after TEB_BIND_STATE and
!!    before the first CALL_DRIVER. The model step is 0-based.
!!
INTEGER, INTENT(IN) :: KSTART, KEND
INTEGER :: J, L, M, NROOF, NWALL
REAL    :: ZD_ROOF_LAYERS, ZD_WALL_LAYERS, ZD_REMAIN
!------------------------------------------------------------------------------
!* Resolve the initial building state first: the cold-start profiles and the
!* floor/mass temperatures below are anchored to the initial building
!* temperature (XTI_BLD), as in the 2018 original.
DO J = KSTART, KEND
  IF (BSTATE%XTI_BLD(J) == XUNDEF) BSTATE%XTI_BLD(J) = BPARAMS%XTCOOL_TARGET(J)
  IF (BSTATE%XQI_BLD(J) == XUNDEF) BSTATE%XQI_BLD(J) = 0.5 * QSAT(BSTATE%XTI_BLD(J), FORC%XPS(J))
END DO
DO J = KSTART, KEND
  TSTATE%XT_CANYON(J)          = FORC%XTA(J)
  TSTATE%XQ_CANYON(J)          = FORC%XQA(J)
  DMT%XWIND_CANYON(J)          = 1.
  DMT%XTSTOWN_S(J)             = FORC%XTA(J)
  DMT%XQSTOWN_S(J)             = FORC%XQA(J)
  NROOF = SIZE(TSTATE%XT_ROOF,2)
  NWALL = SIZE(TSTATE%XT_WALL_A,2)
  TSTATE%XT_ROOF(J,:) = FORC%XTA(J)
  TSTATE%XT_ROAD(J,:) = FORC%XTA(J)
  TSTATE%XT_WALL_A(J,:) = FORC%XTA(J)
  ! Preserve the five-layer initialization's summation order and generalize
  ! its outside-to-inside temperature profile to the configured layer count.
  IF (NROOF > 1) THEN
    ZD_ROOF_LAYERS = TPARAMS%XD_ROOF(J,NROOF-1)
    DO L = NROOF-2, 1, -1
      ZD_ROOF_LAYERS = ZD_ROOF_LAYERS + TPARAMS%XD_ROOF(J,L)
    END DO
    DO L = 2, NROOF-1
      ZD_REMAIN = TPARAMS%XD_ROOF(J,NROOF-1)
      DO M = NROOF-2, L, -1
        ZD_REMAIN = ZD_REMAIN + TPARAMS%XD_ROOF(J,M)
      END DO
      TSTATE%XT_ROOF(J,L) = BSTATE%XTI_BLD(J) - &
        (BSTATE%XTI_BLD(J)-FORC%XTA(J)) * ZD_REMAIN / ZD_ROOF_LAYERS
    END DO
    TSTATE%XT_ROOF(J,NROOF) = BSTATE%XTI_BLD(J)
  END IF
  IF (NWALL > 1) THEN
    ZD_WALL_LAYERS = TPARAMS%XD_WALL(J,1)
    DO L = 2, NWALL-1
      ZD_WALL_LAYERS = ZD_WALL_LAYERS + TPARAMS%XD_WALL(J,L)
    END DO
    DO L = 2, NWALL-1
      ZD_REMAIN = TPARAMS%XD_WALL(J,NWALL-1)
      DO M = NWALL-2, L, -1
        ZD_REMAIN = ZD_REMAIN + TPARAMS%XD_WALL(J,M)
      END DO
      TSTATE%XT_WALL_A(J,L) = BSTATE%XTI_BLD(J) - &
        (BSTATE%XTI_BLD(J)-FORC%XTA(J)) * ZD_REMAIN / ZD_WALL_LAYERS
    END DO
    TSTATE%XT_WALL_A(J,NWALL) = BSTATE%XTI_BLD(J)
  END IF
  BSTATE%XT_FLOOR(J,:) = BSTATE%XTI_BLD(J)
  BSTATE%XT_MASS(J,:) = BSTATE%XTI_BLD(J)
  TSTATE%XT_WALL_B(J,:)        = TSTATE%XT_WALL_A(J,:)
  BSTATE%XT_FLOOR(J,1)         = BSTATE%XTI_BLD(J)
  BSTATE%XT_FLOOR(J,2)         = BSTATE%XTI_BLD(J)
  BSTATE%XT_FLOOR(J,3)         = BSTATE%XTI_BLD(J)
  BSTATE%XT_FLOOR(J,4)         = BSTATE%XTI_BLD(J)
  BSTATE%XT_FLOOR(J,5)         = BSTATE%XTI_BLD(J)
  BSTATE%XT_MASS(J,1)          = BSTATE%XTI_BLD(J)
  BSTATE%XT_MASS(J,2)          = BSTATE%XTI_BLD(J)
  BSTATE%XT_MASS(J,3)          = BSTATE%XTI_BLD(J)
  BSTATE%XT_MASS(J,4)          = BSTATE%XTI_BLD(J)
  BSTATE%XT_MASS(J,5)          = BSTATE%XTI_BLD(J)
  TSTATE%XWS_ROOF(J)           = 0.
  TSTATE%XWS_ROAD(J)           = 0.
  TSTATE%TSNOW_ROOF%WSNOW(J,:) = 0.
  TSTATE%TSNOW_ROAD%WSNOW(J,:) = 0.
  TSTATE%TSNOW_ROOF%T(J,:)     = XUNDEF
  TSTATE%TSNOW_ROAD%T(J,:)     = XUNDEF
  TSTATE%TSNOW_ROOF%RHO(J,:)   = XUNDEF
  TSTATE%TSNOW_ROAD%RHO(J,:)   = XUNDEF
  TSTATE%TSNOW_ROOF%TS(J)      = XUNDEF
  TSTATE%TSNOW_ROAD%TS(J)      = XUNDEF
  TSTATE%TSNOW_ROOF%ALB(J)     = XUNDEF
  TSTATE%TSNOW_ROOF%EMIS(J)    = XUNDEF
  TSTATE%TSNOW_ROAD%ALB(J)     = XUNDEF
  TSTATE%TSNOW_ROAD%EMIS(J)    = XUNDEF
  BSTATE%XT_WIN1(J)            = FORC%XTA(J)
  BSTATE%XT_WIN2(J)            = BSTATE%XTI_BLD(J)
  BSTATE%XNATVENT(J)           = 0.
  BSTATE%XSHADE(J)             = 0.
  BSTATE%XAUX_MAX(J)           = 5.
  BSTATE%LSHAD_DAY(J)          = .FALSE.
  BSTATE%LNATVENT_NIGHT(J)     = .FALSE.
  ! Cold-start capacity is supplied per floor and used per building footprint.
  BSTATE%XCAP_SYS_RAT(J) = BSTATE%XCAP_SYS_RAT(J) * BPARAMS%XN_FLOOR(J)
  DMT%XUSTAR_TOWN(J) = 0.2
  DMT%XPCD_GREENROOF_ATM(J) = XUNDEF
END DO
END SUBROUTINE TEB_INIT_STATE

SUBROUTINE TEB_UNBIND_STATE (KSTART, KEND, teb_ti_bld, teb_twin2, teb_qi_bld, teb_cap_sys_rat, &
                             teb_m_sys_rat, teb_twin1, teb_shad_day, teb_natvent_night, &
                             teb_ws_roof, teb_troof, teb_troad, teb_twalla, teb_twallb, &
                             teb_wsnow_roof, teb_tsnow_roof, teb_rsnow_roof, &
                             teb_asnow_roof, teb_esnow_roof, teb_tssnow_roof, &
                             teb_wsnow_road, teb_tsnow_road, teb_rsnow_road, &
                             teb_asnow_road, teb_esnow_road, teb_tssnow_road, &
                             teb_tcanyon, teb_qcanyon, teb_ws_road, teb_tfloor, teb_tmass, teb_albwin)
!
INTEGER, INTENT(IN) :: KSTART, KEND
REAL, DIMENSION(:), INTENT(INOUT) :: teb_ti_bld
REAL, DIMENSION(:), INTENT(INOUT) :: teb_twin2
REAL, DIMENSION(:), INTENT(INOUT) :: teb_qi_bld
REAL, DIMENSION(:), INTENT(INOUT) :: teb_cap_sys_rat
REAL, DIMENSION(:), INTENT(INOUT) :: teb_m_sys_rat
REAL, DIMENSION(:), INTENT(INOUT) :: teb_twin1
LOGICAL, DIMENSION(:), INTENT(INOUT) :: teb_shad_day
LOGICAL, DIMENSION(:), INTENT(INOUT) :: teb_natvent_night
REAL, DIMENSION(:), INTENT(INOUT) :: teb_ws_roof
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_troof
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_troad
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_twalla
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_twallb
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_wsnow_roof
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_tsnow_roof
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_rsnow_roof
REAL, DIMENSION(:), INTENT(INOUT) :: teb_asnow_roof
REAL, DIMENSION(:), INTENT(INOUT) :: teb_esnow_roof
REAL, DIMENSION(:), INTENT(INOUT) :: teb_tssnow_roof
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_wsnow_road
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_tsnow_road
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_rsnow_road
REAL, DIMENSION(:), INTENT(INOUT) :: teb_asnow_road
REAL, DIMENSION(:), INTENT(INOUT) :: teb_esnow_road
REAL, DIMENSION(:), INTENT(INOUT) :: teb_tssnow_road
REAL, DIMENSION(:), INTENT(INOUT) :: teb_tcanyon
REAL, DIMENSION(:), INTENT(INOUT) :: teb_qcanyon
REAL, DIMENSION(:), INTENT(INOUT) :: teb_ws_road
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_tfloor
REAL, DIMENSION(:,:), INTENT(INOUT) :: teb_tmass
REAL, DIMENSION(:), INTENT(OUT) :: teb_albwin
!
teb_ti_bld(KSTART:KEND)        = BSTATE%XTI_BLD(KSTART:KEND)
teb_qi_bld(KSTART:KEND)        = BSTATE%XQI_BLD(KSTART:KEND)
teb_twin1(KSTART:KEND)         = BSTATE%XT_WIN1(KSTART:KEND)
teb_twin2(KSTART:KEND)         = BSTATE%XT_WIN2(KSTART:KEND)
teb_cap_sys_rat(KSTART:KEND)   = BSTATE%XCAP_SYS_RAT(KSTART:KEND)
teb_m_sys_rat(KSTART:KEND)     = BSTATE%XM_SYS_RAT(KSTART:KEND)
teb_shad_day(KSTART:KEND)      = BSTATE%LSHAD_DAY(KSTART:KEND)
teb_natvent_night(KSTART:KEND) = BSTATE%LNATVENT_NIGHT(KSTART:KEND)
teb_troof(KSTART:KEND,:)       = TSTATE%XT_ROOF(KSTART:KEND,:)
teb_troad(KSTART:KEND,:)       = TSTATE%XT_ROAD(KSTART:KEND,:)
teb_twalla(KSTART:KEND,:)      = TSTATE%XT_WALL_A(KSTART:KEND,:)
teb_twallb(KSTART:KEND,:)      = TSTATE%XT_WALL_B(KSTART:KEND,:)
teb_ws_roof(KSTART:KEND)       = TSTATE%XWS_ROOF(KSTART:KEND)
teb_wsnow_roof(KSTART:KEND,:)  = TSTATE%TSNOW_ROOF%WSNOW(KSTART:KEND,:)
teb_tsnow_roof(KSTART:KEND,:)  = TSTATE%TSNOW_ROOF%T(KSTART:KEND,:)
teb_rsnow_roof(KSTART:KEND,:)  = TSTATE%TSNOW_ROOF%RHO(KSTART:KEND,:)
teb_asnow_roof(KSTART:KEND)    = TSTATE%TSNOW_ROOF%ALB(KSTART:KEND)
teb_esnow_roof(KSTART:KEND)    = TSTATE%TSNOW_ROOF%EMIS(KSTART:KEND)
teb_tssnow_roof(KSTART:KEND)   = TSTATE%TSNOW_ROOF%TS(KSTART:KEND)
teb_wsnow_road(KSTART:KEND,:)  = TSTATE%TSNOW_ROAD%WSNOW(KSTART:KEND,:)
teb_tsnow_road(KSTART:KEND,:)  = TSTATE%TSNOW_ROAD%T(KSTART:KEND,:)
teb_rsnow_road(KSTART:KEND,:)  = TSTATE%TSNOW_ROAD%RHO(KSTART:KEND,:)
teb_asnow_road(KSTART:KEND)    = TSTATE%TSNOW_ROAD%ALB(KSTART:KEND)
teb_esnow_road(KSTART:KEND)    = TSTATE%TSNOW_ROAD%EMIS(KSTART:KEND)
teb_tssnow_road(KSTART:KEND)   = TSTATE%TSNOW_ROAD%TS(KSTART:KEND)
teb_tcanyon(KSTART:KEND)       = TSTATE%XT_CANYON(KSTART:KEND)
teb_qcanyon(KSTART:KEND)       = TSTATE%XQ_CANYON(KSTART:KEND)
teb_ws_road(KSTART:KEND)       = TSTATE%XWS_ROAD(KSTART:KEND)
teb_tfloor(KSTART:KEND,:)      = BSTATE%XT_FLOOR(KSTART:KEND,:)
teb_tmass(KSTART:KEND,:)       = BSTATE%XT_MASS(KSTART:KEND,:)
teb_albwin(KSTART:KEND)        = BSTATE%XALB_WIN(KSTART:KEND)
!
END SUBROUTINE TEB_UNBIND_STATE
!
END MODULE TEB_HOST
