

!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      Pre-repository -- Maria Tarasova (MT)
!!        Create the COSMO-oriented block adapter with host-supplied forcing,
!!        surface parameters and model state.
!!      09/2026 -- mvarentsov
!!        Extend the host interface for CBS and diagnostic garden/greenroof
!!        schemes.
!!      10/2026 -- mvarentsov
!!        Reorganize the adapter around reusable workspace containers and
!!        explicit host/workspace state transfers.
!!      11/2026 -- mvarentsov
!!        Define the public input/output contract and preserve lagged
!!        USTAR/greenroof-CD inputs independently for each host column.
!!        Expose the snow-filter option, undefined sentinel and workspace/log
!!        finalization through the public API.
!!        Expose independent optional road, roof and canyon exchange algorithms.
!!        Accept shared layer-depth profiles and runtime roof/road/wall counts.
!!        Take the named canyon wind scheme through the public interface.
!!        Expose dynamic town roughness and displacement height, sharing the
!!        per-column stability history.
!!      12/2026 -- mvarentsov
!!        Accept full material arrays, with shared or per-cell thickness.
!!        Validate the host's rated HVAC air flow for BEM.
!!        Require per-column road, roof and snow momentum roughness.
!!        Parse heat roughness rules and validate host vegetation ratios.
!!        Load shared physics options before the column loop.
!!        Accept the host's read-only TEB and BEM options and expose library
!!        namelist readers.
!!        Expose and validate parsed town length rules for coupled callers.
!!        Derive geometry and window properties from completed column inputs.
!!        Accept read-only parameter blocks and copy active cells by value.
!!        Take material dimensions from TOPTS and initialize CSV selection
!!        outside the model step.
!!        Read panel coverage and watering schedules from the input block.
!!        Resolve host vegetation inputs in the active column before physics.
!!        Expose file and text readers for complete model configurations.
!!        Check canyon azimuth and sensible heat release in active columns.
!!        Support shared input templates and maps on the host grid.
!!        Expose forcing block storage and return the density used by TEB
!!        for each active cell through an optional diagnostic.
!!        Validate one UTC timestamp per active block and export its setter.
!!------------------------------------------------------------------------------
MODULE sfc_teb

!------------------------------------------------------------------------------
! Public subroutines
!------------------------------------------------------------------------------

!* CALL_DRIVER has a compiler-checked module interface.
!* Host arrays are loaded into a one-column workspace for each physics call.
USE MODI_CALL_DRIVER, ONLY : CALL_DRIVER
USE MODI_WINDOW_DATA, ONLY : WINDOW_DATA
USE MODI_INI_CSTS,   ONLY : INI_CSTS
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
USE MODD_TEB_OPTION_n, ONLY : TEB_OPTIONS_t, TEB_EXCH_VALID, TEB_Z0H_RULE_t, TEB_Z0_RATIO_VALID, TEB_VEG_RATIO_VALID, &
                              TEB_TOWN_LENGTH_RULE_t, TEB_TOWN_LENGTH_VALID, TEB_EXTERNAL_SURFACE, XTEB_USE_EXT
USE MODD_BEM_OPTION_n, ONLY : BEM_OPTIONS_t
USE MODD_TEB_PARAMS_n, ONLY : TEB_PARAMS_INP_t, ALLOC_TEB_PARAMS_INP, DEALLOC_TEB_PARAMS_INP, &
                              TEB_PARAMS_SET_DEFAULTS, TEB_PARAMS_COPY_COLUMN
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_INP_t, ALLOC_BEM_PARAMS_INP, DEALLOC_BEM_PARAMS_INP, &
                              BEM_PARAMS_SET_DEFAULTS, BEM_PARAMS_COPY_COLUMN
USE MODD_TEB_FORCING_n, ONLY : TEB_FORCING_INP_t, ALLOC_TEB_FORCING_INP, DEALLOC_TEB_FORCING_INP, &
                               TEB_FORCING_COPY_COLUMN, DATE_TIME, TEB_SET_TIME
USE TEB_OPTIONS_IO, ONLY : teb_read_options, teb_parse_options, TEB_LOG_OPTIONS_t, TEB_LOG_SELECT
USE TEB_PARAMS_IO, ONLY : teb_read_config, teb_parse_config, TEB_APPLY_INPUT_MAPS
USE TEB_MAPS, ONLY : TEB_MAPS_t
USE TEB_NAMELIST_IO, ONLY : check_road_and_heat_column
USE TEB_HOST, ONLY : TCOL => TPARAMS, BCOL => BPARAMS, TSTATE, BSTATE, TPN, TIR, DMT, FORC, EXT, &
                     TEB_FILL_PANEL_IRRIG, TEB_COMPUTE_DERIVED, TEB_FILL_FORCING, TEB_FILL_EXT, &
                     TEB_BIND_STATE, TEB_UNBIND_STATE, TEB_INIT_STATE, TEB_HOST_ENSURE, TEB_HOST_FINAL
USE TEB_LOG,  ONLY : TEB_LOG_INIT, TEB_LOG_SET_POINT_IDS, TEB_LOG_AT_CADENCE, TEB_LOG_EMIT, TEB_LOG_FINAL
USE MODD_SURF_PAR, ONLY : teb_undef => XUNDEF
IMPLICIT NONE
PRIVATE
INTEGER, PARAMETER :: teb_real_kind = KIND(0.0)

PUBLIC :: TEB_LOG_OPTIONS_t, TEB_LOG_SELECT, TEB_LOG_INIT, TEB_LOG_SET_POINT_IDS
PUBLIC :: teb_interface, teb_finalize, teb_real_kind, teb_undef
PUBLIC :: TEB_OPTIONS_t, BEM_OPTIONS_t, TEB_TOWN_LENGTH_RULE_t, teb_read_options, teb_parse_options
PUBLIC :: teb_read_config, teb_parse_config, TEB_MAPS_t

PUBLIC :: TEB_FORCING_INP_t, ALLOC_TEB_FORCING_INP, DEALLOC_TEB_FORCING_INP, TEB_FORCING_COPY_COLUMN
PUBLIC :: DATE_TIME, TEB_SET_TIME
PUBLIC :: TEB_PARAMS_INP_t, ALLOC_TEB_PARAMS_INP, DEALLOC_TEB_PARAMS_INP, TEB_PARAMS_SET_DEFAULTS, TEB_PARAMS_COPY_COLUMN
PUBLIC :: BEM_PARAMS_INP_t, ALLOC_BEM_PARAMS_INP, DEALLOC_BEM_PARAMS_INP, BEM_PARAMS_SET_DEFAULTS, BEM_PARAMS_COPY_COLUMN

CONTAINS

!> Release library-owned resources; host-owned column state is unchanged.
!! Safe before the first model call and on repeated calls.
SUBROUTINE teb_finalize
CALL TEB_LOG_FINAL
CALL TEB_HOST_FINAL
END SUBROUTINE teb_finalize

!==============================================================================
!! Computation of the first part of the soil parameterization scheme
!------------------------------------------------------------------------------

!> Advance active cells using the caller's resolved options and parameter blocks.
SUBROUTINE teb_interface (topts, bopts, tparams, bparams, ntstep, nvec, iblock, dt, teb_year, teb_month, &
                          teb_day, teb_hour, teb_min, teb_sec, teb_hour_seconds, sa_uc, lon_teb, lat_teb, &
                          hlev_teb, ivstart, ivend, u, v, t, qv, ps, prr_con, prs_con, prr_gsp, prs_gsp, &
                          prg_gsp, lwd_s, swdir_s, swdifd_s, &
                          teb_ti_bld, teb_troof, teb_troad, teb_twalla, &
                          teb_twallb, teb_tfloor, teb_tmass, teb_qi_bld, teb_tcanyon, teb_qcanyon, &
                          teb_ws_roof, teb_ws_road, teb_wsnow_roof, teb_wsnow_road, teb_tsnow_roof, &
                          teb_tsnow_road, teb_rsnow_roof, teb_rsnow_road, teb_tssnow_roof, teb_tssnow_road, &
                          teb_asnow_roof, teb_asnow_road, teb_esnow_roof, teb_esnow_road, teb_twin1, &
                          teb_twin2, teb_albwin, teb_cap_sys_rat, teb_m_sys_rat, teb_shad_day, &
                          teb_natvent_night, teb_z0_gr, teb_alb_gr, teb_emis_gr, teb_ts_gr, teb_qs_gr, &
                          teb_shfl_gr, teb_lhfl_gr, teb_qvfl_gr, teb_runoff_gr, teb_z0_gd, teb_alb_gd, &
                          teb_emis_gd, teb_ts_gd, teb_qs_gd, teb_shfl_gd, teb_lhfl_gd, teb_qvfl_gd, &
                          teb_tch_gd, teb_tcm_gd, teb_runoff_gd, &
                          teb_wind_canyon, teb_u_can_ped, teb_u_can_10m, teb_sobs, teb_thbs, teb_runoff_road, &
                          teb_runoff_roof, teb_ustar_town, &
                          teb_cd_greenroof_atm, teb_troad_before, teb_ucanyon, teb_vcanyon, teb_tsroof, &
                          teb_tswalla, teb_tswallb, teb_shfl, teb_lhfl, teb_qvfl, teb_tstown_s, teb_qstown_s, &
                          teb_wstown, teb_runoff_town, teb_tssnow_town, teb_wsnow_town, teb_rsnow_town, &
                          teb_frsnow, teb_hsnow_town, teb_tch_town, teb_shfl_snow, teb_lhfl_snow, &
                          teb_snow_melt, teb_alb_so, teb_emis_town, teb_hwaste, teb_hvac_cool, teb_hvac_heat, &
                          teb_dqs_town, teb_gflux, teb_shfl_rf, teb_shfl_rd, teb_shfl_wl, teb_ac_rf, &
                          teb_ac_rd, teb_ac_wl, teb_ac_top, teb_tch_rf, teb_tch_rd, teb_tch_wl, teb_tch_top, &
                          teb_wind_top, teb_cd_garden_atm, teb_ch_garden_atm, ahf_traffic_now, teb_rhoa, &
                          teb_inv_l_town_prev, teb_z0_o_z0h_gd, teb_z0_o_z0h_gr, tmaps)
TYPE(TEB_OPTIONS_t),    INTENT(IN) :: TOPTS    ! TEB schemes shared by the block
TYPE(BEM_OPTIONS_t),    INTENT(IN) :: BOPTS    ! BEM schemes shared by the block
TYPE(TEB_PARAMS_INP_t), INTENT(IN) :: TPARAMS  ! Outdoor inputs (cell, layer or direction)
TYPE(BEM_PARAMS_INP_t), INTENT(IN) :: BPARAMS  ! Building inputs (cell, layer)
TYPE(TEB_MAPS_t), OPTIONAL, INTENT(IN) :: TMAPS ! Host maps. Omission requires no active map requests
INTEGER, INTENT(IN) :: ntstep
INTEGER, INTENT(IN) :: nvec     ! array dimensions
INTEGER, INTENT(IN) :: ivstart  ! first index of the active window
INTEGER, INTENT(IN) :: ivend    ! last index of the active window
INTEGER, INTENT(IN) :: iblock   !IN number of block
REAL, INTENT(IN) :: dt          !IN integration timestep

INTEGER, INTENT(IN) :: teb_year   ! Gregorian year of the block timestamp (UTC)
INTEGER, INTENT(IN) :: teb_month  ! Calendar month (1 to 12)
INTEGER, INTENT(IN) :: teb_day    ! Day of the month
INTEGER, INTENT(IN) :: teb_hour   ! UTC hour (0 to 23)
INTEGER, INTENT(IN) :: teb_min    ! Minute within the hour (0 to 59)
INTEGER, INTENT(IN) :: teb_sec    ! Whole seconds within the minute (0 to 59)

REAL, DIMENSION(1),    INTENT(IN) :: teb_hour_seconds  ! Seconds since midnight UTC, including fractions
REAL, DIMENSION(nvec), INTENT(IN) :: lon_teb           ! Longitude of each host cell (degrees east)
REAL, DIMENSION(nvec), INTENT(IN) :: lat_teb           ! Latitude of each host cell (degrees north)
REAL, DIMENSION(nvec), INTENT(IN) :: hlev_teb          ! Air and wind forcing height above the surface (m)
REAL ,DIMENSION(nvec), INTENT(IN) :: sa_uc  !IN total impervious surface-area index

REAL ,DIMENSION(nvec), INTENT(IN) :: u         !IN zonal wind speed
REAL ,DIMENSION(nvec), INTENT(IN) :: v         !IN meridional wind speed
REAL ,DIMENSION(nvec), INTENT(IN) :: t         !IN temperature                            (  K  )
REAL ,DIMENSION(nvec), INTENT(IN) :: qv        !IN specific water vapor content           (kg/kg)
REAL ,DIMENSION(nvec), INTENT(IN) :: ps        !IN surface pressure                       ( Pa  )
REAL ,DIMENSION(nvec), INTENT(IN) :: prr_con   !IN precipitation rate of rain, convective       (kg/m2*s)
REAL ,DIMENSION(nvec), INTENT(IN) :: prs_con   !IN precipitation rate of snow, convective       (kg/m2*s)
REAL ,DIMENSION(nvec), INTENT(IN) :: prr_gsp   !IN precipitation rate of rain, grid-scale       (kg/m2*s)
REAL ,DIMENSION(nvec), INTENT(IN) :: prs_gsp   !IN precipitation rate of snow, grid-scale       (kg/m2*s)
REAL ,DIMENSION(nvec), INTENT(IN) :: prg_gsp   !IN precipitation rate of graupel, grid-scale    (kg/m2*s)
REAL ,DIMENSION(nvec), INTENT(IN) :: lwd_s     !IN downward comp. of long  wave rad. flux
REAL ,DIMENSION(nvec), INTENT(IN) :: swdir_s   !IN direct comp. of solar radiative flux at surface
REAL ,DIMENSION(nvec), INTENT(IN) :: swdifd_s  !IN diffuse downward comp. of short wave rad. flux

REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_ti_bld  !INOUT indoor air temperature (K)

! A host ratio is required only for the EXT rule of the corresponding surface.
REAL, OPTIONAL, INTENT(IN) :: teb_z0_o_z0h_gd(:)  ! Garden z0/z0h by cell (-)
REAL, OPTIONAL, INTENT(IN) :: teb_z0_o_z0h_gr(:)  ! Green roof z0/z0h by cell (-)
!
! Only a -1 in the corresponding input property selects the host value.

REAL ,DIMENSION(nvec), INTENT(IN) :: teb_z0_gr     ! Host green roof roughness (m)
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_alb_gr    ! Host green roof albedo (-)
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_emis_gr   ! Host green roof emissivity (-)
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_ts_gr
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_qs_gr
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_shfl_gr
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_lhfl_gr
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_qvfl_gr
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_runoff_gr

REAL ,DIMENSION(nvec), INTENT(IN) :: teb_z0_gd     ! Host garden roughness (m)
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_alb_gd    ! Host garden albedo (-)
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_emis_gd   ! Host garden emissivity (-)
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_ts_gd
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_qs_gd
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_shfl_gd
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_lhfl_gd
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_qvfl_gd
REAL ,DIMENSION(nvec), INTENT(OUT) :: teb_tch_gd
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_tcm_gd
REAL ,DIMENSION(nvec), INTENT(IN) :: teb_runoff_gd

REAL ,DIMENSION(nvec, 1:TOPTS%NROOF_LAYER), INTENT(INOUT) :: teb_troof
REAL ,DIMENSION(nvec, 1:TOPTS%NROAD_LAYER), INTENT(INOUT) :: teb_troad
REAL ,DIMENSION(nvec, 1:TOPTS%NWALL_LAYER), INTENT(INOUT) :: teb_twalla
REAL ,DIMENSION(nvec, 1:TOPTS%NWALL_LAYER), INTENT(INOUT) :: teb_twallb
REAL ,DIMENSION(nvec, 1:TOPTS%NFLOOR_LAYER), INTENT(INOUT) :: teb_tfloor
REAL ,DIMENSION(nvec, 1:TOPTS%NFLOOR_LAYER), INTENT(INOUT) :: teb_tmass
REAL,DIMENSION(nvec), INTENT(INOUT) :: teb_qi_bld
REAL,DIMENSION(nvec), INTENT(INOUT) :: teb_tcanyon
REAL,DIMENSION(nvec), INTENT(INOUT) :: teb_qcanyon

REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_ws_roof  ! roof water content (kg/m2)
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_ws_road  ! road water content (kg/m2)
REAL ,DIMENSION(nvec, 1), INTENT(INOUT) :: teb_wsnow_roof
REAL ,DIMENSION(nvec, 1), INTENT(INOUT) :: teb_wsnow_road
REAL ,DIMENSION(nvec, 1), INTENT(INOUT) :: teb_tsnow_roof
REAL ,DIMENSION(nvec, 1), INTENT(INOUT) :: teb_tsnow_road
REAL ,DIMENSION(nvec, 1), INTENT(INOUT) :: teb_rsnow_roof
REAL ,DIMENSION(nvec, 1), INTENT(INOUT) :: teb_rsnow_road
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_tssnow_roof
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_tssnow_road
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_asnow_roof
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_asnow_road
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_esnow_roof
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_esnow_road
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_twin1
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_twin2
REAL ,DIMENSION(nvec), INTENT(OUT) :: teb_albwin
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_cap_sys_rat
REAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_m_sys_rat
LOGICAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_shad_day
LOGICAL ,DIMENSION(nvec), INTENT(INOUT) :: teb_natvent_night

REAL, DIMENSION(nvec), INTENT(OUT) :: teb_wind_canyon  ! canyon wind (m/s)
REAL, DIMENSION(nvec), INTENT(OUT) :: teb_u_can_ped    ! wind speed at pedestrian height (1.1 m) (m/s)
REAL, DIMENSION(nvec), INTENT(OUT) :: teb_u_can_10m    ! wind speed at 10 m height (m/s)
REAL, DIMENSION(nvec), INTENT(OUT) :: teb_sobs         ! solar radiation absorbed by the ground (W/m2)
REAL, DIMENSION(nvec), INTENT(OUT) :: teb_thbs         ! thermal radiation absorbed by the ground (W/m2)
REAL, DIMENSION(nvec), INTENT(OUT) :: teb_runoff_road  ! road runoff of this sub-step (kg/m2/s)
REAL, DIMENSION(nvec), INTENT(OUT) :: teb_runoff_roof  ! roof runoff of this sub-step (kg/m2/s)
!* Cold start uses u*=0.2 m/s and an unavailable roof CD (neutral fallback).
!* Later calls, including restart, restore both values from the host.
REAL, DIMENSION(nvec), INTENT(INOUT) :: teb_ustar_town        ! town friction velocity (m/s)
REAL, DIMENSION(nvec), INTENT(INOUT) :: teb_cd_greenroof_atm  ! external greenroof momentum coefficient (-)
!* Either ZIL2008 correction requires an inverse Obukhov length (1/m) per
!* column in the convention of Zilitinkevich et al. (2008). The host carries
!* the returned values between steps and across restarts. Cold starts use zero.
REAL, OPTIONAL, INTENT(INOUT) :: teb_inv_l_town_prev(:)
!* Only ivstart:ivend is valid. The host owns history and unit conversions.
!* teb_troad_before is sampled after cold-start, before CALL_DRIVER.
!* HVAC power is zero with DEF; unavailable diagnostics retain XUNDEF.
REAL, DIMENSION(nvec,TOPTS%NROAD_LAYER), OPTIONAL, INTENT(OUT) :: teb_troad_before  ! K; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_ucanyon                       ! m/s; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_vcanyon                       ! m/s; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tsroof                        ! K; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tswalla                       ! K; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tswallb                       ! K; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_shfl                          ! W/m2; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_lhfl                          ! W/m2; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_qvfl                          ! kg/m2/s; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tstown_s                      ! K; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_qstown_s                      ! kg/kg; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_wstown                        ! m H2O; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_runoff_town                   ! kg/m2/s; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tssnow_town                   ! K; snow
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_wsnow_town                    ! m H2O; impervious
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_rsnow_town                    ! kg/m3; snow
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_frsnow                        ! -; impervious
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_hsnow_town                    ! m; impervious
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tch_town                      ! -; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_shfl_snow                     ! W/m2; impervious
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_lhfl_snow                     ! W/m2; impervious
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_snow_melt                     ! kg/m2/s; impervious
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_alb_so                        ! -; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_emis_town                     ! -; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_hwaste                        ! W/m2; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_hvac_cool                     ! W/m2; building
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_hvac_heat                     ! W/m2; building
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_dqs_town                      ! W/m2; impervious
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_gflux                         ! W/m2; town
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_shfl_rf                       ! W/m2; weighted
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_shfl_rd                       ! W/m2; weighted
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_shfl_wl                       ! W/m2; weighted
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_ac_rf                         ! m/s; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_ac_rd                         ! m/s; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_ac_wl                         ! m/s; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_ac_top                        ! m/s; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tch_rf                        ! -; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tch_rd                        ! -; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tch_wl                        ! -; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_tch_top                       ! -; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_wind_top                      ! m/s; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_cd_garden_atm                 ! -; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_ch_garden_atm                 ! -; none
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: ahf_traffic_now                   ! W/m2; town
! Returned only at active host indices. Omitting it leaves physics and logging unchanged.
REAL, DIMENSION(nvec), OPTIONAL, INTENT(OUT) :: teb_rhoa                          ! Air density at hlev_teb (kg/m3)
TYPE(DATE_TIME) :: TTIME  ! UTC timestamp shared by the active cells of this block
INTEGER :: i        ! Host row of maps, forcing and state
INTEGER :: nparams  ! Shared template (1) or one input row per host cell
INTEGER :: isrc     ! Parameter row for the active host cell
LOGICAL :: LWRITE_LOG, LTOWN_DYNCORR
REAL :: ZZ0_O_Z0H_GD(1), ZZ0_O_Z0H_GR(1), ZINV_L_TOWN_PREV(1)

IF (nvec < 1) ERROR STOP 'TEB_INTERFACE: nvec must be positive'
IF (ivstart < 1 .OR. ivstart > nvec+1 .OR. ivend < 0 .OR. ivend > nvec .OR. &
    ivend < ivstart-1) ERROR STOP 'TEB_INTERFACE: invalid window bounds'
IF (MIN(TOPTS%NROOF_LAYER,TOPTS%NROAD_LAYER,TOPTS%NWALL_LAYER)<1) &
  ERROR STOP 'TEB_INTERFACE: material layer counts must be positive'
IF (TOPTS%NFLOOR_LAYER /= 5) ERROR STOP 'TEB_INTERFACE: floor requires five layers'
IF (TOPTS%CTYPE_WIND /= 'DEF' .AND. TOPTS%CTYPE_WIND /= 'WANG') &
  ERROR STOP 'TEB_INTERFACE: teb_ctype_wind must be DEF or WANG'
IF (.NOT.ALLOCATED(TPARAMS%XBLD)) ERROR STOP 'TEB_INTERFACE: missing TPARAMS%XBLD'
nparams=SIZE(TPARAMS%XBLD)
IF (nparams/=1 .AND. nparams/=nvec) ERROR STOP 'TEB_INTERFACE: expected 1 or nvec parameter rows'
IF (PRESENT(TMAPS)) CALL TMAPS%CHECK(nvec,TOPTS)
CALL CHECK_INPUT_SHAPES(TPARAMS, BPARAMS, nparams, TOPTS%NROOF_LAYER, TOPTS%NROAD_LAYER, &
                        TOPTS%NWALL_LAYER, TOPTS%NFLOOR_LAYER)
IF (.NOT. TEB_EXCH_VALID(TOPTS%CEXCH_ROAD)) &
  ERROR STOP 'Invalid teb_ctype_exch_rd: expected MASC95 or DELAGE'
IF (.NOT. TEB_EXCH_VALID(TOPTS%CEXCH_ROOF)) &
  ERROR STOP 'Invalid teb_ctype_exch_rf: expected MASC95 or DELAGE'
IF (.NOT. TEB_EXCH_VALID(TOPTS%CEXCH_CANYON)) &
  ERROR STOP 'Invalid teb_ctype_exch_canyon: expected MASC95 or DELAGE'
IF (.NOT. TEB_TOWN_LENGTH_VALID(TOPTS%TZ0_TOWN)) ERROR STOP 'TEB_INTERFACE: invalid teb_ctype_z0_town rule'
IF (.NOT. TEB_TOWN_LENGTH_VALID(TOPTS%TZD_TOWN)) ERROR STOP 'TEB_INTERFACE: invalid teb_ctype_zd_town rule'
IF (.NOT. VALID_DRY_Z0H(TOPTS%TZ0H_ROAD)) &
  ERROR STOP 'TEB_INTERFACE: teb_ctype_z0_o_z0h_rd expects a finite ratio >= 1, KANDA07 or BRUT82'
IF (.NOT. VALID_DRY_Z0H(TOPTS%TZ0H_ROOF)) &
  ERROR STOP 'TEB_INTERFACE: teb_ctype_z0_o_z0h_rf expects a finite ratio >= 1, KANDA07 or BRUT82'
IF (.NOT. VALID_DRY_Z0H(TOPTS%TZ0H_TOWN)) &
  ERROR STOP 'TEB_INTERFACE: teb_ctype_z0_o_z0h_town expects a finite ratio >= 1, KANDA07 or BRUT82'
CALL CHECK_VEG_Z0H(TOPTS%TZ0H_GARDEN,TOPTS%CTYPE_GARDEN,TOPTS%LGARDEN, &
                   'teb_ctype_z0_o_z0h_gdn','teb_z0_o_z0h_gd',teb_z0_o_z0h_gd,nvec)
CALL CHECK_VEG_Z0H(TOPTS%TZ0H_GREENROOF,TOPTS%CTYPE_GREENROOF,TOPTS%LGREENROOF, &
                   'teb_ctype_z0_o_z0h_grf','teb_z0_o_z0h_gr',teb_z0_o_z0h_gr,nvec)
ZZ0_O_Z0H_GD = teb_undef
ZZ0_O_Z0H_GR = teb_undef
IF (TOPTS%CTYPE_Z0_TOWN_DYNCORR /= 'OFF' .AND. TOPTS%CTYPE_Z0_TOWN_DYNCORR /= 'ZIL2008') &
  ERROR STOP 'TEB_INTERFACE: teb_ctype_z0_town_dyncorr must be OFF or ZIL2008'
IF (TOPTS%CTYPE_ZD_TOWN_DYNCORR /= 'OFF' .AND. TOPTS%CTYPE_ZD_TOWN_DYNCORR /= 'ZIL2008') &
  ERROR STOP 'TEB_INTERFACE: teb_ctype_zd_town_dyncorr must be OFF or ZIL2008'
LTOWN_DYNCORR = TOPTS%CTYPE_Z0_TOWN_DYNCORR == 'ZIL2008' .OR. TOPTS%CTYPE_ZD_TOWN_DYNCORR == 'ZIL2008'
IF (LTOWN_DYNCORR) THEN
  IF (.NOT. PRESENT(teb_inv_l_town_prev)) &
    ERROR STOP 'TEB_INTERFACE: ZIL2008 requires teb_inv_l_town_prev'
  IF (SIZE(teb_inv_l_town_prev) /= nvec) &
    ERROR STOP 'TEB_INTERFACE: teb_inv_l_town_prev must have nvec elements'
END IF
! All blocks of the same model step share the output decision.
LWRITE_LOG = TEB_LOG_AT_CADENCE(ntstep)
IF (ivend < ivstart) RETURN
IF (.NOT. ANY(sa_uc(ivstart:ivend) > 0.)) RETURN
CALL TEB_SET_TIME(TTIME, teb_year, teb_month, teb_day, teb_hour, teb_min, teb_sec, teb_hour_seconds)
CALL INI_CSTS
CALL TEB_HOST_ENSURE(1, TOPTS%NROOF_LAYER, TOPTS%NROAD_LAYER, TOPTS%NWALL_LAYER, TOPTS%NFLOOR_LAYER)
DO i = ivstart, ivend
  IF (.NOT. (sa_uc(i) > 0.)) CYCLE
  IF (TOPTS%TZ0H_GARDEN%CFORM == 'EXT') THEN
    IF (.NOT. TEB_VEG_RATIO_VALID(teb_z0_o_z0h_gd(i))) &
      ERROR STOP 'TEB_INTERFACE: teb_z0_o_z0h_gd must be a finite ratio in [1,XUNDEF)'
    ZZ0_O_Z0H_GD(1) = teb_z0_o_z0h_gd(i)
  END IF
  IF (TOPTS%TZ0H_GREENROOF%CFORM == 'EXT') THEN
    IF (.NOT. TEB_VEG_RATIO_VALID(teb_z0_o_z0h_gr(i))) &
      ERROR STOP 'TEB_INTERFACE: teb_z0_o_z0h_gr must be a finite ratio in [1,XUNDEF)'
    ZZ0_O_Z0H_GR(1) = teb_z0_o_z0h_gr(i)
  END IF
  IF (TOPTS%CBEM == 'BEM') THEN
    IF (.NOT. IEEE_IS_FINITE(teb_m_sys_rat(i))) &
      ERROR STOP 'TEB_INTERFACE: teb_m_sys_rat must be finite for BEM'
    IF (teb_m_sys_rat(i) <= 0.) &
      ERROR STOP 'TEB_INTERFACE: teb_m_sys_rat must be positive for BEM'
  END IF
  ! Copy all inputs, including host overrides of the allocation defaults.
  isrc=MERGE(1,i,nparams==1)
  CALL TEB_PARAMS_COPY_COLUMN(TCOL%TEB_PARAMS_INP_t, 1, TPARAMS, isrc)
  CALL BEM_PARAMS_COPY_COLUMN(BCOL%BEM_PARAMS_INP_t, 1, BPARAMS, isrc)
  ! Even without TMAPS a request must fail here, before any physics.
  IF (PRESENT(TMAPS)) THEN
    CALL TMAPS%APPLY(iblock,i,TOPTS,BOPTS,TCOL%TEB_PARAMS_INP_t,BCOL%BEM_PARAMS_INP_t)
  ELSE
    CALL TEB_APPLY_INPUT_MAPS(iblock,i,TOPTS,BOPTS,TCOL%TEB_PARAMS_INP_t,BCOL%BEM_PARAMS_INP_t)
  END IF
  !* Copy external garden/greenroof state and fluxes for this column.
  !* Convert both runoffs from kg/m2 to kg/m2/s by dividing by dt.
  CALL TEB_FILL_EXT (1, 1, dt, teb_z0_gr(i:i), teb_alb_gr(i:i), teb_emis_gr(i:i), teb_ts_gr(i:i), &
                     teb_qs_gr(i:i), teb_shfl_gr(i:i), teb_lhfl_gr(i:i), teb_qvfl_gr(i:i), teb_runoff_gr(i:i), &
                     teb_z0_gd(i:i), teb_alb_gd(i:i), teb_emis_gd(i:i), teb_ts_gd(i:i), teb_qs_gd(i:i), teb_shfl_gd(i:i), &
                     teb_lhfl_gd(i:i), teb_qvfl_gd(i:i), teb_runoff_gd(i:i), ZZ0_O_Z0H_GR, ZZ0_O_Z0H_GD)
  CALL RESOLVE_VEG_PROPERTIES('GD', TEB_EXTERNAL_SURFACE(TOPTS%LGARDEN,TOPTS%CTYPE_GARDEN), &
                              TCOL%XZ0_GD(1), TCOL%XALB_GD(1), TCOL%XEMIS_GD(1), &
                              EXT%XZ0_GD(1), EXT%XALB_GD(1), EXT%XEMIS_GD(1))
  CALL RESOLVE_VEG_PROPERTIES('GR', TEB_EXTERNAL_SURFACE(TOPTS%LGREENROOF,TOPTS%CTYPE_GREENROOF), &
                              TCOL%XZ0_GR(1), TCOL%XALB_GR(1), TCOL%XEMIS_GR(1), &
                              EXT%XZ0_GR(1), EXT%XALB_GR(1), EXT%XEMIS_GR(1))
  CALL check_road_and_heat_column(iblock,i,TCOL%XROAD_DIR(1),TCOL%XH_TRAFFIC_MEAN(1),TCOL%XH_INDUSTRY(1))
  CALL CHECK_COLUMN_INPUTS(TCOL%TEB_PARAMS_INP_t, BCOL%BEM_PARAMS_INP_t)
  CALL TEB_FILL_PANEL_IRRIG(TCOL)
  CALL TEB_COMPUTE_DERIVED(TOPTS, TCOL, BCOL, [iblock,i])
  CALL WINDOW_DATA(1, BSTATE, BCOL)

  CALL TEB_FILL_FORCING (1, 1, TTIME, lon_teb(i:i), lat_teb(i:i), &
                         u(i:i), v(i:i), t(i:i), qv(i:i), ps(i:i), prr_con(i:i), prs_con(i:i), prr_gsp(i:i), prs_gsp(i:i), &
                         prg_gsp(i:i), lwd_s(i:i), swdir_s(i:i), swdifd_s(i:i), hlev_teb(i:i))
  CALL TEB_BIND_STATE (1, 1, teb_ti_bld(i:i), teb_twin2(i:i), teb_qi_bld(i:i), teb_cap_sys_rat(i:i), &
                       teb_m_sys_rat(i:i), teb_twin1(i:i), teb_shad_day(i:i), teb_natvent_night(i:i), &
                       teb_ws_roof(i:i), teb_troof(i:i,:), teb_troad(i:i,:), teb_twalla(i:i,:), teb_twallb(i:i,:), &
                       teb_wsnow_roof(i:i,:), teb_tsnow_roof(i:i,:), teb_rsnow_roof(i:i,:), teb_asnow_roof(i:i), &
                       teb_esnow_roof(i:i), teb_tssnow_roof(i:i), teb_wsnow_road(i:i,:), teb_tsnow_road(i:i,:), &
                       teb_rsnow_road(i:i,:), teb_asnow_road(i:i), teb_esnow_road(i:i), teb_tssnow_road(i:i), &
                       teb_tcanyon(i:i), teb_qcanyon(i:i), teb_ws_road(i:i), teb_tfloor(i:i,:), teb_tmass(i:i,:))
  IF (ntstep == 0) THEN
    CALL TEB_INIT_STATE (1, 1)
  ELSE
    DMT%XUSTAR_TOWN(1:1) = teb_ustar_town(i:i)
    DMT%XPCD_GREENROOF_ATM(1:1) = teb_cd_greenroof_atm(i:i)
  END IF
  IF (PRESENT(teb_troad_before)) &
    teb_troad_before(i:i,:) = TSTATE%XT_ROAD(1:1,:)
  ZINV_L_TOWN_PREV = 0.
  IF (LTOWN_DYNCORR .AND. ntstep /= 0) ZINV_L_TOWN_PREV(1) = teb_inv_l_town_prev(i)
  CALL CALL_DRIVER (ntstep, 1, iblock, dt, sa_uc(i), FORC, EXT, &
                    teb_tch_gd(i), teb_tcm_gd(i), &
                    DMT, TOPTS, TCOL, BOPTS, BCOL, TSTATE, BSTATE, TPN, TIR, &
                    PINV_L_TOWN_PREV=ZINV_L_TOWN_PREV)
  IF (LTOWN_DYNCORR) teb_inv_l_town_prev(i) = ZINV_L_TOWN_PREV(1)
  teb_ustar_town(i:i) = DMT%XUSTAR_TOWN(1:1)
  teb_cd_greenroof_atm(i:i) = DMT%XPCD_GREENROOF_ATM(1:1)
  IF (ntstep == 0) DMT%XTSTOWN_S_NOW(1:1) = DMT%XTSTOWN_S(1:1)
  CALL TEB_UNBIND_STATE (1, 1, teb_ti_bld(i:i), teb_twin2(i:i), teb_qi_bld(i:i), teb_cap_sys_rat(i:i), &
                         teb_m_sys_rat(i:i), teb_twin1(i:i), teb_shad_day(i:i), teb_natvent_night(i:i), &
                         teb_ws_roof(i:i), teb_troof(i:i,:), teb_troad(i:i,:), teb_twalla(i:i,:), teb_twallb(i:i,:), &
                         teb_wsnow_roof(i:i,:), teb_tsnow_roof(i:i,:), teb_rsnow_roof(i:i,:), teb_asnow_roof(i:i), &
                         teb_esnow_roof(i:i), teb_tssnow_roof(i:i), teb_wsnow_road(i:i,:), teb_tsnow_road(i:i,:), &
                         teb_rsnow_road(i:i,:), teb_asnow_road(i:i), teb_esnow_road(i:i), teb_tssnow_road(i:i), &
                         teb_tcanyon(i:i), teb_qcanyon(i:i), teb_ws_road(i:i), teb_tfloor(i:i,:), teb_tmass(i:i,:), &
                         teb_albwin(i:i))
  !* sobs/thbs are the solar/thermal radiation absorbed by the garden, i.e. the
  !* XABS_SW_GARDEN/XABS_LW_GARDEN that TEB_GARDEN computes for the sub-step
  !* (the dedicated XSOBS/XTHBS fields of the container were never filled and
  !* have been removed; check_diag_producers.py guards against a recurrence)
  teb_wind_canyon(i:i) = DMT%XWIND_CANYON(1:1)
  teb_u_can_ped(i:i)   = DMT%XU_CAN_PED(1:1)
  teb_u_can_10m(i:i)   = DMT%XU_CAN_10M(1:1)
  teb_sobs(i:i)        = DMT%XABS_SW_GARDEN(1:1)
  teb_thbs(i:i)        = DMT%XABS_LW_GARDEN(1:1)
  teb_runoff_road(i:i) = DMT%XRUNOFF_ROAD(1:1)
  teb_runoff_roof(i:i) = DMT%XRUNOFF_ROOF(1:1)
  IF (PRESENT(teb_ucanyon)) &
    teb_ucanyon(i:i) = DMT%XUCANYON(1:1)
  IF (PRESENT(teb_vcanyon)) &
    teb_vcanyon(i:i) = DMT%XVCANYON(1:1)
  IF (PRESENT(teb_tsroof)) &
    teb_tsroof(i:i) = DMT%XTS_ROOF(1:1)
  IF (PRESENT(teb_tswalla)) &
    teb_tswalla(i:i) = DMT%XTS_WALL_A(1:1)
  IF (PRESENT(teb_tswallb)) &
    teb_tswallb(i:i) = DMT%XTS_WALL_B(1:1)
  IF (PRESENT(teb_shfl)) &
    teb_shfl(i:i) = DMT%XH_TOWN(1:1)
  IF (PRESENT(teb_lhfl)) &
    teb_lhfl(i:i) = DMT%XLE_TOWN(1:1)
  IF (PRESENT(teb_qvfl)) &
    teb_qvfl(i:i) = DMT%XQVFL(1:1)
  IF (PRESENT(teb_tstown_s)) &
    teb_tstown_s(i:i) = DMT%XTSTOWN_S(1:1)
  IF (PRESENT(teb_qstown_s)) &
    teb_qstown_s(i:i) = DMT%XQSTOWN_S(1:1)
  IF (PRESENT(teb_wstown)) &
    teb_wstown(i:i) = DMT%XWSTOWN(1:1)
  IF (PRESENT(teb_runoff_town)) &
    teb_runoff_town(i:i) = DMT%XRUNOFF_TOWN(1:1)
  IF (PRESENT(teb_tssnow_town)) &
    teb_tssnow_town(i:i) = DMT%XTSSNOW_TOWN(1:1)
  IF (PRESENT(teb_wsnow_town)) &
    teb_wsnow_town(i:i) = DMT%XWSNOW_TOWN(1:1)
  IF (PRESENT(teb_rsnow_town)) &
    teb_rsnow_town(i:i) = DMT%XRSNOW_TOWN(1:1)
  IF (PRESENT(teb_frsnow)) &
    teb_frsnow(i:i) = DMT%XFRSNOW(1:1)
  IF (PRESENT(teb_hsnow_town)) &
    teb_hsnow_town(i:i) = DMT%XHSNOW_TOWN(1:1)
  IF (PRESENT(teb_tch_town)) &
    teb_tch_town(i:i) = DMT%XTCH_TOWN(1:1)
  IF (PRESENT(teb_shfl_snow)) &
    teb_shfl_snow(i:i) = DMT%XSHFL_SNOW(1:1)
  IF (PRESENT(teb_lhfl_snow)) &
    teb_lhfl_snow(i:i) = DMT%XLHFL_SNOW(1:1)
  IF (PRESENT(teb_snow_melt)) &
    teb_snow_melt(i:i) = DMT%XSNOW_MELT(1:1)
  IF (PRESENT(teb_alb_so)) &
    teb_alb_so(i:i) = DMT%XALB_SO(1:1)
  IF (PRESENT(teb_emis_town)) &
    teb_emis_town(i:i) = DMT%XEMIS_TOWN(1:1)
  IF (PRESENT(teb_hwaste)) &
    teb_hwaste(i:i) = DMT%XH_WASTE(1:1)
  IF (PRESENT(teb_hvac_cool)) THEN
    teb_hvac_cool(i:i) = 0.
    IF (TOPTS%CBEM == 'BEM') &
      teb_hvac_cool(i:i) = DMT%XHVAC_COOL(1:1)
  END IF
  IF (PRESENT(teb_hvac_heat)) THEN
    teb_hvac_heat(i:i) = 0.
    IF (TOPTS%CBEM == 'BEM') &
      teb_hvac_heat(i:i) = DMT%XHVAC_HEAT(1:1)
  END IF
  IF (PRESENT(teb_dqs_town)) &
    teb_dqs_town(i:i) = DMT%XDQS_TOWN(1:1)
  IF (PRESENT(teb_gflux)) &
    teb_gflux(i:i) = DMT%XGFLUX_TOWN(1:1)
  IF (PRESENT(teb_shfl_rf)) &
    teb_shfl_rf(i:i) = DMT%XH_ROOF_FR(1:1)
  IF (PRESENT(teb_shfl_rd)) &
    teb_shfl_rd(i:i) = DMT%XH_ROAD_FR(1:1)
  IF (PRESENT(teb_shfl_wl)) &
    teb_shfl_wl(i:i) = DMT%XH_WALL_FR(1:1)
  IF (PRESENT(teb_ac_rf)) &
    teb_ac_rf(i:i) = DMT%XAC_RF(1:1)
  IF (PRESENT(teb_ac_rd)) &
    teb_ac_rd(i:i) = DMT%CAN%PAC_ROAD(1:1)
  IF (PRESENT(teb_ac_wl)) &
    teb_ac_wl(i:i) = DMT%XAC_WL(1:1)
  IF (PRESENT(teb_ac_top)) &
    teb_ac_top(i:i) = DMT%XAC_TOP(1:1)
  IF (PRESENT(teb_tch_rf)) &
    teb_tch_rf(i:i) = DMT%XTCH_RF(1:1)
  IF (PRESENT(teb_tch_rd)) &
    teb_tch_rd(i:i) = DMT%CAN%PCH_ROAD(1:1)
  IF (PRESENT(teb_tch_wl)) &
    teb_tch_wl(i:i) = DMT%XTCH_WL(1:1)
  IF (PRESENT(teb_tch_top)) &
    teb_tch_top(i:i) = DMT%XTCH_TOP(1:1)
  IF (PRESENT(teb_wind_top)) &
    teb_wind_top(i:i) = DMT%XWIND_TOP(1:1)
  IF (PRESENT(teb_cd_garden_atm)) &
    teb_cd_garden_atm(i:i) = DMT%ATM%PCD_GARDEN(1:1)
  IF (PRESENT(teb_ch_garden_atm)) &
    teb_ch_garden_atm(i:i) = DMT%ATM%PCH_GARDEN(1:1)
  IF (PRESENT(teb_rhoa)) teb_rhoa(i) = FORC%XRHOA(1)
  IF (PRESENT(ahf_traffic_now)) &
    ahf_traffic_now(i:i) = DMT%XAHF_TRAFFIC_NOW(1:1)

  IF (LWRITE_LOG) THEN
    CALL TEB_LOG_EMIT (iblock, DMT, TOPTS, TSTATE, BSTATE, FORC, &
                       t(i:i), qv(i:i), ps(i:i), u(i:i), v(i:i), prr_con(i:i), &
                       prs_con(i:i), prr_gsp(i:i), prs_gsp(i:i), prg_gsp(i:i), lwd_s(i:i), swdir_s(i:i), swdifd_s(i:i), &
                       KHOST_CELL=i)
  END IF
END DO

END SUBROUTINE teb_interface

LOGICAL FUNCTION VALID_DRY_Z0H(rule) RESULT(valid)
TYPE(TEB_Z0H_RULE_t), INTENT(IN) :: rule

valid=.TRUE.
SELECT CASE (rule%CFORM)
CASE ('RATIO')
  valid=TEB_Z0_RATIO_VALID(rule%XRATIO)
CASE ('KANDA07','BRUT82')
CASE DEFAULT
  valid=.FALSE.
END SELECT
END FUNCTION VALID_DRY_Z0H

SUBROUTINE CHECK_VEG_Z0H(rule, model, enabled, option_key, ratio_key, ratios, nvec)
TYPE(TEB_Z0H_RULE_t), INTENT(IN) :: rule
CHARACTER(LEN=*), INTENT(IN) :: model, option_key, ratio_key
LOGICAL, INTENT(IN) :: enabled
REAL, OPTIONAL, INTENT(IN) :: ratios(:)
INTEGER, INTENT(IN) :: nvec

SELECT CASE (rule%CFORM)
CASE ('RATIO')
  IF (TEB_VEG_RATIO_VALID(rule%XRATIO)) RETURN
CASE ('EXT')
  IF (TEB_EXTERNAL_SURFACE(enabled,model)) THEN
    IF (.NOT. PRESENT(ratios)) ERROR STOP 'TEB_INTERFACE: EXT requires '//ratio_key
    IF (SIZE(ratios) /= nvec) ERROR STOP 'TEB_INTERFACE: '//ratio_key//' must have nvec elements'
    RETURN
  END IF
END SELECT
ERROR STOP 'TEB_INTERFACE: '//option_key//' expects a ratio in [1,XUNDEF) or EXT for enabled EXT/EXT_NEU'
END SUBROUTINE CHECK_VEG_Z0H

!------------------------------------------------------------------------------
!* Check the block layout once, even if no cell in the window is urban.
!* The host may leave values outside the active window undefined.
!------------------------------------------------------------------------------
SUBROUTINE CHECK_INPUT_SHAPES(TPARAMS, BPARAMS, KNVEC, KROOF, KROAD, KWALL, KFLOOR)
TYPE(TEB_PARAMS_INP_t), INTENT(IN) :: TPARAMS  ! Outdoor input block
TYPE(BEM_PARAMS_INP_t), INTENT(IN) :: BPARAMS  ! Building input block
INTEGER, INTENT(IN)                :: KNVEC    ! Expected input row count (1 or host block length)
INTEGER, INTENT(IN)                :: KROOF    ! Roof layers
INTEGER, INTENT(IN)                :: KROAD    ! Road layers
INTEGER, INTENT(IN)                :: KWALL    ! Wall layers
INTEGER, INTENT(IN)                :: KFLOOR   ! Floor and internal mass layers
!
IF (MIN(KROOF,KROAD,KWALL) < 1) ERROR STOP 'TEB_INTERFACE: layer counts must be positive'
!
CALL CHECK_VECTOR(TPARAMS%XROAD_DIR, 'TPARAMS%XROAD_DIR')
CALL CHECK_VECTOR(TPARAMS%XGARDEN, 'TPARAMS%XGARDEN')
CALL CHECK_VECTOR(TPARAMS%XGREENROOF, 'TPARAMS%XGREENROOF')
CALL CHECK_VECTOR(TPARAMS%XBLD, 'TPARAMS%XBLD')
CALL CHECK_VECTOR(TPARAMS%XCAN_HW_RATIO, 'TPARAMS%XCAN_HW_RATIO')
CALL CHECK_VECTOR(TPARAMS%XBLD_HEIGHT, 'TPARAMS%XBLD_HEIGHT')
CALL CHECK_PROFILE(TPARAMS%XFAI, 8, 'TPARAMS%XFAI')
CALL CHECK_VECTOR(TPARAMS%XALB_ROOF, 'TPARAMS%XALB_ROOF')
CALL CHECK_VECTOR(TPARAMS%XEMIS_ROOF, 'TPARAMS%XEMIS_ROOF')
CALL CHECK_VECTOR(TPARAMS%XZ0_ROOF, 'TPARAMS%XZ0_ROOF')
CALL CHECK_PROFILE(TPARAMS%XHC_ROOF, KROOF, 'TPARAMS%XHC_ROOF')
CALL CHECK_PROFILE(TPARAMS%XTC_ROOF, KROOF, 'TPARAMS%XTC_ROOF')
CALL CHECK_PROFILE(TPARAMS%XD_ROOF, KROOF, 'TPARAMS%XD_ROOF')
CALL CHECK_VECTOR(TPARAMS%XALB_ROAD, 'TPARAMS%XALB_ROAD')
CALL CHECK_VECTOR(TPARAMS%XEMIS_ROAD, 'TPARAMS%XEMIS_ROAD')
CALL CHECK_VECTOR(TPARAMS%XZ0_ROAD, 'TPARAMS%XZ0_ROAD')
CALL CHECK_PROFILE(TPARAMS%XHC_ROAD, KROAD, 'TPARAMS%XHC_ROAD')
CALL CHECK_PROFILE(TPARAMS%XTC_ROAD, KROAD, 'TPARAMS%XTC_ROAD')
CALL CHECK_PROFILE(TPARAMS%XD_ROAD, KROAD, 'TPARAMS%XD_ROAD')
CALL CHECK_VECTOR(TPARAMS%XALB_WALL, 'TPARAMS%XALB_WALL')
CALL CHECK_VECTOR(TPARAMS%XEMIS_WALL, 'TPARAMS%XEMIS_WALL')
CALL CHECK_PROFILE(TPARAMS%XHC_WALL, KWALL, 'TPARAMS%XHC_WALL')
CALL CHECK_PROFILE(TPARAMS%XTC_WALL, KWALL, 'TPARAMS%XTC_WALL')
CALL CHECK_PROFILE(TPARAMS%XD_WALL, KWALL, 'TPARAMS%XD_WALL')
CALL CHECK_VECTOR(TPARAMS%XZ0_SNOW, 'TPARAMS%XZ0_SNOW')
CALL CHECK_VECTOR(TPARAMS%XZ0_GD, 'TPARAMS%XZ0_GD')
CALL CHECK_VECTOR(TPARAMS%XALB_GD, 'TPARAMS%XALB_GD')
CALL CHECK_VECTOR(TPARAMS%XEMIS_GD, 'TPARAMS%XEMIS_GD')
CALL CHECK_VECTOR(TPARAMS%XZ0_GR, 'TPARAMS%XZ0_GR')
CALL CHECK_VECTOR(TPARAMS%XALB_GR, 'TPARAMS%XALB_GR')
CALL CHECK_VECTOR(TPARAMS%XEMIS_GR, 'TPARAMS%XEMIS_GR')
CALL CHECK_VECTOR(TPARAMS%XFRAC_PANEL, 'TPARAMS%XFRAC_PANEL')
CALL CHECK_VECTOR(TPARAMS%XRD_START_MONTH, 'TPARAMS%XRD_START_MONTH')
CALL CHECK_VECTOR(TPARAMS%XRD_END_MONTH, 'TPARAMS%XRD_END_MONTH')
CALL CHECK_VECTOR(TPARAMS%XRD_START_HOUR, 'TPARAMS%XRD_START_HOUR')
CALL CHECK_VECTOR(TPARAMS%XRD_END_HOUR, 'TPARAMS%XRD_END_HOUR')
CALL CHECK_VECTOR(TPARAMS%XRD_24H_IRRIG, 'TPARAMS%XRD_24H_IRRIG')
CALL CHECK_VECTOR(TPARAMS%XRESIDENTIAL, 'TPARAMS%XRESIDENTIAL')
CALL CHECK_VECTOR(TPARAMS%XDT_RES, 'TPARAMS%XDT_RES')
CALL CHECK_VECTOR(TPARAMS%XDT_OFF, 'TPARAMS%XDT_OFF')
CALL CHECK_VECTOR(TPARAMS%XH_TRAFFIC_MEAN, 'TPARAMS%XH_TRAFFIC_MEAN')
CALL CHECK_VECTOR(TPARAMS%XLE_TRAFFIC, 'TPARAMS%XLE_TRAFFIC')
CALL CHECK_VECTOR(TPARAMS%XH_INDUSTRY, 'TPARAMS%XH_INDUSTRY')
CALL CHECK_VECTOR(TPARAMS%XLE_INDUSTRY, 'TPARAMS%XLE_INDUSTRY')
IF (.NOT. ALLOCATED(TPARAMS%NUTC_HOUR)) ERROR STOP 'TEB_INTERFACE: missing TPARAMS%NUTC_HOUR'
IF (LBOUND(TPARAMS%NUTC_HOUR,1) /= 1 .OR. SIZE(TPARAMS%NUTC_HOUR) /= KNVEC) &
  ERROR STOP 'TEB_INTERFACE: invalid dimensions for TPARAMS%NUTC_HOUR'
CALL CHECK_VECTOR(TPARAMS%XROUGH_DOE_ROOF, 'TPARAMS%XROUGH_DOE_ROOF')
CALL CHECK_VECTOR(TPARAMS%XROUGH_DOE_WALL, 'TPARAMS%XROUGH_DOE_WALL')
!
CALL CHECK_VECTOR(BPARAMS%XTCOOL_TARGET, 'BPARAMS%XTCOOL_TARGET')
CALL CHECK_VECTOR(BPARAMS%XTHEAT_TARGET, 'BPARAMS%XTHEAT_TARGET')
CALL CHECK_VECTOR(BPARAMS%XGR, 'BPARAMS%XGR')
CALL CHECK_VECTOR(BPARAMS%XINF, 'BPARAMS%XINF')
CALL CHECK_VECTOR(BPARAMS%XV_VENT, 'BPARAMS%XV_VENT')
CALL CHECK_VECTOR(BPARAMS%XCAP_SYS_HEAT, 'BPARAMS%XCAP_SYS_HEAT')
CALL CHECK_VECTOR(BPARAMS%XCOP_RAT, 'BPARAMS%XCOP_RAT')
CALL CHECK_VECTOR(BPARAMS%XTI_BLD_INIT, 'BPARAMS%XTI_BLD_INIT')
CALL CHECK_VECTOR(BPARAMS%XQI_BLD_INIT, 'BPARAMS%XQI_BLD_INIT')
CALL CHECK_VECTOR(BPARAMS%XCAP_SYS_RAT_INIT, 'BPARAMS%XCAP_SYS_RAT_INIT')
CALL CHECK_VECTOR(BPARAMS%XM_SYS_RAT_INIT, 'BPARAMS%XM_SYS_RAT_INIT')
CALL CHECK_PROFILE(BPARAMS%XHC_FLOOR, KFLOOR, 'BPARAMS%XHC_FLOOR')
CALL CHECK_PROFILE(BPARAMS%XTC_FLOOR, KFLOOR, 'BPARAMS%XTC_FLOOR')
CALL CHECK_PROFILE(BPARAMS%XD_FLOOR, KFLOOR, 'BPARAMS%XD_FLOOR')
CALL CHECK_VECTOR(BPARAMS%XQIN, 'BPARAMS%XQIN')
CALL CHECK_VECTOR(BPARAMS%XQIN_FRAD, 'BPARAMS%XQIN_FRAD')
CALL CHECK_VECTOR(BPARAMS%XQIN_FLAT, 'BPARAMS%XQIN_FLAT')
CALL CHECK_VECTOR(BPARAMS%XSHGC, 'BPARAMS%XSHGC')
CALL CHECK_VECTOR(BPARAMS%XSHGC_SH, 'BPARAMS%XSHGC_SH')
CALL CHECK_VECTOR(BPARAMS%XF_WASTE_CAN, 'BPARAMS%XF_WASTE_CAN')
CALL CHECK_VECTOR(BPARAMS%XF_WATER_COND, 'BPARAMS%XF_WATER_COND')
CALL CHECK_VECTOR(BPARAMS%XEFF_HEAT, 'BPARAMS%XEFF_HEAT')
CALL CHECK_VECTOR(BPARAMS%XHR_TARGET, 'BPARAMS%XHR_TARGET')
CALL CHECK_VECTOR(BPARAMS%XFLOOR_HEIGHT, 'BPARAMS%XFLOOR_HEIGHT')
CALL CHECK_VECTOR(BPARAMS%XU_WIN, 'BPARAMS%XU_WIN')

CONTAINS
  SUBROUTINE CHECK_VECTOR(PFIELD, HNAME)
  REAL, ALLOCATABLE, INTENT(IN) :: PFIELD(:)  ! One value per block cell
  CHARACTER(LEN=*), INTENT(IN)  :: HNAME      ! Field name for diagnostics
  !
  IF (.NOT. ALLOCATED(PFIELD)) ERROR STOP 'TEB_INTERFACE: missing '//HNAME
  IF (LBOUND(PFIELD,1) /= 1 .OR. SIZE(PFIELD) /= KNVEC) &
    ERROR STOP 'TEB_INTERFACE: invalid dimensions for '//HNAME
  END SUBROUTINE CHECK_VECTOR

  SUBROUTINE CHECK_PROFILE(PFIELD, KCOUNT, HNAME)
  REAL, ALLOCATABLE, INTENT(IN) :: PFIELD(:,:)  ! Values by cell and layer or direction
  INTEGER, INTENT(IN)           :: KCOUNT       ! Number of layers or directions
  CHARACTER(LEN=*), INTENT(IN)  :: HNAME        ! Field name for diagnostics
  !
  IF (.NOT. ALLOCATED(PFIELD)) ERROR STOP 'TEB_INTERFACE: missing '//HNAME
  IF (ANY(LBOUND(PFIELD) /= 1) .OR. SIZE(PFIELD,1) /= KNVEC .OR. SIZE(PFIELD,2) /= KCOUNT) &
    ERROR STOP 'TEB_INTERFACE: invalid dimensions for '//HNAME
  END SUBROUTINE CHECK_PROFILE
END SUBROUTINE CHECK_INPUT_SHAPES

SUBROUTINE RESOLVE_VEG_PROPERTIES(HSURF, OEXT, PZ0, PALB, PEMIS, PZ0_EXT, PALB_EXT, PEMIS_EXT)
!! Replace source requests in the working column only. A missing or invalid
!! selected value is an error, even if the other source has a valid value.
!
CHARACTER(LEN=*), INTENT(IN) :: HSURF     ! GD for garden, GR for green roof
LOGICAL, INTENT(IN)          :: OEXT      ! Enabled EXT or EXT_NEU surface
REAL, INTENT(INOUT)          :: PZ0       ! Configured or selected roughness (m)
REAL, INTENT(INOUT)          :: PALB      ! Configured or selected albedo (-)
REAL, INTENT(INOUT)          :: PEMIS     ! Configured or selected emissivity (-)
REAL, INTENT(IN)             :: PZ0_EXT   ! Host momentum roughness length (m)
REAL, INTENT(IN)             :: PALB_EXT  ! Host shortwave albedo (-)
REAL, INTENT(IN)             :: PEMIS_EXT ! Host longwave emissivity (-)
!
CALL SELECT_VALUE(PZ0,   PZ0_EXT,   'XZ0_')
CALL SELECT_VALUE(PALB,  PALB_EXT,  'XALB_')
CALL SELECT_VALUE(PEMIS, PEMIS_EXT, 'XEMIS_')
IF (PZ0 <= 0. .OR. PZ0 >= teb_undef) ERROR STOP 'TEB_INTERFACE: XZ0_'//HSURF//' must be in (0,XUNDEF)'
IF (PALB < 0. .OR. PALB >= 1.) ERROR STOP 'TEB_INTERFACE: XALB_'//HSURF//' must be in [0,1)'
IF (PEMIS <= 0. .OR. PEMIS > 1.) ERROR STOP 'TEB_INTERFACE: XEMIS_'//HSURF//' must be in (0,1]'
!
CONTAINS
  SUBROUTINE SELECT_VALUE(PVALUE, PHOST, HFIELD)
  REAL, INTENT(INOUT)          :: PVALUE ! Keep a number or replace -1 with host data
  REAL, INTENT(IN)             :: PHOST  ! Current value from the external model
  CHARACTER(LEN=*), INTENT(IN) :: HFIELD ! Field prefix for diagnostics
  !
  IF (.NOT. IEEE_IS_FINITE(PVALUE)) ERROR STOP 'TEB_INTERFACE: nonfinite TPARAMS%'//HFIELD//HSURF
  IF (PVALUE /= XTEB_USE_EXT) RETURN
  IF (.NOT. OEXT) ERROR STOP 'TEB_INTERFACE: -1 in '//HFIELD//HSURF//' requires an enabled EXT or EXT_NEU surface'
  IF (.NOT. IEEE_IS_FINITE(PHOST)) ERROR STOP 'TEB_INTERFACE: nonfinite EXT%'//HFIELD//HSURF
  PVALUE = PHOST
  END SUBROUTINE SELECT_VALUE
END SUBROUTINE RESOLVE_VEG_PROPERTIES

SUBROUTINE CHECK_COLUMN_INPUTS(TPARAMS, BPARAMS)
!! Validate complete profiles in the one-cell workspace before deriving geometry.
TYPE(TEB_PARAMS_INP_t), INTENT(IN) :: TPARAMS  ! Active urban cell
TYPE(BEM_PARAMS_INP_t), INTENT(IN) :: BPARAMS  ! Corresponding building inputs
!
CALL CHECK_POSITIVE(TPARAMS%XZ0_ROAD, 'TPARAMS%XZ0_ROAD')
CALL CHECK_POSITIVE(TPARAMS%XZ0_ROOF, 'TPARAMS%XZ0_ROOF')
CALL CHECK_POSITIVE(TPARAMS%XZ0_SNOW, 'TPARAMS%XZ0_SNOW')
CALL CHECK_POSITIVE([TPARAMS%XPROXY_PHU_GDN], 'TPARAMS%XPROXY_PHU_GDN')
CALL CHECK_POSITIVE([TPARAMS%XPROXY_PHU_GRF], 'TPARAMS%XPROXY_PHU_GRF')
IF (TPARAMS%XPROXY_PHU_GDN > 1.) ERROR STOP 'TEB_INTERFACE: TPARAMS%XPROXY_PHU_GDN exceeds one'
IF (TPARAMS%XPROXY_PHU_GRF > 1.) ERROR STOP 'TEB_INTERFACE: TPARAMS%XPROXY_PHU_GRF exceeds one'
CALL CHECK_POSITIVE(TPARAMS%XFAI(1,:), 'TPARAMS%XFAI')
CALL CHECK_POSITIVE(TPARAMS%XHC_ROOF(1,:), 'TPARAMS%XHC_ROOF')
CALL CHECK_POSITIVE(TPARAMS%XTC_ROOF(1,:), 'TPARAMS%XTC_ROOF')
CALL CHECK_POSITIVE(TPARAMS%XD_ROOF(1,:), 'TPARAMS%XD_ROOF')
CALL CHECK_POSITIVE(TPARAMS%XHC_ROAD(1,:), 'TPARAMS%XHC_ROAD')
CALL CHECK_POSITIVE(TPARAMS%XTC_ROAD(1,:), 'TPARAMS%XTC_ROAD')
CALL CHECK_POSITIVE(TPARAMS%XD_ROAD(1,:), 'TPARAMS%XD_ROAD')
CALL CHECK_POSITIVE(TPARAMS%XHC_WALL(1,:), 'TPARAMS%XHC_WALL')
CALL CHECK_POSITIVE(TPARAMS%XTC_WALL(1,:), 'TPARAMS%XTC_WALL')
CALL CHECK_POSITIVE(TPARAMS%XD_WALL(1,:), 'TPARAMS%XD_WALL')
CALL CHECK_POSITIVE(BPARAMS%XHC_FLOOR(1,:), 'BPARAMS%XHC_FLOOR')
CALL CHECK_POSITIVE(BPARAMS%XTC_FLOOR(1,:), 'BPARAMS%XTC_FLOOR')
CALL CHECK_POSITIVE(BPARAMS%XD_FLOOR(1,:), 'BPARAMS%XD_FLOOR')
!
! Heating efficiency is a divisor in BEM. WINDOW_DATA takes log(XU_WIN)
! and has no optical coefficients at the open boundary of zones 21 and 22.
CALL CHECK_POSITIVE(BPARAMS%XEFF_HEAT, 'BPARAMS%XEFF_HEAT')
CALL CHECK_POSITIVE(BPARAMS%XU_WIN, 'BPARAMS%XU_WIN')
IF (.NOT. IEEE_IS_FINITE(BPARAMS%XSHGC(1))) ERROR STOP 'TEB_INTERFACE: nonfinite BPARAMS%XSHGC'
IF (BPARAMS%XU_WIN(1) > 3.41 .AND. BPARAMS%XU_WIN(1) < 4.54 .AND. BPARAMS%XSHGC(1) == 0.30) &
  ERROR STOP 'TEB_INTERFACE: WINDOW_DATA has no coefficients for 3.41 < XU_WIN < 4.54 and XSHGC = 0.30'
END SUBROUTINE CHECK_COLUMN_INPUTS

SUBROUTINE CHECK_POSITIVE(PVALUES, HNAME)
REAL, INTENT(IN)             :: PVALUES(:)  ! One active value or all layers or directions
CHARACTER(LEN=*), INTENT(IN) :: HNAME       ! Field name for diagnostics
!
IF (.NOT. ALL(IEEE_IS_FINITE(PVALUES))) ERROR STOP 'TEB_INTERFACE: nonfinite '//HNAME
IF (ANY(PVALUES <= 0.) .OR. ANY(PVALUES == teb_undef)) &
  ERROR STOP 'TEB_INTERFACE: expected positive, defined values for '//HNAME
END SUBROUTINE CHECK_POSITIVE

END MODULE sfc_teb
