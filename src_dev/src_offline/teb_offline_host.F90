!SFX_LIC This diagnostic host uses the TEB/SURFEX interfaces under the CeCILL-C licence.
! The typed packet mirrors the public API; every OUT, including OPTIONAL, is requested.
! Keep packet, copies, schema and checkpoint serialization synchronized with sfc_teb.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      11/2026 -- mvarentsov
!!        Create a host-owned block/state packet with uniform and perturbed
!!        columns, masks, permutations, restart and external-surface emulation.
!!        Share the complete packet with the ordinary offline driver and retain
!!        per-cell diagnostic/interval state in checkpoints.
!!        Forward the shared snow-filter option through the public API.
!!        Pass run-level exchange configuration through block and serial steps.
!!        Bind offline road, roof and snow lengths for block and serial calls.
!!        Track vegetation roughness ratios with cell identity across restart.
!!        Carry variable layer counts/depths through serial/block calls,
!!        diagnostic packets and versioned checkpoints.
!!        Pass and checkpoint the named wind scheme as text.
!!        Carry dynamic town roughness/displacement and per-cell stability.
!!      12/2026 -- mvarentsov
!!        Copy and checkpoint cell-dependent material profiles, including
!!        thickness in version 8. Expand shared depths from versions 4-7.
!!        Use the shared reader and cadence checks for atmospheric forcing.
!!        Pass and checkpoint cell-specific road, roof and snow roughness.
!!        Pass heat roughness options and vegetation ratios explicitly.
!!        Keep independent parameter blocks and preserve the on-disk
!!        parameter order and scalar UTC offset across restarts.
!!        Use run-owned option containers throughout the offline host.
!!        Preserve the two 16-character town rule slots in checkpoints.
!!        Allocate block state from TOPTS and retain the historical layer
!!        and main-output slots only in the serialized formats.
!!        Preserve vegetation, panel and irrigation packet slots when
!!        moving inputs to TPARAMS. Recover BEM inputs by saved cell ID.
!!        Separate emulator values from source requests and recover the
!!        latter by saved cell ID without changing the checkpoint layout.
!!        Own atmospheric inputs in a block and use the density returned
!!        for each cell in the offline emulators and diagnostic packets.
!!        Keep one UTC clock and derive the integer fields of the step
!!        interface, diagnostic packets and checkpoints from it.
!!        Omit the redundant external greenroof flag from diagnostic
!!        packets and version 9 checkpoints. Read older packets in order.
!!------------------------------------------------------------------------------
MODULE TEB_OFFLINE_HOST
USE sfc_teb, ONLY: teb_interface, teb_real_kind, XUNDEF => teb_undef, TEB_OPTIONS_t, BEM_OPTIONS_t, &
                   TEB_FORCING_INP_t, ALLOC_TEB_FORCING_INP, TEB_FORCING_COPY_COLUMN, &
                   TEB_PARAMS_INP_t, ALLOC_TEB_PARAMS_INP, TEB_PARAMS_COPY_COLUMN, &
                   BEM_PARAMS_INP_t, ALLOC_BEM_PARAMS_INP, BEM_PARAMS_COPY_COLUMN
USE MODD_TEB_FORCING_n, ONLY: TEB_TIME_HMS
USE MODD_TEB_OPTION_n, ONLY: CTEB_TOWN_DYNCORR_DEFAULT, XTEB_USE_EXT
USE TEB_PARAMS_IO, ONLY: TEB_SET_EMISSIVITY
USE MODE_THERMOS, ONLY: QSAT
USE MODI_GARDEN, ONLY: GARDEN_PCD
USE MODE_GARDEN_BALANCE, ONLY: GARDEN_PCD_NEUTRAL,GARDEN_PCH_NEUTRAL,XVMIN_GD
USE MODI_OL_ALLOC_ATM, ONLY: OL_ALLOC_ATM
USE MODI_OL_READ_ATM, ONLY: OL_READ_ATM
USE MODI_OL_TIME_INTERP_ATM, ONLY: OL_TIME_INTERP_ATM
USE MODI_ADD_FORECAST_TO_DATE_SURF, ONLY: ADD_FORECAST_TO_DATE_SURF
USE MODD_FORC_ATM, ONLY: XZREF,XUREF,XTA,XQA,XRHOA,XPS,XU,XV,XLW,XDIR_SW,XSCA_SW,XRAIN,XSNOW
USE TEB_NAMELIST_IO, ONLY: FORCING_NAMELIST, read_forcing_namelist, forcing_cadence
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INT32
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
IMPLICIT NONE
PRIVATE
PUBLIC :: BLOCK_CONFIG, TEB_BLOCK, field_count, READ_BLOCK_CONFIG
PUBLIC :: allocate_block, copy_column, copy_result, api_step, active, validate
PUBLIC :: pack, write_schema, sanitize_outputs, dump, permute
PUBLIC :: config_echo, save_checkpoint, load_checkpoint
PUBLIC :: load_file, forcing, modify
TYPE BLOCK_CONFIG
  INTEGER :: nvec=1
  INTEGER :: nblocks=1
  INTEGER :: nsteps=48
  INTEGER :: source_nvec=0
  INTEGER :: sample_column=0
  INTEGER :: ivstart=1
  INTEGER :: ivend=-1
  INTEGER :: mask_stride=0
  INTEGER :: perturb_column=1
  INTEGER :: from_step=0
  INTEGER :: permute_step=-1
  INTEGER :: stop_after=0
  REAL(teb_real_kind) :: dt=300.
  REAL(teb_real_kind) :: factor=1.
  REAL(teb_real_kind) :: delta=0.
  INTEGER :: year=2026
  INTEGER :: month=7
  INTEGER :: day=10
  INTEGER :: hour=12
  INTEGER :: minute=0
  REAL(teb_real_kind) :: lon=37.6
  REAL(teb_real_kind) :: lat=55.7
  REAL(teb_real_kind) :: height=28.
  CHARACTER(LEN=24) :: profile='DEF'
  CHARACTER(LEN=16) :: scenario='UNIFORM'
  CHARACTER(LEN=16) :: layout='BLOCK'
  CHARACTER(LEN=40) :: parameter='none'
  CHARACTER(LEN=16) :: forcing_source='SYNTHETIC'
  CHARACTER(LEN=512) :: forcing_nml=''
  CHARACTER(LEN=512) :: checkpoint_file=''
  CHARACTER(LEN=512) :: restart_file=''
  CHARACTER(LEN=24) :: test_fault='NONE'
  LOGICAL :: reverse=.FALSE.
  LOGICAL :: fresh_work=.FALSE.
  LOGICAL :: test_mode=.FALSE.
  LOGICAL :: write_emu=.TRUE.
  LOGICAL :: write_runoff=.TRUE.
  LOGICAL :: test_dump=.FALSE.
  LOGICAL :: verbose=.FALSE.
  CHARACTER(LEN=1024) :: param_nml=''
  INTEGER(INT32) :: parameter_signature=0
END TYPE
TYPE TEB_BLOCK
  INTEGER :: ntstep
  INTEGER :: nvec
  INTEGER :: iblock
  REAL(teb_real_kind) :: dt
  TYPE(TEB_FORCING_INP_t) :: FORC_IN  ! UTC time and unmodified forcing for this block
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: sa_uc  ! Positive for urban cells
  INTEGER :: ivstart                  ! First host cell in the active window
  INTEGER :: ivend                    ! Last host cell in the active window
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: rho   ! Returned air density at XZREF (kg/m3)
  ! Offline totals are passed through the convective slots. Other components are zero.
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: prr_gsp  ! Grid-scale rain (kg/m2/s)
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: prs_gsp  ! Grid-scale snow (kg/m2/s)
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: prg_gsp  ! Graupel (kg/m2/s)
  TYPE(TEB_PARAMS_INP_t) :: TPARAMS  ! Outdoor inputs by cell, direction and layer
  TYPE(BEM_PARAMS_INP_t) :: BPARAMS  ! Indoor inputs by cell and layer
  ! Preserve the resolved thermal albedos for metadata and binary packets.
  ! Reconstructing them from emissivity would lose the original rounding.
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: urb_alb_rd_th
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: urb_alb_rf_th
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: urb_alb_wl_th
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_ti_bld
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_troof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_troad
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_twalla
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_twallb
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_tfloor
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_tmass
  REAL(teb_real_kind),ALLOCATABLE, DIMENSION(:) :: teb_qi_bld
  REAL(teb_real_kind),ALLOCATABLE, DIMENSION(:) :: teb_tcanyon
  REAL(teb_real_kind),ALLOCATABLE, DIMENSION(:) :: teb_qcanyon
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_ws_roof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_ws_road
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_wsnow_roof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_wsnow_road
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_tsnow_roof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_tsnow_road
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_rsnow_roof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:,:) :: teb_rsnow_road
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_tssnow_roof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_tssnow_road
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_asnow_roof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_asnow_road
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_esnow_roof
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_esnow_road
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_twin1
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_twin2
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_albwin
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_cap_sys_rat
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_m_sys_rat
  LOGICAL ,ALLOCATABLE, DIMENSION(:) :: teb_shad_day
  LOGICAL ,ALLOCATABLE, DIMENSION(:) :: teb_natvent_night
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_ts_gr
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_qs_gr
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_shfl_gr
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_lhfl_gr
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_qvfl_gr
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_runoff_gr
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_ts_gd
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_qs_gd
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_shfl_gd
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_lhfl_gd
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_qvfl_gd
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_tch_gd
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_tcm_gd
  REAL(teb_real_kind) ,ALLOCATABLE, DIMENSION(:) :: teb_runoff_gd
  ! Physical host properties by cell. Only TPARAMS can contain source requests.
  REAL(teb_real_kind), ALLOCATABLE :: teb_z0_gd(:)      ! Roughness (m) for garden
  REAL(teb_real_kind), ALLOCATABLE :: teb_alb_gd(:)     ! Albedo (-) for garden
  REAL(teb_real_kind), ALLOCATABLE :: teb_emis_gd(:)    ! Emissivity (-) for garden
  REAL(teb_real_kind), ALLOCATABLE :: teb_z0_gr(:)      ! Roughness (m) for green roof
  REAL(teb_real_kind), ALLOCATABLE :: teb_alb_gr(:)     ! Albedo (-) for green roof
  REAL(teb_real_kind), ALLOCATABLE :: teb_emis_gr(:)    ! Emissivity (-) for green roof
  ! Physical ratios for the emulator and the historical diagnostic slots.
  REAL(teb_real_kind), ALLOCATABLE :: teb_z0_o_z0h_gd(:)  ! Garden z0/z0h (-)
  REAL(teb_real_kind), ALLOCATABLE :: teb_z0_o_z0h_gr(:)  ! Green roof z0/z0h (-)
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_wind_canyon
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_u_can_ped
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_u_can_10m
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_sobs
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_thbs
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_runoff_road
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_runoff_roof
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_ustar_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_inv_l_town_prev
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_cd_greenroof_atm
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:,:) :: teb_troad_before
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_ucanyon
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_vcanyon
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tsroof
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tswalla
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tswallb
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_shfl
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_lhfl
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_qvfl
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tstown_s
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_qstown_s
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_wstown
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_runoff_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tssnow_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_wsnow_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_rsnow_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_frsnow
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_hsnow_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tch_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_shfl_snow
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_lhfl_snow
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_snow_melt
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_alb_so
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_emis_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_hwaste
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_hvac_cool
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_hvac_heat
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_dqs_town
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_gflux
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_shfl_rf
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_shfl_rd
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_shfl_wl
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_ac_rf
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_ac_rd
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_ac_wl
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_ac_top
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tch_rf
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tch_rd
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tch_wl
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_tch_top
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_wind_top
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_cd_garden_atm
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: teb_ch_garden_atm
  REAL(teb_real_kind), ALLOCATABLE, DIMENSION(:) :: ahf_traffic_now
  REAL(teb_real_kind), ALLOCATABLE :: emu_tau(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_pcd_can(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_pcd_atm(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_pch_can(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_pch_atm(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_v_can(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_v_atm(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_ca_can(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_ca_atm(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_ca_eff(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_v_star(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_t_star(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_q_star(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_ch_eff(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_cd_eff(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_ch_naive(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_psw(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_plw(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_ts(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_rn(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_h(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_le(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_evap(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_qsat(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_pac(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_puw(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gflux(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_sfco2(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_runoff(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_drain(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_irrig(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_pcd(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_pch(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_v(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_t(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_q(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_ca(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_cd(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_ch(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_psw(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_plw(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_ts(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_rn(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_h(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_le(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_evap(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_qsat(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_pac(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_puw(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_gflux(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_sfco2(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_runoff(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_drain(:)
  REAL(teb_real_kind), ALLOCATABLE :: emu_gr_irrig(:)
  REAL(teb_real_kind), ALLOCATABLE :: runoff_road_acc(:)
  REAL(teb_real_kind), ALLOCATABLE :: runoff_roof_acc(:)
  INTEGER :: output_count=0
END TYPE

CONTAINS
SUBROUTINE READ_BLOCK_CONFIG(path,c)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(BLOCK_CONFIG),INTENT(OUT)::c
INTEGER::unit,rc
CHARACTER(LEN=512)::message
INTEGER :: nvec
INTEGER :: nblocks
INTEGER :: nsteps
INTEGER :: source_nvec
INTEGER :: sample_column
INTEGER :: ivstart
INTEGER :: ivend
INTEGER :: mask_stride
INTEGER :: perturb_column
INTEGER :: from_step
INTEGER :: permute_step
INTEGER :: stop_after
REAL(teb_real_kind) :: dt
REAL(teb_real_kind) :: factor
REAL(teb_real_kind) :: delta
INTEGER :: year
INTEGER :: month
INTEGER :: day
INTEGER :: hour
INTEGER :: minute
REAL(teb_real_kind) :: lon
REAL(teb_real_kind) :: lat
REAL(teb_real_kind) :: height
CHARACTER(LEN=24) :: profile
CHARACTER(LEN=16) :: scenario
CHARACTER(LEN=16) :: layout
CHARACTER(LEN=40) :: parameter
CHARACTER(LEN=16) :: forcing_source
CHARACTER(LEN=512) :: forcing_nml
CHARACTER(LEN=512) :: checkpoint_file
CHARACTER(LEN=512) :: restart_file
CHARACTER(LEN=24) :: test_fault
LOGICAL :: reverse
LOGICAL :: fresh_work
LOGICAL :: model_log
CHARACTER(LEN=1024) :: param_nml
NAMELIST /block_test/ param_nml, nvec, &
  nblocks, &
  nsteps, &
  source_nvec, &
  sample_column, &
  ivstart, &
  ivend, &
  mask_stride, &
  perturb_column, &
  from_step, &
  permute_step, &
  stop_after, &
  dt, &
  factor, &
  delta, &
  year, &
  month, &
  day, &
  hour, &
  minute, &
  lon, &
  lat, &
  height, &
  profile, &
  scenario, &
  layout, &
  parameter, &
  forcing_source, &
  forcing_nml, &
  checkpoint_file, &
  restart_file, &
  test_fault, &
  reverse, &
  fresh_work, &
  model_log
param_nml=c%param_nml
nvec=-1
nblocks=c%nblocks
nsteps=c%nsteps
source_nvec=c%source_nvec
sample_column=c%sample_column
ivstart=c%ivstart
ivend=c%ivend
mask_stride=c%mask_stride
perturb_column=c%perturb_column
from_step=c%from_step
permute_step=c%permute_step
stop_after=c%stop_after
dt=c%dt
factor=c%factor
delta=c%delta
year=c%year
month=c%month
day=c%day
hour=c%hour
minute=c%minute
lon=c%lon
lat=c%lat
height=c%height
profile=c%profile
scenario=c%scenario
layout=c%layout
parameter=c%parameter
forcing_source=c%forcing_source
forcing_nml=c%forcing_nml
checkpoint_file=c%checkpoint_file
restart_file=c%restart_file
test_fault=c%test_fault
reverse=c%reverse
fresh_work=c%fresh_work
model_log=.FALSE. ! Accepted by &block_test. The model file controls CSV output.
OPEN(NEWUNIT=unit,FILE=TRIM(path),STATUS='OLD',ACTION='READ',IOSTAT=rc)
IF(rc/=0) ERROR STOP 'Cannot open block configuration'
READ(unit,NML=block_test,IOSTAT=rc,IOMSG=message)
CLOSE(unit)
IF(rc/=0) THEN
  WRITE(*,*) TRIM(message)
  ERROR STOP 'Invalid block_test namelist'
END IF
c%param_nml=param_nml
c%nvec=nvec
c%nblocks=nblocks
c%nsteps=nsteps
c%source_nvec=source_nvec
c%sample_column=sample_column
c%ivstart=ivstart
c%ivend=ivend
c%mask_stride=mask_stride
c%perturb_column=perturb_column
c%from_step=from_step
c%permute_step=permute_step
c%stop_after=stop_after
c%dt=dt
c%factor=factor
c%delta=delta
c%year=year
c%month=month
c%day=day
c%hour=hour
c%minute=minute
c%lon=lon
c%lat=lat
c%height=height
c%profile=profile
c%scenario=scenario
c%layout=layout
c%parameter=parameter
c%forcing_source=forcing_source
c%forcing_nml=forcing_nml
c%checkpoint_file=checkpoint_file
c%restart_file=restart_file
c%test_fault=test_fault
c%reverse=reverse
c%fresh_work=fresh_work
END SUBROUTINE
SUBROUTINE allocate_block(c,knvec,topts)
TYPE(TEB_BLOCK), INTENT(OUT)    :: c      ! Host-owned inputs and state for one block
INTEGER, INTENT(IN)             :: knvec  ! Number of columns
TYPE(TEB_OPTIONS_t), INTENT(IN) :: topts  ! Common dimensions of material profiles

IF(MIN(knvec,topts%NROOF_LAYER,topts%NROAD_LAYER,topts%NWALL_LAYER)<1) &
  ERROR STOP 'Invalid offline block or layer dimensions'
CALL ALLOC_TEB_PARAMS_INP(c%TPARAMS,knvec,topts%NROOF_LAYER,topts%NROAD_LAYER,topts%NWALL_LAYER)
CALL ALLOC_BEM_PARAMS_INP(c%BPARAMS,knvec,topts%NFLOOR_LAYER)
CALL ALLOC_TEB_FORCING_INP(c%FORC_IN,knvec)
ALLOCATE(c%sa_uc(knvec))
ALLOCATE(c%rho(knvec))
ALLOCATE(c%prr_gsp(knvec))
ALLOCATE(c%prs_gsp(knvec))
ALLOCATE(c%prg_gsp(knvec))
ALLOCATE(c%teb_z0_gd(knvec),c%teb_alb_gd(knvec),c%teb_emis_gd(knvec))
ALLOCATE(c%teb_z0_gr(knvec),c%teb_alb_gr(knvec),c%teb_emis_gr(knvec))
ALLOCATE(c%teb_z0_o_z0h_gd(knvec),c%teb_z0_o_z0h_gr(knvec))
ALLOCATE(c%urb_alb_rd_th(knvec))
ALLOCATE(c%urb_alb_rf_th(knvec))
ALLOCATE(c%urb_alb_wl_th(knvec))
ALLOCATE(c%teb_ti_bld(knvec))
ALLOCATE(c%teb_troof(knvec,topts%NROOF_LAYER))
ALLOCATE(c%teb_troad(knvec,topts%NROAD_LAYER))
ALLOCATE(c%teb_twalla(knvec,topts%NWALL_LAYER))
ALLOCATE(c%teb_twallb(knvec,topts%NWALL_LAYER))
ALLOCATE(c%teb_tfloor(knvec,topts%NFLOOR_LAYER))
ALLOCATE(c%teb_tmass(knvec,topts%NFLOOR_LAYER))
ALLOCATE(c%teb_qi_bld(knvec))
ALLOCATE(c%teb_tcanyon(knvec))
ALLOCATE(c%teb_qcanyon(knvec))
ALLOCATE(c%teb_ws_roof(knvec))
ALLOCATE(c%teb_ws_road(knvec))
ALLOCATE(c%teb_wsnow_roof(knvec,1))
ALLOCATE(c%teb_wsnow_road(knvec,1))
ALLOCATE(c%teb_tsnow_roof(knvec,1))
ALLOCATE(c%teb_tsnow_road(knvec,1))
ALLOCATE(c%teb_rsnow_roof(knvec,1))
ALLOCATE(c%teb_rsnow_road(knvec,1))
ALLOCATE(c%teb_tssnow_roof(knvec))
ALLOCATE(c%teb_tssnow_road(knvec))
ALLOCATE(c%teb_asnow_roof(knvec))
ALLOCATE(c%teb_asnow_road(knvec))
ALLOCATE(c%teb_esnow_roof(knvec))
ALLOCATE(c%teb_esnow_road(knvec))
ALLOCATE(c%teb_twin1(knvec))
ALLOCATE(c%teb_twin2(knvec))
ALLOCATE(c%teb_albwin(knvec))
ALLOCATE(c%teb_cap_sys_rat(knvec))
ALLOCATE(c%teb_m_sys_rat(knvec))
ALLOCATE(c%teb_shad_day(knvec))
ALLOCATE(c%teb_natvent_night(knvec))
ALLOCATE(c%teb_ts_gr(knvec))
ALLOCATE(c%teb_qs_gr(knvec))
ALLOCATE(c%teb_shfl_gr(knvec))
ALLOCATE(c%teb_lhfl_gr(knvec))
ALLOCATE(c%teb_qvfl_gr(knvec))
ALLOCATE(c%teb_runoff_gr(knvec))
ALLOCATE(c%teb_ts_gd(knvec))
ALLOCATE(c%teb_qs_gd(knvec))
ALLOCATE(c%teb_shfl_gd(knvec))
ALLOCATE(c%teb_lhfl_gd(knvec))
ALLOCATE(c%teb_qvfl_gd(knvec))
ALLOCATE(c%teb_tch_gd(knvec))
ALLOCATE(c%teb_tcm_gd(knvec))
ALLOCATE(c%teb_runoff_gd(knvec))
ALLOCATE(c%teb_wind_canyon(knvec))
ALLOCATE(c%teb_u_can_ped(knvec))
ALLOCATE(c%teb_u_can_10m(knvec))
ALLOCATE(c%teb_sobs(knvec))
ALLOCATE(c%teb_thbs(knvec))
ALLOCATE(c%teb_runoff_road(knvec))
ALLOCATE(c%teb_runoff_roof(knvec))
ALLOCATE(c%teb_ustar_town(knvec))
ALLOCATE(c%teb_inv_l_town_prev(knvec))
ALLOCATE(c%teb_cd_greenroof_atm(knvec))
ALLOCATE(c%teb_troad_before(knvec,topts%NROAD_LAYER))
ALLOCATE(c%teb_ucanyon(knvec))
ALLOCATE(c%teb_vcanyon(knvec))
ALLOCATE(c%teb_tsroof(knvec))
ALLOCATE(c%teb_tswalla(knvec))
ALLOCATE(c%teb_tswallb(knvec))
ALLOCATE(c%teb_shfl(knvec))
ALLOCATE(c%teb_lhfl(knvec))
ALLOCATE(c%teb_qvfl(knvec))
ALLOCATE(c%teb_tstown_s(knvec))
ALLOCATE(c%teb_qstown_s(knvec))
ALLOCATE(c%teb_wstown(knvec))
ALLOCATE(c%teb_runoff_town(knvec))
ALLOCATE(c%teb_tssnow_town(knvec))
ALLOCATE(c%teb_wsnow_town(knvec))
ALLOCATE(c%teb_rsnow_town(knvec))
ALLOCATE(c%teb_frsnow(knvec))
ALLOCATE(c%teb_hsnow_town(knvec))
ALLOCATE(c%teb_tch_town(knvec))
ALLOCATE(c%teb_shfl_snow(knvec))
ALLOCATE(c%teb_lhfl_snow(knvec))
ALLOCATE(c%teb_snow_melt(knvec))
ALLOCATE(c%teb_alb_so(knvec))
ALLOCATE(c%teb_emis_town(knvec))
ALLOCATE(c%teb_hwaste(knvec))
ALLOCATE(c%teb_hvac_cool(knvec))
ALLOCATE(c%teb_hvac_heat(knvec))
ALLOCATE(c%teb_dqs_town(knvec))
ALLOCATE(c%teb_gflux(knvec))
ALLOCATE(c%teb_shfl_rf(knvec))
ALLOCATE(c%teb_shfl_rd(knvec))
ALLOCATE(c%teb_shfl_wl(knvec))
ALLOCATE(c%teb_ac_rf(knvec))
ALLOCATE(c%teb_ac_rd(knvec))
ALLOCATE(c%teb_ac_wl(knvec))
ALLOCATE(c%teb_ac_top(knvec))
ALLOCATE(c%teb_tch_rf(knvec))
ALLOCATE(c%teb_tch_rd(knvec))
ALLOCATE(c%teb_tch_wl(knvec))
ALLOCATE(c%teb_tch_top(knvec))
ALLOCATE(c%teb_wind_top(knvec))
ALLOCATE(c%teb_cd_garden_atm(knvec))
ALLOCATE(c%teb_ch_garden_atm(knvec))
ALLOCATE(c%ahf_traffic_now(knvec))
c%ntstep=0
c%nvec=0
c%iblock=0
c%dt=0.
c%sa_uc=0.
c%FORC_IN%XLON=0.
c%FORC_IN%XLAT=0.
c%FORC_IN%XZREF=0.
c%ivstart=0
c%ivend=0
c%FORC_IN%XU=0.
c%FORC_IN%XV=0.
c%FORC_IN%XTA=0.
c%FORC_IN%XQA=0.
c%FORC_IN%XPS=0.
c%rho=XUNDEF
c%FORC_IN%XRAIN=0.
c%FORC_IN%XSNOW=0.
c%prr_gsp=0.
c%prs_gsp=0.
c%prg_gsp=0.
c%FORC_IN%XLW=0.
c%FORC_IN%XDIR_SW(:,1)=0.
c%FORC_IN%XSCA_SW(:,1)=0.
c%urb_alb_rd_th=0.
c%urb_alb_rf_th=0.
c%urb_alb_wl_th=0.
c%teb_ti_bld=0.
c%teb_troof=0.
c%teb_troad=0.
c%teb_twalla=0.
c%teb_twallb=0.
c%teb_tfloor=0.
c%teb_tmass=0.
c%teb_qi_bld=0.
c%teb_tcanyon=0.
c%teb_qcanyon=0.
c%teb_ws_roof=0.
c%teb_ws_road=0.
c%teb_wsnow_roof=0.
c%teb_wsnow_road=0.
c%teb_tsnow_roof=0.
c%teb_tsnow_road=0.
c%teb_rsnow_roof=0.
c%teb_rsnow_road=0.
c%teb_tssnow_roof=0.
c%teb_tssnow_road=0.
c%teb_asnow_roof=0.
c%teb_asnow_road=0.
c%teb_esnow_roof=0.
c%teb_esnow_road=0.
c%teb_twin1=0.
c%teb_twin2=0.
c%teb_albwin=XUNDEF
c%teb_cap_sys_rat=0.
c%teb_m_sys_rat=0.
c%teb_shad_day=.FALSE.
c%teb_natvent_night=.FALSE.
c%teb_ts_gr=0.
c%teb_qs_gr=0.
c%teb_shfl_gr=0.
c%teb_lhfl_gr=0.
c%teb_qvfl_gr=0.
c%teb_runoff_gr=0.
c%teb_ts_gd=0.
c%teb_qs_gd=0.
c%teb_shfl_gd=0.
c%teb_lhfl_gd=0.
c%teb_qvfl_gd=0.
c%teb_tch_gd=XUNDEF
c%teb_tcm_gd=0.
c%teb_runoff_gd=0.
c%teb_z0_gd=c%TPARAMS%XZ0_GD
c%teb_alb_gd=c%TPARAMS%XALB_GD
c%teb_emis_gd=c%TPARAMS%XEMIS_GD
c%teb_z0_gr=c%TPARAMS%XZ0_GR
c%teb_alb_gr=c%TPARAMS%XALB_GR
c%teb_emis_gr=c%TPARAMS%XEMIS_GR
c%teb_z0_o_z0h_gd=0.
c%teb_z0_o_z0h_gr=0.
c%teb_wind_canyon=XUNDEF
c%teb_u_can_ped=XUNDEF
c%teb_u_can_10m=XUNDEF
c%teb_sobs=XUNDEF
c%teb_thbs=XUNDEF
c%teb_runoff_road=XUNDEF
c%teb_runoff_roof=XUNDEF
c%teb_ustar_town=0.
c%teb_inv_l_town_prev=0.
c%teb_cd_greenroof_atm=0.
c%teb_troad_before=XUNDEF
c%teb_ucanyon=XUNDEF
c%teb_vcanyon=XUNDEF
c%teb_tsroof=XUNDEF
c%teb_tswalla=XUNDEF
c%teb_tswallb=XUNDEF
c%teb_shfl=XUNDEF
c%teb_lhfl=XUNDEF
c%teb_qvfl=XUNDEF
c%teb_tstown_s=XUNDEF
c%teb_qstown_s=XUNDEF
c%teb_wstown=XUNDEF
c%teb_runoff_town=XUNDEF
c%teb_tssnow_town=XUNDEF
c%teb_wsnow_town=XUNDEF
c%teb_rsnow_town=XUNDEF
c%teb_frsnow=XUNDEF
c%teb_hsnow_town=XUNDEF
c%teb_tch_town=XUNDEF
c%teb_shfl_snow=XUNDEF
c%teb_lhfl_snow=XUNDEF
c%teb_snow_melt=XUNDEF
c%teb_alb_so=XUNDEF
c%teb_emis_town=XUNDEF
c%teb_hwaste=XUNDEF
c%teb_hvac_cool=XUNDEF
c%teb_hvac_heat=XUNDEF
c%teb_dqs_town=XUNDEF
c%teb_gflux=XUNDEF
c%teb_shfl_rf=XUNDEF
c%teb_shfl_rd=XUNDEF
c%teb_shfl_wl=XUNDEF
c%teb_ac_rf=XUNDEF
c%teb_ac_rd=XUNDEF
c%teb_ac_wl=XUNDEF
c%teb_ac_top=XUNDEF
c%teb_tch_rf=XUNDEF
c%teb_tch_rd=XUNDEF
c%teb_tch_wl=XUNDEF
c%teb_tch_top=XUNDEF
c%teb_wind_top=XUNDEF
c%teb_cd_garden_atm=XUNDEF
c%teb_ch_garden_atm=XUNDEF
c%ahf_traffic_now=XUNDEF
c%nvec=knvec
c%output_count=0
ALLOCATE(c%emu_tau(knvec))
c%emu_tau=0.
ALLOCATE(c%emu_pcd_can(knvec))
c%emu_pcd_can=0.
ALLOCATE(c%emu_pcd_atm(knvec))
c%emu_pcd_atm=0.
ALLOCATE(c%emu_pch_can(knvec))
c%emu_pch_can=0.
ALLOCATE(c%emu_pch_atm(knvec))
c%emu_pch_atm=0.
ALLOCATE(c%emu_v_can(knvec))
c%emu_v_can=0.
ALLOCATE(c%emu_v_atm(knvec))
c%emu_v_atm=0.
ALLOCATE(c%emu_ca_can(knvec))
c%emu_ca_can=0.
ALLOCATE(c%emu_ca_atm(knvec))
c%emu_ca_atm=0.
ALLOCATE(c%emu_ca_eff(knvec))
c%emu_ca_eff=0.
ALLOCATE(c%emu_v_star(knvec))
c%emu_v_star=0.
ALLOCATE(c%emu_t_star(knvec))
c%emu_t_star=0.
ALLOCATE(c%emu_q_star(knvec))
c%emu_q_star=0.
ALLOCATE(c%emu_ch_eff(knvec))
c%emu_ch_eff=0.
ALLOCATE(c%emu_cd_eff(knvec))
c%emu_cd_eff=0.
ALLOCATE(c%emu_ch_naive(knvec))
c%emu_ch_naive=0.
ALLOCATE(c%emu_psw(knvec))
c%emu_psw=0.
ALLOCATE(c%emu_plw(knvec))
c%emu_plw=0.
ALLOCATE(c%emu_ts(knvec))
c%emu_ts=0.
ALLOCATE(c%emu_rn(knvec))
c%emu_rn=0.
ALLOCATE(c%emu_h(knvec))
c%emu_h=0.
ALLOCATE(c%emu_le(knvec))
c%emu_le=0.
ALLOCATE(c%emu_evap(knvec))
c%emu_evap=0.
ALLOCATE(c%emu_qsat(knvec))
c%emu_qsat=0.
ALLOCATE(c%emu_pac(knvec))
c%emu_pac=0.
ALLOCATE(c%emu_puw(knvec))
c%emu_puw=0.
ALLOCATE(c%emu_gflux(knvec))
c%emu_gflux=0.
ALLOCATE(c%emu_sfco2(knvec))
c%emu_sfco2=0.
ALLOCATE(c%emu_runoff(knvec))
c%emu_runoff=0.
ALLOCATE(c%emu_drain(knvec))
c%emu_drain=0.
ALLOCATE(c%emu_irrig(knvec))
c%emu_irrig=0.
ALLOCATE(c%emu_gr_pcd(knvec))
c%emu_gr_pcd=0.
ALLOCATE(c%emu_gr_pch(knvec))
c%emu_gr_pch=0.
ALLOCATE(c%emu_gr_v(knvec))
c%emu_gr_v=0.
ALLOCATE(c%emu_gr_t(knvec))
c%emu_gr_t=0.
ALLOCATE(c%emu_gr_q(knvec))
c%emu_gr_q=0.
ALLOCATE(c%emu_gr_ca(knvec))
c%emu_gr_ca=0.
ALLOCATE(c%emu_gr_cd(knvec))
c%emu_gr_cd=0.
ALLOCATE(c%emu_gr_ch(knvec))
c%emu_gr_ch=0.
ALLOCATE(c%emu_gr_psw(knvec))
c%emu_gr_psw=0.
ALLOCATE(c%emu_gr_plw(knvec))
c%emu_gr_plw=0.
ALLOCATE(c%emu_gr_ts(knvec))
c%emu_gr_ts=0.
ALLOCATE(c%emu_gr_rn(knvec))
c%emu_gr_rn=0.
ALLOCATE(c%emu_gr_h(knvec))
c%emu_gr_h=0.
ALLOCATE(c%emu_gr_le(knvec))
c%emu_gr_le=0.
ALLOCATE(c%emu_gr_evap(knvec))
c%emu_gr_evap=0.
ALLOCATE(c%emu_gr_qsat(knvec))
c%emu_gr_qsat=0.
ALLOCATE(c%emu_gr_pac(knvec))
c%emu_gr_pac=0.
ALLOCATE(c%emu_gr_puw(knvec))
c%emu_gr_puw=0.
ALLOCATE(c%emu_gr_gflux(knvec))
c%emu_gr_gflux=0.
ALLOCATE(c%emu_gr_sfco2(knvec))
c%emu_gr_sfco2=0.
ALLOCATE(c%emu_gr_runoff(knvec))
c%emu_gr_runoff=0.
ALLOCATE(c%emu_gr_drain(knvec))
c%emu_gr_drain=0.
ALLOCATE(c%emu_gr_irrig(knvec))
c%emu_gr_irrig=0.
ALLOCATE(c%runoff_road_acc(knvec))
c%runoff_road_acc=0.
ALLOCATE(c%runoff_roof_acc(knvec))
c%runoff_roof_acc=0.
END SUBROUTINE

SUBROUTINE copy_column(d,k,s,j)
TYPE(TEB_BLOCK),INTENT(INOUT)::d
TYPE(TEB_BLOCK),INTENT(IN)::s
INTEGER,INTENT(IN)::k,j
CALL TEB_PARAMS_COPY_COLUMN(d%TPARAMS,k,s%TPARAMS,j)
CALL BEM_PARAMS_COPY_COLUMN(d%BPARAMS,k,s%BPARAMS,j)
d%ntstep=s%ntstep
d%iblock=s%iblock
d%dt=s%dt
CALL TEB_FORCING_COPY_COLUMN(d%FORC_IN,k,s%FORC_IN,j)
d%sa_uc(k:k)=s%sa_uc(j:j)
d%rho(k)=s%rho(j)
d%prr_gsp(k:k)=s%prr_gsp(j:j)
d%prs_gsp(k:k)=s%prs_gsp(j:j)
d%prg_gsp(k:k)=s%prg_gsp(j:j)
d%urb_alb_rd_th(k:k)=s%urb_alb_rd_th(j:j)
d%urb_alb_rf_th(k:k)=s%urb_alb_rf_th(j:j)
d%urb_alb_wl_th(k:k)=s%urb_alb_wl_th(j:j)
d%teb_ti_bld(k:k)=s%teb_ti_bld(j:j)
d%teb_troof(k:k,:)=s%teb_troof(j:j,:)
d%teb_troad(k:k,:)=s%teb_troad(j:j,:)
d%teb_twalla(k:k,:)=s%teb_twalla(j:j,:)
d%teb_twallb(k:k,:)=s%teb_twallb(j:j,:)
d%teb_tfloor(k:k,:)=s%teb_tfloor(j:j,:)
d%teb_tmass(k:k,:)=s%teb_tmass(j:j,:)
d%teb_qi_bld(k:k)=s%teb_qi_bld(j:j)
d%teb_tcanyon(k:k)=s%teb_tcanyon(j:j)
d%teb_qcanyon(k:k)=s%teb_qcanyon(j:j)
d%teb_ws_roof(k:k)=s%teb_ws_roof(j:j)
d%teb_ws_road(k:k)=s%teb_ws_road(j:j)
d%teb_wsnow_roof(k:k,:)=s%teb_wsnow_roof(j:j,:)
d%teb_wsnow_road(k:k,:)=s%teb_wsnow_road(j:j,:)
d%teb_tsnow_roof(k:k,:)=s%teb_tsnow_roof(j:j,:)
d%teb_tsnow_road(k:k,:)=s%teb_tsnow_road(j:j,:)
d%teb_rsnow_roof(k:k,:)=s%teb_rsnow_roof(j:j,:)
d%teb_rsnow_road(k:k,:)=s%teb_rsnow_road(j:j,:)
d%teb_tssnow_roof(k:k)=s%teb_tssnow_roof(j:j)
d%teb_tssnow_road(k:k)=s%teb_tssnow_road(j:j)
d%teb_asnow_roof(k:k)=s%teb_asnow_roof(j:j)
d%teb_asnow_road(k:k)=s%teb_asnow_road(j:j)
d%teb_esnow_roof(k:k)=s%teb_esnow_roof(j:j)
d%teb_esnow_road(k:k)=s%teb_esnow_road(j:j)
d%teb_twin1(k:k)=s%teb_twin1(j:j)
d%teb_twin2(k:k)=s%teb_twin2(j:j)
d%teb_albwin(k:k)=s%teb_albwin(j:j)
d%teb_cap_sys_rat(k:k)=s%teb_cap_sys_rat(j:j)
d%teb_m_sys_rat(k:k)=s%teb_m_sys_rat(j:j)
d%teb_shad_day(k:k)=s%teb_shad_day(j:j)
d%teb_natvent_night(k:k)=s%teb_natvent_night(j:j)
d%teb_ts_gr(k:k)=s%teb_ts_gr(j:j)
d%teb_qs_gr(k:k)=s%teb_qs_gr(j:j)
d%teb_shfl_gr(k:k)=s%teb_shfl_gr(j:j)
d%teb_lhfl_gr(k:k)=s%teb_lhfl_gr(j:j)
d%teb_qvfl_gr(k:k)=s%teb_qvfl_gr(j:j)
d%teb_runoff_gr(k:k)=s%teb_runoff_gr(j:j)
d%teb_ts_gd(k:k)=s%teb_ts_gd(j:j)
d%teb_qs_gd(k:k)=s%teb_qs_gd(j:j)
d%teb_shfl_gd(k:k)=s%teb_shfl_gd(j:j)
d%teb_lhfl_gd(k:k)=s%teb_lhfl_gd(j:j)
d%teb_qvfl_gd(k:k)=s%teb_qvfl_gd(j:j)
d%teb_tch_gd(k:k)=s%teb_tch_gd(j:j)
d%teb_tcm_gd(k:k)=s%teb_tcm_gd(j:j)
d%teb_runoff_gd(k:k)=s%teb_runoff_gd(j:j)
d%teb_z0_gd(k)=s%teb_z0_gd(j)
d%teb_alb_gd(k)=s%teb_alb_gd(j)
d%teb_emis_gd(k)=s%teb_emis_gd(j)
d%teb_z0_gr(k)=s%teb_z0_gr(j)
d%teb_alb_gr(k)=s%teb_alb_gr(j)
d%teb_emis_gr(k)=s%teb_emis_gr(j)
d%teb_z0_o_z0h_gd(k)=s%teb_z0_o_z0h_gd(j)
d%teb_z0_o_z0h_gr(k)=s%teb_z0_o_z0h_gr(j)
d%teb_wind_canyon(k:k)=s%teb_wind_canyon(j:j)
d%teb_u_can_ped(k:k)=s%teb_u_can_ped(j:j)
d%teb_u_can_10m(k:k)=s%teb_u_can_10m(j:j)
d%teb_sobs(k:k)=s%teb_sobs(j:j)
d%teb_thbs(k:k)=s%teb_thbs(j:j)
d%teb_runoff_road(k:k)=s%teb_runoff_road(j:j)
d%teb_runoff_roof(k:k)=s%teb_runoff_roof(j:j)
d%teb_ustar_town(k:k)=s%teb_ustar_town(j:j)
d%teb_inv_l_town_prev(k:k)=s%teb_inv_l_town_prev(j:j)
d%teb_cd_greenroof_atm(k:k)=s%teb_cd_greenroof_atm(j:j)
d%teb_troad_before(k:k,:)=s%teb_troad_before(j:j,:)
d%teb_ucanyon(k:k)=s%teb_ucanyon(j:j)
d%teb_vcanyon(k:k)=s%teb_vcanyon(j:j)
d%teb_tsroof(k:k)=s%teb_tsroof(j:j)
d%teb_tswalla(k:k)=s%teb_tswalla(j:j)
d%teb_tswallb(k:k)=s%teb_tswallb(j:j)
d%teb_shfl(k:k)=s%teb_shfl(j:j)
d%teb_lhfl(k:k)=s%teb_lhfl(j:j)
d%teb_qvfl(k:k)=s%teb_qvfl(j:j)
d%teb_tstown_s(k:k)=s%teb_tstown_s(j:j)
d%teb_qstown_s(k:k)=s%teb_qstown_s(j:j)
d%teb_wstown(k:k)=s%teb_wstown(j:j)
d%teb_runoff_town(k:k)=s%teb_runoff_town(j:j)
d%teb_tssnow_town(k:k)=s%teb_tssnow_town(j:j)
d%teb_wsnow_town(k:k)=s%teb_wsnow_town(j:j)
d%teb_rsnow_town(k:k)=s%teb_rsnow_town(j:j)
d%teb_frsnow(k:k)=s%teb_frsnow(j:j)
d%teb_hsnow_town(k:k)=s%teb_hsnow_town(j:j)
d%teb_tch_town(k:k)=s%teb_tch_town(j:j)
d%teb_shfl_snow(k:k)=s%teb_shfl_snow(j:j)
d%teb_lhfl_snow(k:k)=s%teb_lhfl_snow(j:j)
d%teb_snow_melt(k:k)=s%teb_snow_melt(j:j)
d%teb_alb_so(k:k)=s%teb_alb_so(j:j)
d%teb_emis_town(k:k)=s%teb_emis_town(j:j)
d%teb_hwaste(k:k)=s%teb_hwaste(j:j)
d%teb_hvac_cool(k:k)=s%teb_hvac_cool(j:j)
d%teb_hvac_heat(k:k)=s%teb_hvac_heat(j:j)
d%teb_dqs_town(k:k)=s%teb_dqs_town(j:j)
d%teb_gflux(k:k)=s%teb_gflux(j:j)
d%teb_shfl_rf(k:k)=s%teb_shfl_rf(j:j)
d%teb_shfl_rd(k:k)=s%teb_shfl_rd(j:j)
d%teb_shfl_wl(k:k)=s%teb_shfl_wl(j:j)
d%teb_ac_rf(k:k)=s%teb_ac_rf(j:j)
d%teb_ac_rd(k:k)=s%teb_ac_rd(j:j)
d%teb_ac_wl(k:k)=s%teb_ac_wl(j:j)
d%teb_ac_top(k:k)=s%teb_ac_top(j:j)
d%teb_tch_rf(k:k)=s%teb_tch_rf(j:j)
d%teb_tch_rd(k:k)=s%teb_tch_rd(j:j)
d%teb_tch_wl(k:k)=s%teb_tch_wl(j:j)
d%teb_tch_top(k:k)=s%teb_tch_top(j:j)
d%teb_wind_top(k:k)=s%teb_wind_top(j:j)
d%teb_cd_garden_atm(k:k)=s%teb_cd_garden_atm(j:j)
d%teb_ch_garden_atm(k:k)=s%teb_ch_garden_atm(j:j)
d%ahf_traffic_now(k:k)=s%ahf_traffic_now(j:j)
d%emu_tau(k)=s%emu_tau(j)
d%emu_pcd_can(k)=s%emu_pcd_can(j)
d%emu_pcd_atm(k)=s%emu_pcd_atm(j)
d%emu_pch_can(k)=s%emu_pch_can(j)
d%emu_pch_atm(k)=s%emu_pch_atm(j)
d%emu_v_can(k)=s%emu_v_can(j)
d%emu_v_atm(k)=s%emu_v_atm(j)
d%emu_ca_can(k)=s%emu_ca_can(j)
d%emu_ca_atm(k)=s%emu_ca_atm(j)
d%emu_ca_eff(k)=s%emu_ca_eff(j)
d%emu_v_star(k)=s%emu_v_star(j)
d%emu_t_star(k)=s%emu_t_star(j)
d%emu_q_star(k)=s%emu_q_star(j)
d%emu_ch_eff(k)=s%emu_ch_eff(j)
d%emu_cd_eff(k)=s%emu_cd_eff(j)
d%emu_ch_naive(k)=s%emu_ch_naive(j)
d%emu_psw(k)=s%emu_psw(j)
d%emu_plw(k)=s%emu_plw(j)
d%emu_ts(k)=s%emu_ts(j)
d%emu_rn(k)=s%emu_rn(j)
d%emu_h(k)=s%emu_h(j)
d%emu_le(k)=s%emu_le(j)
d%emu_evap(k)=s%emu_evap(j)
d%emu_qsat(k)=s%emu_qsat(j)
d%emu_pac(k)=s%emu_pac(j)
d%emu_puw(k)=s%emu_puw(j)
d%emu_gflux(k)=s%emu_gflux(j)
d%emu_sfco2(k)=s%emu_sfco2(j)
d%emu_runoff(k)=s%emu_runoff(j)
d%emu_drain(k)=s%emu_drain(j)
d%emu_irrig(k)=s%emu_irrig(j)
d%emu_gr_pcd(k)=s%emu_gr_pcd(j)
d%emu_gr_pch(k)=s%emu_gr_pch(j)
d%emu_gr_v(k)=s%emu_gr_v(j)
d%emu_gr_t(k)=s%emu_gr_t(j)
d%emu_gr_q(k)=s%emu_gr_q(j)
d%emu_gr_ca(k)=s%emu_gr_ca(j)
d%emu_gr_cd(k)=s%emu_gr_cd(j)
d%emu_gr_ch(k)=s%emu_gr_ch(j)
d%emu_gr_psw(k)=s%emu_gr_psw(j)
d%emu_gr_plw(k)=s%emu_gr_plw(j)
d%emu_gr_ts(k)=s%emu_gr_ts(j)
d%emu_gr_rn(k)=s%emu_gr_rn(j)
d%emu_gr_h(k)=s%emu_gr_h(j)
d%emu_gr_le(k)=s%emu_gr_le(j)
d%emu_gr_evap(k)=s%emu_gr_evap(j)
d%emu_gr_qsat(k)=s%emu_gr_qsat(j)
d%emu_gr_pac(k)=s%emu_gr_pac(j)
d%emu_gr_puw(k)=s%emu_gr_puw(j)
d%emu_gr_gflux(k)=s%emu_gr_gflux(j)
d%emu_gr_sfco2(k)=s%emu_gr_sfco2(j)
d%emu_gr_runoff(k)=s%emu_gr_runoff(j)
d%emu_gr_drain(k)=s%emu_gr_drain(j)
d%emu_gr_irrig(k)=s%emu_gr_irrig(j)
d%runoff_road_acc(k)=s%runoff_road_acc(j)
d%runoff_roof_acc(k)=s%runoff_roof_acc(j)
END SUBROUTINE
SUBROUTINE copy_result(d,k,s,j)
TYPE(TEB_BLOCK),INTENT(INOUT)::d
TYPE(TEB_BLOCK),INTENT(IN)::s
INTEGER,INTENT(IN)::k,j
d%rho(k)=s%rho(j)
d%teb_ti_bld(k:k)=s%teb_ti_bld(j:j)
d%teb_troof(k:k,:)=s%teb_troof(j:j,:)
d%teb_troad(k:k,:)=s%teb_troad(j:j,:)
d%teb_twalla(k:k,:)=s%teb_twalla(j:j,:)
d%teb_twallb(k:k,:)=s%teb_twallb(j:j,:)
d%teb_tfloor(k:k,:)=s%teb_tfloor(j:j,:)
d%teb_tmass(k:k,:)=s%teb_tmass(j:j,:)
d%teb_qi_bld(k:k)=s%teb_qi_bld(j:j)
d%teb_tcanyon(k:k)=s%teb_tcanyon(j:j)
d%teb_qcanyon(k:k)=s%teb_qcanyon(j:j)
d%teb_ws_roof(k:k)=s%teb_ws_roof(j:j)
d%teb_ws_road(k:k)=s%teb_ws_road(j:j)
d%teb_wsnow_roof(k:k,:)=s%teb_wsnow_roof(j:j,:)
d%teb_wsnow_road(k:k,:)=s%teb_wsnow_road(j:j,:)
d%teb_tsnow_roof(k:k,:)=s%teb_tsnow_roof(j:j,:)
d%teb_tsnow_road(k:k,:)=s%teb_tsnow_road(j:j,:)
d%teb_rsnow_roof(k:k,:)=s%teb_rsnow_roof(j:j,:)
d%teb_rsnow_road(k:k,:)=s%teb_rsnow_road(j:j,:)
d%teb_tssnow_roof(k:k)=s%teb_tssnow_roof(j:j)
d%teb_tssnow_road(k:k)=s%teb_tssnow_road(j:j)
d%teb_asnow_roof(k:k)=s%teb_asnow_roof(j:j)
d%teb_asnow_road(k:k)=s%teb_asnow_road(j:j)
d%teb_esnow_roof(k:k)=s%teb_esnow_roof(j:j)
d%teb_esnow_road(k:k)=s%teb_esnow_road(j:j)
d%teb_twin1(k:k)=s%teb_twin1(j:j)
d%teb_twin2(k:k)=s%teb_twin2(j:j)
d%teb_albwin(k:k)=s%teb_albwin(j:j)
d%teb_cap_sys_rat(k:k)=s%teb_cap_sys_rat(j:j)
d%teb_m_sys_rat(k:k)=s%teb_m_sys_rat(j:j)
d%teb_shad_day(k:k)=s%teb_shad_day(j:j)
d%teb_natvent_night(k:k)=s%teb_natvent_night(j:j)
d%teb_tch_gd(k:k)=s%teb_tch_gd(j:j)
d%teb_tcm_gd(k:k)=s%teb_tcm_gd(j:j)
d%teb_wind_canyon(k:k)=s%teb_wind_canyon(j:j)
d%teb_u_can_ped(k:k)=s%teb_u_can_ped(j:j)
d%teb_u_can_10m(k:k)=s%teb_u_can_10m(j:j)
d%teb_sobs(k:k)=s%teb_sobs(j:j)
d%teb_thbs(k:k)=s%teb_thbs(j:j)
d%teb_runoff_road(k:k)=s%teb_runoff_road(j:j)
d%teb_runoff_roof(k:k)=s%teb_runoff_roof(j:j)
d%teb_ustar_town(k:k)=s%teb_ustar_town(j:j)
d%teb_inv_l_town_prev(k:k)=s%teb_inv_l_town_prev(j:j)
d%teb_cd_greenroof_atm(k:k)=s%teb_cd_greenroof_atm(j:j)
d%teb_troad_before(k:k,:)=s%teb_troad_before(j:j,:)
d%teb_ucanyon(k:k)=s%teb_ucanyon(j:j)
d%teb_vcanyon(k:k)=s%teb_vcanyon(j:j)
d%teb_tsroof(k:k)=s%teb_tsroof(j:j)
d%teb_tswalla(k:k)=s%teb_tswalla(j:j)
d%teb_tswallb(k:k)=s%teb_tswallb(j:j)
d%teb_shfl(k:k)=s%teb_shfl(j:j)
d%teb_lhfl(k:k)=s%teb_lhfl(j:j)
d%teb_qvfl(k:k)=s%teb_qvfl(j:j)
d%teb_tstown_s(k:k)=s%teb_tstown_s(j:j)
d%teb_qstown_s(k:k)=s%teb_qstown_s(j:j)
d%teb_wstown(k:k)=s%teb_wstown(j:j)
d%teb_runoff_town(k:k)=s%teb_runoff_town(j:j)
d%teb_tssnow_town(k:k)=s%teb_tssnow_town(j:j)
d%teb_wsnow_town(k:k)=s%teb_wsnow_town(j:j)
d%teb_rsnow_town(k:k)=s%teb_rsnow_town(j:j)
d%teb_frsnow(k:k)=s%teb_frsnow(j:j)
d%teb_hsnow_town(k:k)=s%teb_hsnow_town(j:j)
d%teb_tch_town(k:k)=s%teb_tch_town(j:j)
d%teb_shfl_snow(k:k)=s%teb_shfl_snow(j:j)
d%teb_lhfl_snow(k:k)=s%teb_lhfl_snow(j:j)
d%teb_snow_melt(k:k)=s%teb_snow_melt(j:j)
d%teb_alb_so(k:k)=s%teb_alb_so(j:j)
d%teb_emis_town(k:k)=s%teb_emis_town(j:j)
d%teb_hwaste(k:k)=s%teb_hwaste(j:j)
d%teb_hvac_cool(k:k)=s%teb_hvac_cool(j:j)
d%teb_hvac_heat(k:k)=s%teb_hvac_heat(j:j)
d%teb_dqs_town(k:k)=s%teb_dqs_town(j:j)
d%teb_gflux(k:k)=s%teb_gflux(j:j)
d%teb_shfl_rf(k:k)=s%teb_shfl_rf(j:j)
d%teb_shfl_rd(k:k)=s%teb_shfl_rd(j:j)
d%teb_shfl_wl(k:k)=s%teb_shfl_wl(j:j)
d%teb_ac_rf(k:k)=s%teb_ac_rf(j:j)
d%teb_ac_rd(k:k)=s%teb_ac_rd(j:j)
d%teb_ac_wl(k:k)=s%teb_ac_wl(j:j)
d%teb_ac_top(k:k)=s%teb_ac_top(j:j)
d%teb_tch_rf(k:k)=s%teb_tch_rf(j:j)
d%teb_tch_rd(k:k)=s%teb_tch_rd(j:j)
d%teb_tch_wl(k:k)=s%teb_tch_wl(j:j)
d%teb_tch_top(k:k)=s%teb_tch_top(j:j)
d%teb_wind_top(k:k)=s%teb_wind_top(j:j)
d%teb_cd_garden_atm(k:k)=s%teb_cd_garden_atm(j:j)
d%teb_ch_garden_atm(k:k)=s%teb_ch_garden_atm(j:j)
d%ahf_traffic_now(k:k)=s%ahf_traffic_now(j:j)
END SUBROUTINE
SUBROUTINE api_step(c,topts,bopts)
TYPE(TEB_BLOCK),INTENT(INOUT)::c
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
TYPE(BEM_OPTIONS_t),INTENT(IN)::bopts
INTEGER :: ihms(3)  ! UTC hour, minute and whole second for the host interface

ihms=TEB_TIME_HMS(c%FORC_IN%TTIME)
CALL teb_interface(topts=topts, bopts=bopts, tparams=c%TPARAMS, bparams=c%BPARAMS, ntstep=c%ntstep, &
                   nvec=c%nvec, iblock=c%iblock, dt=c%dt, sa_uc=c%sa_uc, ivstart=c%ivstart, ivend=c%ivend, &
                   teb_year=c%FORC_IN%TTIME%TDATE%YEAR, teb_month=c%FORC_IN%TTIME%TDATE%MONTH, &
                   teb_day=c%FORC_IN%TTIME%TDATE%DAY, teb_hour_seconds=[c%FORC_IN%TTIME%TIME], &
                   teb_hour=ihms(1), teb_min=ihms(2), teb_sec=ihms(3), &
                   lon_teb=c%FORC_IN%XLON, lat_teb=c%FORC_IN%XLAT, hlev_teb=c%FORC_IN%XZREF, &
                   u=c%FORC_IN%XU, v=c%FORC_IN%XV, t=c%FORC_IN%XTA, qv=c%FORC_IN%XQA, ps=c%FORC_IN%XPS, &
                   prr_con=c%FORC_IN%XRAIN, prs_con=c%FORC_IN%XSNOW, prr_gsp=c%prr_gsp, prs_gsp=c%prs_gsp, &
                   prg_gsp=c%prg_gsp, lwd_s=c%FORC_IN%XLW, swdir_s=c%FORC_IN%XDIR_SW(:,1), &
                   swdifd_s=c%FORC_IN%XSCA_SW(:,1), teb_rhoa=c%rho, &
                   teb_ti_bld=c%teb_ti_bld, teb_troof=c%teb_troof, teb_troad=c%teb_troad, &
                   teb_twalla=c%teb_twalla, teb_twallb=c%teb_twallb, teb_tfloor=c%teb_tfloor, &
                   teb_tmass=c%teb_tmass, teb_qi_bld=c%teb_qi_bld, teb_tcanyon=c%teb_tcanyon, &
                   teb_qcanyon=c%teb_qcanyon, teb_ws_roof=c%teb_ws_roof, teb_ws_road=c%teb_ws_road, &
                   teb_wsnow_roof=c%teb_wsnow_roof, teb_wsnow_road=c%teb_wsnow_road, &
                   teb_tsnow_roof=c%teb_tsnow_roof, teb_tsnow_road=c%teb_tsnow_road, &
                   teb_rsnow_roof=c%teb_rsnow_roof, teb_rsnow_road=c%teb_rsnow_road, &
                   teb_tssnow_roof=c%teb_tssnow_roof, teb_tssnow_road=c%teb_tssnow_road, &
                   teb_asnow_roof=c%teb_asnow_roof, teb_asnow_road=c%teb_asnow_road, &
                   teb_esnow_roof=c%teb_esnow_roof, teb_esnow_road=c%teb_esnow_road, teb_twin1=c%teb_twin1, &
                   teb_twin2=c%teb_twin2, teb_albwin=c%teb_albwin, teb_cap_sys_rat=c%teb_cap_sys_rat, &
                   teb_m_sys_rat=c%teb_m_sys_rat, teb_shad_day=c%teb_shad_day, &
                   teb_natvent_night=c%teb_natvent_night, &
                   teb_z0_gr=c%teb_z0_gr, teb_alb_gr=c%teb_alb_gr, &
                   teb_emis_gr=c%teb_emis_gr, teb_ts_gr=c%teb_ts_gr, teb_qs_gr=c%teb_qs_gr, &
                   teb_shfl_gr=c%teb_shfl_gr, teb_lhfl_gr=c%teb_lhfl_gr, teb_qvfl_gr=c%teb_qvfl_gr, &
                   teb_runoff_gr=c%teb_runoff_gr, teb_z0_gd=c%teb_z0_gd, teb_alb_gd=c%teb_alb_gd, &
                   teb_emis_gd=c%teb_emis_gd, teb_ts_gd=c%teb_ts_gd, teb_qs_gd=c%teb_qs_gd, &
                   teb_shfl_gd=c%teb_shfl_gd, teb_lhfl_gd=c%teb_lhfl_gd, teb_qvfl_gd=c%teb_qvfl_gd, &
                   teb_tch_gd=c%teb_tch_gd, teb_tcm_gd=c%teb_tcm_gd, teb_runoff_gd=c%teb_runoff_gd, &
                   teb_z0_o_z0h_gd=c%teb_z0_o_z0h_gd, teb_z0_o_z0h_gr=c%teb_z0_o_z0h_gr, &
                   teb_wind_canyon=c%teb_wind_canyon, teb_u_can_ped=c%teb_u_can_ped, &
                   teb_u_can_10m=c%teb_u_can_10m, teb_sobs=c%teb_sobs, teb_thbs=c%teb_thbs, &
                   teb_runoff_road=c%teb_runoff_road, teb_runoff_roof=c%teb_runoff_roof, &
                   teb_ustar_town=c%teb_ustar_town, teb_cd_greenroof_atm=c%teb_cd_greenroof_atm, &
                   teb_troad_before=c%teb_troad_before, teb_ucanyon=c%teb_ucanyon, teb_vcanyon=c%teb_vcanyon, &
                   teb_tsroof=c%teb_tsroof, teb_tswalla=c%teb_tswalla, teb_tswallb=c%teb_tswallb, &
                   teb_shfl=c%teb_shfl, teb_lhfl=c%teb_lhfl, teb_qvfl=c%teb_qvfl, teb_tstown_s=c%teb_tstown_s, &
                   teb_qstown_s=c%teb_qstown_s, teb_wstown=c%teb_wstown, teb_runoff_town=c%teb_runoff_town, &
                   teb_tssnow_town=c%teb_tssnow_town, teb_wsnow_town=c%teb_wsnow_town, &
                   teb_rsnow_town=c%teb_rsnow_town, teb_frsnow=c%teb_frsnow, teb_hsnow_town=c%teb_hsnow_town, &
                   teb_tch_town=c%teb_tch_town, teb_shfl_snow=c%teb_shfl_snow, teb_lhfl_snow=c%teb_lhfl_snow, &
                   teb_snow_melt=c%teb_snow_melt, teb_alb_so=c%teb_alb_so, teb_emis_town=c%teb_emis_town, &
                   teb_hwaste=c%teb_hwaste, teb_hvac_cool=c%teb_hvac_cool, teb_hvac_heat=c%teb_hvac_heat, &
                   teb_dqs_town=c%teb_dqs_town, teb_gflux=c%teb_gflux, teb_shfl_rf=c%teb_shfl_rf, &
                   teb_shfl_rd=c%teb_shfl_rd, teb_shfl_wl=c%teb_shfl_wl, teb_ac_rf=c%teb_ac_rf, &
                   teb_ac_rd=c%teb_ac_rd, teb_ac_wl=c%teb_ac_wl, teb_ac_top=c%teb_ac_top, &
                   teb_tch_rf=c%teb_tch_rf, teb_tch_rd=c%teb_tch_rd, teb_tch_wl=c%teb_tch_wl, &
                   teb_tch_top=c%teb_tch_top, teb_wind_top=c%teb_wind_top, &
                   teb_cd_garden_atm=c%teb_cd_garden_atm, teb_ch_garden_atm=c%teb_ch_garden_atm, &
                   ahf_traffic_now=c%ahf_traffic_now, teb_inv_l_town_prev=c%teb_inv_l_town_prev)
END SUBROUTINE
PURE INTEGER FUNCTION field_count(c) RESULT(n)
TYPE(TEB_BLOCK),INTENT(IN)::c
! Scalar/fixed-size fields plus temperatures, saved road state and depths.
n=202+2*SIZE(c%teb_troof,2)+3*SIZE(c%teb_troad,2)+3*SIZE(c%teb_twalla,2)
END FUNCTION field_count

SUBROUTINE pack(c,j,values,topts,bopts)
TYPE(TEB_BLOCK),INTENT(IN)::c
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
TYPE(BEM_OPTIONS_t),INTENT(IN)::bopts
INTEGER,INTENT(IN)::j
REAL(teb_real_kind),INTENT(OUT)::values(:)
INTEGER::k,l
INTEGER :: ihms(3)  ! UTC hour, minute and whole second in diagnostic field order
IF(SIZE(values)/=field_count(c)) ERROR STOP 'Invalid diagnostic packet size'
ihms=TEB_TIME_HMS(c%FORC_IN%TTIME)
k=0
CALL add_value(REAL(c%ntstep,teb_real_kind))
CALL add_value(REAL(c%nvec,teb_real_kind))
CALL add_value(REAL(c%iblock,teb_real_kind))
CALL add_value(c%dt)
CALL add_value(REAL(c%FORC_IN%TTIME%TDATE%YEAR,teb_real_kind))
CALL add_value(REAL(c%FORC_IN%TTIME%TDATE%MONTH,teb_real_kind))
CALL add_value(REAL(c%FORC_IN%TTIME%TDATE%DAY,teb_real_kind))
CALL add_value(REAL(ihms(1),teb_real_kind))
CALL add_value(REAL(ihms(2),teb_real_kind))
CALL add_value(REAL(ihms(3),teb_real_kind))
CALL add_value(c%FORC_IN%TTIME%TIME)
CALL add_value(c%sa_uc(j))
CALL add_value(c%FORC_IN%XLON(j))
CALL add_value(c%FORC_IN%XLAT(j))
CALL add_value(c%FORC_IN%XZREF(j))
CALL add_value(REAL(c%ivstart,teb_real_kind))
CALL add_value(REAL(c%ivend,teb_real_kind))
CALL add_value(c%FORC_IN%XU(j))
CALL add_value(c%FORC_IN%XV(j))
CALL add_value(c%FORC_IN%XTA(j))
CALL add_value(c%FORC_IN%XQA(j))
CALL add_value(c%FORC_IN%XPS(j))
CALL add_value(c%rho(j))
CALL add_value(c%FORC_IN%XRAIN(j))
CALL add_value(c%FORC_IN%XSNOW(j))
CALL add_value(c%prr_gsp(j))
CALL add_value(c%prs_gsp(j))
CALL add_value(c%prg_gsp(j))
CALL add_value(c%FORC_IN%XLW(j))
CALL add_value(c%FORC_IN%XDIR_SW(j,1))
CALL add_value(c%FORC_IN%XSCA_SW(j,1))
CALL add_value(REAL(SIZE(c%teb_troof,2),teb_real_kind))
CALL add_value(REAL(SIZE(c%teb_troad,2),teb_real_kind))
CALL add_value(REAL(SIZE(c%teb_twalla,2),teb_real_kind))
CALL add_value(REAL(SIZE(c%teb_tfloor,2),teb_real_kind))
CALL add_value(c%TPARAMS%XBLD(j))
CALL add_value(c%TPARAMS%XGARDEN(j))
CALL add_value(c%TPARAMS%XCAN_HW_RATIO(j))
CALL add_value(c%TPARAMS%XBLD_HEIGHT(j))
CALL add_value(c%TPARAMS%XHC_ROAD(j,1))
CALL add_value(c%TPARAMS%XHC_ROOF(j,1))
CALL add_value(c%TPARAMS%XHC_WALL(j,1))
CALL add_value(c%TPARAMS%XTC_ROAD(j,1))
CALL add_value(c%TPARAMS%XTC_ROOF(j,1))
CALL add_value(c%TPARAMS%XTC_WALL(j,1))
CALL add_value(c%TPARAMS%XALB_ROAD(j))
CALL add_value(c%TPARAMS%XALB_ROOF(j))
CALL add_value(c%TPARAMS%XALB_WALL(j))
CALL add_value(c%urb_alb_rd_th(j))
CALL add_value(c%urb_alb_rf_th(j))
CALL add_value(c%urb_alb_wl_th(j))
CALL add_value(c%TPARAMS%XZ0_ROAD(j))
CALL add_value(c%TPARAMS%XZ0_ROOF(j))
CALL add_value(c%TPARAMS%XZ0_SNOW(j))
CALL add_value(c%TPARAMS%XH_TRAFFIC_MEAN(j))
CALL add_value(c%TPARAMS%XH_INDUSTRY(j))
CALL add_value(c%teb_ti_bld(j))
DO l=1,SIZE(c%teb_troof,2)
  CALL add_value(c%teb_troof(j,l))
END DO
DO l=1,SIZE(c%teb_troad,2)
  CALL add_value(c%teb_troad(j,l))
END DO
DO l=1,SIZE(c%teb_twalla,2)
  CALL add_value(c%teb_twalla(j,l))
END DO
DO l=1,SIZE(c%teb_twalla,2)
  CALL add_value(c%teb_twallb(j,l))
END DO
CALL add_value(c%teb_tfloor(j,1))
CALL add_value(c%teb_tfloor(j,2))
CALL add_value(c%teb_tfloor(j,3))
CALL add_value(c%teb_tfloor(j,4))
CALL add_value(c%teb_tfloor(j,5))
CALL add_value(c%teb_tmass(j,1))
CALL add_value(c%teb_tmass(j,2))
CALL add_value(c%teb_tmass(j,3))
CALL add_value(c%teb_tmass(j,4))
CALL add_value(c%teb_tmass(j,5))
CALL add_value(c%teb_qi_bld(j))
CALL add_value(c%teb_tcanyon(j))
CALL add_value(c%teb_qcanyon(j))
CALL add_value(c%teb_ws_roof(j))
CALL add_value(c%teb_ws_road(j))
CALL add_value(c%teb_wsnow_roof(j,1))
CALL add_value(c%teb_wsnow_road(j,1))
CALL add_value(c%teb_tsnow_roof(j,1))
CALL add_value(c%teb_tsnow_road(j,1))
CALL add_value(c%teb_rsnow_roof(j,1))
CALL add_value(c%teb_rsnow_road(j,1))
CALL add_value(c%teb_tssnow_roof(j))
CALL add_value(c%teb_tssnow_road(j))
CALL add_value(c%teb_asnow_roof(j))
CALL add_value(c%teb_asnow_road(j))
CALL add_value(c%teb_esnow_roof(j))
CALL add_value(c%teb_esnow_road(j))
CALL add_value(c%teb_twin1(j))
CALL add_value(c%teb_twin2(j))
CALL add_value(c%teb_albwin(j))
CALL add_value(MERGE(1.,0.,bopts%LBEM_AC))
CALL add_value(c%BPARAMS%XGR(j))
CALL add_value(c%BPARAMS%XTCOOL_TARGET(j))
CALL add_value(c%BPARAMS%XTHEAT_TARGET(j))
CALL add_value(c%BPARAMS%XV_VENT(j))
CALL add_value(c%BPARAMS%XINF(j))
CALL add_value(c%BPARAMS%XCOP_RAT(j))
CALL add_value(c%teb_cap_sys_rat(j))
CALL add_value(c%teb_m_sys_rat(j))
CALL add_value(MERGE(1.,0.,c%teb_shad_day(j)))
CALL add_value(MERGE(1.,0.,c%teb_natvent_night(j)))
CALL add_value(MERGE(1.,0.,topts%LGREENROOF))
CALL add_value(c%TPARAMS%XGREENROOF(j))
CALL add_value(c%teb_z0_gr(j))
CALL add_value(c%teb_alb_gr(j))
CALL add_value(c%teb_emis_gr(j))
CALL add_value(c%teb_ts_gr(j))
CALL add_value(c%teb_qs_gr(j))
CALL add_value(c%teb_shfl_gr(j))
CALL add_value(c%teb_lhfl_gr(j))
CALL add_value(c%teb_qvfl_gr(j))
CALL add_value(c%teb_runoff_gr(j))
CALL add_value(MERGE(1.,0.,topts%LGARDEN))
CALL add_value(c%teb_z0_gd(j))
CALL add_value(c%teb_alb_gd(j))
CALL add_value(c%teb_emis_gd(j))
CALL add_value(c%teb_ts_gd(j))
CALL add_value(c%teb_qs_gd(j))
CALL add_value(c%teb_shfl_gd(j))
CALL add_value(c%teb_lhfl_gd(j))
CALL add_value(c%teb_qvfl_gd(j))
CALL add_value(c%teb_tch_gd(j))
CALL add_value(c%teb_tcm_gd(j))
CALL add_value(c%teb_runoff_gd(j))
CALL add_value(c%TPARAMS%XFAI(j,1))
CALL add_value(c%TPARAMS%XFAI(j,2))
CALL add_value(c%TPARAMS%XFAI(j,3))
CALL add_value(c%TPARAMS%XFAI(j,4))
CALL add_value(c%TPARAMS%XFAI(j,5))
CALL add_value(c%TPARAMS%XFAI(j,6))
CALL add_value(c%TPARAMS%XFAI(j,7))
CALL add_value(c%TPARAMS%XFAI(j,8))
CALL add_value(c%TPARAMS%XROAD_DIR(j))
CALL add_value(c%TPARAMS%XRESIDENTIAL(j))
CALL add_value(c%TPARAMS%XDT_RES(j))
CALL add_value(c%TPARAMS%XDT_OFF(j))
CALL add_value(c%BPARAMS%XCAP_SYS_HEAT(j))
CALL add_value(MERGE(1.,0.,topts%LSOLAR_PANEL))
CALL add_value(c%TPARAMS%XFRAC_PANEL(j))
CALL add_value(MERGE(1.,0.,topts%LROAD_IRRIG))
CALL add_value(c%TPARAMS%XRD_START_MONTH(j))
CALL add_value(c%TPARAMS%XRD_END_MONTH(j))
CALL add_value(c%TPARAMS%XRD_START_HOUR(j))
CALL add_value(c%TPARAMS%XRD_END_HOUR(j))
CALL add_value(c%TPARAMS%XRD_24H_IRRIG(j))
CALL add_value(REAL(c%TPARAMS%NUTC_HOUR(j),teb_real_kind))
CALL add_value(MERGE(1.,0.,bopts%LSHADE))
CALL add_value(c%teb_z0_o_z0h_gd(j))
CALL add_value(c%teb_z0_o_z0h_gr(j))
CALL add_value(MERGE(1.,0.,topts%LCBS_SCHEME))
CALL add_value(topts%XTAU_HW_THRESH)
CALL add_value(topts%XTAU_HW_WIDTH)
CALL add_value(c%teb_wind_canyon(j))
CALL add_value(c%teb_u_can_ped(j))
CALL add_value(c%teb_u_can_10m(j))
CALL add_value(c%teb_sobs(j))
CALL add_value(c%teb_thbs(j))
CALL add_value(c%teb_runoff_road(j))
CALL add_value(c%teb_runoff_roof(j))
CALL add_value(c%teb_ustar_town(j))
CALL add_value(c%teb_cd_greenroof_atm(j))
DO l=1,SIZE(c%teb_troad,2)
  CALL add_value(c%teb_troad_before(j,l))
END DO
CALL add_value(c%teb_ucanyon(j))
CALL add_value(c%teb_vcanyon(j))
CALL add_value(c%teb_tsroof(j))
CALL add_value(c%teb_tswalla(j))
CALL add_value(c%teb_tswallb(j))
CALL add_value(c%teb_shfl(j))
CALL add_value(c%teb_lhfl(j))
CALL add_value(c%teb_qvfl(j))
CALL add_value(c%teb_tstown_s(j))
CALL add_value(c%teb_qstown_s(j))
CALL add_value(c%teb_wstown(j))
CALL add_value(c%teb_runoff_town(j))
CALL add_value(c%teb_tssnow_town(j))
CALL add_value(c%teb_wsnow_town(j))
CALL add_value(c%teb_rsnow_town(j))
CALL add_value(c%teb_frsnow(j))
CALL add_value(c%teb_hsnow_town(j))
CALL add_value(c%teb_tch_town(j))
CALL add_value(c%teb_shfl_snow(j))
CALL add_value(c%teb_lhfl_snow(j))
CALL add_value(c%teb_snow_melt(j))
CALL add_value(c%teb_alb_so(j))
CALL add_value(c%teb_emis_town(j))
CALL add_value(c%teb_hwaste(j))
CALL add_value(c%teb_hvac_cool(j))
CALL add_value(c%teb_hvac_heat(j))
CALL add_value(c%teb_dqs_town(j))
CALL add_value(c%teb_gflux(j))
CALL add_value(c%teb_shfl_rf(j))
CALL add_value(c%teb_shfl_rd(j))
CALL add_value(c%teb_shfl_wl(j))
CALL add_value(c%teb_ac_rf(j))
CALL add_value(c%teb_ac_rd(j))
CALL add_value(c%teb_ac_wl(j))
CALL add_value(c%teb_ac_top(j))
CALL add_value(c%teb_tch_rf(j))
CALL add_value(c%teb_tch_rd(j))
CALL add_value(c%teb_tch_wl(j))
CALL add_value(c%teb_tch_top(j))
CALL add_value(c%teb_wind_top(j))
CALL add_value(c%teb_cd_garden_atm(j))
CALL add_value(c%teb_ch_garden_atm(j))
CALL add_value(c%ahf_traffic_now(j))
DO l=1,SIZE(c%teb_troof,2)
  CALL add_value(c%TPARAMS%XD_ROOF(j,l))
END DO
DO l=1,SIZE(c%teb_troad,2)
  CALL add_value(c%TPARAMS%XD_ROAD(j,l))
END DO
DO l=1,SIZE(c%teb_twalla,2)
  CALL add_value(c%TPARAMS%XD_WALL(j,l))
END DO
CALL add_value(c%teb_inv_l_town_prev(j))
IF(k/=SIZE(values)) ERROR STOP 'Incomplete diagnostic packet'
CONTAINS
SUBROUTINE add_value(value)
REAL(teb_real_kind),INTENT(IN)::value
k=k+1
values(k)=value
END SUBROUTINE add_value
END SUBROUTINE pack

SUBROUTINE write_schema(path,c)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(TEB_BLOCK),INTENT(IN)::c
INTEGER::unit,rc,l
OPEN(NEWUNIT=unit,FILE=TRIM(path),STATUS='REPLACE',ACTION='WRITE',IOSTAT=rc)
IF(rc/=0) ERROR STOP 'Cannot create fields.csv'
WRITE(unit,'(A)') 'name;intent;type'
WRITE(unit,'(A)') 'ntstep;IN;INTEGER'
WRITE(unit,'(A)') 'nvec;IN;INTEGER'
WRITE(unit,'(A)') 'iblock;IN;INTEGER'
WRITE(unit,'(A)') 'dt;IN;REAL'
WRITE(unit,'(A)') 'teb_year;IN;INTEGER'
WRITE(unit,'(A)') 'teb_month;IN;INTEGER'
WRITE(unit,'(A)') 'teb_day;IN;INTEGER'
WRITE(unit,'(A)') 'teb_hour;IN;INTEGER'
WRITE(unit,'(A)') 'teb_min;IN;INTEGER'
WRITE(unit,'(A)') 'teb_sec;IN;INTEGER'
WRITE(unit,'(A)') 'teb_hour_seconds;IN;REAL'
WRITE(unit,'(A)') 'sa_uc;IN;REAL'
WRITE(unit,'(A)') 'lon_teb;IN;REAL'
WRITE(unit,'(A)') 'lat_teb;IN;REAL'
WRITE(unit,'(A)') 'hlev_teb;IN;REAL'
WRITE(unit,'(A)') 'ivstart;IN;INTEGER'
WRITE(unit,'(A)') 'ivend;IN;INTEGER'
WRITE(unit,'(A)') 'u;IN;REAL'
WRITE(unit,'(A)') 'v;IN;REAL'
WRITE(unit,'(A)') 't;IN;REAL'
WRITE(unit,'(A)') 'qv;IN;REAL'
WRITE(unit,'(A)') 'ps;IN;REAL'
WRITE(unit,'(A)') 'teb_rhoa;OUT;REAL'
WRITE(unit,'(A)') 'prr_con;IN;REAL'
WRITE(unit,'(A)') 'prs_con;IN;REAL'
WRITE(unit,'(A)') 'prr_gsp;IN;REAL'
WRITE(unit,'(A)') 'prs_gsp;IN;REAL'
WRITE(unit,'(A)') 'prg_gsp;IN;REAL'
WRITE(unit,'(A)') 'lwd_s;IN;REAL'
WRITE(unit,'(A)') 'swdir_s;IN;REAL'
WRITE(unit,'(A)') 'swdifd_s;IN;REAL'
WRITE(unit,'(A)') 'teb_nroof_layer;IN;INTEGER'
WRITE(unit,'(A)') 'teb_nroad_layer;IN;INTEGER'
WRITE(unit,'(A)') 'teb_nwall_layer;IN;INTEGER'
WRITE(unit,'(A)') 'teb_nfloor_layer;IN;INTEGER'
WRITE(unit,'(A)') 'urb_fr_bld;IN;REAL'
WRITE(unit,'(A)') 'fr_garden;IN;REAL'
WRITE(unit,'(A)') 'urb_h2w;IN;REAL'
WRITE(unit,'(A)') 'urb_h_bld;IN;REAL'
WRITE(unit,'(A)') 'urb_hcap_rd;IN;REAL'
WRITE(unit,'(A)') 'urb_hcap_rf;IN;REAL'
WRITE(unit,'(A)') 'urb_hcap_wl;IN;REAL'
WRITE(unit,'(A)') 'urb_hcon_rd;IN;REAL'
WRITE(unit,'(A)') 'urb_hcon_rf;IN;REAL'
WRITE(unit,'(A)') 'urb_hcon_wl;IN;REAL'
WRITE(unit,'(A)') 'urb_alb_rd_so;IN;REAL'
WRITE(unit,'(A)') 'urb_alb_rf_so;IN;REAL'
WRITE(unit,'(A)') 'urb_alb_wl_so;IN;REAL'
WRITE(unit,'(A)') 'urb_alb_rd_th;IN;REAL'
WRITE(unit,'(A)') 'urb_alb_rf_th;IN;REAL'
WRITE(unit,'(A)') 'urb_alb_wl_th;IN;REAL'
WRITE(unit,'(A)') 'urb_z0_rd;IN;REAL'
WRITE(unit,'(A)') 'urb_z0_rf;IN;REAL'
WRITE(unit,'(A)') 'urb_z0_snow;IN;REAL'
WRITE(unit,'(A)') 'ahf_traffic;IN;REAL'
WRITE(unit,'(A)') 'ahf_industry;IN;REAL'
WRITE(unit,'(A)') 'teb_ti_bld;INOUT;REAL'
DO l=1,SIZE(c%teb_troof,2)
  WRITE(unit,'(A,I0,A)') 'teb_troof[',l,'];INOUT;REAL'
END DO
DO l=1,SIZE(c%teb_troad,2)
  WRITE(unit,'(A,I0,A)') 'teb_troad[',l,'];INOUT;REAL'
END DO
DO l=1,SIZE(c%teb_twalla,2)
  WRITE(unit,'(A,I0,A)') 'teb_twalla[',l,'];INOUT;REAL'
END DO
DO l=1,SIZE(c%teb_twalla,2)
  WRITE(unit,'(A,I0,A)') 'teb_twallb[',l,'];INOUT;REAL'
END DO
WRITE(unit,'(A)') 'teb_tfloor[1];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tfloor[2];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tfloor[3];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tfloor[4];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tfloor[5];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tmass[1];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tmass[2];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tmass[3];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tmass[4];INOUT;REAL'
WRITE(unit,'(A)') 'teb_tmass[5];INOUT;REAL'
WRITE(unit,'(A)') 'teb_qi_bld;INOUT;REAL'
WRITE(unit,'(A)') 'teb_tcanyon;INOUT;REAL'
WRITE(unit,'(A)') 'teb_qcanyon;INOUT;REAL'
WRITE(unit,'(A)') 'teb_ws_roof;INOUT;REAL'
WRITE(unit,'(A)') 'teb_ws_road;INOUT;REAL'
WRITE(unit,'(A)') 'teb_wsnow_roof;INOUT;REAL'
WRITE(unit,'(A)') 'teb_wsnow_road;INOUT;REAL'
WRITE(unit,'(A)') 'teb_tsnow_roof;INOUT;REAL'
WRITE(unit,'(A)') 'teb_tsnow_road;INOUT;REAL'
WRITE(unit,'(A)') 'teb_rsnow_roof;INOUT;REAL'
WRITE(unit,'(A)') 'teb_rsnow_road;INOUT;REAL'
WRITE(unit,'(A)') 'teb_tssnow_roof;INOUT;REAL'
WRITE(unit,'(A)') 'teb_tssnow_road;INOUT;REAL'
WRITE(unit,'(A)') 'teb_asnow_roof;INOUT;REAL'
WRITE(unit,'(A)') 'teb_asnow_road;INOUT;REAL'
WRITE(unit,'(A)') 'teb_esnow_roof;INOUT;REAL'
WRITE(unit,'(A)') 'teb_esnow_road;INOUT;REAL'
WRITE(unit,'(A)') 'teb_twin1;INOUT;REAL'
WRITE(unit,'(A)') 'teb_twin2;INOUT;REAL'
WRITE(unit,'(A)') 'teb_albwin;OUT;REAL'
WRITE(unit,'(A)') 'teb_lbem_ac;IN;LOGICAL'
WRITE(unit,'(A)') 'teb_frac_gz;IN;REAL'
WRITE(unit,'(A)') 'teb_tcool_target;IN;REAL'
WRITE(unit,'(A)') 'teb_theat_target;IN;REAL'
WRITE(unit,'(A)') 'teb_bem_vent;IN;REAL'
WRITE(unit,'(A)') 'teb_bem_inf;IN;REAL'
WRITE(unit,'(A)') 'teb_bem_cop;IN;REAL'
WRITE(unit,'(A)') 'teb_cap_sys_rat;INOUT;REAL'
WRITE(unit,'(A)') 'teb_m_sys_rat;INOUT;REAL'
WRITE(unit,'(A)') 'teb_shad_day;INOUT;LOGICAL'
WRITE(unit,'(A)') 'teb_natvent_night;INOUT;LOGICAL'
WRITE(unit,'(A)') 'teb_lgreenroof;IN;LOGICAL'
WRITE(unit,'(A)') 'teb_frac_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_z0_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_alb_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_emis_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_ts_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_qs_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_shfl_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_lhfl_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_qvfl_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_runoff_gr;IN;REAL'
WRITE(unit,'(A)') 'teb_lgarden;IN;LOGICAL'
WRITE(unit,'(A)') 'teb_z0_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_alb_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_emis_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_ts_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_qs_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_shfl_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_lhfl_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_qvfl_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_tch_gd;OUT;REAL'
WRITE(unit,'(A)') 'teb_tcm_gd;INOUT;REAL'
WRITE(unit,'(A)') 'teb_runoff_gd;IN;REAL'
WRITE(unit,'(A)') 'teb_fai[1];IN;REAL'
WRITE(unit,'(A)') 'teb_fai[2];IN;REAL'
WRITE(unit,'(A)') 'teb_fai[3];IN;REAL'
WRITE(unit,'(A)') 'teb_fai[4];IN;REAL'
WRITE(unit,'(A)') 'teb_fai[5];IN;REAL'
WRITE(unit,'(A)') 'teb_fai[6];IN;REAL'
WRITE(unit,'(A)') 'teb_fai[7];IN;REAL'
WRITE(unit,'(A)') 'teb_fai[8];IN;REAL'
WRITE(unit,'(A)') 'teb_road_dir;IN;REAL'
WRITE(unit,'(A)') 'teb_zresidential;IN;REAL'
WRITE(unit,'(A)') 'teb_dt_res;IN;REAL'
WRITE(unit,'(A)') 'teb_dt_off;IN;REAL'
WRITE(unit,'(A)') 'teb_cap_sys_heat;IN;REAL'
WRITE(unit,'(A)') 'teb_lsolar_panel;IN;LOGICAL'
WRITE(unit,'(A)') 'teb_fr_panel;IN;REAL'
WRITE(unit,'(A)') 'teb_lroad_irrig;IN;LOGICAL'
WRITE(unit,'(A)') 'teb_rd_irrig_start_m;IN;REAL'
WRITE(unit,'(A)') 'teb_rd_irrig_end_m;IN;REAL'
WRITE(unit,'(A)') 'teb_rd_irrig_start_h;IN;REAL'
WRITE(unit,'(A)') 'teb_rd_irrig_end_h;IN;REAL'
WRITE(unit,'(A)') 'teb_rd_irrig_sum;IN;REAL'
WRITE(unit,'(A)') 'teb_utc_hour;IN;INTEGER'
WRITE(unit,'(A)') 'teb_lshade;IN;LOGICAL'
WRITE(unit,'(A)') 'urb_z0_o_z0h_gdn;IN;REAL'
WRITE(unit,'(A)') 'urb_z0_o_z0h_grf;IN;REAL'
WRITE(unit,'(A)') 'teb_lcbs_scheme;IN;LOGICAL'
WRITE(unit,'(A)') 'teb_tau_hw_thresh;IN;REAL'
WRITE(unit,'(A)') 'teb_tau_hw_width;IN;REAL'
WRITE(unit,'(A)') 'teb_wind_canyon;OUT;REAL'
WRITE(unit,'(A)') 'teb_u_can_ped;OUT;REAL'
WRITE(unit,'(A)') 'teb_u_can_10m;OUT;REAL'
WRITE(unit,'(A)') 'teb_sobs;OUT;REAL'
WRITE(unit,'(A)') 'teb_thbs;OUT;REAL'
WRITE(unit,'(A)') 'teb_runoff_road;OUT;REAL'
WRITE(unit,'(A)') 'teb_runoff_roof;OUT;REAL'
WRITE(unit,'(A)') 'teb_ustar_town;INOUT;REAL'
WRITE(unit,'(A)') 'teb_cd_greenroof_atm;INOUT;REAL'
DO l=1,SIZE(c%teb_troad,2)
  WRITE(unit,'(A,I0,A)') 'teb_troad_before[',l,'];OUT;REAL'
END DO
WRITE(unit,'(A)') 'teb_ucanyon;OUT;REAL'
WRITE(unit,'(A)') 'teb_vcanyon;OUT;REAL'
WRITE(unit,'(A)') 'teb_tsroof;OUT;REAL'
WRITE(unit,'(A)') 'teb_tswalla;OUT;REAL'
WRITE(unit,'(A)') 'teb_tswallb;OUT;REAL'
WRITE(unit,'(A)') 'teb_shfl;OUT;REAL'
WRITE(unit,'(A)') 'teb_lhfl;OUT;REAL'
WRITE(unit,'(A)') 'teb_qvfl;OUT;REAL'
WRITE(unit,'(A)') 'teb_tstown_s;OUT;REAL'
WRITE(unit,'(A)') 'teb_qstown_s;OUT;REAL'
WRITE(unit,'(A)') 'teb_wstown;OUT;REAL'
WRITE(unit,'(A)') 'teb_runoff_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_tssnow_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_wsnow_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_rsnow_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_frsnow;OUT;REAL'
WRITE(unit,'(A)') 'teb_hsnow_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_tch_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_shfl_snow;OUT;REAL'
WRITE(unit,'(A)') 'teb_lhfl_snow;OUT;REAL'
WRITE(unit,'(A)') 'teb_snow_melt;OUT;REAL'
WRITE(unit,'(A)') 'teb_alb_so;OUT;REAL'
WRITE(unit,'(A)') 'teb_emis_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_hwaste;OUT;REAL'
WRITE(unit,'(A)') 'teb_hvac_cool;OUT;REAL'
WRITE(unit,'(A)') 'teb_hvac_heat;OUT;REAL'
WRITE(unit,'(A)') 'teb_dqs_town;OUT;REAL'
WRITE(unit,'(A)') 'teb_gflux;OUT;REAL'
WRITE(unit,'(A)') 'teb_shfl_rf;OUT;REAL'
WRITE(unit,'(A)') 'teb_shfl_rd;OUT;REAL'
WRITE(unit,'(A)') 'teb_shfl_wl;OUT;REAL'
WRITE(unit,'(A)') 'teb_ac_rf;OUT;REAL'
WRITE(unit,'(A)') 'teb_ac_rd;OUT;REAL'
WRITE(unit,'(A)') 'teb_ac_wl;OUT;REAL'
WRITE(unit,'(A)') 'teb_ac_top;OUT;REAL'
WRITE(unit,'(A)') 'teb_tch_rf;OUT;REAL'
WRITE(unit,'(A)') 'teb_tch_rd;OUT;REAL'
WRITE(unit,'(A)') 'teb_tch_wl;OUT;REAL'
WRITE(unit,'(A)') 'teb_tch_top;OUT;REAL'
WRITE(unit,'(A)') 'teb_wind_top;OUT;REAL'
WRITE(unit,'(A)') 'teb_cd_garden_atm;OUT;REAL'
WRITE(unit,'(A)') 'teb_ch_garden_atm;OUT;REAL'
WRITE(unit,'(A)') 'ahf_traffic_now;OUT;REAL'
DO l=1,SIZE(c%teb_troof,2)
  WRITE(unit,'(A,I0,A)') 'urb_d_rf[',l,'];IN;REAL'
END DO
DO l=1,SIZE(c%teb_troad,2)
  WRITE(unit,'(A,I0,A)') 'urb_d_rd[',l,'];IN;REAL'
END DO
DO l=1,SIZE(c%teb_twalla,2)
  WRITE(unit,'(A,I0,A)') 'urb_d_wl[',l,'];IN;REAL'
END DO
WRITE(unit,'(A)') 'teb_inv_l_town_prev;INOUT;REAL'
CLOSE(unit)
END SUBROUTINE
SUBROUTINE sanitize_outputs(c,ids,cfg)
TYPE(TEB_BLOCK),INTENT(INOUT)::c
INTEGER,INTENT(IN)::ids(:)
TYPE(BLOCK_CONFIG),INTENT(IN)::cfg
INTEGER::j
DO j=1,c%nvec
  IF(active(c,j)) CYCLE
  c%rho(j)=XUNDEF
  c%teb_albwin(j)=XUNDEF
  c%teb_tch_gd(j)=XUNDEF
  c%teb_wind_canyon(j)=XUNDEF
  c%teb_u_can_ped(j)=XUNDEF
  c%teb_u_can_10m(j)=XUNDEF
  c%teb_sobs(j)=XUNDEF
  c%teb_thbs(j)=XUNDEF
  c%teb_runoff_road(j)=XUNDEF
  c%teb_runoff_roof(j)=XUNDEF
  c%teb_troad_before(j,:)=XUNDEF
  c%teb_ucanyon(j)=XUNDEF
  c%teb_vcanyon(j)=XUNDEF
  c%teb_tsroof(j)=XUNDEF
  c%teb_tswalla(j)=XUNDEF
  c%teb_tswallb(j)=XUNDEF
  c%teb_shfl(j)=XUNDEF
  c%teb_lhfl(j)=XUNDEF
  c%teb_qvfl(j)=XUNDEF
  c%teb_tstown_s(j)=XUNDEF
  c%teb_qstown_s(j)=XUNDEF
  c%teb_wstown(j)=XUNDEF
  c%teb_runoff_town(j)=XUNDEF
  c%teb_tssnow_town(j)=XUNDEF
  c%teb_wsnow_town(j)=XUNDEF
  c%teb_rsnow_town(j)=XUNDEF
  c%teb_frsnow(j)=XUNDEF
  c%teb_hsnow_town(j)=XUNDEF
  c%teb_tch_town(j)=XUNDEF
  c%teb_shfl_snow(j)=XUNDEF
  c%teb_lhfl_snow(j)=XUNDEF
  c%teb_snow_melt(j)=XUNDEF
  c%teb_alb_so(j)=XUNDEF
  c%teb_emis_town(j)=XUNDEF
  c%teb_hwaste(j)=XUNDEF
  c%teb_hvac_cool(j)=XUNDEF
  c%teb_hvac_heat(j)=XUNDEF
  c%teb_dqs_town(j)=XUNDEF
  c%teb_gflux(j)=XUNDEF
  c%teb_shfl_rf(j)=XUNDEF
  c%teb_shfl_rd(j)=XUNDEF
  c%teb_shfl_wl(j)=XUNDEF
  c%teb_ac_rf(j)=XUNDEF
  c%teb_ac_rd(j)=XUNDEF
  c%teb_ac_wl(j)=XUNDEF
  c%teb_ac_top(j)=XUNDEF
  c%teb_tch_rf(j)=XUNDEF
  c%teb_tch_rd(j)=XUNDEF
  c%teb_tch_wl(j)=XUNDEF
  c%teb_tch_top(j)=XUNDEF
  c%teb_wind_top(j)=XUNDEF
  c%teb_cd_garden_atm(j)=XUNDEF
  c%teb_ch_garden_atm(j)=XUNDEF
  c%ahf_traffic_now(j)=XUNDEF
END DO
END SUBROUTINE
SUBROUTINE write_packet(unit,c,topts,bopts,town_specs)
CHARACTER(LEN=16), INTENT(IN) :: town_specs(2)
INTEGER,INTENT(IN)::unit
TYPE(TEB_BLOCK),INTENT(IN)::c
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
TYPE(BEM_OPTIONS_t),INTENT(IN)::bopts
INTEGER :: ihms(3)  ! UTC hour, minute and whole second in checkpoint order

ihms=TEB_TIME_HMS(c%FORC_IN%TTIME)
WRITE(unit) c%ntstep
WRITE(unit) c%nvec
WRITE(unit) c%iblock
WRITE(unit) c%dt
WRITE(unit) c%FORC_IN%TTIME%TDATE%YEAR
WRITE(unit) c%FORC_IN%TTIME%TDATE%MONTH
WRITE(unit) c%FORC_IN%TTIME%TDATE%DAY
WRITE(unit) ihms
WRITE(unit) c%FORC_IN%TTIME%TIME
WRITE(unit) c%sa_uc
WRITE(unit) c%FORC_IN%XLON
WRITE(unit) c%FORC_IN%XLAT
WRITE(unit) c%FORC_IN%XZREF
WRITE(unit) c%ivstart
WRITE(unit) c%ivend
WRITE(unit) c%FORC_IN%XU
WRITE(unit) c%FORC_IN%XV
WRITE(unit) c%FORC_IN%XTA
WRITE(unit) c%FORC_IN%XQA
WRITE(unit) c%FORC_IN%XPS
WRITE(unit) c%rho
WRITE(unit) c%FORC_IN%XRAIN
WRITE(unit) c%FORC_IN%XSNOW
WRITE(unit) c%prr_gsp
WRITE(unit) c%prs_gsp
WRITE(unit) c%prg_gsp
WRITE(unit) c%FORC_IN%XLW
WRITE(unit) c%FORC_IN%XDIR_SW(:,1)
WRITE(unit) c%FORC_IN%XSCA_SW(:,1)
WRITE(unit) SIZE(c%teb_troof,2)
WRITE(unit) SIZE(c%teb_troad,2)
WRITE(unit) SIZE(c%teb_twalla,2)
WRITE(unit) SIZE(c%teb_tfloor,2)
WRITE(unit) c%TPARAMS%XD_ROOF
WRITE(unit) c%TPARAMS%XD_ROAD
WRITE(unit) c%TPARAMS%XD_WALL
WRITE(unit) c%TPARAMS%XBLD
WRITE(unit) c%TPARAMS%XGARDEN
WRITE(unit) c%TPARAMS%XCAN_HW_RATIO
WRITE(unit) c%TPARAMS%XBLD_HEIGHT
WRITE(unit) c%TPARAMS%XHC_ROAD
WRITE(unit) c%TPARAMS%XHC_ROOF
WRITE(unit) c%TPARAMS%XHC_WALL
WRITE(unit) c%TPARAMS%XTC_ROAD
WRITE(unit) c%TPARAMS%XTC_ROOF
WRITE(unit) c%TPARAMS%XTC_WALL
WRITE(unit) c%TPARAMS%XALB_ROAD
WRITE(unit) c%TPARAMS%XALB_ROOF
WRITE(unit) c%TPARAMS%XALB_WALL
WRITE(unit) c%urb_alb_rd_th
WRITE(unit) c%urb_alb_rf_th
WRITE(unit) c%urb_alb_wl_th
WRITE(unit) c%TPARAMS%XZ0_ROAD,c%TPARAMS%XZ0_ROOF,c%TPARAMS%XZ0_SNOW
WRITE(unit) c%TPARAMS%XH_TRAFFIC_MEAN
WRITE(unit) c%TPARAMS%XH_INDUSTRY
WRITE(unit) c%teb_ti_bld
WRITE(unit) c%teb_troof
WRITE(unit) c%teb_troad
WRITE(unit) c%teb_twalla
WRITE(unit) c%teb_twallb
WRITE(unit) c%teb_tfloor
WRITE(unit) c%teb_tmass
WRITE(unit) c%teb_qi_bld
WRITE(unit) c%teb_tcanyon
WRITE(unit) c%teb_qcanyon
WRITE(unit) c%teb_ws_roof
WRITE(unit) c%teb_ws_road
WRITE(unit) c%teb_wsnow_roof
WRITE(unit) c%teb_wsnow_road
WRITE(unit) c%teb_tsnow_roof
WRITE(unit) c%teb_tsnow_road
WRITE(unit) c%teb_rsnow_roof
WRITE(unit) c%teb_rsnow_road
WRITE(unit) c%teb_tssnow_roof
WRITE(unit) c%teb_tssnow_road
WRITE(unit) c%teb_asnow_roof
WRITE(unit) c%teb_asnow_road
WRITE(unit) c%teb_esnow_roof
WRITE(unit) c%teb_esnow_road
WRITE(unit) c%teb_twin1
WRITE(unit) c%teb_twin2
WRITE(unit) c%teb_albwin
WRITE(unit) topts%CBEM
WRITE(unit) bopts%LBEM_AC
WRITE(unit) bopts%CNATVENT
WRITE(unit) bopts%CCOOL_COIL
WRITE(unit) bopts%CHEAT_COIL
WRITE(unit) c%BPARAMS%XGR
WRITE(unit) c%BPARAMS%XTCOOL_TARGET
WRITE(unit) c%BPARAMS%XTHEAT_TARGET
WRITE(unit) c%BPARAMS%XV_VENT
WRITE(unit) c%BPARAMS%XINF
WRITE(unit) c%BPARAMS%XCOP_RAT
WRITE(unit) c%teb_cap_sys_rat
WRITE(unit) c%teb_m_sys_rat
WRITE(unit) c%teb_shad_day
WRITE(unit) c%teb_natvent_night
WRITE(unit) topts%LGREENROOF
WRITE(unit) c%TPARAMS%XGREENROOF
WRITE(unit) c%teb_z0_gr
WRITE(unit) c%teb_alb_gr
WRITE(unit) c%teb_emis_gr
WRITE(unit) c%teb_ts_gr
WRITE(unit) c%teb_qs_gr
WRITE(unit) c%teb_shfl_gr
WRITE(unit) c%teb_lhfl_gr
WRITE(unit) c%teb_qvfl_gr
WRITE(unit) c%teb_runoff_gr
WRITE(unit) topts%LGARDEN
WRITE(unit) c%teb_z0_gd
WRITE(unit) c%teb_alb_gd
WRITE(unit) c%teb_emis_gd
WRITE(unit) c%teb_ts_gd
WRITE(unit) c%teb_qs_gd
WRITE(unit) c%teb_shfl_gd
WRITE(unit) c%teb_lhfl_gd
WRITE(unit) c%teb_qvfl_gd
WRITE(unit) c%teb_tch_gd
WRITE(unit) c%teb_tcm_gd
WRITE(unit) c%teb_runoff_gd
WRITE(unit) topts%CTYPE_WIND
WRITE(unit) c%TPARAMS%XFAI
WRITE(unit) topts%CTYPE_GARDEN
WRITE(unit) topts%CTYPE_GREENROOF
WRITE(unit) topts%CROAD_DIR
WRITE(unit) topts%CWALL_OPT
WRITE(unit) c%TPARAMS%XROAD_DIR
WRITE(unit) c%TPARAMS%XRESIDENTIAL
WRITE(unit) c%TPARAMS%XDT_RES
WRITE(unit) c%TPARAMS%XDT_OFF
WRITE(unit) c%BPARAMS%XCAP_SYS_HEAT
WRITE(unit) topts%LSOLAR_PANEL
WRITE(unit) c%TPARAMS%XFRAC_PANEL
WRITE(unit) topts%LROAD_IRRIG
WRITE(unit) c%TPARAMS%XRD_START_MONTH
WRITE(unit) c%TPARAMS%XRD_END_MONTH
WRITE(unit) c%TPARAMS%XRD_START_HOUR
WRITE(unit) c%TPARAMS%XRD_END_HOUR
WRITE(unit) c%TPARAMS%XRD_24H_IRRIG
! The offline namelist and all checkpoint versions use one UTC offset.
WRITE(unit) c%TPARAMS%NUTC_HOUR(1)
WRITE(unit) bopts%LSHADE
WRITE(unit) town_specs
! Retain the scalar slots in checkpoint v2. The lists come from the namelist.
WRITE(unit) c%teb_z0_o_z0h_gd(1)
WRITE(unit) c%teb_z0_o_z0h_gr(1)
WRITE(unit) topts%LCBS_SCHEME
WRITE(unit) topts%XTAU_HW_THRESH
WRITE(unit) topts%XTAU_HW_WIDTH
WRITE(unit) c%teb_wind_canyon
WRITE(unit) c%teb_u_can_ped
WRITE(unit) c%teb_u_can_10m
WRITE(unit) c%teb_sobs
WRITE(unit) c%teb_thbs
WRITE(unit) c%teb_runoff_road
WRITE(unit) c%teb_runoff_roof
WRITE(unit) c%teb_ustar_town
WRITE(unit) c%teb_cd_greenroof_atm
WRITE(unit) c%teb_troad_before
WRITE(unit) c%teb_ucanyon
WRITE(unit) c%teb_vcanyon
WRITE(unit) c%teb_tsroof
WRITE(unit) c%teb_tswalla
WRITE(unit) c%teb_tswallb
WRITE(unit) c%teb_shfl
WRITE(unit) c%teb_lhfl
WRITE(unit) c%teb_qvfl
WRITE(unit) c%teb_tstown_s
WRITE(unit) c%teb_qstown_s
WRITE(unit) c%teb_wstown
WRITE(unit) c%teb_runoff_town
WRITE(unit) c%teb_tssnow_town
WRITE(unit) c%teb_wsnow_town
WRITE(unit) c%teb_rsnow_town
WRITE(unit) c%teb_frsnow
WRITE(unit) c%teb_hsnow_town
WRITE(unit) c%teb_tch_town
WRITE(unit) c%teb_shfl_snow
WRITE(unit) c%teb_lhfl_snow
WRITE(unit) c%teb_snow_melt
WRITE(unit) c%teb_alb_so
WRITE(unit) c%teb_emis_town
WRITE(unit) c%teb_hwaste
WRITE(unit) c%teb_hvac_cool
WRITE(unit) c%teb_hvac_heat
WRITE(unit) c%teb_dqs_town
WRITE(unit) c%teb_gflux
WRITE(unit) c%teb_shfl_rf
WRITE(unit) c%teb_shfl_rd
WRITE(unit) c%teb_shfl_wl
WRITE(unit) c%teb_ac_rf
WRITE(unit) c%teb_ac_rd
WRITE(unit) c%teb_ac_wl
WRITE(unit) c%teb_ac_top
WRITE(unit) c%teb_tch_rf
WRITE(unit) c%teb_tch_rd
WRITE(unit) c%teb_tch_wl
WRITE(unit) c%teb_tch_top
WRITE(unit) c%teb_wind_top
WRITE(unit) c%teb_cd_garden_atm
WRITE(unit) c%teb_ch_garden_atm
WRITE(unit) c%ahf_traffic_now
WRITE(unit) c%emu_tau
WRITE(unit) c%emu_pcd_can
WRITE(unit) c%emu_pcd_atm
WRITE(unit) c%emu_pch_can
WRITE(unit) c%emu_pch_atm
WRITE(unit) c%emu_v_can
WRITE(unit) c%emu_v_atm
WRITE(unit) c%emu_ca_can
WRITE(unit) c%emu_ca_atm
WRITE(unit) c%emu_ca_eff
WRITE(unit) c%emu_v_star
WRITE(unit) c%emu_t_star
WRITE(unit) c%emu_q_star
WRITE(unit) c%emu_ch_eff
WRITE(unit) c%emu_cd_eff
WRITE(unit) c%emu_ch_naive
WRITE(unit) c%emu_psw
WRITE(unit) c%emu_plw
WRITE(unit) c%emu_ts
WRITE(unit) c%emu_rn
WRITE(unit) c%emu_h
WRITE(unit) c%emu_le
WRITE(unit) c%emu_evap
WRITE(unit) c%emu_qsat
WRITE(unit) c%emu_pac
WRITE(unit) c%emu_puw
WRITE(unit) c%emu_gflux
WRITE(unit) c%emu_sfco2
WRITE(unit) c%emu_runoff
WRITE(unit) c%emu_drain
WRITE(unit) c%emu_irrig
WRITE(unit) c%emu_gr_pcd
WRITE(unit) c%emu_gr_pch
WRITE(unit) c%emu_gr_v
WRITE(unit) c%emu_gr_t
WRITE(unit) c%emu_gr_q
WRITE(unit) c%emu_gr_ca
WRITE(unit) c%emu_gr_cd
WRITE(unit) c%emu_gr_ch
WRITE(unit) c%emu_gr_psw
WRITE(unit) c%emu_gr_plw
WRITE(unit) c%emu_gr_ts
WRITE(unit) c%emu_gr_rn
WRITE(unit) c%emu_gr_h
WRITE(unit) c%emu_gr_le
WRITE(unit) c%emu_gr_evap
WRITE(unit) c%emu_gr_qsat
WRITE(unit) c%emu_gr_pac
WRITE(unit) c%emu_gr_puw
WRITE(unit) c%emu_gr_gflux
WRITE(unit) c%emu_gr_sfco2
WRITE(unit) c%emu_gr_runoff
WRITE(unit) c%emu_gr_drain
WRITE(unit) c%emu_gr_irrig
WRITE(unit) c%runoff_road_acc
WRITE(unit) c%runoff_roof_acc
WRITE(unit) c%output_count
WRITE(unit) c%teb_inv_l_town_prev
END SUBROUTINE
SUBROUTINE read_packet(unit,c,version)
INTEGER,INTENT(IN)::unit
TYPE(TEB_BLOCK),INTENT(INOUT)::c
INTEGER(INT32),INTENT(IN)::version
! Consume the historical option slots. The namelist checked by load_checkpoint
! is the source of the run's TEB/BEM options.
TYPE(TEB_OPTIONS_t)::saved_topts
TYPE(BEM_OPTIONS_t)::saved_bopts
CHARACTER(LEN=16) :: saved_town_specs(2)
INTEGER :: saved_hms(3)  ! Consume the three integer slots. TTIME retains the exact seconds.
INTEGER::rc
LOGICAL::has_material_profiles
LOGICAL :: legacy_external_roof  ! Discard the redundant flag in versions 4-8
INTEGER :: layers(4) ! Saved roof, road, wall and floor dimensions in checkpoint order
has_material_profiles=version>=6
READ(unit,IOSTAT=rc) c%ntstep
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%nvec
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%iblock
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%dt
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%TTIME%TDATE%YEAR
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%TTIME%TDATE%MONTH
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%TTIME%TDATE%DAY
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_hms
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%TTIME%TIME
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%sa_uc
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XLON
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XLAT
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XZREF
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%ivstart
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%ivend
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XU
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XV
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XTA
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XQA
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XPS
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%rho
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XRAIN
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XSNOW
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%prr_gsp
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%prs_gsp
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%prg_gsp
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XLW
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XDIR_SW(:,1)
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%FORC_IN%XSCA_SW(:,1)
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) layers
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
IF(ANY(layers/=[SIZE(c%teb_troof,2),SIZE(c%teb_troad,2),SIZE(c%teb_twalla,2),SIZE(c%teb_tfloor,2)])) &
  ERROR STOP 'Checkpoint layer mismatch'
CALL read_layer_depth(unit,c%TPARAMS%XD_ROOF,version)
CALL read_layer_depth(unit,c%TPARAMS%XD_ROAD,version)
CALL read_layer_depth(unit,c%TPARAMS%XD_WALL,version)
READ(unit,IOSTAT=rc) c%TPARAMS%XBLD
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XGARDEN
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XCAN_HW_RATIO
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XBLD_HEIGHT
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
CALL read_material_profile(unit,c%TPARAMS%XHC_ROAD,has_material_profiles)
CALL read_material_profile(unit,c%TPARAMS%XHC_ROOF,has_material_profiles)
CALL read_material_profile(unit,c%TPARAMS%XHC_WALL,has_material_profiles)
CALL read_material_profile(unit,c%TPARAMS%XTC_ROAD,has_material_profiles)
CALL read_material_profile(unit,c%TPARAMS%XTC_ROOF,has_material_profiles)
CALL read_material_profile(unit,c%TPARAMS%XTC_WALL,has_material_profiles)
READ(unit,IOSTAT=rc) c%TPARAMS%XALB_ROAD
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XALB_ROOF
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XALB_WALL
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%urb_alb_rd_th
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%urb_alb_rf_th
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%urb_alb_wl_th
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
CALL TEB_SET_EMISSIVITY(c%TPARAMS,c%urb_alb_rf_th,c%urb_alb_rd_th,c%urb_alb_wl_th)
IF (version>=7) THEN
  READ(unit,IOSTAT=rc) c%TPARAMS%XZ0_ROAD,c%TPARAMS%XZ0_ROOF,c%TPARAMS%XZ0_SNOW
  IF(rc/=0) ERROR STOP 'Incomplete checkpoint surface roughness'
END IF
READ(unit,IOSTAT=rc) c%TPARAMS%XH_TRAFFIC_MEAN
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XH_INDUSTRY
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ti_bld
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_troof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_troad
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_twalla
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_twallb
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tfloor
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tmass
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qi_bld
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tcanyon
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qcanyon
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ws_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ws_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_wsnow_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_wsnow_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tsnow_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tsnow_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_rsnow_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_rsnow_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tssnow_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tssnow_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_asnow_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_asnow_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_esnow_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_esnow_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_twin1
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_twin2
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_albwin
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%CBEM
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_bopts%LBEM_AC
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_bopts%CNATVENT
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_bopts%CCOOL_COIL
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_bopts%CHEAT_COIL
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%BPARAMS%XGR
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%BPARAMS%XTCOOL_TARGET
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%BPARAMS%XTHEAT_TARGET
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%BPARAMS%XV_VENT
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%BPARAMS%XINF
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%BPARAMS%XCOP_RAT
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_cap_sys_rat
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_m_sys_rat
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shad_day
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_natvent_night
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%LGREENROOF
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XGREENROOF
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_z0_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_alb_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_emis_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ts_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qs_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shfl_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_lhfl_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qvfl_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_runoff_gr
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%LGARDEN
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_z0_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_alb_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_emis_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ts_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qs_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shfl_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_lhfl_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qvfl_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tch_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tcm_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_runoff_gd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%CTYPE_WIND
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XFAI
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%CTYPE_GARDEN
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%CTYPE_GREENROOF
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
IF (version<9) THEN
  READ(unit,IOSTAT=rc) legacy_external_roof
  IF(rc/=0) ERROR STOP "Incomplete checkpoint"
END IF
READ(unit,IOSTAT=rc) saved_topts%CROAD_DIR
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%CWALL_OPT
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XROAD_DIR
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XRESIDENTIAL
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XDT_RES
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XDT_OFF
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%BPARAMS%XCAP_SYS_HEAT
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%LSOLAR_PANEL
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XFRAC_PANEL
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%LROAD_IRRIG
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XRD_START_MONTH
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XRD_END_MONTH
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XRD_START_HOUR
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XRD_END_HOUR
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%XRD_24H_IRRIG
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%TPARAMS%NUTC_HOUR(1)
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
c%TPARAMS%NUTC_HOUR(:)=c%TPARAMS%NUTC_HOUR(1)
READ(unit,IOSTAT=rc) saved_bopts%LSHADE
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_town_specs
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_z0_o_z0h_gd(1)
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_z0_o_z0h_gr(1)
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%LCBS_SCHEME
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%XTAU_HW_THRESH
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) saved_topts%XTAU_HW_WIDTH
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_wind_canyon
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_u_can_ped
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_u_can_10m
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_sobs
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_thbs
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_runoff_road
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_runoff_roof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ustar_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_cd_greenroof_atm
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_troad_before
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ucanyon
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_vcanyon
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tsroof
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tswalla
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tswallb
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shfl
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_lhfl
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qvfl
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tstown_s
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_qstown_s
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_wstown
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_runoff_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tssnow_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_wsnow_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_rsnow_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_frsnow
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_hsnow_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tch_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shfl_snow
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_lhfl_snow
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_snow_melt
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_alb_so
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_emis_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_hwaste
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_hvac_cool
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_hvac_heat
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_dqs_town
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_gflux
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shfl_rf
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shfl_rd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_shfl_wl
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ac_rf
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ac_rd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ac_wl
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ac_top
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tch_rf
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tch_rd
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tch_wl
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_tch_top
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_wind_top
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_cd_garden_atm
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%teb_ch_garden_atm
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%ahf_traffic_now
IF(rc/=0) ERROR STOP "Incomplete checkpoint"
READ(unit,IOSTAT=rc) c%emu_tau
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_pcd_can
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_pcd_atm
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_pch_can
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_pch_atm
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_v_can
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_v_atm
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_ca_can
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_ca_atm
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_ca_eff
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_v_star
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_t_star
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_q_star
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_ch_eff
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_cd_eff
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_ch_naive
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_psw
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_plw
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_ts
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_rn
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_h
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_le
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_evap
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_qsat
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_pac
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_puw
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gflux
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_sfco2
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_runoff
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_drain
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_irrig
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_pcd
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_pch
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_v
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_t
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_q
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_ca
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_cd
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_ch
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_psw
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_plw
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_ts
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_rn
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_h
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_le
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_evap
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_qsat
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_pac
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_puw
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_gflux
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_sfco2
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_runoff
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_drain
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%emu_gr_irrig
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%runoff_road_acc
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%runoff_roof_acc
IF(rc/=0) ERROR STOP 'Truncated output state'
READ(unit,IOSTAT=rc) c%output_count
IF(rc/=0) ERROR STOP 'Truncated output count'
IF (version>=5) THEN
  READ(unit,IOSTAT=rc) c%teb_inv_l_town_prev
  IF (rc/=0) ERROR STOP 'Truncated town stability history'
ELSE
  c%teb_inv_l_town_prev=0.
END IF
END SUBROUTINE
SUBROUTINE read_layer_depth(unit,depth,version)
INTEGER,INTENT(IN)::unit
REAL(teb_real_kind),INTENT(OUT)::depth(:,:)
INTEGER(INT32),INTENT(IN)::version
INTEGER::rc
IF(version>=8) THEN
  READ(unit,IOSTAT=rc) depth
ELSE
  READ(unit,IOSTAT=rc) depth(1,:)
  IF(rc==0) depth=SPREAD(depth(1,:),1,SIZE(depth,1))
END IF
IF(rc/=0) ERROR STOP 'Incomplete layer depths'
END SUBROUTINE read_layer_depth

SUBROUTINE read_material_profile(unit,profile,has_material_profiles)
INTEGER,INTENT(IN)::unit
REAL(teb_real_kind),INTENT(OUT)::profile(:,:)
LOGICAL,INTENT(IN)::has_material_profiles
INTEGER::rc
IF(has_material_profiles) THEN
  READ(unit,IOSTAT=rc) profile
ELSE
  ! Older checkpoints carry the current scalar, including test perturbations.
  READ(unit,IOSTAT=rc) profile(:,1)
  IF(rc==0) profile=SPREAD(profile(:,1),2,SIZE(profile,2))
END IF
IF(rc/=0) ERROR STOP 'Incomplete checkpoint material profile'
END SUBROUTINE read_material_profile

LOGICAL FUNCTION same_config(a,b)
TYPE(BLOCK_CONFIG),INTENT(IN)::a,b
same_config=( (a%nvec==b%nvec) &
  .AND. (a%nblocks==b%nblocks) &
  .AND. (a%nsteps==b%nsteps) &
  .AND. (a%source_nvec==b%source_nvec) &
  .AND. (a%sample_column==b%sample_column) &
  .AND. (a%ivstart==b%ivstart) &
  .AND. (a%ivend==b%ivend) &
  .AND. (a%mask_stride==b%mask_stride) &
  .AND. (a%perturb_column==b%perturb_column) &
  .AND. (a%from_step==b%from_step) &
  .AND. (a%permute_step==b%permute_step) &
  .AND. (a%dt==b%dt) &
  .AND. (a%factor==b%factor) &
  .AND. (a%delta==b%delta) &
  .AND. (a%year==b%year) &
  .AND. (a%month==b%month) &
  .AND. (a%day==b%day) &
  .AND. (a%hour==b%hour) &
  .AND. (a%minute==b%minute) &
  .AND. (a%lon==b%lon) &
  .AND. (a%lat==b%lat) &
  .AND. (a%height==b%height) &
  .AND. (a%profile==b%profile) &
  .AND. (a%scenario==b%scenario) &
  .AND. (a%layout==b%layout) &
  .AND. (a%parameter==b%parameter) &
  .AND. (a%forcing_source==b%forcing_source) &
  .AND. (a%forcing_nml==b%forcing_nml) &
  .AND. (a%test_fault==b%test_fault) &
  .AND. (a%reverse .EQV. b%reverse) &
  .AND. (a%fresh_work .EQV. b%fresh_work) &
  .AND. a%parameter_signature==b%parameter_signature &
  .AND. (a%write_emu .EQV. b%write_emu) &
  .AND. (a%write_runoff .EQV. b%write_runoff) )
END FUNCTION
SUBROUTINE config_echo(path,c,write_output)
LOGICAL, INTENT(IN) :: write_output ! Main CSV flag for the configuration echo
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(BLOCK_CONFIG),INTENT(IN)::c
INTEGER::unit,rc
OPEN(NEWUNIT=unit,FILE=TRIM(path),STATUS='REPLACE',ACTION='WRITE',IOSTAT=rc)
IF(rc/=0) ERROR STOP 'Cannot create configuration echo'
WRITE(unit,'(A,I0)') 'nvec=',c%nvec
WRITE(unit,'(A,I0)') 'nblocks=',c%nblocks
WRITE(unit,'(A,I0)') 'nsteps=',c%nsteps
WRITE(unit,'(A,I0)') 'source_nvec=',c%source_nvec
WRITE(unit,'(A,I0)') 'sample_column=',c%sample_column
WRITE(unit,'(A,I0)') 'ivstart=',c%ivstart
WRITE(unit,'(A,I0)') 'ivend=',c%ivend
WRITE(unit,'(A,I0)') 'mask_stride=',c%mask_stride
WRITE(unit,'(A,I0)') 'perturb_column=',c%perturb_column
WRITE(unit,'(A,I0)') 'from_step=',c%from_step
WRITE(unit,'(A,I0)') 'permute_step=',c%permute_step
WRITE(unit,'(A,I0)') 'stop_after=',c%stop_after
WRITE(unit,'(A,ES26.17E3)') 'dt=',c%dt
WRITE(unit,'(A,ES26.17E3)') 'factor=',c%factor
WRITE(unit,'(A,ES26.17E3)') 'delta=',c%delta
WRITE(unit,'(A,I0)') 'year=',c%year
WRITE(unit,'(A,I0)') 'month=',c%month
WRITE(unit,'(A,I0)') 'day=',c%day
WRITE(unit,'(A,I0)') 'hour=',c%hour
WRITE(unit,'(A,I0)') 'minute=',c%minute
WRITE(unit,'(A,ES26.17E3)') 'lon=',c%lon
WRITE(unit,'(A,ES26.17E3)') 'lat=',c%lat
WRITE(unit,'(A,ES26.17E3)') 'height=',c%height
WRITE(unit,'(A,A)') 'profile=',c%profile
WRITE(unit,'(A,A)') 'scenario=',c%scenario
WRITE(unit,'(A,A)') 'layout=',c%layout
WRITE(unit,'(A,A)') 'parameter=',c%parameter
WRITE(unit,'(A,A)') 'forcing_source=',c%forcing_source
WRITE(unit,'(A,A)') 'forcing_nml=',c%forcing_nml
WRITE(unit,'(A,A)') 'checkpoint_file=',c%checkpoint_file
WRITE(unit,'(A,A)') 'restart_file=',c%restart_file
WRITE(unit,'(A,A)') 'test_fault=',c%test_fault
WRITE(unit,'(A,L1)') 'reverse=',c%reverse
WRITE(unit,'(A,L1)') 'fresh_work=',c%fresh_work
WRITE(unit,'(A,L1)') 'model_log=',write_output
WRITE(unit,'(A,A)') 'param_nml=',TRIM(c%param_nml)
WRITE(unit,'(A,L1)') 'write_emu=',c%write_emu
WRITE(unit,'(A,L1)') 'write_runoff=',c%write_runoff
WRITE(unit,'(A,L1)') 'test_dump=',c%test_dump
WRITE(unit,'(A,I0)') 'parameter_signature=',c%parameter_signature
CLOSE(unit)
END SUBROUTINE

! All state below belongs to the host. The physics still receives one complete
! runtime-sized packet per block through the public interface.
LOGICAL FUNCTION active(c,j)
TYPE(TEB_BLOCK),INTENT(IN)::c
INTEGER,INTENT(IN)::j
active=j>=c%ivstart .AND. j<=c%ivend .AND. c%sa_uc(j)>0.
END FUNCTION

SUBROUTINE validate(cfg,write_output)
LOGICAL, INTENT(IN) :: write_output ! Main CSV requires a block call for multiple cells
TYPE(BLOCK_CONFIG),INTENT(INOUT)::cfg
IF(cfg%nvec<1 .OR. cfg%nblocks<1 .OR. cfg%nsteps<0 .OR. cfg%dt<=0.) ERROR STOP &
  'Invalid dimensions or time step'
IF(cfg%source_nvec==0) cfg%source_nvec=cfg%nvec
IF(cfg%source_nvec<cfg%nvec) ERROR STOP 'source_nvec is smaller than nvec'
IF(cfg%sample_column<0 .OR. cfg%sample_column>cfg%source_nvec) ERROR STOP 'Invalid scalar sample'
IF(cfg%sample_column>0 .AND. cfg%nvec/=1) ERROR STOP 'A scalar sample requires nvec=1'
IF(cfg%ivend==-1) cfg%ivend=cfg%nvec
IF(cfg%ivstart<1 .OR. cfg%ivstart>cfg%nvec+1 .OR. cfg%ivend>cfg%nvec &
  .OR. cfg%ivend<cfg%ivstart-1) ERROR STOP 'Invalid block window'
IF(cfg%mask_stride<0 .OR. cfg%from_step<0) ERROR STOP 'Invalid mask or modification step'
IF(cfg%perturb_column<1 .OR. cfg%perturb_column>cfg%source_nvec) ERROR STOP 'Invalid perturbation column'
SELECT CASE(TRIM(cfg%scenario))
CASE('UNIFORM','SINGLE','RAMP')
CASE DEFAULT
  ERROR STOP 'Unknown scenario'
END SELECT
SELECT CASE(TRIM(cfg%layout))
CASE('BLOCK','SERIAL')
CASE DEFAULT
  ERROR STOP 'Unknown call layout'
END SELECT
SELECT CASE(TRIM(cfg%forcing_source))
CASE('SYNTHETIC','FILE')
CASE DEFAULT
  ERROR STOP 'Unknown forcing source'
END SELECT
IF(cfg%nsteps==0 .AND. cfg%forcing_source/='FILE') ERROR STOP 'Synthetic forcing needs nsteps>0'
SELECT CASE(TRIM(cfg%test_fault))
CASE('NONE','BROADCAST_FIRST')
CASE DEFAULT
  ERROR STOP 'Unknown checker fault injection'
END SELECT
IF(write_output .AND. cfg%layout=='SERIAL' .AND. cfg%nvec>1) ERROR STOP &
  'Use BLOCK layout for per-cell model CSV'
END SUBROUTINE



SUBROUTINE load_file(cfg,table,cadence)
TYPE(BLOCK_CONFIG),INTENT(INOUT)::cfg
REAL(teb_real_kind),ALLOCATABLE,INTENT(OUT)::table(:,:)
INTEGER,INTENT(OUT)::cadence
TYPE(FORCING_NAMELIST)::input
REAL(teb_real_kind)::zta(2,1),zqa(2,1),zwind(2,1),zdir_sw(2,1),zsca_sw(2,1),zlw(2,1)
REAL(teb_real_kind)::zsnow(2,1),zrain(2,1),zps(2,1),zdir(2,1)
INTEGER::k,sub,step,total
CALL read_forcing_namelist(TRIM(cfg%forcing_nml),.FALSE.,input)
cadence=forcing_cadence(TRIM(cfg%forcing_nml),input,cfg%dt)
total=(input%nsteps-1)*cadence
IF(cfg%nsteps==0) cfg%nsteps=total
IF(cfg%nsteps>total) ERROR STOP 'Requested more steps than file forcing supplies'
cfg%lon=input%lon
cfg%lat=input%lat
cfg%height=input%height
cfg%year=input%year
cfg%month=input%month
cfg%day=input%day
cfg%hour=input%hour
cfg%minute=input%minute
ALLOCATE(table(10,cfg%nsteps))
CALL OPEN_CLOSE_BIN_ASC_FORC('OPEN ','ASCII ',1,'R',input%path)
CALL OL_ALLOC_ATM(1,1,1)
! Set the host-owned heights before the first interpolation, as in ordinary offline.
XZREF=input%height
XUREF=input%height
step=0
outer: DO k=1,input%nsteps-1
  CALL OL_READ_ATM('ASCII ','ASCII ',k,input%path,zta,zqa,zwind,zdir_sw,zsca_sw,zlw,zsnow,zrain, &
                   zps,zdir)
  DO sub=1,cadence
    CALL OL_TIME_INTERP_ATM(sub,cadence,zta,zqa,zwind,zdir_sw,zsca_sw,zlw,zsnow,zrain,zps,zdir)
    step=step+1
    table(:,step)=[XTA(1),XQA(1)/XRHOA(1),XU(1),XV(1),XPS(1), &
      XRAIN(1),XSNOW(1),XLW(1),XDIR_SW(1,1),XSCA_SW(1,1)]
    IF(step==cfg%nsteps) EXIT outer
  END DO
END DO outer
CALL OPEN_CLOSE_BIN_ASC_FORC('CLOSE ','ASCII ',1,'R',input%path)
END SUBROUTINE

SUBROUTINE forcing(c,cfg,step,table)
TYPE(TEB_BLOCK),INTENT(INOUT)::c
TYPE(BLOCK_CONFIG),INTENT(IN)::cfg
INTEGER,INTENT(IN)::step
REAL(teb_real_kind),INTENT(IN)::table(:,:)
REAL(teb_real_kind)::wave
c%ntstep=step
! Both input sources lack level pressure and density. Reset the previous
! output before the input dump, including cells outside the active window.
c%FORC_IN%XRHOA(:)=XUNDEF
c%FORC_IN%XPA(:)=XUNDEF
c%rho(:)=XUNDEF
IF(step==0) THEN
  c%FORC_IN%TTIME%TDATE%YEAR=cfg%year
  c%FORC_IN%TTIME%TDATE%MONTH=cfg%month
  c%FORC_IN%TTIME%TDATE%DAY=cfg%day
  c%FORC_IN%TTIME%TIME=cfg%hour*3600.+cfg%minute*60.
END IF
c%FORC_IN%TTIME%TIME=c%FORC_IN%TTIME%TIME+cfg%dt
CALL ADD_FORECAST_TO_DATE_SURF(c%FORC_IN%TTIME%TDATE%YEAR,c%FORC_IN%TTIME%TDATE%MONTH, &
                               c%FORC_IN%TTIME%TDATE%DAY,c%FORC_IN%TTIME%TIME)
c%FORC_IN%XRAIN=0.
c%FORC_IN%XSNOW=0.
c%prr_gsp=0.
c%prs_gsp=0.
c%prg_gsp=0.
IF(cfg%forcing_source=='FILE') THEN
  c%FORC_IN%XTA=table(1,step+1)
  c%FORC_IN%XQA=table(2,step+1)
  c%FORC_IN%XU=table(3,step+1)
  c%FORC_IN%XV=table(4,step+1)
  c%FORC_IN%XPS=table(5,step+1)
  c%FORC_IN%XRAIN=table(6,step+1)
  c%FORC_IN%XSNOW=table(7,step+1)
  c%FORC_IN%XLW=table(8,step+1)
  c%FORC_IN%XDIR_SW(:,1)=table(9,step+1)
  c%FORC_IN%XSCA_SW(:,1)=table(10,step+1)
ELSE
  wave=SIN(0.17*step)
  c%FORC_IN%XTA=295.+wave
  c%FORC_IN%XQA=0.007
  c%FORC_IN%XU=3.+0.3*wave
  c%FORC_IN%XV=1.2
  c%FORC_IN%XPS=100900.
  c%FORC_IN%XLW=330.
  c%FORC_IN%XDIR_SW(:,1)=MAX(100.,500.-2.*step)
  c%FORC_IN%XSCA_SW(:,1)=80.
  IF(cfg%profile=='SNOW') THEN
    c%FORC_IN%XTA=268.
    c%FORC_IN%XLW=240.
    c%FORC_IN%XDIR_SW(:,1)=0.
    c%FORC_IN%XSCA_SW(:,1)=0.
    IF(step<12) c%FORC_IN%XSNOW=0.0001
    IF(step>=12) THEN
      c%FORC_IN%XTA=282.
      c%FORC_IN%XDIR_SW(:,1)=500.
      c%FORC_IN%XSCA_SW(:,1)=80.
      c%FORC_IN%XLW=330.
    END IF
    IF(step>=24 .AND. step<30) c%FORC_IN%XRAIN=0.0002
  END IF
END IF
IF(cfg%profile=='SNOW' .AND. step==1) THEN
  c%teb_wsnow_roof=20.
  c%teb_wsnow_road=30.
  c%teb_tsnow_roof=265.
  c%teb_tsnow_road=265.
  c%teb_tssnow_roof=265.
  c%teb_tssnow_road=265.
  c%teb_rsnow_roof=200.
  c%teb_rsnow_road=200.
  c%teb_asnow_roof=0.7
  c%teb_asnow_road=0.7
  c%teb_esnow_roof=1.
  c%teb_esnow_road=1.
END IF
END SUBROUTINE

SUBROUTINE modify(c,cfg,ids,step)
TYPE(TEB_BLOCK),INTENT(INOUT)::c
TYPE(BLOCK_CONFIG),INTENT(IN)::cfg
INTEGER,INTENT(IN)::ids(:),step
REAL(teb_real_kind)::weight,mult,offset
INTEGER::j
LOGICAL::each_step
IF(cfg%scenario=='UNIFORM' .OR. step<cfg%from_step) RETURN
each_step=cfg%parameter=='t' .OR. cfg%parameter=='u'
IF(.NOT.each_step .AND. step/=cfg%from_step) RETURN
DO j=1,c%nvec
  weight=1.
  IF(cfg%scenario=='SINGLE' .AND. ids(j)/=cfg%perturb_column) CYCLE
  IF(cfg%scenario=='RAMP') weight=REAL(ids(j)-1+(c%iblock-1)*cfg%source_nvec,teb_real_kind)
  mult=1.+weight*(cfg%factor-1.)
  offset=weight*cfg%delta
  SELECT CASE(TRIM(cfg%parameter))
  CASE('ahf_traffic')
    c%TPARAMS%XH_TRAFFIC_MEAN(j)=c%TPARAMS%XH_TRAFFIC_MEAN(j)*mult+offset
  CASE('urb_alb_rf_so')
    c%TPARAMS%XALB_ROOF(j)=c%TPARAMS%XALB_ROOF(j)*mult+offset
    IF(c%TPARAMS%XALB_ROOF(j)<0. .OR. c%TPARAMS%XALB_ROOF(j)>1.) ERROR STOP 'Albedo outside 0:1'
  CASE('urb_hcap_rd')
    c%TPARAMS%XHC_ROAD(j,:)=c%TPARAMS%XHC_ROAD(j,:)*mult+offset
    IF(ANY(c%TPARAMS%XHC_ROAD(j,:)<=0.)) ERROR STOP 'Nonpositive heat capacity'
  CASE('urb_h2w')
    c%TPARAMS%XCAN_HW_RATIO(j)=c%TPARAMS%XCAN_HW_RATIO(j)*mult+offset
    IF(c%TPARAMS%XCAN_HW_RATIO(j)<=0.) ERROR STOP 'Nonpositive aspect ratio'
  ! A single host input is changed before TEB reads the emulator state.
  CASE('teb_qs_gr')
    c%teb_qs_gr(j)=c%teb_qs_gr(j)*mult+offset
  CASE('teb_runoff_gr')
    c%teb_runoff_gr(j)=c%teb_runoff_gr(j)*mult+offset
  CASE('teb_z0_gr')
    ! Perturb the physical input, preserving an external source request.
    c%teb_z0_gr(j)=c%teb_z0_gr(j)*mult+offset
    IF (c%TPARAMS%XZ0_GR(j)/=XTEB_USE_EXT) c%TPARAMS%XZ0_GR(j)=c%teb_z0_gr(j)
    IF(c%teb_z0_gr(j)<=0. .OR. c%teb_z0_gr(j)>=c%FORC_IN%XZREF(j)) ERROR STOP 'Invalid roof roughness'
  CASE('u')
    c%FORC_IN%XU(j)=c%FORC_IN%XU(j)*mult+offset
  CASE('t')
    c%FORC_IN%XTA(j)=c%FORC_IN%XTA(j)*mult+offset
    IF(c%FORC_IN%XTA(j)<150. .OR. c%FORC_IN%XTA(j)>350.) ERROR STOP 'Implausible air temperature'
  CASE('teb_troad_top')
    IF(step==0) ERROR STOP 'Road state perturbation requires a warm step'
    c%teb_troad(j,1)=c%teb_troad(j,1)*mult+offset
  CASE('teb_ustar_town')
    IF(step==0) ERROR STOP 'Friction memory perturbation requires a warm step'
    c%teb_ustar_town(j)=c%teb_ustar_town(j)*mult+offset
  CASE('teb_cd_greenroof_atm')
    IF(step==0) ERROR STOP 'Roof CD memory perturbation requires a warm step'
    c%teb_cd_greenroof_atm(j)=c%teb_cd_greenroof_atm(j)*mult+offset
  CASE DEFAULT
    ERROR STOP 'Unknown array modification'
  END SELECT
END DO
END SUBROUTINE



SUBROUTINE dump(unit,c,ids,phase,topts,bopts)
! Stream format v1: four INT32 header words, then six INT32 metadata words and
! field_count(c) REAL64 values per record. fields.csv describes their order and intent.
! Phase 0 is immediately before the API; phase 1 precedes host emulator updates.
INTEGER,INTENT(IN)::unit,ids(:),phase
TYPE(TEB_BLOCK),INTENT(IN)::c
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
TYPE(BEM_OPTIONS_t),INTENT(IN)::bopts
REAL(teb_real_kind)::values(field_count(c))
INTEGER::j
DO j=1,c%nvec
  CALL pack(c,j,values,topts,bopts)
  IF(ANY(.NOT.IEEE_IS_FINITE(values))) ERROR STOP 'Nonfinite value in diagnostic packet'
  WRITE(unit) INT([c%ntstep,c%iblock,ids(j),j,MERGE(1,0,active(c,j)),phase],INT32),values
END DO
END SUBROUTINE

SUBROUTINE permute(c,ids)
TYPE(TEB_BLOCK),INTENT(INOUT)::c
INTEGER,INTENT(INOUT)::ids(:)
TYPE(TEB_BLOCK)::saved
INTEGER::j
saved=c
DO j=1,c%nvec
  CALL copy_column(c,j,saved,c%nvec+1-j)
END DO
ids=ids(SIZE(ids):1:-1)
END SUBROUTINE

SUBROUTINE save_checkpoint(path,cfg,next_step,blocks,ids,topts,bopts,town_specs,write_output)
LOGICAL, INTENT(IN) :: write_output ! Value for the historical model_log slot
! Diagnostic checkpoint for the same platform and run configuration.
! Store full external-surface packets after emulator updates, not just TEB INOUT.
CHARACTER(LEN=*),INTENT(IN)::path
CHARACTER(LEN=16), INTENT(IN) :: town_specs(2)
TYPE(BLOCK_CONFIG),INTENT(IN)::cfg
INTEGER,INTENT(IN)::next_step,ids(:,:)
TYPE(TEB_BLOCK),INTENT(IN)::blocks(:)
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
TYPE(BEM_OPTIONS_t),INTENT(IN)::bopts
INTEGER::unit,b,rc
OPEN(NEWUNIT=unit,FILE=TRIM(path),ACCESS='STREAM',FORM='UNFORMATTED',STATUS='REPLACE',IOSTAT=rc)
IF(rc/=0) ERROR STOP 'Cannot create checkpoint'
WRITE(unit) INT([1413825074,9,field_count(blocks(1)),STORAGE_SIZE(blocks(1)%FORC_IN%XTA)],INT32)
! Keep the v4-v8 configuration order, including the former BLOCK_CONFIG%model_log.
WRITE(unit) &
  cfg%nvec,cfg%nblocks,cfg%nsteps,cfg%source_nvec,cfg%sample_column,cfg%ivstart,cfg%ivend,cfg%mask_stride, &
  cfg%perturb_column,cfg%from_step,cfg%permute_step,cfg%stop_after,cfg%dt,cfg%factor,cfg%delta, &
  cfg%year,cfg%month,cfg%day,cfg%hour,cfg%minute,cfg%lon,cfg%lat,cfg%height,cfg%profile,cfg%scenario,cfg%layout, &
  cfg%parameter,cfg%forcing_source,cfg%forcing_nml,cfg%checkpoint_file,cfg%restart_file,cfg%test_fault, &
  cfg%reverse,cfg%fresh_work,write_output,cfg%test_mode,cfg%write_emu,cfg%write_runoff,cfg%test_dump, &
  cfg%verbose,cfg%param_nml,cfg%parameter_signature,next_step,ids
DO b=1,SIZE(blocks)
  CALL write_packet(unit,blocks(b),topts,bopts,town_specs)
END DO
CLOSE(unit)
END SUBROUTINE

SUBROUTINE load_checkpoint(path,cfg,next_step,blocks,ids,base,topts,write_output)
LOGICAL, INTENT(IN) :: write_output ! Current main CSV flag for restart validation
LOGICAL             :: saved_output ! Main CSV flag read from the checkpoint
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(BLOCK_CONFIG),INTENT(IN)::cfg
TYPE(TEB_BLOCK),INTENT(IN)::base
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
INTEGER,INTENT(OUT)::next_step,ids(:,:)
TYPE(TEB_BLOCK),INTENT(INOUT)::blocks(:)
TYPE(BLOCK_CONFIG)::saved_cfg
INTEGER(INT32)::header(4)
INTEGER::unit,b,rc,columns(SIZE(ids,1)),saved_field_count
INTEGER :: j ! Storage slot corresponding to the original column columns(j)
OPEN(NEWUNIT=unit,FILE=TRIM(path),ACCESS='STREAM',FORM='UNFORMATTED',STATUS='OLD',IOSTAT=rc)
IF(rc/=0) ERROR STOP 'Cannot open checkpoint'
READ(unit,IOSTAT=rc) header
IF(rc/=0) ERROR STOP 'Invalid checkpoint header'
! Three nominal lengths entered the packet in v7 and stability history in v5.
IF (header(2)<4 .OR. header(2)>9) ERROR STOP 'Checkpoint format mismatch'
saved_field_count=field_count(blocks(1))
IF (header(2)<9) saved_field_count=saved_field_count+1  ! Old external greenroof flag
IF (header(2)<7) saved_field_count=saved_field_count-3
IF (header(2)==4) THEN
  IF (topts%CTYPE_Z0_TOWN_DYNCORR/=CTEB_TOWN_DYNCORR_DEFAULT .OR. &
      topts%CTYPE_ZD_TOWN_DYNCORR/=CTEB_TOWN_DYNCORR_DEFAULT) &
    ERROR STOP 'Checkpoint lacks town stability history for ZIL2008'
  saved_field_count=saved_field_count-1
END IF
IF (ANY(header([1,3,4])/=INT([1413825074,saved_field_count,STORAGE_SIZE(blocks(1)%FORC_IN%XTA)],INT32))) &
  ERROR STOP 'Checkpoint format mismatch'
! Match the stream fields written by save_checkpoint.
READ(unit,IOSTAT=rc) &
  saved_cfg%nvec,saved_cfg%nblocks,saved_cfg%nsteps,saved_cfg%source_nvec,saved_cfg%sample_column, &
  saved_cfg%ivstart,saved_cfg%ivend,saved_cfg%mask_stride,saved_cfg%perturb_column,saved_cfg%from_step, &
  saved_cfg%permute_step,saved_cfg%stop_after,saved_cfg%dt,saved_cfg%factor,saved_cfg%delta, &
  saved_cfg%year,saved_cfg%month,saved_cfg%day,saved_cfg%hour,saved_cfg%minute,saved_cfg%lon,saved_cfg%lat, &
  saved_cfg%height,saved_cfg%profile,saved_cfg%scenario,saved_cfg%layout,saved_cfg%parameter,saved_cfg%forcing_source, &
  saved_cfg%forcing_nml,saved_cfg%checkpoint_file,saved_cfg%restart_file,saved_cfg%test_fault, &
  saved_cfg%reverse,saved_cfg%fresh_work,saved_output,saved_cfg%test_mode,saved_cfg%write_emu, &
  saved_cfg%write_runoff,saved_cfg%test_dump,saved_cfg%verbose,saved_cfg%param_nml,saved_cfg%parameter_signature,next_step
IF(rc/=0) ERROR STOP 'Incomplete checkpoint configuration'
IF(.NOT.same_config(cfg,saved_cfg) .OR. (saved_output.NEQV.write_output)) ERROR STOP 'Checkpoint configuration mismatch'
IF(next_step<1 .OR. next_step>=cfg%nsteps) ERROR STOP 'Invalid checkpoint time'
READ(unit,IOSTAT=rc) ids
IF(rc/=0) ERROR STOP 'Incomplete checkpoint indices'
DO b=1,SIZE(blocks)
  columns=ids(:,b)
  ! A scalar sample has its original diagnostic ID and one namelist slot.
  IF (cfg%sample_column>0) columns=1
  IF (ANY(columns<1) .OR. ANY(columns>base%nvec)) ERROR STOP 'Invalid checkpoint column IDs'
  ! The packet contains the current indoor state only. Restore the original
  ! building inputs in saved order before overlaying the serialized fields.
  DO j=1,SIZE(columns)
    CALL BEM_PARAMS_COPY_COLUMN(blocks(b)%BPARAMS,j,base%BPARAMS,columns(j))
  END DO
  CALL read_packet(unit,blocks(b),header(2))
  ! The six packet slots have always held physical values. Recover the
  ! source mask from the matching namelist, retaining saved perturbations.
  blocks(b)%TPARAMS%XZ0_GD=MERGE(XTEB_USE_EXT,blocks(b)%teb_z0_gd,base%TPARAMS%XZ0_GD(columns)==XTEB_USE_EXT)
  blocks(b)%TPARAMS%XALB_GD=MERGE(XTEB_USE_EXT,blocks(b)%teb_alb_gd,base%TPARAMS%XALB_GD(columns)==XTEB_USE_EXT)
  blocks(b)%TPARAMS%XEMIS_GD=MERGE(XTEB_USE_EXT,blocks(b)%teb_emis_gd,base%TPARAMS%XEMIS_GD(columns)==XTEB_USE_EXT)
  blocks(b)%TPARAMS%XZ0_GR=MERGE(XTEB_USE_EXT,blocks(b)%teb_z0_gr,base%TPARAMS%XZ0_GR(columns)==XTEB_USE_EXT)
  blocks(b)%TPARAMS%XALB_GR=MERGE(XTEB_USE_EXT,blocks(b)%teb_alb_gr,base%TPARAMS%XALB_GR(columns)==XTEB_USE_EXT)
  blocks(b)%TPARAMS%XEMIS_GR=MERGE(XTEB_USE_EXT,blocks(b)%teb_emis_gr,base%TPARAMS%XEMIS_GR(columns)==XTEB_USE_EXT)
  IF (header(2)<7) THEN
    blocks(b)%TPARAMS%XZ0_ROAD=base%TPARAMS%XZ0_ROAD(columns)
    blocks(b)%TPARAMS%XZ0_ROOF=base%TPARAMS%XZ0_ROOF(columns)
    blocks(b)%TPARAMS%XZ0_SNOW=base%TPARAMS%XZ0_SNOW(columns)
  END IF
  ! The scalar ratio slots are retained for layout only. Rebuild the
  ! uniform emulator arrays from the current block options.
  blocks(b)%teb_z0_o_z0h_gd=base%teb_z0_o_z0h_gd(columns)
  blocks(b)%teb_z0_o_z0h_gr=base%teb_z0_o_z0h_gr(columns)
END DO
CLOSE(unit)
END SUBROUTINE


END MODULE TEB_OFFLINE_HOST
