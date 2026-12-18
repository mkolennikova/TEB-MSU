!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      Pre-repository -- Maria Tarasova (MT)
!!        Configure the standalone host through model/forcing namelists.
!!      09/2026 -- Mikhail Varentsov (MV)
!!        Validate namelist input and configurable diagnostic surface properties.
!!      11/2026 -- Mikhail Varentsov (MV)
!!        Share strict options/parameters and scalar-or-nvec expansion.
!!        Read timestep and named scheme selectors from common options,
!!        translating them to the unchanged API and retaining legacy input.
!!      11/2026 -- OpenAI Codex
!!        Read independent road, roof and canyon exchange algorithms.
!!      11/2026 -- OpenAI Codex
!!        Read the scalar road, roof and snow momentum roughness lengths.
!!      11/2026 -- OpenAI Codex
!!        Configure the town roughness rule in tebopts.
!!      11/2026 -- OpenAI Codex
!!        Read thermal roughness rules and per-column vegetation ratios.
!!        Keep scalar CBS settings together in tebopts for split namelists.
!!        Read layer counts and one positive depth profile per surface.
!!      11/2026 -- OpenAI Codex
!!        Read the named canyon wind scheme in both model namelist formats.
!!      11/2026 -- OpenAI Codex
!!        Read the dynamic town roughness and displacement rules in tebopts.
!!      11/2026 -- OpenAI Codex
!!        Derive omitted frontal area indices from each cell's wall area.
!!        Retire the monolithic parameter group.
!!      12/2026 -- OpenAI Codex
!!        Resolve common and per-cell material layers from the existing keys.
!!      12/2026 -- OpenAI Codex
!!        Read and validate model input through the shared offline scanner.
!!        Validate numerical inputs before distributing cells to blocks.
!!        Resolve FAI cell lists and profiles before town aerodynamics.
!!        Accept scalar or per-cell road, roof and snow roughness lengths.
!!        Read numeric or named heat roughness and external ratio data.
!-------------------------------------------------------------------------------
MODULE TEB_OFFLINE_NAMELISTS
USE TEB_OFFLINE_HOST, ONLY: BLOCK_CONFIG, TEB_BLOCK, allocate_block
USE TEB_HOST, ONLY: TEB_DEFAULT_D_RF, TEB_DEFAULT_D_RD, TEB_DEFAULT_D_WL, TEB_WALL_AREA_INDEX
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, assignment_text, require_count, &
                           line_of, supplied, fail, read_profile_values, check_values, check_integer_range, check_geometry, &
                           check_roughness, check_timestep, fail_read, &
                           check_vegetation, check_building, check_surface, check_irrigation, check_initial_state, &
                           check_town_lengths
USE MODD_CSTS, ONLY: XPI
USE MODD_SURF_PAR, ONLY: XUNDEF, teb_snow_check
USE MODD_SNOW_PAR, ONLY: XZ0SN
USE MODD_TEB_OPTION_n, ONLY: CTEB_EXCH_DEFAULT, TEB_TOWN_LENGTH_VALID, &
                             CTEB_Z0H_DEFAULT, CTEB_Z0H_VEG_DEFAULT, &
                             TEB_Z0H_RULE_t, TEB_PARSE_Z0H, &
                             CTEB_TOWN_DYNCORR_DEFAULT, TEB_PARSE_TOWN_DYNCORR
USE MODD_PROXI_SVAT_PAR, ONLY: XZ0_GD, XZ0_GR, proxy_phu_gdn, proxy_phu_grf
USE MODE_THERMOS, ONLY: QSAT
USE MODI_URB_AERO_PARAMS, ONLY: URB_AERO_PARAMS
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INT32
IMPLICIT NONE
PRIVATE
PUBLIC :: READ_OFFLINE_PARAMETERS
CONTAINS
SUBROUTINE READ_OFFLINE_PARAMETERS(path,c,cfg)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(TEB_BLOCK), INTENT(OUT) :: c
TYPE(BLOCK_CONFIG), INTENT(INOUT) :: cfg
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: a(:),o(:)
CHARACTER(LEN=:), ALLOCATABLE :: text,body
CHARACTER(LEN=1024) :: message
INTEGER :: nvec,rc,j,k
INTEGER :: teb_nroof_layer, teb_nroad_layer, teb_nwall_layer
REAL, ALLOCATABLE :: urb_d_rf(:), urb_d_rd(:), urb_d_wl(:)
LOGICAL :: found,teb_lwrite_output,teb_lwrite_emu,teb_lwrite_runoff,teb_lwrite_test_dump
LOGICAL :: valid_town_dyncorr
REAL :: dt, z0(1), zd(1)
CHARACTER(LEN=3) :: teb_ctype_bem
CHARACTER(LEN=4) :: teb_ctype_natvent
CHARACTER(LEN=6) :: teb_ctype_bem_cool
CHARACTER(LEN=6) :: teb_ctype_bem_heat
CHARACTER(LEN=4) :: teb_ctype_wind
CHARACTER(LEN=6) :: teb_ctype_exch_rd, teb_ctype_exch_rf, teb_ctype_exch_canyon
CHARACTER(LEN=9) :: teb_ctype_garden
CHARACTER(LEN=9) :: teb_ctype_greenroof
CHARACTER(LEN=16) :: teb_ctype_z0_town, teb_ctype_zd_town
CHARACTER(LEN=16) :: teb_ctype_z0_town_dyncorr, teb_ctype_zd_town_dyncorr
CHARACTER(LEN=LEN(CTEB_TOWN_DYNCORR_DEFAULT)) :: z0_town_dyncorr, zd_town_dyncorr
CHARACTER(LEN=16) :: teb_ctype_z0_o_z0h_rd, teb_ctype_z0_o_z0h_rf, teb_ctype_z0_o_z0h_town
CHARACTER(LEN=16) :: teb_ctype_z0_o_z0h_gdn, teb_ctype_z0_o_z0h_grf
REAL, ALLOCATABLE :: urb_h_bld(:)
REAL, ALLOCATABLE :: urb_fr_bld(:)
REAL, ALLOCATABLE :: fr_garden(:)
REAL, ALLOCATABLE :: urb_h2w(:)
REAL, ALLOCATABLE :: teb_road_dir(:)
CHARACTER(LEN=4) :: teb_hroad_dir
CHARACTER(LEN=4) :: teb_wall_opt
REAL, ALLOCATABLE :: teb_ti_bld_init(:)
REAL, ALLOCATABLE :: teb_qi_bld_init(:)
REAL, ALLOCATABLE :: urb_alb_rf_so(:)
REAL, ALLOCATABLE :: urb_alb_rf_th(:)
REAL, ALLOCATABLE :: urb_emis_rf(:)
REAL, ALLOCATABLE :: urb_hcap_rf(:)
REAL, ALLOCATABLE :: urb_hcon_rf(:)
REAL, ALLOCATABLE :: urb_alb_rd_so(:)
REAL, ALLOCATABLE :: urb_alb_rd_th(:)
REAL, ALLOCATABLE :: urb_emis_rd(:)
REAL, ALLOCATABLE :: urb_hcap_rd(:)
REAL, ALLOCATABLE :: urb_hcon_rd(:)
REAL, ALLOCATABLE :: urb_alb_wl_so(:)
REAL, ALLOCATABLE :: urb_alb_wl_th(:)
REAL, ALLOCATABLE :: urb_emis_wl(:)
REAL, ALLOCATABLE :: urb_hcap_wl(:)
REAL, ALLOCATABLE :: urb_hcon_wl(:)
LOGICAL :: teb_lbem_ac
REAL, ALLOCATABLE :: teb_frac_gz(:)
REAL, ALLOCATABLE :: teb_tcool_target(:)
REAL, ALLOCATABLE :: teb_theat_target(:)
REAL, ALLOCATABLE :: teb_zresidential(:)
REAL, ALLOCATABLE :: teb_dt_res(:)
REAL, ALLOCATABLE :: teb_dt_off(:)
REAL, ALLOCATABLE :: teb_bem_inf(:)
REAL, ALLOCATABLE :: teb_bem_vent(:)
REAL, ALLOCATABLE :: teb_bem_cop(:)
REAL, ALLOCATABLE :: teb_cap_sys_rat(:)
REAL, ALLOCATABLE :: teb_m_sys_rat(:)
REAL, ALLOCATABLE :: teb_cap_sys_heat(:)
REAL, ALLOCATABLE :: ahf_traffic(:)
REAL, ALLOCATABLE :: ahf_industry(:)
REAL, ALLOCATABLE :: teb_fai(:)
LOGICAL :: teb_lgarden
REAL, ALLOCATABLE :: urb_z0_gdn(:)
REAL, ALLOCATABLE :: urb_z0_o_z0h_gdn(:)
REAL, ALLOCATABLE :: urb_alb_gdn(:)
REAL, ALLOCATABLE :: urb_emis_gdn(:)
LOGICAL :: teb_lgreenroof
REAL, ALLOCATABLE :: teb_frac_gr(:)
REAL, ALLOCATABLE :: urb_z0_grf(:)
REAL, ALLOCATABLE :: urb_z0_o_z0h_grf(:)
REAL, ALLOCATABLE :: urb_alb_grf(:)
REAL, ALLOCATABLE :: urb_emis_grf(:)
LOGICAL :: teb_lsolar_panel
REAL, ALLOCATABLE :: teb_fr_panel(:)
LOGICAL :: teb_lroad_irrig
REAL, ALLOCATABLE :: teb_rd_irrig_start_m(:)
REAL, ALLOCATABLE :: teb_rd_irrig_end_m(:)
REAL, ALLOCATABLE :: teb_rd_irrig_start_h(:)
REAL, ALLOCATABLE :: teb_rd_irrig_end_h(:)
REAL, ALLOCATABLE :: teb_rd_irrig_sum(:)
INTEGER :: teb_utc_hour
LOGICAL :: teb_lshade
REAL, ALLOCATABLE :: urb_z0_rd(:), urb_z0_rf(:), urb_z0_snow(:)
LOGICAL :: teb_lcbs_scheme
REAL :: teb_cbs_hw_thresh, teb_cbs_hw_width
NAMELIST /tebopts/ &
  dt, &
  nvec, teb_nroof_layer, teb_nroad_layer, teb_nwall_layer, &
  teb_lbem_ac, teb_lgarden, &
  teb_lgreenroof, teb_lsolar_panel, teb_lroad_irrig, &
  teb_lshade, teb_snow_check, &
  teb_lcbs_scheme, teb_cbs_hw_thresh, teb_cbs_hw_width, &
  teb_ctype_bem, teb_ctype_natvent, teb_ctype_bem_cool, &
  teb_ctype_bem_heat, teb_ctype_wind, teb_ctype_garden, &
  teb_ctype_greenroof, teb_hroad_dir, teb_wall_opt, &
  teb_ctype_exch_rd, teb_ctype_exch_rf, teb_ctype_exch_canyon, &
  teb_ctype_z0_town, teb_ctype_zd_town, &
  teb_ctype_z0_town_dyncorr, teb_ctype_zd_town_dyncorr, &
  teb_ctype_z0_o_z0h_rd, teb_ctype_z0_o_z0h_rf, teb_ctype_z0_o_z0h_town, &
  teb_ctype_z0_o_z0h_gdn, teb_ctype_z0_o_z0h_grf, &
  teb_lwrite_output, teb_lwrite_emu, teb_lwrite_runoff, &
  teb_lwrite_test_dump
NAMELIST /tebparams/ &
  urb_d_rf, urb_d_rd, urb_d_wl, &
  urb_h_bld, urb_fr_bld, &
  fr_garden, urb_h2w, teb_road_dir, &
  teb_ti_bld_init, teb_qi_bld_init, urb_alb_rf_so, &
  urb_alb_rf_th, urb_emis_rf, urb_hcap_rf, &
  urb_hcon_rf, urb_alb_rd_so, urb_alb_rd_th, &
  urb_emis_rd, urb_hcap_rd, urb_hcon_rd, &
  urb_alb_wl_so, urb_alb_wl_th, urb_emis_wl, &
  urb_hcap_wl, urb_hcon_wl, teb_frac_gz, &
  teb_tcool_target, teb_theat_target, teb_zresidential, &
  teb_dt_res, teb_dt_off, teb_bem_inf, &
  teb_bem_vent, teb_bem_cop, teb_cap_sys_rat, &
  teb_m_sys_rat, teb_cap_sys_heat, ahf_traffic, &
  ahf_industry, teb_fai, urb_z0_gdn, &
  urb_z0_o_z0h_gdn, urb_alb_gdn, urb_emis_gdn, &
  teb_frac_gr, urb_z0_grf, urb_z0_o_z0h_grf, &
  urb_alb_grf, urb_emis_grf, proxy_phu_gdn, &
  proxy_phu_grf, teb_fr_panel, teb_rd_irrig_start_m, &
  teb_rd_irrig_end_m, teb_rd_irrig_start_h, teb_rd_irrig_end_h, &
  teb_rd_irrig_sum, teb_utc_hour, &
  urb_z0_rd, urb_z0_rf, urb_z0_snow
teb_nroof_layer=5
teb_nroad_layer=5
teb_nwall_layer=5
CALL read_text(path,text)
CALL scan_group(text,'tebopts',o,found,path,.FALSE.)
CALL check_items(o,path,'tebopts',.FALSE.)
nvec=1
DO j=1,SIZE(o)
  SELECT CASE(o(j)%name)
  CASE('nvec','teb_nroof_layer','teb_nroad_layer','teb_nwall_layer')
    CALL require_count(o(j),1,1,path)
    SELECT CASE(o(j)%name)
    CASE('nvec')
      READ(o(j)%value,*,IOSTAT=rc) nvec
    CASE('teb_nroof_layer')
      READ(o(j)%value,*,IOSTAT=rc) teb_nroof_layer
    CASE('teb_nroad_layer')
      READ(o(j)%value,*,IOSTAT=rc) teb_nroad_layer
    CASE('teb_nwall_layer')
      READ(o(j)%value,*,IOSTAT=rc) teb_nwall_layer
    END SELECT
    IF(rc/=0) CALL fail_read(path,o(j),'expected an integer')
  END SELECT
END DO
CALL scan_group(text,'tebparams',a,found,path,.FALSE.)
IF(.NOT.found) CALL fail(path,'tebparams',0,'missing namelist group')
CALL check_items(a,path,'tebparams',.FALSE.)
CALL check_integer_range(path,o,'nvec',nvec,1,'must be positive')
CALL check_integer_range(path,o,'teb_nroof_layer',teb_nroof_layer,1,'must be positive')
CALL check_integer_range(path,o,'teb_nroad_layer',teb_nroad_layer,1,'must be positive')
CALL check_integer_range(path,o,'teb_nwall_layer',teb_nwall_layer,1,'must be positive')
IF(cfg%test_mode .AND. cfg%nvec>0 .AND. cfg%nvec/=nvec) CALL fail(path,'nvec',0, &
  'differs from block_test nvec')
cfg%nvec=nvec
ALLOCATE(urb_d_rf(teb_nroof_layer),urb_d_rd(teb_nroad_layer),urb_d_wl(teb_nwall_layer))
urb_d_rf=XUNDEF
urb_d_rd=XUNDEF
urb_d_wl=XUNDEF
IF(teb_nroof_layer==5) urb_d_rf=TEB_DEFAULT_D_RF
IF(teb_nroad_layer==5) urb_d_rd=TEB_DEFAULT_D_RD
IF(teb_nwall_layer==5) urb_d_wl=TEB_DEFAULT_D_WL
ALLOCATE(urb_h_bld(nvec))
ALLOCATE(urb_fr_bld(nvec))
ALLOCATE(fr_garden(nvec))
ALLOCATE(urb_h2w(nvec))
ALLOCATE(teb_road_dir(nvec))
ALLOCATE(teb_ti_bld_init(nvec))
ALLOCATE(teb_qi_bld_init(nvec))
ALLOCATE(urb_alb_rf_so(nvec))
ALLOCATE(urb_alb_rf_th(nvec))
ALLOCATE(urb_hcap_rf(nvec))
ALLOCATE(urb_hcon_rf(nvec))
ALLOCATE(urb_alb_rd_so(nvec))
ALLOCATE(urb_alb_rd_th(nvec))
ALLOCATE(urb_hcap_rd(nvec))
ALLOCATE(urb_hcon_rd(nvec))
ALLOCATE(urb_alb_wl_so(nvec))
ALLOCATE(urb_alb_wl_th(nvec))
ALLOCATE(urb_hcap_wl(nvec))
ALLOCATE(urb_hcon_wl(nvec))
ALLOCATE(teb_frac_gz(nvec))
ALLOCATE(teb_tcool_target(nvec))
ALLOCATE(teb_theat_target(nvec))
ALLOCATE(teb_zresidential(nvec))
ALLOCATE(teb_dt_res(nvec))
ALLOCATE(teb_dt_off(nvec))
ALLOCATE(teb_bem_inf(nvec))
ALLOCATE(teb_bem_vent(nvec))
ALLOCATE(teb_bem_cop(nvec))
ALLOCATE(teb_cap_sys_rat(nvec))
ALLOCATE(teb_m_sys_rat(nvec))
ALLOCATE(teb_cap_sys_heat(nvec))
ALLOCATE(ahf_traffic(nvec))
ALLOCATE(ahf_industry(nvec))
ALLOCATE(teb_fai(nvec))
ALLOCATE(urb_z0_gdn(nvec),urb_z0_o_z0h_gdn(nvec))
ALLOCATE(urb_alb_gdn(nvec))
ALLOCATE(urb_emis_gdn(nvec))
ALLOCATE(teb_frac_gr(nvec))
ALLOCATE(urb_z0_grf(nvec),urb_z0_o_z0h_grf(nvec))
ALLOCATE(urb_alb_grf(nvec))
ALLOCATE(urb_emis_grf(nvec))
ALLOCATE(teb_fr_panel(nvec))
ALLOCATE(teb_rd_irrig_start_m(nvec))
ALLOCATE(teb_rd_irrig_end_m(nvec))
ALLOCATE(teb_rd_irrig_start_h(nvec))
ALLOCATE(teb_rd_irrig_end_h(nvec))
ALLOCATE(teb_rd_irrig_sum(nvec))
ALLOCATE(urb_emis_rf(nvec))
ALLOCATE(urb_emis_rd(nvec))
ALLOCATE(urb_emis_wl(nvec))
ALLOCATE(urb_z0_rd(nvec),urb_z0_rf(nvec),urb_z0_snow(nvec))
dt=300.
urb_h_bld=20.
urb_fr_bld=0.62
fr_garden=0.2
urb_h2w=1.38158
teb_road_dir=0.0
teb_hroad_dir='UNIF'
teb_wall_opt='UNIF'
teb_ti_bld_init=XUNDEF
teb_qi_bld_init=XUNDEF
urb_alb_rf_so=0.40
urb_alb_rf_th=XUNDEF
urb_emis_rf=XUNDEF
urb_hcap_rf=1580000.
urb_hcon_rf=1.15
urb_alb_rd_so=0.08
urb_alb_rd_th=XUNDEF
urb_emis_rd=XUNDEF
urb_hcap_rd=1740000.
urb_hcon_rd=0.82
urb_alb_wl_so=0.32
urb_alb_wl_th=XUNDEF
urb_emis_wl=XUNDEF
urb_hcap_wl=1580000.
urb_hcon_wl=1.15
teb_ctype_bem='BEM'
teb_lbem_ac=.TRUE.
teb_ctype_natvent='NONE'
teb_ctype_bem_cool='IDEAL '
teb_ctype_bem_heat='IDEAL '
teb_frac_gz=0.1
teb_tcool_target=297.16
teb_theat_target=292.16
teb_zresidential=1.
teb_dt_res=3.
teb_dt_off=3.
teb_bem_inf=0.5
teb_bem_vent=0.0
teb_bem_cop=2.5
teb_cap_sys_rat=100.
teb_m_sys_rat=0.0067
teb_cap_sys_heat=90.
ahf_traffic=0.0
ahf_industry=0.0
teb_ctype_wind='DEF'
teb_lgarden=.TRUE.
teb_ctype_garden='PROXY_NEW'
urb_z0_gdn=XZ0_GD
urb_alb_gdn=0.15
urb_emis_gdn=0.98
teb_lgreenroof=.FALSE.
teb_ctype_greenroof='PROXY_NEW'
teb_frac_gr=0.0
urb_z0_grf=XZ0_GR
urb_alb_grf=0.15
urb_emis_grf=0.98
proxy_phu_gdn=0.7
proxy_phu_grf=0.7
teb_lsolar_panel=.FALSE.
teb_fr_panel=0.
teb_lroad_irrig=.FALSE.
teb_rd_irrig_start_m=6.
teb_rd_irrig_end_m=8.
teb_rd_irrig_start_h=6.
teb_rd_irrig_end_h=9.
teb_rd_irrig_sum=1.
teb_utc_hour=3
teb_lshade=.TRUE.
teb_ctype_z0_town='0.1H'
teb_ctype_zd_town='H/3'
teb_ctype_z0_town_dyncorr=CTEB_TOWN_DYNCORR_DEFAULT
teb_ctype_zd_town_dyncorr=CTEB_TOWN_DYNCORR_DEFAULT
urb_z0_rd=0.05
urb_z0_rf=0.15
urb_z0_snow=XZ0SN
teb_lcbs_scheme=.FALSE.
teb_cbs_hw_thresh=0.5
teb_cbs_hw_width=0.25
teb_snow_check=.FALSE.
teb_ctype_exch_rd=CTEB_EXCH_DEFAULT
teb_ctype_exch_rf=CTEB_EXCH_DEFAULT
teb_ctype_exch_canyon=CTEB_EXCH_DEFAULT
teb_ctype_z0_o_z0h_rd=CTEB_Z0H_DEFAULT
teb_ctype_z0_o_z0h_rf=CTEB_Z0H_DEFAULT
teb_ctype_z0_o_z0h_town=CTEB_Z0H_DEFAULT
teb_ctype_z0_o_z0h_gdn=CTEB_Z0H_VEG_DEFAULT
teb_ctype_z0_o_z0h_grf=CTEB_Z0H_VEG_DEFAULT
teb_lwrite_output=.TRUE.
teb_lwrite_emu=.TRUE.
teb_lwrite_runoff=.TRUE.
teb_lwrite_test_dump=.FALSE.
DO j=1,SIZE(o)
  ! Quote a bare numeric token before the CHARACTER namelist read. Keep
  ! its original precision and use the same parser as for a quoted ratio.
  IF(INDEX(o(j)%name,'teb_ctype_z0_o_z0h_')==1) THEN
    IF(VERIFY(o(j)%value,'0123456789+-.eEdD')==0) o(j)%value="'"//o(j)%value//"'"
  END IF
  body=assignment_text('tebopts',o(j))
  READ(body,NML=tebopts,IOSTAT=rc,IOMSG=message)
  IF(rc/=0) CALL fail_read(path,o(j),message)
END DO
CALL check_timestep(path,o,dt)
CALL check_values(path,o,'teb_cbs_hw_thresh',[teb_cbs_hw_thresh],axis='')
CALL check_values(path,o,'teb_cbs_hw_width',[teb_cbs_hw_width],axis='')
IF(.NOT.TEB_TOWN_LENGTH_VALID(teb_ctype_z0_town)) &
  CALL fail(path,'teb_ctype_z0_town',line_of(o,'teb_ctype_z0_town'), &
    'expected a length, fraction of H, H/n or a Macdonald scheme, got '//TRIM(teb_ctype_z0_town))
IF(.NOT.TEB_TOWN_LENGTH_VALID(teb_ctype_zd_town)) &
  CALL fail(path,'teb_ctype_zd_town',line_of(o,'teb_ctype_zd_town'), &
    'expected a length, fraction of H, H/n or a Macdonald scheme, got '//TRIM(teb_ctype_zd_town))
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_rd',teb_ctype_z0_o_z0h_rd)
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_rf',teb_ctype_z0_o_z0h_rf)
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_town',teb_ctype_z0_o_z0h_town)
CALL read_vegetation_rule(path,o,a,'gdn',teb_ctype_z0_o_z0h_gdn,teb_ctype_garden,teb_lgarden,urb_z0_o_z0h_gdn)
CALL read_vegetation_rule(path,o,a,'grf',teb_ctype_z0_o_z0h_grf,teb_ctype_greenroof,teb_lgreenroof,urb_z0_o_z0h_grf)
CALL TEB_PARSE_TOWN_DYNCORR(teb_ctype_z0_town_dyncorr,z0_town_dyncorr,valid_town_dyncorr)
IF (.NOT. valid_town_dyncorr) &
  CALL fail(path,'teb_ctype_z0_town_dyncorr',line_of(o,'teb_ctype_z0_town_dyncorr'),'expected OFF or ZIL2008')
CALL TEB_PARSE_TOWN_DYNCORR(teb_ctype_zd_town_dyncorr,zd_town_dyncorr,valid_town_dyncorr)
IF (.NOT. valid_town_dyncorr) &
  CALL fail(path,'teb_ctype_zd_town_dyncorr',line_of(o,'teb_ctype_zd_town_dyncorr'),'expected OFF or ZIL2008')
DO j=1,SIZE(a)
  IF(a(j)%profile_cell>=0) CYCLE
  SELECT CASE(a(j)%name)
  CASE('urb_h_bld','urb_fr_bld','fr_garden','urb_h2w','teb_road_dir','teb_ti_bld_init','teb_qi_bld_init', &
       'urb_alb_rf_so','urb_alb_rf_th','urb_hcap_rf','urb_hcon_rf','urb_alb_rd_so','urb_alb_rd_th', &
       'urb_hcap_rd','urb_hcon_rd','urb_alb_wl_so','urb_alb_wl_th','urb_hcap_wl','urb_hcon_wl', &
       'teb_frac_gz','teb_tcool_target','teb_theat_target','teb_zresidential','teb_dt_res','teb_dt_off', &
       'teb_bem_inf','teb_bem_vent','teb_bem_cop','teb_cap_sys_rat','teb_m_sys_rat','teb_cap_sys_heat', &
       'ahf_traffic','ahf_industry','urb_z0_gdn','urb_alb_gdn','urb_emis_gdn','teb_frac_gr','urb_z0_grf', &
       'urb_z0_o_z0h_gdn','urb_z0_o_z0h_grf', &
       'urb_alb_grf','urb_emis_grf','teb_fr_panel','teb_rd_irrig_start_m','teb_rd_irrig_end_m', &
       'teb_rd_irrig_start_h','teb_rd_irrig_end_h','teb_rd_irrig_sum','urb_emis_rf','urb_emis_rd', &
       'urb_emis_wl','teb_fai','urb_z0_rd','urb_z0_rf','urb_z0_snow')
    CALL require_count(a(j),1,nvec,path)
  CASE('urb_d_rf')
    CALL require_count(a(j),teb_nroof_layer,teb_nroof_layer,path)
  CASE('urb_d_rd')
    CALL require_count(a(j),teb_nroad_layer,teb_nroad_layer,path)
  CASE('urb_d_wl')
    CALL require_count(a(j),teb_nwall_layer,teb_nwall_layer,path)
  CASE DEFAULT
    CALL require_count(a(j),1,1,path)
  END SELECT
  body=assignment_text('tebparams',a(j))
  READ(body,NML=tebparams,IOSTAT=rc,IOMSG=message)
  IF(rc/=0) CALL fail_read(path,a(j),message)
END DO
CALL check_layer_depths(path,a,'urb_d_rf',urb_d_rf)
CALL check_layer_depths(path,a,'urb_d_rd',urb_d_rd)
CALL check_layer_depths(path,a,'urb_d_wl',urb_d_wl)
DO j=1,SIZE(a)
  IF(a(j)%profile_cell>=0) CYCLE
  IF(a(j)%count/=1) CYCLE
  SELECT CASE(a(j)%name)
  CASE('urb_h_bld')
    urb_h_bld=urb_h_bld(1)
  CASE('urb_fr_bld')
    urb_fr_bld=urb_fr_bld(1)
  CASE('fr_garden')
    fr_garden=fr_garden(1)
  CASE('urb_h2w')
    urb_h2w=urb_h2w(1)
  CASE('teb_road_dir')
    teb_road_dir=teb_road_dir(1)
  CASE('teb_ti_bld_init')
    teb_ti_bld_init=teb_ti_bld_init(1)
  CASE('teb_qi_bld_init')
    teb_qi_bld_init=teb_qi_bld_init(1)
  CASE('urb_alb_rf_so')
    urb_alb_rf_so=urb_alb_rf_so(1)
  CASE('urb_alb_rf_th')
    urb_alb_rf_th=urb_alb_rf_th(1)
  CASE('urb_hcap_rf')
    urb_hcap_rf=urb_hcap_rf(1)
  CASE('urb_hcon_rf')
    urb_hcon_rf=urb_hcon_rf(1)
  CASE('urb_alb_rd_so')
    urb_alb_rd_so=urb_alb_rd_so(1)
  CASE('urb_alb_rd_th')
    urb_alb_rd_th=urb_alb_rd_th(1)
  CASE('urb_hcap_rd')
    urb_hcap_rd=urb_hcap_rd(1)
  CASE('urb_hcon_rd')
    urb_hcon_rd=urb_hcon_rd(1)
  CASE('urb_alb_wl_so')
    urb_alb_wl_so=urb_alb_wl_so(1)
  CASE('urb_alb_wl_th')
    urb_alb_wl_th=urb_alb_wl_th(1)
  CASE('urb_hcap_wl')
    urb_hcap_wl=urb_hcap_wl(1)
  CASE('urb_hcon_wl')
    urb_hcon_wl=urb_hcon_wl(1)
  CASE('teb_frac_gz')
    teb_frac_gz=teb_frac_gz(1)
  CASE('teb_tcool_target')
    teb_tcool_target=teb_tcool_target(1)
  CASE('teb_theat_target')
    teb_theat_target=teb_theat_target(1)
  CASE('teb_zresidential')
    teb_zresidential=teb_zresidential(1)
  CASE('teb_dt_res')
    teb_dt_res=teb_dt_res(1)
  CASE('teb_dt_off')
    teb_dt_off=teb_dt_off(1)
  CASE('teb_bem_inf')
    teb_bem_inf=teb_bem_inf(1)
  CASE('teb_bem_vent')
    teb_bem_vent=teb_bem_vent(1)
  CASE('teb_bem_cop')
    teb_bem_cop=teb_bem_cop(1)
  CASE('teb_cap_sys_rat')
    teb_cap_sys_rat=teb_cap_sys_rat(1)
  CASE('teb_m_sys_rat')
    teb_m_sys_rat=teb_m_sys_rat(1)
  CASE('teb_cap_sys_heat')
    teb_cap_sys_heat=teb_cap_sys_heat(1)
  CASE('ahf_traffic')
    ahf_traffic=ahf_traffic(1)
  CASE('ahf_industry')
    ahf_industry=ahf_industry(1)
  CASE('teb_fai')
    teb_fai=teb_fai(1)
  CASE('urb_z0_gdn')
    urb_z0_gdn=urb_z0_gdn(1)
  CASE('urb_z0_o_z0h_gdn')
    urb_z0_o_z0h_gdn=urb_z0_o_z0h_gdn(1)
  CASE('urb_alb_gdn')
    urb_alb_gdn=urb_alb_gdn(1)
  CASE('urb_emis_gdn')
    urb_emis_gdn=urb_emis_gdn(1)
  CASE('teb_frac_gr')
    teb_frac_gr=teb_frac_gr(1)
  CASE('urb_z0_grf')
    urb_z0_grf=urb_z0_grf(1)
  CASE('urb_z0_o_z0h_grf')
    urb_z0_o_z0h_grf=urb_z0_o_z0h_grf(1)
  CASE('urb_alb_grf')
    urb_alb_grf=urb_alb_grf(1)
  CASE('urb_emis_grf')
    urb_emis_grf=urb_emis_grf(1)
  CASE('teb_fr_panel')
    teb_fr_panel=teb_fr_panel(1)
  CASE('teb_rd_irrig_start_m')
    teb_rd_irrig_start_m=teb_rd_irrig_start_m(1)
  CASE('teb_rd_irrig_end_m')
    teb_rd_irrig_end_m=teb_rd_irrig_end_m(1)
  CASE('teb_rd_irrig_start_h')
    teb_rd_irrig_start_h=teb_rd_irrig_start_h(1)
  CASE('teb_rd_irrig_end_h')
    teb_rd_irrig_end_h=teb_rd_irrig_end_h(1)
  CASE('teb_rd_irrig_sum')
    teb_rd_irrig_sum=teb_rd_irrig_sum(1)
  CASE('urb_emis_rf')
    urb_emis_rf=urb_emis_rf(1)
  CASE('urb_emis_rd')
    urb_emis_rd=urb_emis_rd(1)
  CASE('urb_emis_wl')
    urb_emis_wl=urb_emis_wl(1)
  CASE('urb_z0_rd')
    urb_z0_rd=urb_z0_rd(1)
  CASE('urb_z0_rf')
    urb_z0_rf=urb_z0_rf(1)
  CASE('urb_z0_snow')
    urb_z0_snow=urb_z0_snow(1)
  END SELECT
END DO
CALL check_geometry(path,a,o,urb_h_bld,urb_h2w,urb_fr_bld,fr_garden,teb_frac_gr,teb_fr_panel,teb_frac_gz, &
  teb_lgarden,teb_lgreenroof,teb_lsolar_panel,teb_ctype_bem)
CALL check_values(path,a,'teb_road_dir',teb_road_dir)
CALL check_roughness(path,a,urb_z0_rd,urb_z0_rf,urb_z0_snow)
CALL check_values(path,a,'ahf_traffic',ahf_traffic)
CALL check_values(path,a,'ahf_industry',ahf_industry)
CALL check_values(path,a,'teb_theat_target',teb_theat_target)
CALL check_values(path,a,'teb_dt_res',teb_dt_res)
CALL check_values(path,a,'teb_dt_off',teb_dt_off)
CALL check_building(path,a,teb_ctype_bem,teb_lbem_ac,teb_ctype_bem_cool,teb_ctype_bem_heat, &
  teb_zresidential,teb_bem_inf,teb_bem_vent,teb_bem_cop,teb_cap_sys_rat,teb_m_sys_rat,teb_cap_sys_heat)
CALL check_irrigation(path,a,teb_lroad_irrig,teb_rd_irrig_start_m,teb_rd_irrig_end_m, &
  teb_rd_irrig_start_h,teb_rd_irrig_end_h,teb_rd_irrig_sum)
CALL check_surface(path,a,'rf',urb_alb_rf_so,urb_emis_rf,urb_alb_rf_th,0.03,urb_hcap_rf,urb_hcon_rf)
CALL check_surface(path,a,'rd',urb_alb_rd_so,urb_emis_rd,urb_alb_rd_th,0.04,urb_hcap_rd,urb_hcon_rd)
CALL check_surface(path,a,'wl',urb_alb_wl_so,urb_emis_wl,urb_alb_wl_th,0.03,urb_hcap_wl,urb_hcon_wl)
CALL check_vegetation(path,a,'gdn',urb_z0_gdn,urb_alb_gdn,urb_emis_gdn,urb_z0_o_z0h_gdn,XUNDEF,proxy_phu_gdn)
CALL check_vegetation(path,a,'grf',urb_z0_grf,urb_alb_grf,urb_emis_grf,urb_z0_o_z0h_grf,XUNDEF,proxy_phu_grf)
CALL check_initial_state(path,a,teb_ti_bld_init,teb_qi_bld_init,teb_tcool_target,XUNDEF)
cfg%dt=dt
cfg%model_log=teb_lwrite_output
cfg%write_emu=teb_lwrite_emu
cfg%write_runoff=teb_lwrite_runoff
cfg%test_dump=teb_lwrite_test_dump
! CRC32 guards restart against changed physical input, independent of its path.
cfg%parameter_signature=NOT(0_INT32)
DO j=1,LEN(text)
  cfg%parameter_signature=IEOR(cfg%parameter_signature,INT(IACHAR(text(j:j)),INT32))
  DO k=1,8
    IF(BTEST(cfg%parameter_signature,0)) THEN
      cfg%parameter_signature=IEOR(SHIFTR(cfg%parameter_signature,1),INT(Z'EDB88320',INT32))
    ELSE
      cfg%parameter_signature=SHIFTR(cfg%parameter_signature,1)
    END IF
  END DO
END DO
cfg%parameter_signature=NOT(cfg%parameter_signature)
CALL allocate_block(c,nvec,teb_nroof_layer,teb_nroad_layer,teb_nwall_layer)
c%dt=dt
c%iblock=1
c%ivstart=1
c%ivend=nvec
c%sa_uc=1.
c%teb_nroof_layer=teb_nroof_layer
c%teb_nroad_layer=teb_nroad_layer
c%teb_nwall_layer=teb_nwall_layer
c%urb_d_rf=urb_d_rf
c%urb_d_rd=urb_d_rd
c%urb_d_wl=urb_d_wl
c%teb_nfloor_layer=5
c%dt=dt
c%urb_h_bld=urb_h_bld
c%urb_fr_bld=urb_fr_bld
c%fr_garden=fr_garden
c%urb_h2w=urb_h2w
c%teb_road_dir=teb_road_dir
c%teb_hroad_dir=teb_hroad_dir
c%teb_wall_opt=teb_wall_opt
c%teb_ti_bld=teb_ti_bld_init
c%teb_qi_bld=teb_qi_bld_init
c%urb_alb_rf_so=urb_alb_rf_so
c%urb_alb_rf_th=urb_alb_rf_th
c%materials%hcap_rf=SPREAD(urb_hcap_rf,2,teb_nroof_layer)
c%materials%hcon_rf=SPREAD(urb_hcon_rf,2,teb_nroof_layer)
c%urb_alb_rd_so=urb_alb_rd_so
c%urb_alb_rd_th=urb_alb_rd_th
c%materials%hcap_rd=SPREAD(urb_hcap_rd,2,teb_nroad_layer)
c%materials%hcon_rd=SPREAD(urb_hcon_rd,2,teb_nroad_layer)
c%urb_alb_wl_so=urb_alb_wl_so
c%urb_alb_wl_th=urb_alb_wl_th
c%urb_z0_rd=urb_z0_rd
c%urb_z0_rf=urb_z0_rf
c%urb_z0_snow=urb_z0_snow
c%materials%hcap_wl=SPREAD(urb_hcap_wl,2,teb_nwall_layer)
c%materials%hcon_wl=SPREAD(urb_hcon_wl,2,teb_nwall_layer)
! A bare FAI is isotropic within each cell. Without a base assignment,
! use the cell's mean windward projection for all eight directions.
IF(ANY(a%name=='teb_fai' .AND. a%profile_cell<0)) THEN
  CALL check_values(path,a,'teb_fai',teb_fai,'expected finite positive FAI',0.,open_lo=.TRUE.)
  c%teb_fai=SPREAD(teb_fai,2,SIZE(c%teb_fai,2))
ELSE IF(.NOT.ANY(a%name=='teb_fai' .AND. a%profile_cell==0)) THEN
  DO k=1,nvec
    c%teb_fai(k,:)=TEB_WALL_AREA_INDEX(urb_h2w(k),urb_fr_bld(k))/XPI
  END DO
END IF
! Apply per-cell overrides last, regardless of the order in the file.
DO j=1,SIZE(a)
  IF(a(j)%profile_cell==0) CALL read_column_profile(a(j),c,path)
END DO
DO j=1,SIZE(a)
  IF(a(j)%profile_cell>0) CALL read_column_profile(a(j),c,path)
END DO
! Explicit inputs were checked before broadcasting. Geometric defaults are
! isotropic and have no assignment line, even when another cell has one.
CALL check_values(path,a(:0),'teb_fai',c%teb_fai(:,1),'expected finite positive FAI from geometry',0.,open_lo=.TRUE.)
c%teb_itype_bem=teb_ctype_bem
c%teb_lbem_ac=teb_lbem_ac
c%teb_itype_natvent=teb_ctype_natvent
c%teb_itype_bem_cool=teb_ctype_bem_cool
c%teb_itype_bem_heat=teb_ctype_bem_heat
c%teb_frac_gz=teb_frac_gz
c%teb_tcool_target=teb_tcool_target
c%teb_theat_target=teb_theat_target
c%teb_zresidential=teb_zresidential
c%teb_dt_res=teb_dt_res
c%teb_dt_off=teb_dt_off
c%teb_bem_inf=teb_bem_inf
c%teb_bem_vent=teb_bem_vent
c%teb_bem_cop=teb_bem_cop
c%teb_cap_sys_rat=teb_cap_sys_rat
c%teb_m_sys_rat=teb_m_sys_rat
c%teb_cap_sys_heat=teb_cap_sys_heat
c%ahf_traffic=ahf_traffic
c%ahf_industry=ahf_industry
c%teb_ctype_wind=teb_ctype_wind
c%teb_ctype_exch_road=teb_ctype_exch_rd
c%teb_ctype_exch_roof=teb_ctype_exch_rf
c%teb_ctype_exch_canyon=teb_ctype_exch_canyon
c%teb_ctype_z0_town_dyncorr=z0_town_dyncorr
c%teb_ctype_zd_town_dyncorr=zd_town_dyncorr
c%teb_lgarden=teb_lgarden
c%teb_type_garden=teb_ctype_garden
c%teb_z0_gd=urb_z0_gdn
c%urb_z0_o_z0h_gdn=urb_z0_o_z0h_gdn
c%teb_alb_gd=urb_alb_gdn
c%teb_emis_gd=urb_emis_gdn
c%teb_lgreenroof=teb_lgreenroof
c%teb_type_greenroof=teb_ctype_greenroof
c%teb_frac_gr=teb_frac_gr
c%teb_z0_gr=urb_z0_grf
c%urb_z0_o_z0h_grf=urb_z0_o_z0h_grf
c%teb_alb_gr=urb_alb_grf
c%teb_emis_gr=urb_emis_grf
c%teb_lsolar_panel=teb_lsolar_panel
c%teb_fr_panel=teb_fr_panel
c%teb_lroad_irrig=teb_lroad_irrig
c%teb_rd_irrig_start_m=teb_rd_irrig_start_m
c%teb_rd_irrig_end_m=teb_rd_irrig_end_m
c%teb_rd_irrig_start_h=teb_rd_irrig_start_h
c%teb_rd_irrig_end_h=teb_rd_irrig_end_h
c%teb_rd_irrig_sum=teb_rd_irrig_sum
c%teb_utc_hour=teb_utc_hour
c%teb_lshade=teb_lshade
c%urb_z0_town=teb_ctype_z0_town
c%teb_ctype_z0_o_z0h_rd=teb_ctype_z0_o_z0h_rd
c%teb_ctype_z0_o_z0h_rf=teb_ctype_z0_o_z0h_rf
c%teb_ctype_z0_o_z0h_town=teb_ctype_z0_o_z0h_town
c%teb_ctype_z0_o_z0h_gdn=teb_ctype_z0_o_z0h_gdn
c%teb_ctype_z0_o_z0h_grf=teb_ctype_z0_o_z0h_grf
c%urb_zd_town=teb_ctype_zd_town
c%teb_lcbs_scheme=teb_lcbs_scheme
c%teb_tau_hw_thresh=teb_cbs_hw_thresh
c%teb_tau_hw_width=teb_cbs_hw_width
! Resolve each column as in TEB_FILL_DERIVED, including the default FAI.
DO k=1,nvec
  CALL URB_AERO_PARAMS(teb_ctype_z0_town,teb_ctype_zd_town,urb_h_bld(k:k),urb_fr_bld(k:k),c%teb_fai(k:k,:),z0,zd)
  CALL check_town_lengths(path,o,k,urb_h_bld(k),z0(1),zd(1))
END DO
c%teb_lgreenroof_ext=teb_ctype_greenroof=='EXT' .OR. teb_ctype_greenroof=='EXT_NEU'
c%teb_tch_gd=XUNDEF
c%teb_tcm_gd=XUNDEF
c%teb_ustar_town=0.2
c%teb_cd_greenroof_atm=XUNDEF
! Preserve ordinary-offline external-surface initialization and its call order.
c%t=290.3
c%ps=98872.90000
c%teb_ts_gd=275.
c%teb_ts_gr=275.
c%teb_qs_gd=0.00380
c%teb_qs_gr=0.00380
IF(teb_ctype_garden=='EXT' .OR. teb_ctype_garden=='EXT_NEU') THEN
  c%teb_ts_gd=c%t
  c%teb_qs_gd=proxy_phu_gdn*QSAT(c%teb_ts_gd,c%ps)
END IF
IF(c%teb_lgreenroof_ext) THEN
  c%teb_ts_gr=c%t
  c%teb_qs_gr=proxy_phu_grf*QSAT(c%teb_ts_gr,c%ps)
END IF
END SUBROUTINE READ_OFFLINE_PARAMETERS

SUBROUTINE check_layer_depths(path,a,key,depths)
CHARACTER(LEN=*), INTENT(IN) :: path,key
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)
REAL, INTENT(IN) :: depths(:)
CALL check_values(path,a,key,depths,'layer depths must be finite and positive',0.,open_lo=.TRUE.,axis='layer')
IF(ANY(depths==XUNDEF)) CALL fail(path,key,line_of(a,key),'explicit profile required for this layer count')
END SUBROUTINE check_layer_depths

SUBROUTINE read_column_profile(a,c,path)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
TYPE(TEB_BLOCK),INTENT(INOUT)::c
CHARACTER(LEN=*),INTENT(IN)::path
SELECT CASE(a%name)
CASE('teb_fai')
  CALL set_profile(a,c%teb_fai,path)
CASE('urb_hcap_rf')
  CALL set_profile(a,c%materials%hcap_rf,path)
CASE('urb_hcon_rf')
  CALL set_profile(a,c%materials%hcon_rf,path)
CASE('urb_hcap_rd')
  CALL set_profile(a,c%materials%hcap_rd,path)
CASE('urb_hcon_rd')
  CALL set_profile(a,c%materials%hcon_rd,path)
CASE('urb_hcap_wl')
  CALL set_profile(a,c%materials%hcap_wl,path)
CASE('urb_hcon_wl')
  CALL set_profile(a,c%materials%hcon_wl,path)
END SELECT
END SUBROUTINE read_column_profile

SUBROUTINE set_profile(a,target,path)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
REAL,INTENT(INOUT)::target(:,:)
CHARACTER(LEN=*),INTENT(IN)::path
REAL::profile(SIZE(target,2))
INTEGER::cell
cell=a%profile_cell
IF(cell>SIZE(target,1)) THEN
  IF(a%name=='teb_fai') CALL fail(path,a%name,a%line,'FAI cell index out of range')
  CALL fail(path,a%name,a%line,'material cell index out of range')
END IF
CALL read_profile_values(a,path,profile)
IF(cell==0) THEN
  target=SPREAD(profile,1,SIZE(target,1))
ELSE
  target(cell,:)=profile
END IF
END SUBROUTINE set_profile

SUBROUTINE read_z0h_rule(path,o,key,spec)
CHARACTER(LEN=*),INTENT(IN)::path,key,spec
TYPE(NML_ASSIGNMENT),INTENT(IN)::o(:)
TYPE(TEB_Z0H_RULE_t)::rule
LOGICAL::valid

CALL TEB_PARSE_Z0H(spec,rule,valid)
IF (.NOT.valid) CALL fail(path,key,line_of(o,key),'expected a finite ratio >= 1, KANDA07 or BRUT82, got '//TRIM(spec))
END SUBROUTINE read_z0h_rule

SUBROUTINE read_vegetation_rule(path,o,a,suffix,spec,model,enabled,ratios)
CHARACTER(LEN=*),INTENT(IN)::path,suffix,spec,model
TYPE(NML_ASSIGNMENT),INTENT(IN)::o(:),a(:)
LOGICAL,INTENT(IN)::enabled
REAL,INTENT(OUT)::ratios(:)
TYPE(TEB_Z0H_RULE_t)::rule
CHARACTER(LEN=:),ALLOCATABLE::key,data_key
LOGICAL::valid

key='teb_ctype_z0_o_z0h_'//suffix
data_key='urb_z0_o_z0h_'//suffix
CALL TEB_PARSE_Z0H(spec,rule,valid,model,enabled)
IF (.NOT.valid) CALL fail(path,key,line_of(o,key), &
  'expected a finite ratio >= 1 below XUNDEF or EXTERNAL for an enabled EXT or EXT_NEU surface, got '//TRIM(spec))
! Both the offline emulator and the host call must use the same ratios.
IF(rule%CFORM=='EXTERNAL') THEN
  IF(.NOT.supplied(a,data_key)) CALL fail(path,key,line_of(o,key),'EXTERNAL requires &tebparams '//data_key)
  ratios=XUNDEF
ELSE
  IF(supplied(a,data_key)) CALL fail(path,data_key,line_of(a,data_key), &
    'use &tebopts '//key//' for a constant ratio. Per-cell data require '//key//"='EXTERNAL' with EXT or EXT_NEU")
  ratios=rule%XRATIO
END IF
END SUBROUTINE read_vegetation_rule

END MODULE TEB_OFFLINE_NAMELISTS
