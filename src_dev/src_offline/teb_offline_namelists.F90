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
!!        Resolve cell lists, common profiles and per-cell overrides for
!!        FAI, layer thickness, heat capacity and conductivity.
!!        Accept scalar or per-cell road, roof and snow roughness lengths.
!!        Read numeric or named heat roughness and external ratio data.
!!        Use the library's shared TEB/BEM options and bind external ratios
!!        from the original offline input grid.
!!        Read all driver options once before allocating column arrays.
!!        Check geometry using the resolved neutral town length rules.
!!        Share the geometric FAI default with the control driver.
!-------------------------------------------------------------------------------
MODULE TEB_OFFLINE_NAMELISTS
USE TEB_OFFLINE_HOST, ONLY: BLOCK_CONFIG, TEB_BLOCK, allocate_block
USE TEB_GEOMETRY, ONLY: TEB_DEFAULT_FAI
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, assignment_text, &
                           line_of, supplied, fail, read_profile_values, check_values, check_integer_range, check_geometry, &
                           check_roughness, check_timestep, fail_read, &
                           check_vegetation, check_building, check_surface, check_irrigation, check_initial_state, &
                           check_town_lengths, check_cell_count, check_parameter_values, is_profile
USE MODD_CSTS, ONLY: XPI
USE MODD_SURF_PAR, ONLY: XUNDEF
USE MODD_SNOW_PAR, ONLY: XZ0SN
USE sfc_teb, ONLY: TEB_OPTIONS_t, BEM_OPTIONS_t
USE MODD_TEB_OPTION_n, ONLY: TEB_Z0H_RULE_t
USE TEB_OPTIONS_IO, ONLY: TEB_OPTIONS_FROM_ITEMS, get_option
USE MODD_PROXI_SVAT_PAR, ONLY: XZ0_GD, XZ0_GR, proxy_phu_gdn, proxy_phu_grf
USE MODE_THERMOS, ONLY: QSAT
USE MODI_URB_AERO_PARAMS, ONLY: URB_AERO_PARAMS
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INT32
IMPLICIT NONE
PRIVATE
PUBLIC :: READ_OFFLINE_PARAMETERS
CONTAINS
SUBROUTINE READ_OFFLINE_OPTIONS(path,o,cfg,nroof,nroad,nwall)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
TYPE(BLOCK_CONFIG), INTENT(INOUT) :: cfg
INTEGER, INTENT(OUT) :: nroof,nroad,nwall
INTEGER :: nvec

! Model-file defaults also apply when the test harness supplied settings.
nvec=1
nroof=5
nroad=5
nwall=5
cfg%dt=300.
cfg%model_log=.TRUE.
cfg%write_emu=.TRUE.
cfg%write_runoff=.TRUE.
cfg%test_dump=.FALSE.
CALL get_option(o,path,'nvec',nvec)
CALL get_option(o,path,'teb_nroof_layer',nroof)
CALL get_option(o,path,'teb_nroad_layer',nroad)
CALL get_option(o,path,'teb_nwall_layer',nwall)
CALL get_option(o,path,'dt',cfg%dt)
CALL get_option(o,path,'teb_lwrite_output',cfg%model_log)
CALL get_option(o,path,'teb_lwrite_emu',cfg%write_emu)
CALL get_option(o,path,'teb_lwrite_runoff',cfg%write_runoff)
CALL get_option(o,path,'teb_lwrite_test_dump',cfg%test_dump)
CALL check_integer_range(path,o,'nvec',nvec,1,'must be positive')
CALL check_integer_range(path,o,'teb_nroof_layer',nroof,1,'must be positive')
CALL check_integer_range(path,o,'teb_nroad_layer',nroad,1,'must be positive')
CALL check_integer_range(path,o,'teb_nwall_layer',nwall,1,'must be positive')
IF (cfg%test_mode .AND. cfg%nvec>0 .AND. cfg%nvec/=nvec) &
  CALL fail(path,'nvec',line_of(o,'nvec'),'differs from block_test nvec')
cfg%nvec=nvec
CALL check_timestep(path,o,cfg%dt)
END SUBROUTINE READ_OFFLINE_OPTIONS

SUBROUTINE READ_OFFLINE_PARAMETERS(path,c,cfg,topts,bopts,z0h_specs,town_specs)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(TEB_BLOCK), INTENT(OUT) :: c
TYPE(BLOCK_CONFIG), INTENT(INOUT) :: cfg
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
CHARACTER(LEN=16), INTENT(OUT) :: z0h_specs(5),town_specs(2)
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: a(:),o(:)
CHARACTER(LEN=:), ALLOCATABLE :: text,body
CHARACTER(LEN=1024) :: message
INTEGER :: nvec,rc,j,k
INTEGER :: teb_nroof_layer, teb_nroad_layer, teb_nwall_layer
LOGICAL :: found
REAL :: z0(1), zd(1)
REAL, ALLOCATABLE :: urb_h_bld(:)
REAL, ALLOCATABLE :: urb_fr_bld(:)
REAL, ALLOCATABLE :: fr_garden(:)
REAL, ALLOCATABLE :: urb_h2w(:)
REAL, ALLOCATABLE :: teb_road_dir(:)
REAL, ALLOCATABLE :: teb_ti_bld_init(:)
REAL, ALLOCATABLE :: teb_qi_bld_init(:)
REAL, ALLOCATABLE :: urb_alb_rf_so(:)
REAL, ALLOCATABLE :: urb_alb_rf_th(:)
REAL, ALLOCATABLE :: urb_emis_rf(:)
REAL, ALLOCATABLE :: urb_alb_rd_so(:)
REAL, ALLOCATABLE :: urb_alb_rd_th(:)
REAL, ALLOCATABLE :: urb_emis_rd(:)
REAL, ALLOCATABLE :: urb_alb_wl_so(:)
REAL, ALLOCATABLE :: urb_alb_wl_th(:)
REAL, ALLOCATABLE :: urb_emis_wl(:)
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
REAL, ALLOCATABLE :: urb_z0_gdn(:)
REAL, ALLOCATABLE :: urb_z0_o_z0h_gdn(:)
REAL, ALLOCATABLE :: urb_alb_gdn(:)
REAL, ALLOCATABLE :: urb_emis_gdn(:)
REAL, ALLOCATABLE :: teb_frac_gr(:)
REAL, ALLOCATABLE :: urb_z0_grf(:)
REAL, ALLOCATABLE :: urb_z0_o_z0h_grf(:)
REAL, ALLOCATABLE :: urb_alb_grf(:)
REAL, ALLOCATABLE :: urb_emis_grf(:)
REAL, ALLOCATABLE :: teb_fr_panel(:)
REAL, ALLOCATABLE :: teb_rd_irrig_start_m(:)
REAL, ALLOCATABLE :: teb_rd_irrig_end_m(:)
REAL, ALLOCATABLE :: teb_rd_irrig_start_h(:)
REAL, ALLOCATABLE :: teb_rd_irrig_end_h(:)
REAL, ALLOCATABLE :: teb_rd_irrig_sum(:)
INTEGER :: teb_utc_hour
REAL, ALLOCATABLE :: urb_z0_rd(:), urb_z0_rf(:), urb_z0_snow(:)
NAMELIST /tebparams/ &
  urb_h_bld, urb_fr_bld, &
  fr_garden, urb_h2w, teb_road_dir, &
  teb_ti_bld_init, teb_qi_bld_init, urb_alb_rf_so, &
  urb_alb_rf_th, urb_emis_rf, urb_alb_rd_so, urb_alb_rd_th, urb_emis_rd, &
  urb_alb_wl_so, urb_alb_wl_th, urb_emis_wl, &
  teb_frac_gz, &
  teb_tcool_target, teb_theat_target, teb_zresidential, &
  teb_dt_res, teb_dt_off, teb_bem_inf, &
  teb_bem_vent, teb_bem_cop, teb_cap_sys_rat, &
  teb_m_sys_rat, teb_cap_sys_heat, ahf_traffic, &
  ahf_industry, urb_z0_gdn, &
  urb_z0_o_z0h_gdn, urb_alb_gdn, urb_emis_gdn, &
  teb_frac_gr, urb_z0_grf, urb_z0_o_z0h_grf, &
  urb_alb_grf, urb_emis_grf, proxy_phu_gdn, &
  proxy_phu_grf, teb_fr_panel, teb_rd_irrig_start_m, &
  teb_rd_irrig_end_m, teb_rd_irrig_start_h, teb_rd_irrig_end_h, &
  teb_rd_irrig_sum, teb_utc_hour, &
  urb_z0_rd, urb_z0_rf, urb_z0_snow
CALL read_text(path,text)
CALL scan_group(text,'tebopts',o,found,path,.FALSE.)
CALL TEB_OPTIONS_FROM_ITEMS(path,o,topts,bopts,z0h_specs,town_specs)
CALL READ_OFFLINE_OPTIONS(path,o,cfg,teb_nroof_layer,teb_nroad_layer,teb_nwall_layer)
nvec=cfg%nvec
CALL scan_group(text,'tebparams',a,found,path,.FALSE.)
IF(.NOT.found) CALL fail(path,'tebparams',0,'missing namelist group')
CALL check_items(a,path,'tebparams',.FALSE.)
ALLOCATE(urb_h_bld(nvec))
ALLOCATE(urb_fr_bld(nvec))
ALLOCATE(fr_garden(nvec))
ALLOCATE(urb_h2w(nvec))
ALLOCATE(teb_road_dir(nvec))
ALLOCATE(teb_ti_bld_init(nvec))
ALLOCATE(teb_qi_bld_init(nvec))
ALLOCATE(urb_alb_rf_so(nvec))
ALLOCATE(urb_alb_rf_th(nvec))
ALLOCATE(urb_alb_rd_so(nvec))
ALLOCATE(urb_alb_rd_th(nvec))
ALLOCATE(urb_alb_wl_so(nvec))
ALLOCATE(urb_alb_wl_th(nvec))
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
urb_h_bld=20.
urb_fr_bld=0.62
fr_garden=0.2
urb_h2w=1.38158
teb_road_dir=0.0
teb_ti_bld_init=XUNDEF
teb_qi_bld_init=XUNDEF
urb_alb_rf_so=0.40
urb_alb_rf_th=XUNDEF
urb_emis_rf=XUNDEF
urb_alb_rd_so=0.08
urb_alb_rd_th=XUNDEF
urb_emis_rd=XUNDEF
urb_alb_wl_so=0.32
urb_alb_wl_th=XUNDEF
urb_emis_wl=XUNDEF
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
urb_z0_gdn=XZ0_GD
urb_alb_gdn=0.15
urb_emis_gdn=0.98
teb_frac_gr=0.0
urb_z0_grf=XZ0_GR
urb_alb_grf=0.15
urb_emis_grf=0.98
proxy_phu_gdn=0.7
proxy_phu_grf=0.7
teb_fr_panel=0.
teb_rd_irrig_start_m=6.
teb_rd_irrig_end_m=8.
teb_rd_irrig_start_h=6.
teb_rd_irrig_end_h=9.
teb_rd_irrig_sum=1.
teb_utc_hour=3
urb_z0_rd=0.05
urb_z0_rf=0.15
urb_z0_snow=XZ0SN
CALL read_vegetation_ratio(path,o,a,'gdn',topts%TZ0H_GARDEN,urb_z0_o_z0h_gdn)
CALL read_vegetation_ratio(path,o,a,'grf',topts%TZ0H_GREENROOF,urb_z0_o_z0h_grf)
DO j=1,SIZE(a)
  IF(is_profile(a(j)%name)) CYCLE
  CALL check_cell_count(a(j),path,nvec)
  CALL check_parameter_values(a(j),path)
  body=assignment_text('tebparams',a(j))
  READ(body,NML=tebparams,IOSTAT=rc,IOMSG=message)
  IF(rc/=0) CALL fail_read(path,a(j),message)
END DO
DO j=1,SIZE(a)
  IF(is_profile(a(j)%name)) CYCLE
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
  CASE('urb_alb_rd_so')
    urb_alb_rd_so=urb_alb_rd_so(1)
  CASE('urb_alb_rd_th')
    urb_alb_rd_th=urb_alb_rd_th(1)
  CASE('urb_alb_wl_so')
    urb_alb_wl_so=urb_alb_wl_so(1)
  CASE('urb_alb_wl_th')
    urb_alb_wl_th=urb_alb_wl_th(1)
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
  topts%LGARDEN,topts%LGREENROOF,topts%LSOLAR_PANEL,topts%CBEM)
CALL check_values(path,a,'teb_road_dir',teb_road_dir)
CALL check_roughness(path,a,urb_z0_rd,urb_z0_rf,urb_z0_snow)
CALL check_values(path,a,'ahf_traffic',ahf_traffic)
CALL check_values(path,a,'ahf_industry',ahf_industry)
CALL check_values(path,a,'teb_theat_target',teb_theat_target)
CALL check_values(path,a,'teb_dt_res',teb_dt_res)
CALL check_values(path,a,'teb_dt_off',teb_dt_off)
CALL check_building(path,a,topts%CBEM,bopts%LBEM_AC,bopts%CCOOL_COIL,bopts%CHEAT_COIL, &
  teb_zresidential,teb_bem_inf,teb_bem_vent,teb_bem_cop,teb_cap_sys_rat,teb_m_sys_rat,teb_cap_sys_heat)
CALL check_irrigation(path,a,topts%LROAD_IRRIG,teb_rd_irrig_start_m,teb_rd_irrig_end_m, &
  teb_rd_irrig_start_h,teb_rd_irrig_end_h,teb_rd_irrig_sum)
CALL check_surface(path,a,'rf',urb_alb_rf_so,urb_emis_rf,urb_alb_rf_th,0.03)
CALL check_surface(path,a,'rd',urb_alb_rd_so,urb_emis_rd,urb_alb_rd_th,0.04)
CALL check_surface(path,a,'wl',urb_alb_wl_so,urb_emis_wl,urb_alb_wl_th,0.03)
CALL check_vegetation(path,a,'gdn',urb_z0_gdn,urb_alb_gdn,urb_emis_gdn,urb_z0_o_z0h_gdn,XUNDEF,proxy_phu_gdn)
CALL check_vegetation(path,a,'grf',urb_z0_grf,urb_alb_grf,urb_emis_grf,urb_z0_o_z0h_grf,XUNDEF,proxy_phu_grf)
CALL check_initial_state(path,a,teb_ti_bld_init,teb_qi_bld_init,teb_tcool_target,XUNDEF)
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
c%iblock=1
c%ivstart=1
c%ivend=nvec
c%sa_uc=1.
c%teb_nroof_layer=teb_nroof_layer
c%teb_nroad_layer=teb_nroad_layer
c%teb_nwall_layer=teb_nwall_layer
c%teb_nfloor_layer=5
c%dt=cfg%dt
c%urb_h_bld=urb_h_bld
c%urb_fr_bld=urb_fr_bld
c%fr_garden=fr_garden
c%urb_h2w=urb_h2w
c%teb_road_dir=teb_road_dir
c%teb_ti_bld=teb_ti_bld_init
c%teb_qi_bld=teb_qi_bld_init
c%urb_alb_rf_so=urb_alb_rf_so
c%urb_alb_rf_th=urb_alb_rf_th
c%materials%hcap_rf=1580000.
c%materials%hcon_rf=1.15
c%urb_alb_rd_so=urb_alb_rd_so
c%urb_alb_rd_th=urb_alb_rd_th
c%materials%hcap_rd=1740000.
c%materials%hcon_rd=0.82
c%urb_alb_wl_so=urb_alb_wl_so
c%urb_alb_wl_th=urb_alb_wl_th
c%urb_z0_rd=urb_z0_rd
c%urb_z0_rf=urb_z0_rf
c%urb_z0_snow=urb_z0_snow
c%materials%hcap_wl=1580000.
c%materials%hcon_wl=1.15
! Defaults are resolved on the original input grid before scattering.
DO k=1,nvec
  c%teb_fai(k,:)=TEB_DEFAULT_FAI(urb_h2w(k),urb_fr_bld(k),XPI)
END DO
! Apply per-cell overrides last, regardless of the order in the file.
DO j=1,SIZE(a)
  IF(is_profile(a(j)%name) .AND. a(j)%profile_cell==0) CALL read_column_profile(a(j),c,path)
END DO
DO j=1,SIZE(a)
  IF(a(j)%profile_cell>0) CALL read_column_profile(a(j),c,path)
END DO
CALL check_layer_depths(path,a,'urb_d_rf',c%materials%d_rf)
CALL check_layer_depths(path,a,'urb_d_rd',c%materials%d_rd)
CALL check_layer_depths(path,a,'urb_d_wl',c%materials%d_wl)
! Explicit inputs were checked before broadcasting. Geometric defaults are
! isotropic and have no assignment line, even when another cell has one.
CALL check_values(path,a(:0),'teb_fai',c%teb_fai(:,1),'expected finite positive FAI from geometry',0.,open_lo=.TRUE.)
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
c%teb_z0_gd=urb_z0_gdn
c%urb_z0_o_z0h_gdn=urb_z0_o_z0h_gdn
c%teb_alb_gd=urb_alb_gdn
c%teb_emis_gd=urb_emis_gdn
c%teb_frac_gr=teb_frac_gr
c%teb_z0_gr=urb_z0_grf
c%urb_z0_o_z0h_grf=urb_z0_o_z0h_grf
c%teb_alb_gr=urb_alb_grf
c%teb_emis_gr=urb_emis_grf
c%teb_fr_panel=teb_fr_panel
c%teb_rd_irrig_start_m=teb_rd_irrig_start_m
c%teb_rd_irrig_end_m=teb_rd_irrig_end_m
c%teb_rd_irrig_start_h=teb_rd_irrig_start_h
c%teb_rd_irrig_end_h=teb_rd_irrig_end_h
c%teb_rd_irrig_sum=teb_rd_irrig_sum
c%teb_utc_hour=teb_utc_hour
! Resolve each column as in TEB_FILL_DERIVED, including the default FAI.
DO k=1,nvec
  CALL URB_AERO_PARAMS(topts%TZ0_TOWN,topts%TZD_TOWN,urb_h_bld(k:k),urb_fr_bld(k:k),c%teb_fai(k:k,:),z0,zd)
  CALL check_town_lengths(path,o,k,urb_h_bld(k),z0(1),zd(1))
END DO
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
IF(topts%CTYPE_GARDEN=='EXT' .OR. topts%CTYPE_GARDEN=='EXT_NEU') THEN
  c%teb_ts_gd=c%t
  c%teb_qs_gd=proxy_phu_gdn*QSAT(c%teb_ts_gd,c%ps)
END IF
IF(topts%LGREENROOF_EXT) THEN
  c%teb_ts_gr=c%t
  c%teb_qs_gr=proxy_phu_grf*QSAT(c%teb_ts_gr,c%ps)
END IF
END SUBROUTINE READ_OFFLINE_PARAMETERS

SUBROUTINE check_layer_depths(path,a,key,depths)
CHARACTER(LEN=*), INTENT(IN) :: path,key
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)
REAL, INTENT(IN) :: depths(:,:)
INTEGER :: k
CHARACTER(LEN=16) :: cell
! Explicit values have been validated. Only missing nondefault depths remain.
DO k=1,SIZE(depths,1)
  IF(.NOT.ANY(depths(k,:)==XUNDEF)) CYCLE
  WRITE(cell,'(I0)') k
  CALL fail(path,key,line_of(a,key),'explicit profile required for this layer count, cell='//TRIM(cell))
END DO
END SUBROUTINE check_layer_depths

SUBROUTINE read_column_profile(a,c,path)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
TYPE(TEB_BLOCK),INTENT(INOUT)::c
CHARACTER(LEN=*),INTENT(IN)::path
SELECT CASE(a%name)
CASE('teb_fai')
  CALL set_profile(a,c%teb_fai,path)
CASE('urb_d_rf')
  CALL set_profile(a,c%materials%d_rf,path)
CASE('urb_d_rd')
  CALL set_profile(a,c%materials%d_rd,path)
CASE('urb_d_wl')
  CALL set_profile(a,c%materials%d_wl,path)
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
! Pre-migration FAI and thermal profiles swapped the meanings of bare
! lists and (:). Equal extents are the only ambiguous multi-value case.
IF(cell==0 .AND. a%count>1 .AND. a%count==SIZE(target,1) .AND. &
   a%count==SIZE(target,2) .AND. INDEX(a%name,'urb_d_')/=1) THEN
  IF(a%cell_list) THEN
    WRITE(*,'(A,I0,A)') 'WARNING '//TRIM(path)//' line ',a%line,': '//TRIM(a%name)// &
      '(:) is a cell list. Remove (:) for a common profile.'
  ELSE
    WRITE(*,'(A,I0,A)') 'WARNING '//TRIM(path)//' line ',a%line,': '//TRIM(a%name)// &
      ' is a common profile. Use (:) for a cell list.'
  END IF
END IF
IF(a%cell_list) THEN
  BLOCK
    REAL :: cells(SIZE(target,1))
    CALL read_profile_values(a,path,cells,XUNDEF)
    target=SPREAD(cells,2,SIZE(target,2))
  END BLOCK
  RETURN
END IF
CALL read_profile_values(a,path,profile,XUNDEF)
IF(cell==0) THEN
  target=SPREAD(profile,1,SIZE(target,1))
ELSE
  target(cell,:)=profile
END IF
END SUBROUTINE set_profile

SUBROUTINE read_vegetation_ratio(path,o,a,suffix,rule,ratios)
CHARACTER(LEN=*), INTENT(IN) :: path,suffix
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:),a(:)
TYPE(TEB_Z0H_RULE_t), INTENT(IN) :: rule
REAL, INTENT(OUT) :: ratios(:)
CHARACTER(LEN=:), ALLOCATABLE :: key,data_key

key='teb_ctype_z0_o_z0h_'//suffix
data_key='urb_z0_o_z0h_'//suffix
! Both the offline emulator and the host call must use the same ratios.
IF(rule%CFORM=='EXTERNAL') THEN
  IF(.NOT.supplied(a,data_key)) CALL fail(path,key,line_of(o,key),'EXTERNAL requires &tebparams '//data_key)
  ratios=XUNDEF
ELSE
  IF(supplied(a,data_key)) CALL fail(path,data_key,line_of(a,data_key), &
    'use &tebopts '//key//' for a constant ratio. Per-cell data require '//key//"='EXTERNAL' with EXT or EXT_NEU")
  ratios=rule%XRATIO
END IF
END SUBROUTINE read_vegetation_ratio

END MODULE TEB_OFFLINE_NAMELISTS
