!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      Pre-repository -- Maria Tarasova (MT)
!!        Configure the standalone host through model/forcing namelists.
!!      09/2026 -- mvarentsov
!!        Validate namelist input and configurable diagnostic surface properties.
!!      11/2026 -- mvarentsov
!!        Share strict options/parameters and scalar-or-nvec expansion.
!!        Read timestep and named scheme selectors from common options,
!!        translating them to the unchanged API and retaining legacy input.
!!        Read independent road, roof and canyon exchange algorithms.
!!        Read the scalar road, roof and snow momentum roughness lengths.
!!        Configure the town roughness rule in tebopts.
!!        Read thermal roughness rules and per-column vegetation ratios.
!!        Keep scalar CBS settings together in tebopts for split namelists.
!!        Read layer counts and one positive depth profile per surface.
!!        Read the named canyon wind scheme in both model namelist formats.
!!        Read the dynamic town roughness and displacement rules in tebopts.
!!        Derive omitted frontal area indices from each cell's wall area.
!!        Retire the monolithic parameter group.
!!      12/2026 -- mvarentsov
!!        Resolve common and per-cell material layers from the existing keys.
!!        Read and validate model input through the shared offline scanner.
!!        Validate numerical inputs before distributing cells to blocks.
!!        Resolve cell lists, common profiles and per-cell overrides for
!!        FAI, layer thickness, heat capacity and conductivity.
!!        Accept scalar or per-cell road, roof and snow roughness lengths.
!!        Read numeric or named heat roughness and external ratio data.
!!        Use the library's shared TEB/BEM options and bind external ratios
!!        from the original offline input grid.
!!        Read driver options before allocating column arrays. Use the
!!        shared parameter reader for cell lists and scalar expansion.
!!        Check geometry using the resolved neutral town length rules.
!!        Share the geometric FAI default with the control driver.
!!        Resolve inputs in host-owned TEB and BEM parameter blocks.
!!        Split driver input from layer counts and CSV selection.
!!        Read vegetation, panel, irrigation and building start values
!!        into the input blocks before the host initializes state.
!!        Resolve the vegetation source defaults and initialize physical
!!        emulator properties separately from block configuration.
!-------------------------------------------------------------------------------
MODULE TEB_OFFLINE_NAMELISTS
USE TEB_OFFLINE_HOST, ONLY: BLOCK_CONFIG, TEB_BLOCK, allocate_block, set_block_emissivity
USE TEB_GEOMETRY, ONLY: TEB_DEFAULT_FAI
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, &
                           line_of, supplied, fail, read_profile_values, check_values, read_offline_options, check_geometry, &
                           check_roughness, get_parameter, &
                           check_vegetation, check_building, check_surface, check_irrigation, check_initial_state, &
                           check_town_lengths, is_profile
USE MODD_CSTS, ONLY: XPI
USE MODD_SURF_PAR, ONLY: XUNDEF
USE MODD_SNOW_PAR, ONLY: XZ0SN
USE sfc_teb, ONLY: TEB_OPTIONS_t, BEM_OPTIONS_t, TEB_LOG_OPTIONS_t
USE MODD_TEB_OPTION_n, ONLY: TEB_Z0H_RULE_t, TEB_EXTERNAL_SURFACE, XTEB_USE_EXT, &
                             TEB_DEFAULT_VEG_RATIO
USE TEB_OPTIONS_IO, ONLY: TEB_OPTIONS_FROM_ITEMS
USE MODE_THERMOS, ONLY: QSAT
USE MODI_URB_AERO_PARAMS, ONLY: URB_AERO_PARAMS
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INT32
IMPLICIT NONE
PRIVATE
PUBLIC :: READ_OFFLINE_PARAMETERS
CONTAINS
SUBROUTINE READ_OFFLINE_PARAMETERS(path,c,cfg,topts,bopts,z0h_specs,town_specs,logopts,log_lines)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(TEB_BLOCK), INTENT(OUT) :: c
TYPE(BLOCK_CONFIG), INTENT(INOUT) :: cfg
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
CHARACTER(LEN=16), INTENT(OUT) :: z0h_specs(5),town_specs(2)
TYPE(TEB_LOG_OPTIONS_t), INTENT(OUT) :: logopts      ! Shared main CSV switch and raw indices
INTEGER, INTENT(OUT)                 :: log_lines(2) ! Block and cell lines, zero for omitted selectors
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: a(:),o(:)
CHARACTER(LEN=:), ALLOCATABLE :: text
INTEGER :: nvec,j,k
LOGICAL :: found
REAL :: z0(1), zd(1)
REAL, ALLOCATABLE :: urb_h_bld(:)
REAL, ALLOCATABLE :: urb_fr_bld(:)
REAL, ALLOCATABLE :: fr_garden(:)
REAL, ALLOCATABLE :: urb_h2w(:)
REAL, ALLOCATABLE :: teb_road_dir(:)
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
REAL, ALLOCATABLE :: teb_cap_sys_heat(:)
REAL, ALLOCATABLE :: ahf_traffic(:)
REAL, ALLOCATABLE :: ahf_industry(:)
REAL, ALLOCATABLE :: teb_frac_gr(:)
INTEGER :: teb_utc_hour
REAL, ALLOCATABLE :: urb_z0_rd(:), urb_z0_rf(:), urb_z0_snow(:)

CALL read_text(path,text)
CALL scan_group(text,'tebopts',o,found,path,.FALSE.)
CALL TEB_OPTIONS_FROM_ITEMS(path,o,topts,bopts,z0h_specs,town_specs,logopts)
log_lines=[line_of(o,'teb_log_block',1),line_of(o,'teb_log_cell',1)]
CALL read_offline_options(text,path,.FALSE.,nvec,cfg%dt,cfg%write_emu,cfg%write_runoff,cfg%test_dump, &
                          MERGE(cfg%nvec,0,cfg%test_mode))
cfg%nvec=nvec
CALL scan_group(text,'tebparams',a,found,path,.FALSE.)
IF(.NOT.found) CALL fail(path,'tebparams',0,'missing namelist group')
CALL check_items(a,path,'tebparams',.FALSE.)
! Initialize the new inputs once, before applying namelist overrides.
CALL allocate_block(c,nvec,topts)
ALLOCATE(urb_h_bld(nvec))
ALLOCATE(urb_fr_bld(nvec))
ALLOCATE(fr_garden(nvec))
ALLOCATE(urb_h2w(nvec))
ALLOCATE(teb_road_dir(nvec))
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
ALLOCATE(teb_cap_sys_heat(nvec))
ALLOCATE(ahf_traffic(nvec))
ALLOCATE(ahf_industry(nvec))
ALLOCATE(teb_frac_gr(nvec))
ALLOCATE(urb_emis_rf(nvec))
ALLOCATE(urb_emis_rd(nvec))
ALLOCATE(urb_emis_wl(nvec))
ALLOCATE(urb_z0_rd(nvec),urb_z0_rf(nvec),urb_z0_snow(nvec))
urb_h_bld=20.
urb_fr_bld=0.62
fr_garden=0.2
urb_h2w=1.38158
teb_road_dir=0.0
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
teb_cap_sys_heat=90.
ahf_traffic=0.0
ahf_industry=0.0
teb_frac_gr=0.0
teb_utc_hour=3
urb_z0_rd=0.05
urb_z0_rf=0.15
urb_z0_snow=XZ0SN

CALL get_parameter(a,path,'urb_h_bld',            urb_h_bld)
CALL get_parameter(a,path,'urb_fr_bld',           urb_fr_bld)
CALL get_parameter(a,path,'fr_garden',            fr_garden)
CALL get_parameter(a,path,'urb_h2w',              urb_h2w)
CALL get_parameter(a,path,'teb_road_dir',         teb_road_dir)
CALL get_parameter(a,path,'teb_ti_bld_init',      c%BPARAMS%XTI_BLD_INIT)
CALL get_parameter(a,path,'teb_qi_bld_init',      c%BPARAMS%XQI_BLD_INIT)

CALL get_parameter(a,path,'urb_alb_rf_so',        urb_alb_rf_so)
CALL get_parameter(a,path,'urb_alb_rf_th',        urb_alb_rf_th)
CALL get_parameter(a,path,'urb_emis_rf',          urb_emis_rf)
CALL get_parameter(a,path,'urb_alb_rd_so',        urb_alb_rd_so)
CALL get_parameter(a,path,'urb_alb_rd_th',        urb_alb_rd_th)
CALL get_parameter(a,path,'urb_emis_rd',          urb_emis_rd)
CALL get_parameter(a,path,'urb_alb_wl_so',        urb_alb_wl_so)
CALL get_parameter(a,path,'urb_alb_wl_th',        urb_alb_wl_th)
CALL get_parameter(a,path,'urb_emis_wl',          urb_emis_wl)

CALL get_parameter(a,path,'teb_frac_gz',          teb_frac_gz)
CALL get_parameter(a,path,'teb_tcool_target',     teb_tcool_target)
CALL get_parameter(a,path,'teb_theat_target',     teb_theat_target)
CALL get_parameter(a,path,'teb_zresidential',     teb_zresidential)
CALL get_parameter(a,path,'teb_dt_res',           teb_dt_res)
CALL get_parameter(a,path,'teb_dt_off',           teb_dt_off)
CALL get_parameter(a,path,'teb_bem_inf',          teb_bem_inf)
CALL get_parameter(a,path,'teb_bem_vent',         teb_bem_vent)
CALL get_parameter(a,path,'teb_bem_cop',          teb_bem_cop)
CALL get_parameter(a,path,'teb_cap_sys_rat',      c%BPARAMS%XCAP_SYS_RAT_INIT)
CALL get_parameter(a,path,'teb_m_sys_rat',        c%BPARAMS%XM_SYS_RAT_INIT)
CALL get_parameter(a,path,'teb_cap_sys_heat',     teb_cap_sys_heat)
CALL get_parameter(a,path,'ahf_traffic',          ahf_traffic)
CALL get_parameter(a,path,'ahf_industry',         ahf_industry)

CALL get_parameter(a,path,'teb_frac_gr',          teb_frac_gr)
CALL get_parameter(a,path,'proxy_phu_gdn',        c%TPARAMS%XPROXY_PHU_GDN)
CALL get_parameter(a,path,'proxy_phu_grf',        c%TPARAMS%XPROXY_PHU_GRF)

CALL get_parameter(a,path,'teb_fr_panel',         c%TPARAMS%XFRAC_PANEL)
CALL get_parameter(a,path,'teb_rd_irrig_start_m', c%TPARAMS%XRD_START_MONTH)
CALL get_parameter(a,path,'teb_rd_irrig_end_m',   c%TPARAMS%XRD_END_MONTH)
CALL get_parameter(a,path,'teb_rd_irrig_start_h', c%TPARAMS%XRD_START_HOUR)
CALL get_parameter(a,path,'teb_rd_irrig_end_h',   c%TPARAMS%XRD_END_HOUR)
CALL get_parameter(a,path,'teb_rd_irrig_sum',     c%TPARAMS%XRD_24H_IRRIG)
CALL get_parameter(a,path,'teb_utc_hour',         teb_utc_hour)

CALL get_parameter(a,path,'urb_z0_rd',            urb_z0_rd)
CALL get_parameter(a,path,'urb_z0_rf',            urb_z0_rf)
CALL get_parameter(a,path,'urb_z0_snow',          urb_z0_snow)

CALL check_geometry(path,a,o,urb_h_bld,urb_h2w,urb_fr_bld,fr_garden,teb_frac_gr, &
  c%TPARAMS%XFRAC_PANEL,teb_frac_gz,topts%LGARDEN,topts%LGREENROOF,topts%LSOLAR_PANEL,topts%CBEM)
CALL check_values(path,a,'teb_road_dir',teb_road_dir)
CALL check_roughness(path,a,urb_z0_rd,urb_z0_rf,urb_z0_snow)
CALL check_values(path,a,'ahf_traffic',ahf_traffic)
CALL check_values(path,a,'ahf_industry',ahf_industry)
CALL check_values(path,a,'teb_theat_target',teb_theat_target)
CALL check_values(path,a,'teb_dt_res',teb_dt_res)
CALL check_values(path,a,'teb_dt_off',teb_dt_off)
CALL check_building(path,a,topts%CBEM,bopts%LBEM_AC,bopts%CCOOL_COIL,bopts%CHEAT_COIL, &
  teb_zresidential,teb_bem_inf,teb_bem_vent,teb_bem_cop, &
  c%BPARAMS%XCAP_SYS_RAT_INIT,c%BPARAMS%XM_SYS_RAT_INIT,teb_cap_sys_heat)
CALL check_irrigation(path,a,topts%LROAD_IRRIG,c%TPARAMS%XRD_START_MONTH,c%TPARAMS%XRD_END_MONTH, &
  c%TPARAMS%XRD_START_HOUR,c%TPARAMS%XRD_END_HOUR,c%TPARAMS%XRD_24H_IRRIG)
CALL check_surface(path,a,'rf',urb_alb_rf_so,urb_emis_rf,urb_alb_rf_th,0.03)
CALL check_surface(path,a,'rd',urb_alb_rd_so,urb_emis_rd,urb_alb_rd_th,0.04)
CALL check_surface(path,a,'wl',urb_alb_wl_so,urb_emis_wl,urb_alb_wl_th,0.03)
CALL read_vegetation('gdn',TEB_EXTERNAL_SURFACE(topts%LGARDEN,topts%CTYPE_GARDEN), &
                     topts%TZ0H_GARDEN,c%TPARAMS%XPROXY_PHU_GDN, &
                     c%TPARAMS%XZ0_GD,c%TPARAMS%XALB_GD,c%TPARAMS%XEMIS_GD, &
                     c%teb_z0_gd,c%teb_alb_gd,c%teb_emis_gd,c%teb_z0_o_z0h_gd)
CALL read_vegetation('grf',TEB_EXTERNAL_SURFACE(topts%LGREENROOF,topts%CTYPE_GREENROOF), &
                     topts%TZ0H_GREENROOF,c%TPARAMS%XPROXY_PHU_GRF, &
                     c%TPARAMS%XZ0_GR,c%TPARAMS%XALB_GR,c%TPARAMS%XEMIS_GR, &
                     c%teb_z0_gr,c%teb_alb_gr,c%teb_emis_gr,c%teb_z0_o_z0h_gr)
CALL check_initial_state(path,a,c%BPARAMS%XTI_BLD_INIT,c%BPARAMS%XQI_BLD_INIT,teb_tcool_target,XUNDEF)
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
c%iblock=1
c%ivstart=1
c%ivend=nvec
c%sa_uc=1.
c%dt=cfg%dt
c%TPARAMS%XBLD_HEIGHT=urb_h_bld
c%TPARAMS%XBLD=urb_fr_bld
c%TPARAMS%XGARDEN=fr_garden
c%TPARAMS%XCAN_HW_RATIO=urb_h2w
c%TPARAMS%XROAD_DIR=teb_road_dir
c%TPARAMS%XALB_ROOF=urb_alb_rf_so
c%urb_alb_rf_th=urb_alb_rf_th
c%TPARAMS%XHC_ROOF=1580000.
c%TPARAMS%XTC_ROOF=1.15
c%TPARAMS%XALB_ROAD=urb_alb_rd_so
c%urb_alb_rd_th=urb_alb_rd_th
c%TPARAMS%XHC_ROAD=1740000.
c%TPARAMS%XTC_ROAD=0.82
c%TPARAMS%XALB_WALL=urb_alb_wl_so
c%urb_alb_wl_th=urb_alb_wl_th
CALL set_block_emissivity(c)
c%TPARAMS%XZ0_ROAD=urb_z0_rd
c%TPARAMS%XZ0_ROOF=urb_z0_rf
c%TPARAMS%XZ0_SNOW=urb_z0_snow
c%TPARAMS%XHC_WALL=1580000.
c%TPARAMS%XTC_WALL=1.15
! Defaults are resolved on the original input grid before scattering.
DO k=1,nvec
  c%TPARAMS%XFAI(k,:)=TEB_DEFAULT_FAI(urb_h2w(k),urb_fr_bld(k),XPI)
END DO
! Apply per-cell overrides last, regardless of the order in the file.
DO j=1,SIZE(a)
  IF(is_profile(a(j)%name) .AND. a(j)%profile_cell==0) CALL read_column_profile(a(j),c,path)
END DO
DO j=1,SIZE(a)
  IF(a(j)%profile_cell>0) CALL read_column_profile(a(j),c,path)
END DO
CALL check_layer_depths(path,a,'urb_d_rf',c%TPARAMS%XD_ROOF)
CALL check_layer_depths(path,a,'urb_d_rd',c%TPARAMS%XD_ROAD)
CALL check_layer_depths(path,a,'urb_d_wl',c%TPARAMS%XD_WALL)
! Explicit inputs were checked before broadcasting. Geometric defaults are
! isotropic and have no assignment line, even when another cell has one.
CALL check_values(path,a(:0),'teb_fai',c%TPARAMS%XFAI(:,1),'expected finite positive FAI from geometry',0.,open_lo=.TRUE.)
c%BPARAMS%XGR=teb_frac_gz
c%BPARAMS%XTCOOL_TARGET=teb_tcool_target
c%BPARAMS%XTHEAT_TARGET=teb_theat_target
c%TPARAMS%XRESIDENTIAL=teb_zresidential
c%TPARAMS%XDT_RES=teb_dt_res
c%TPARAMS%XDT_OFF=teb_dt_off
c%BPARAMS%XINF=teb_bem_inf
c%BPARAMS%XV_VENT=teb_bem_vent
c%BPARAMS%XCOP_RAT=teb_bem_cop
c%BPARAMS%XCAP_SYS_HEAT=teb_cap_sys_heat
c%TPARAMS%XH_TRAFFIC_MEAN=ahf_traffic
c%TPARAMS%XH_INDUSTRY=ahf_industry
c%TPARAMS%XGREENROOF=teb_frac_gr
c%TPARAMS%NUTC_HOUR(:)=teb_utc_hour
! Resolve each column as in TEB_COMPUTE_DERIVED, including the default FAI.
DO k=1,nvec
  CALL URB_AERO_PARAMS(topts%TZ0_TOWN,topts%TZD_TOWN,urb_h_bld(k:k),urb_fr_bld(k:k),c%TPARAMS%XFAI(k:k,:),z0,zd)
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
  c%teb_qs_gd=c%TPARAMS%XPROXY_PHU_GDN*QSAT(c%teb_ts_gd,c%ps)
END IF
IF(topts%LGREENROOF_EXT) THEN
  c%teb_ts_gr=c%t
  c%teb_qs_gr=c%TPARAMS%XPROXY_PHU_GRF*QSAT(c%teb_ts_gr,c%ps)
END IF

CONTAINS
  SUBROUTINE read_vegetation(suffix,external,rule,humidity,z0,alb,emis,host_z0,host_alb,host_emis,host_ratio)
  !! Keep the source requests in the block. The emulator starts with the
  !! physical allocation defaults and uses any explicit property overrides.
  !
  CHARACTER(LEN=*), INTENT(IN)      :: suffix        ! gdn or grf
  LOGICAL, INTENT(IN)               :: external      ! Enabled EXT or EXT_NEU surface
  TYPE(TEB_Z0H_RULE_t), INTENT(IN)  :: rule          ! Single z0/z0h rule for all cells
  REAL, INTENT(IN)                  :: humidity      ! Proxy relative humidity (-)
  REAL, INTENT(INOUT)               :: z0(:)         ! Roughness (m) or host request
  REAL, INTENT(INOUT)               :: alb(:)        ! Albedo (-) or host request
  REAL, INTENT(INOUT)               :: emis(:)       ! Emissivity (-) or host request
  REAL, INTENT(INOUT)               :: host_z0(:)    ! Emulator roughness by cell (m)
  REAL, INTENT(INOUT)               :: host_alb(:)   ! Emulator albedo by cell (-)
  REAL, INTENT(INOUT)               :: host_emis(:)  ! Emulator emissivity by cell (-)
  REAL, INTENT(OUT)                 :: host_ratio(:) ! Uniform emulator z0/z0h (-)
  !
  CHARACTER(LEN=:), ALLOCATABLE :: old_key      ! Removed per-cell ratio input
  !
  old_key='urb_z0_o_z0h_'//suffix
  IF (supplied(a,old_key)) CALL fail(path,old_key,line_of(a,old_key), &
    'removed in src_dev. Please use &tebopts teb_ctype_z0_o_z0h_'//suffix)
  IF (external) THEN
    z0=XTEB_USE_EXT
    alb=XTEB_USE_EXT
    emis=XTEB_USE_EXT
  END IF
  CALL get_parameter(a,path,'urb_z0_'//suffix,z0)
  CALL get_parameter(a,path,'urb_alb_'//suffix,alb)
  CALL get_parameter(a,path,'urb_emis_'//suffix,emis)
  ! A request is legal only for a coupled surface. Otherwise -1 reaches
  ! the ordinary bounds check, which reports the input line and cell.
  WHERE (.NOT.external .OR. z0/=XTEB_USE_EXT) host_z0=z0
  WHERE (.NOT.external .OR. alb/=XTEB_USE_EXT) host_alb=alb
  WHERE (.NOT.external .OR. emis/=XTEB_USE_EXT) host_emis=emis
  CALL check_vegetation(path,a,suffix,host_z0,host_alb,host_emis,undef=XUNDEF,humidity=humidity)
  IF (rule%CFORM=='EXT') THEN
    host_ratio=TEB_DEFAULT_VEG_RATIO()
  ELSE
    host_ratio=rule%XRATIO
  END IF
  END SUBROUTINE read_vegetation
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
  CALL set_profile(a,c%TPARAMS%XFAI,path)
CASE('urb_d_rf')
  CALL set_profile(a,c%TPARAMS%XD_ROOF,path)
CASE('urb_d_rd')
  CALL set_profile(a,c%TPARAMS%XD_ROAD,path)
CASE('urb_d_wl')
  CALL set_profile(a,c%TPARAMS%XD_WALL,path)
CASE('urb_hcap_rf')
  CALL set_profile(a,c%TPARAMS%XHC_ROOF,path)
CASE('urb_hcon_rf')
  CALL set_profile(a,c%TPARAMS%XTC_ROOF,path)
CASE('urb_hcap_rd')
  CALL set_profile(a,c%TPARAMS%XHC_ROAD,path)
CASE('urb_hcon_rd')
  CALL set_profile(a,c%TPARAMS%XTC_ROAD,path)
CASE('urb_hcap_wl')
  CALL set_profile(a,c%TPARAMS%XHC_WALL,path)
CASE('urb_hcon_wl')
  CALL set_profile(a,c%TPARAMS%XTC_WALL,path)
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

END MODULE TEB_OFFLINE_NAMELISTS
