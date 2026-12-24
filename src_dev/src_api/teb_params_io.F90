!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!****  MODULE TEB_PARAMS_IO - Shared configuration of TEB and BEM
!!
!!    PURPOSE
!!    -------
!!    Read model options and cell inputs from a file or text. Return owned
!!    input arrays, without allocating model state or setting up output.
!!    Invalid input stops the run with source and assignment diagnostics.
!!
!!**  METHOD
!!    ------
!!    Keep both groups' source locations until cross-checks are complete.
!!    Resolve the parameters on the input grid, before masking or packing.
!!    The offline host supplies its own freshly allocated block and retains
!!    the original thermal albedos for diagnostics and checkpoints.
!!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Move the offline parameter reader into the library and separate
!!        input decoding, dependent defaults and physical checks.
!-------------------------------------------------------------------------------
MODULE TEB_PARAMS_IO
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, line_of, supplied, fail, &
                           get_parameter, is_profile, read_profile_values, check_values, check_geometry, &
                           check_roughness, check_building, check_irrigation, check_surface, check_vegetation, &
                           check_initial_state, check_town_lengths
USE TEB_OPTIONS_IO, ONLY: TEB_OPTIONS_FROM_ITEMS, TEB_LOG_OPTIONS_t
USE MODD_TEB_OPTION_n, ONLY: TEB_OPTIONS_t, TEB_EXTERNAL_SURFACE, XTEB_USE_EXT
USE MODD_BEM_OPTION_n, ONLY: BEM_OPTIONS_t
USE MODD_TEB_PARAMS_n, ONLY: TEB_PARAMS_INP_t, ALLOC_TEB_PARAMS_INP
USE MODD_BEM_PARAMS_n, ONLY: BEM_PARAMS_INP_t, ALLOC_BEM_PARAMS_INP
USE MODD_SURF_PAR, ONLY: XUNDEF
USE MODD_SNOW_PAR, ONLY: XZ0SN
USE MODD_CSTS, ONLY: XPI
USE MODI_INI_CSTS, ONLY: INI_CSTS
USE TEB_GEOMETRY, ONLY: TEB_DEFAULT_FAI
USE MODI_URB_AERO_PARAMS, ONLY: URB_AERO_PARAMS
IMPLICIT NONE
PRIVATE
PUBLIC :: teb_read_config, teb_parse_config
PUBLIC :: TEB_SCAN_PARAMS, TEB_PARAMS_FROM_ITEMS, TEB_SET_EMISSIVITY

CONTAINS

!-------------------------------------------------------------------------------
SUBROUTINE teb_read_config(path, nvec, topts, bopts, tparams, bparams, logopts)
! Read a file once. The caller supplies the number of input cells.
!
CHARACTER(LEN=*), INTENT(IN)                   :: path     ! Parameter file
INTEGER, INTENT(IN)                            :: nvec     ! Positive input cell count
TYPE(TEB_OPTIONS_t), INTENT(OUT)               :: topts    ! Common schemes and layer counts
TYPE(BEM_OPTIONS_t), INTENT(OUT)               :: bopts    ! Building options
TYPE(TEB_PARAMS_INP_t), INTENT(OUT)            :: tparams  ! Outdoor inputs by cell
TYPE(BEM_PARAMS_INP_t), INTENT(OUT)            :: bparams  ! Building inputs by cell
TYPE(TEB_LOG_OPTIONS_t), OPTIONAL, INTENT(OUT) :: logopts  ! CSV options, validated even if discarded
CHARACTER(LEN=:), ALLOCATABLE                  :: text     ! Original file including line breaks
!
CALL read_text(path,text)
CALL teb_parse_config(text,nvec,topts,bopts,tparams,bparams,path,logopts)
END SUBROUTINE teb_read_config

!-------------------------------------------------------------------------------
SUBROUTINE teb_parse_config(text, nvec, topts, bopts, tparams, bparams, source, logopts)
! Parse optional &tebopts and required &tebparams, in either file order.
! INTENT(OUT) replaces all earlier allocations, including on a size change.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)                   :: text     ! Complete namelist text
INTEGER, INTENT(IN)                            :: nvec     ! Input cells, independent of &teboffline
TYPE(TEB_OPTIONS_t), INTENT(OUT)               :: topts    ! Common schemes and layer counts
TYPE(BEM_OPTIONS_t), INTENT(OUT)               :: bopts    ! Building options
TYPE(TEB_PARAMS_INP_t), INTENT(OUT)            :: tparams  ! Cell inputs, materials and FAI
TYPE(BEM_PARAMS_INP_t), INTENT(OUT)            :: bparams  ! Cell inputs including cold-start values
CHARACTER(LEN=*), OPTIONAL, INTENT(IN)         :: source   ! Diagnostic label, defaults to <TEB config text>
TYPE(TEB_LOG_OPTIONS_t), OPTIONAL, INTENT(OUT) :: logopts  ! CSV options, validated even if discarded
!
!*    0.2   Local variables
!
CHARACTER(LEN=:), ALLOCATABLE     :: path   ! Source label shared by both groups
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: o(:)   ! Option assignments in input order
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: a(:)   ! Parameter assignments before allocation
LOGICAL                           :: found  ! Missing options select all defaults
!
path='<TEB config text>'
IF (PRESENT(source)) path=source
IF (nvec<1) CALL fail(path,'teb_parse_config',0,'nvec must be positive')
CALL scan_group(text,'tebopts',o,found,path,.FALSE.)
CALL TEB_OPTIONS_FROM_ITEMS(path,o,topts,bopts,logopts=logopts)
CALL TEB_SCAN_PARAMS(text,path,a)
CALL ALLOC_TEB_PARAMS_INP(tparams,nvec,topts%NROOF_LAYER,topts%NROAD_LAYER,topts%NWALL_LAYER)
CALL ALLOC_BEM_PARAMS_INP(bparams,nvec,topts%NFLOOR_LAYER)
CALL TEB_PARAMS_FROM_ITEMS(path,a,o,topts,bopts,tparams,bparams)
END SUBROUTINE teb_parse_config

!-------------------------------------------------------------------------------
SUBROUTINE TEB_SCAN_PARAMS(text,path,a)
! Check group presence and assignment forms before allocating an input block.
CHARACTER(LEN=*), INTENT(IN)                   :: text   ! Same source text as for &tebopts
CHARACTER(LEN=*), INTENT(IN)                   :: path   ! Input source for diagnostics
TYPE(NML_ASSIGNMENT), ALLOCATABLE, INTENT(OUT) :: a(:)   ! Parameter assignments in input order
LOGICAL                                        :: found  ! True even for an empty group
!
CALL scan_group(text,'tebparams',a,found,path,.FALSE.)
IF (.NOT.found) CALL fail(path,'tebparams',0,'missing namelist group')
CALL check_items(a,path,'tebparams',.FALSE.)
END SUBROUTINE TEB_SCAN_PARAMS

!-------------------------------------------------------------------------------
SUBROUTINE TEB_PARAMS_FROM_ITEMS(path,a,o,topts,bopts,tparams,bparams,rf_th,rd_th,wl_th)
! Shared second pass for library and offline callers. Start with the inputs
! freshly initialized by ALLOC_TEB_PARAMS_INP and ALLOC_BEM_PARAMS_INP.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)          :: path      ! Input source for diagnostics
TYPE(NML_ASSIGNMENT), INTENT(IN)      :: a(:)      ! Checked &tebparams assignments
TYPE(NML_ASSIGNMENT), INTENT(IN)      :: o(:)      ! Locations of switches and town rules
TYPE(TEB_OPTIONS_t), INTENT(IN)       :: topts     ! Surface options and layer counts
TYPE(BEM_OPTIONS_t), INTENT(IN)       :: bopts     ! HVAC switches
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams   ! Fill cell inputs, retaining non-namelist defaults
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: bparams   ! Fill building inputs, retaining floor properties
REAL, OPTIONAL, INTENT(OUT)           :: rf_th(:)  ! Roof thermal albedo by cell, if requested
REAL, OPTIONAL, INTENT(OUT)           :: rd_th(:)  ! Road thermal albedo by cell, if requested
REAL, OPTIONAL, INTENT(OUT)           :: wl_th(:)  ! Wall thermal albedo by cell, if requested
!
!*    0.2   Local variables
!
REAL, ALLOCATABLE :: alb_rf(:)  ! Longwave reflectance of roofs (-)
REAL, ALLOCATABLE :: alb_rd(:)  ! Longwave reflectance of roads (-)
REAL, ALLOCATABLE :: alb_wl(:)  ! Longwave reflectance of walls (-)
INTEGER           :: nvec       ! Cells on the original grid
!
!*    1.    Decode independent inputs before evaluating physical constraints.
!
nvec=SIZE(tparams%XBLD)
ALLOCATE(alb_rf(nvec),alb_rd(nvec),alb_wl(nvec))
CALL read_parameters(path,a,tparams,bparams,alb_rf,alb_rd,alb_wl)
CALL check_parameter_values(path,a,o,topts,bopts,tparams,bparams)
!
!*    2.    Keep the original albedo to avoid rounding in diagnostic output.
!
CALL check_surface(path,a,'rf',tparams%XALB_ROOF,tparams%XEMIS_ROOF,alb_rf,0.03)
CALL check_surface(path,a,'rd',tparams%XALB_ROAD,tparams%XEMIS_ROAD,alb_rd,0.04)
CALL check_surface(path,a,'wl',tparams%XALB_WALL,tparams%XEMIS_WALL,alb_wl,0.03)
CALL TEB_SET_EMISSIVITY(tparams,alb_rf,alb_rd,alb_wl)
IF (PRESENT(rf_th)) rf_th=alb_rf
IF (PRESENT(rd_th)) rd_th=alb_rd
IF (PRESENT(wl_th)) wl_th=alb_wl
!
!*    3.    Resolve source requests and defaults that depend on other inputs.
!
CALL read_vegetation(path,a,'gdn',TEB_EXTERNAL_SURFACE(topts%LGARDEN,topts%CTYPE_GARDEN), &
                     tparams%XPROXY_PHU_GDN,tparams%XZ0_GD,tparams%XALB_GD,tparams%XEMIS_GD)
CALL read_vegetation(path,a,'grf',TEB_EXTERNAL_SURFACE(topts%LGREENROOF,topts%CTYPE_GREENROOF), &
                     tparams%XPROXY_PHU_GRF,tparams%XZ0_GR,tparams%XALB_GR,tparams%XEMIS_GR)
CALL check_initial_state(path,a,bparams%XTI_BLD_INIT,bparams%XQI_BLD_INIT,bparams%XTCOOL_TARGET,XUNDEF)
! The library can be called before the first model step. FAI uses XPI and
! MAC1998 uses XKARMAN, both initialized by INI_CSTS.
CALL INI_CSTS
CALL set_geometric_fai(tparams)
CALL read_profiles(path,a,tparams)
CALL check_aerodynamics(path,o,topts,tparams)
END SUBROUTINE TEB_PARAMS_FROM_ITEMS

!-------------------------------------------------------------------------------
SUBROUTINE read_parameters(path,a,tparams,bparams,alb_rf,alb_rd,alb_wl)
! Apply namelist defaults and expand scalar or cell inputs directly into
! allocated arrays. The UTC offset and proxy humidities are scalar keys.
!
CHARACTER(LEN=*), INTENT(IN)          :: path          ! Source label
TYPE(NML_ASSIGNMENT), INTENT(IN)      :: a(:)          ! Parameter assignments
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams       ! Outdoor values, keeping allocation defaults where applicable
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: bparams       ! Building values including optional cold-start inputs
REAL, INTENT(OUT)                     :: alb_rf(:)     ! Supplied roof thermal albedo or XUNDEF
REAL, INTENT(OUT)                     :: alb_rd(:)     ! Supplied road thermal albedo or XUNDEF
REAL, INTENT(OUT)                     :: alb_wl(:)     ! Supplied wall thermal albedo or XUNDEF
INTEGER                               :: teb_utc_hour  ! Common traffic offset from UTC (h)
!
!*    1.    Defaults specific to namelist input.
!
tparams%XBLD_HEIGHT       = 20.
tparams%XBLD              = 0.62
tparams%XGARDEN           = 0.2
tparams%XCAN_HW_RATIO     = 1.38158
tparams%XROAD_DIR         = 0.0
tparams%XALB_ROOF         = 0.40
alb_rf                    = XUNDEF
tparams%XEMIS_ROOF        = XUNDEF
tparams%XALB_ROAD         = 0.08
alb_rd                    = XUNDEF
tparams%XEMIS_ROAD        = XUNDEF
tparams%XALB_WALL         = 0.32
alb_wl                    = XUNDEF
tparams%XEMIS_WALL        = XUNDEF
bparams%XGR               = 0.1
bparams%XTCOOL_TARGET     = 297.16
bparams%XTHEAT_TARGET     = 292.16
tparams%XRESIDENTIAL      = 1.
tparams%XDT_RES           = 3.
tparams%XDT_OFF           = 3.
bparams%XINF              = 0.5
bparams%XV_VENT           = 0.0
bparams%XCOP_RAT          = 2.5
bparams%XCAP_SYS_HEAT     = 90.
tparams%XH_TRAFFIC_MEAN   = 0.0
tparams%XH_INDUSTRY       = 0.0
tparams%XGREENROOF        = 0.0
teb_utc_hour              = 3
tparams%XZ0_ROAD          = 0.05
tparams%XZ0_ROOF          = 0.15
tparams%XZ0_SNOW          = XZ0SN
tparams%XHC_ROOF          = 1580000.
tparams%XTC_ROOF          = 1.15
tparams%XHC_ROAD          = 1740000.
tparams%XTC_ROAD          = 0.82
tparams%XHC_WALL          = 1580000.
tparams%XTC_WALL          = 1.15
!
!*    2.    Decode the original grid before any block permutation.
!
CALL get_parameter(a,path,'urb_h_bld',            tparams%XBLD_HEIGHT)
CALL get_parameter(a,path,'urb_fr_bld',           tparams%XBLD)
CALL get_parameter(a,path,'fr_garden',            tparams%XGARDEN)
CALL get_parameter(a,path,'urb_h2w',              tparams%XCAN_HW_RATIO)
CALL get_parameter(a,path,'teb_road_dir',         tparams%XROAD_DIR)
CALL get_parameter(a,path,'teb_ti_bld_init',      bparams%XTI_BLD_INIT)
CALL get_parameter(a,path,'teb_qi_bld_init',      bparams%XQI_BLD_INIT)

CALL get_parameter(a,path,'urb_alb_rf_so',        tparams%XALB_ROOF)
CALL get_parameter(a,path,'urb_alb_rf_th',        alb_rf)
CALL get_parameter(a,path,'urb_emis_rf',          tparams%XEMIS_ROOF)
CALL get_parameter(a,path,'urb_alb_rd_so',        tparams%XALB_ROAD)
CALL get_parameter(a,path,'urb_alb_rd_th',        alb_rd)
CALL get_parameter(a,path,'urb_emis_rd',          tparams%XEMIS_ROAD)
CALL get_parameter(a,path,'urb_alb_wl_so',        tparams%XALB_WALL)
CALL get_parameter(a,path,'urb_alb_wl_th',        alb_wl)
CALL get_parameter(a,path,'urb_emis_wl',          tparams%XEMIS_WALL)

CALL get_parameter(a,path,'teb_frac_gz',          bparams%XGR)
CALL get_parameter(a,path,'teb_tcool_target',     bparams%XTCOOL_TARGET)
CALL get_parameter(a,path,'teb_theat_target',     bparams%XTHEAT_TARGET)
CALL get_parameter(a,path,'teb_zresidential',     tparams%XRESIDENTIAL)
CALL get_parameter(a,path,'teb_dt_res',           tparams%XDT_RES)
CALL get_parameter(a,path,'teb_dt_off',           tparams%XDT_OFF)
CALL get_parameter(a,path,'teb_bem_inf',          bparams%XINF)
CALL get_parameter(a,path,'teb_bem_vent',         bparams%XV_VENT)
CALL get_parameter(a,path,'teb_bem_cop',          bparams%XCOP_RAT)
CALL get_parameter(a,path,'teb_cap_sys_rat',      bparams%XCAP_SYS_RAT_INIT)
CALL get_parameter(a,path,'teb_m_sys_rat',        bparams%XM_SYS_RAT_INIT)
CALL get_parameter(a,path,'teb_cap_sys_heat',     bparams%XCAP_SYS_HEAT)
CALL get_parameter(a,path,'ahf_traffic',          tparams%XH_TRAFFIC_MEAN)
CALL get_parameter(a,path,'ahf_industry',         tparams%XH_INDUSTRY)

CALL get_parameter(a,path,'teb_frac_gr',          tparams%XGREENROOF)
CALL get_parameter(a,path,'proxy_phu_gdn',        tparams%XPROXY_PHU_GDN)
CALL get_parameter(a,path,'proxy_phu_grf',        tparams%XPROXY_PHU_GRF)

CALL get_parameter(a,path,'teb_fr_panel',         tparams%XFRAC_PANEL)
CALL get_parameter(a,path,'teb_rd_irrig_start_m', tparams%XRD_START_MONTH)
CALL get_parameter(a,path,'teb_rd_irrig_end_m',   tparams%XRD_END_MONTH)
CALL get_parameter(a,path,'teb_rd_irrig_start_h', tparams%XRD_START_HOUR)
CALL get_parameter(a,path,'teb_rd_irrig_end_h',   tparams%XRD_END_HOUR)
CALL get_parameter(a,path,'teb_rd_irrig_sum',     tparams%XRD_24H_IRRIG)
CALL get_parameter(a,path,'teb_utc_hour',         teb_utc_hour)

CALL get_parameter(a,path,'urb_z0_rd',            tparams%XZ0_ROAD)
CALL get_parameter(a,path,'urb_z0_rf',            tparams%XZ0_ROOF)
CALL get_parameter(a,path,'urb_z0_snow',          tparams%XZ0_SNOW)
tparams%NUTC_HOUR(:)=teb_utc_hour
END SUBROUTINE read_parameters

!-------------------------------------------------------------------------------
SUBROUTINE check_parameter_values(path,a,o,topts,bopts,tparams,bparams)
! Check physical values on the input grid. A one-column block uses the same
! tests. The assignments supply source locations only, never numeric inputs.
!
CHARACTER(LEN=*), INTENT(IN)       :: path     ! Source label
TYPE(NML_ASSIGNMENT), INTENT(IN)   :: a(:)     ! Parameter locations
TYPE(NML_ASSIGNMENT), INTENT(IN)   :: o(:)     ! Switch locations for cross-group errors
TYPE(TEB_OPTIONS_t), INTENT(IN)    :: topts    ! Active surfaces and schemes
TYPE(BEM_OPTIONS_t), INTENT(IN)    :: bopts    ! Building system switches
TYPE(TEB_PARAMS_INP_t), INTENT(IN) :: tparams  ! Outdoor cell values
TYPE(BEM_PARAMS_INP_t), INTENT(IN) :: bparams  ! Corresponding building values
!
CALL check_geometry(path,a,o,tparams%XBLD_HEIGHT,tparams%XCAN_HW_RATIO,tparams%XBLD, &
                    tparams%XGARDEN,tparams%XGREENROOF,tparams%XFRAC_PANEL,bparams%XGR, &
                    topts%LGARDEN,topts%LGREENROOF,topts%LSOLAR_PANEL,topts%CBEM)
CALL check_values(path,a,'teb_road_dir',tparams%XROAD_DIR)
CALL check_roughness(path,a,tparams%XZ0_ROAD,tparams%XZ0_ROOF,tparams%XZ0_SNOW)
CALL check_values(path,a,'ahf_traffic',tparams%XH_TRAFFIC_MEAN)
CALL check_values(path,a,'ahf_industry',tparams%XH_INDUSTRY)
CALL check_values(path,a,'teb_theat_target',bparams%XTHEAT_TARGET)
CALL check_values(path,a,'teb_dt_res',tparams%XDT_RES)
CALL check_values(path,a,'teb_dt_off',tparams%XDT_OFF)
CALL check_building(path,a,topts%CBEM,bopts%LBEM_AC,bopts%CCOOL_COIL,bopts%CHEAT_COIL, &
  tparams%XRESIDENTIAL,bparams%XINF,bparams%XV_VENT,bparams%XCOP_RAT, &
  bparams%XCAP_SYS_RAT_INIT,bparams%XM_SYS_RAT_INIT,bparams%XCAP_SYS_HEAT)
CALL check_irrigation(path,a,topts%LROAD_IRRIG,tparams%XRD_START_MONTH,tparams%XRD_END_MONTH, &
  tparams%XRD_START_HOUR,tparams%XRD_END_HOUR,tparams%XRD_24H_IRRIG)
END SUBROUTINE check_parameter_values

!-------------------------------------------------------------------------------
SUBROUTINE TEB_SET_EMISSIVITY(tparams,alb_rf,alb_rd,alb_wl)
! Derive dry emissivity from retained thermal albedo, including the original
! round trip for explicitly supplied emissivity. Use this also on restart.
!
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams    ! Update only dry roof, road and wall emissivities
REAL, INTENT(IN)                      :: alb_rf(:)  ! Roof thermal albedo by cell (-)
REAL, INTENT(IN)                      :: alb_rd(:)  ! Road thermal albedo by cell (-)
REAL, INTENT(IN)                      :: alb_wl(:)  ! Wall thermal albedo by cell (-)
!
tparams%XEMIS_ROOF(:) = 1. - alb_rf
tparams%XEMIS_ROAD(:) = 1. - alb_rd
tparams%XEMIS_WALL(:) = 1. - alb_wl
END SUBROUTINE TEB_SET_EMISSIVITY

!-------------------------------------------------------------------------------
SUBROUTINE read_vegetation(path,a,suffix,external,humidity,z0,alb,emis)
! A coupled surface may request each property from EXT independently.
! Check fixed values in their original positions. At requested positions
! validate the physical allocation defaults while retaining the request.
!
CHARACTER(LEN=*), INTENT(IN)     :: path      ! Source label
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)      ! Parameter assignments
CHARACTER(LEN=*), INTENT(IN)     :: suffix    ! gdn or grf
LOGICAL, INTENT(IN)              :: external  ! Enabled EXT or EXT_NEU surface
REAL, INTENT(IN)                 :: humidity  ! Shared proxy relative humidity (-)
REAL, INTENT(INOUT)              :: z0(:)     ! Default then selected roughness (m) or host request
REAL, INTENT(INOUT)              :: alb(:)    ! Default then selected albedo (-) or host request
REAL, INTENT(INOUT)              :: emis(:)   ! Default then selected emissivity (-) or host request
CHARACTER(LEN=:), ALLOCATABLE    :: old_key   ! Retired ratio key
REAL                             :: z0_def    ! Allocated surface roughness (m)
REAL                             :: alb_def   ! Allocated shortwave albedo (-)
REAL                             :: emis_def  ! Allocated longwave emissivity (-)
!
old_key='urb_z0_o_z0h_'//suffix
IF (supplied(a,old_key)) CALL fail(path,old_key,line_of(a,old_key), &
  'removed in src_dev. Please use &tebopts teb_ctype_z0_o_z0h_'//suffix)
IF (external) THEN
  z0_def=z0(1)
  alb_def=alb(1)
  emis_def=emis(1)
  z0=XTEB_USE_EXT
  alb=XTEB_USE_EXT
  emis=XTEB_USE_EXT
END IF
CALL get_parameter(a,path,'urb_z0_'//suffix,z0)
CALL get_parameter(a,path,'urb_alb_'//suffix,alb)
CALL get_parameter(a,path,'urb_emis_'//suffix,emis)
IF (external) THEN
  CALL check_vegetation(path,a,suffix,MERGE(z0_def,z0,z0==XTEB_USE_EXT), &
                        MERGE(alb_def,alb,alb==XTEB_USE_EXT),MERGE(emis_def,emis,emis==XTEB_USE_EXT), &
                        undef=XUNDEF,humidity=humidity)
ELSE
  CALL check_vegetation(path,a,suffix,z0,alb,emis,undef=XUNDEF,humidity=humidity)
END IF
END SUBROUTINE read_vegetation

!-------------------------------------------------------------------------------
SUBROUTINE set_geometric_fai(tparams)
! Initialize all eight sectors from the validated geometry before overrides.
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams  ! Replace only the directional FAI (-)
INTEGER                               :: k        ! Cell in the supplied block
!
DO k=1,SIZE(tparams%XBLD)
  tparams%XFAI(k,:)=TEB_DEFAULT_FAI(tparams%XCAN_HW_RATIO(k),tparams%XBLD(k),XPI)
END DO
END SUBROUTINE set_geometric_fai

!-------------------------------------------------------------------------------
SUBROUTINE check_aerodynamics(path,o,topts,tparams)
! Check the final FAI and the neutral lengths used by TEB_COMPUTE_DERIVED.
!
CHARACTER(LEN=*), INTENT(IN)       :: path     ! Source label
TYPE(NML_ASSIGNMENT), INTENT(IN)   :: o(:)     ! Locations of town rules
TYPE(TEB_OPTIONS_t), INTENT(IN)    :: topts    ! Neutral length rules
TYPE(TEB_PARAMS_INP_t), INTENT(IN) :: tparams  ! Geometry and completed directional FAI
INTEGER                            :: k        ! Input cell
REAL                               :: z0(1)    ! Neutral town roughness (m)
REAL                               :: zd(1)    ! Neutral displacement height (m)
!
! Explicit profiles were checked before expansion. Geometric defaults
! are isotropic and have no assignment line.
CALL check_values(path,o(:0),'teb_fai',tparams%XFAI(:,1),'expected finite positive FAI from geometry',0.,open_lo=.TRUE.)
DO k=1,SIZE(tparams%XBLD)
  CALL URB_AERO_PARAMS(topts%TZ0_TOWN,topts%TZD_TOWN,tparams%XBLD_HEIGHT(k:k), &
                       tparams%XBLD(k:k),tparams%XFAI(k:k,:),z0,zd)
  CALL check_town_lengths(path,o,k,tparams%XBLD_HEIGHT(k),z0(1),zd(1))
END DO
END SUBROUTINE check_aerodynamics

!-------------------------------------------------------------------------------
SUBROUTINE read_profiles(path,a,tparams)
! Apply each cell override after the common profile, irrespective of file order.
!
CHARACTER(LEN=*), INTENT(IN)          :: path     ! Input source
TYPE(NML_ASSIGNMENT), INTENT(IN)      :: a(:)     ! All parameter assignments
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams  ! Replace supplied material or FAI entries only
INTEGER                               :: j        ! Assignment in source order
!
DO j=1,SIZE(a)
  IF(is_profile(a(j)%name) .AND. a(j)%profile_cell==0) CALL read_column_profile(a(j),tparams,path)
END DO
DO j=1,SIZE(a)
  IF(a(j)%profile_cell>0) CALL read_column_profile(a(j),tparams,path)
END DO
CALL check_layer_depths(path,a,'urb_d_rf',tparams%XD_ROOF)
CALL check_layer_depths(path,a,'urb_d_rd',tparams%XD_ROAD)
CALL check_layer_depths(path,a,'urb_d_wl',tparams%XD_WALL)
END SUBROUTINE read_profiles

SUBROUTINE check_layer_depths(path,a,key,depths)
! Detect cells with missing non-default thickness profiles.
CHARACTER(LEN=*), INTENT(IN)     :: path         ! Source label
CHARACTER(LEN=*), INTENT(IN)     :: key          ! Surface thickness key
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)         ! Parameter locations
REAL, INTENT(IN)                 :: depths(:,:)  ! Thickness (cell, layer) in m
INTEGER                          :: k            ! Input cell
CHARACTER(LEN=16)                :: cell         ! Cell number for diagnostics
!
! Explicit values have been validated. Only missing nondefault depths remain.
DO k=1,SIZE(depths,1)
  IF(.NOT.ANY(depths(k,:)==XUNDEF)) CYCLE
  WRITE(cell,'(I0)') k
  CALL fail(path,key,line_of(a,key),'explicit profile required for this layer count, cell='//TRIM(cell))
END DO
END SUBROUTINE check_layer_depths

SUBROUTINE read_column_profile(a,tparams,path)
! Dispatch one assignment to its target matrix.
TYPE(NML_ASSIGNMENT), INTENT(IN)      :: a        ! Single profile assignment
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams  ! Update only the selected field and rows
CHARACTER(LEN=*), INTENT(IN)          :: path     ! Source label
!
SELECT CASE(a%name)
CASE('teb_fai')
  CALL set_profile(a,tparams%XFAI,path)
CASE('urb_d_rf')
  CALL set_profile(a,tparams%XD_ROOF,path)
CASE('urb_d_rd')
  CALL set_profile(a,tparams%XD_ROAD,path)
CASE('urb_d_wl')
  CALL set_profile(a,tparams%XD_WALL,path)
CASE('urb_hcap_rf')
  CALL set_profile(a,tparams%XHC_ROOF,path)
CASE('urb_hcon_rf')
  CALL set_profile(a,tparams%XTC_ROOF,path)
CASE('urb_hcap_rd')
  CALL set_profile(a,tparams%XHC_ROAD,path)
CASE('urb_hcon_rd')
  CALL set_profile(a,tparams%XTC_ROAD,path)
CASE('urb_hcap_wl')
  CALL set_profile(a,tparams%XHC_WALL,path)
CASE('urb_hcon_wl')
  CALL set_profile(a,tparams%XTC_WALL,path)
END SELECT
END SUBROUTINE read_column_profile

SUBROUTINE set_profile(a,target,path)
! Expand one common profile, list of isotropic values or cell override.
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a                        ! Values, selector and original line
REAL, INTENT(INOUT)              :: target(:,:)              ! Cell by layer or direction, retain unselected rows
CHARACTER(LEN=*), INTENT(IN)     :: path                     ! Source label
REAL                             :: profile(SIZE(target,2))  ! One layer or direction vector
INTEGER                          :: cell                     ! Zero for a block-wide assignment
!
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
    REAL :: cells(SIZE(target,1))  ! One value to repeat per cell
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

END MODULE TEB_PARAMS_IO
