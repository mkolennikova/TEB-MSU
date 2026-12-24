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
!!    Check explicit values on the input grid. Resolve requests only for
!!    active host cells, using the same field order as the reader.
!!    The offline host supplies its own freshly allocated block and retains
!!    the original thermal albedos for diagnostics and checkpoints.
!!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Move the offline parameter reader into the library and separate
!!        input decoding, dependent defaults and physical checks.
!!        Share one ordered field traversal across input decoding and
!!        inspection of cell, layer and direction dimensions.
!!        Retain map requests on input and resolve them only in the active
!!        column before geometry and physics are evaluated.
!-------------------------------------------------------------------------------
MODULE TEB_PARAMS_IO
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, line_of, supplied, fail, &
                           get_parameter, check_road_and_heat, read_profile_values, check_values, check_geometry, &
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
PUBLIC :: teb_read_config, teb_parse_config, TEB_APPLY_INPUT_MAPS
PUBLIC :: TEB_SCAN_PARAMS, TEB_PARAMS_FROM_ITEMS, TEB_SET_EMISSIVITY, TEB_INPUT_INFO
!
INTEGER, PARAMETER :: INSPECT_FIELDS = 1 ! Count or describe the active dev key set
INTEGER, PARAMETER :: READ_CELLS     = 2 ! Decode scalar and cell inputs
INTEGER, PARAMETER :: READ_PROFILES  = 3 ! Apply base profiles and cell overrides
INTEGER, PARAMETER :: APPLY_MAPS     = 4 ! Resolve one host row in a copied column
!
REAL, PARAMETER :: XMAP = -1. ! Explicit request in a field with a nonnegative physical range
! Thermal albedo and emissivity share one stored emissivity. The usual
! complement distinguishes their requests, including after a restart.
REAL, PARAMETER :: XMAP_TH = 1. - XMAP
!
! Field roles determine eligibility and handling, independently of key order.
INTEGER, PARAMETER :: LOCAL_ONLY = 0 ! Includes signed fields, cold start and vegetation handled by EXT
INTEGER, PARAMETER :: CELL_MAP   = 1 ! Ordinary cell value or profile
INTEGER, PARAMETER :: SOLAR_ALB  = 2 ! Shortwave albedo
INTEGER, PARAMETER :: THERM_ALB  = 3 ! Thermal albedo, paired with the next emissivity
INTEGER, PARAMETER :: EMISSIVITY = 4 ! Emissivity, paired with the previous thermal albedo
INTEGER, PARAMETER :: BEM_ONLY   = 5 ! Infiltration or ventilation with BEM
INTEGER, PARAMETER :: COOL_ONLY  = 6 ! Cooling COP with active air conditioning
INTEGER, PARAMETER :: HEAT_ONLY  = 7 ! Heating capacity with FINCAP
INTEGER, PARAMETER :: IRRIG_ONLY = 8 ! Road watering schedule or amount
INTEGER, PARAMETER :: ROUGHNESS  = 9 ! Positive momentum roughness length
INTEGER, PARAMETER :: FAI_SOURCE =10 ! Geometry needed by the default FAI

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
LOGICAL           :: ext_gd     ! Garden properties may come from the host
LOGICAL           :: ext_gr     ! Green roof properties may come from the host
REAL              :: gd_def(3)  ! Garden defaults for z0 (m), albedo and emissivity
REAL              :: gr_def(3)  ! Green roof defaults in the same order
!
!*    1.    Decode independent inputs before evaluating physical constraints.
!
nvec=SIZE(tparams%XBLD)
ALLOCATE(alb_rf(nvec),alb_rd(nvec),alb_wl(nvec))
CALL set_namelist_defaults(tparams,bparams,alb_rf,alb_rd,alb_wl)
ext_gd=TEB_EXTERNAL_SURFACE(topts%LGARDEN,topts%CTYPE_GARDEN)
ext_gr=TEB_EXTERNAL_SURFACE(topts%LGREENROOF,topts%CTYPE_GREENROOF)
CALL vegetation_defaults(ext_gd,tparams%XZ0_GD,tparams%XALB_GD,tparams%XEMIS_GD,gd_def)
CALL vegetation_defaults(ext_gr,tparams%XZ0_GR,tparams%XALB_GR,tparams%XEMIS_GR,gr_def)
CALL TEB_INPUT_FIELDS(READ_CELLS,tparams,bparams,path,a,alb_rf,alb_rd,alb_wl)
CALL check_parameter_values(path,a,o,topts,bopts,tparams,bparams,missing=XMAP)
!
!*    2.    Keep the original albedo to avoid rounding in diagnostic output.
!
CALL check_surface(path,a,'rf',tparams%XALB_ROOF,tparams%XEMIS_ROOF,alb_rf,0.03,missing=XMAP)
CALL check_surface(path,a,'rd',tparams%XALB_ROAD,tparams%XEMIS_ROAD,alb_rd,0.04,missing=XMAP)
CALL check_surface(path,a,'wl',tparams%XALB_WALL,tparams%XEMIS_WALL,alb_wl,0.03,missing=XMAP)
CALL TEB_SET_EMISSIVITY(tparams,alb_rf,alb_rd,alb_wl)
IF (PRESENT(rf_th)) rf_th=alb_rf
IF (PRESENT(rd_th)) rd_th=alb_rd
IF (PRESENT(wl_th)) wl_th=alb_wl
!
!*    3.    Resolve source requests and defaults that depend on other inputs.
!
CALL validate_vegetation(path,a,'gdn',ext_gd,tparams%XPROXY_PHU_GDN,tparams%XZ0_GD,tparams%XALB_GD,tparams%XEMIS_GD,gd_def)
CALL validate_vegetation(path,a,'grf',ext_gr,tparams%XPROXY_PHU_GRF,tparams%XZ0_GR,tparams%XALB_GR,tparams%XEMIS_GR,gr_def)
CALL check_initial_state(path,a,bparams%XTI_BLD_INIT,bparams%XQI_BLD_INIT,bparams%XTCOOL_TARGET,XUNDEF)
! The library can be called before the first model step. FAI uses XPI and
! MAC1998 uses XKARMAN, both initialized by INI_CSTS.
CALL INI_CSTS
CALL set_geometric_fai(tparams)
CALL TEB_INPUT_FIELDS(READ_PROFILES,tparams,bparams,path,a)
CALL check_layer_depths(path,a,'urb_d_rf',tparams%XD_ROOF)
CALL check_layer_depths(path,a,'urb_d_rd',tparams%XD_ROAD)
CALL check_layer_depths(path,a,'urb_d_wl',tparams%XD_WALL)
CALL check_aerodynamics(path,o,topts,tparams)
END SUBROUTINE TEB_PARAMS_FROM_ITEMS

!-------------------------------------------------------------------------------
SUBROUTINE set_namelist_defaults(tparams,bparams,alb_rf,alb_rd,alb_wl)
! Apply only defaults specific to namelist input. Other components retain
! the values assigned when the input blocks were allocated.
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams   ! Outdoor inputs on the original grid
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: bparams   ! Building inputs on the same grid
REAL, INTENT(OUT)                     :: alb_rf(:) ! Roof thermal albedo, unset until resolved
REAL, INTENT(OUT)                     :: alb_rd(:) ! Road thermal albedo, unset until resolved
REAL, INTENT(OUT)                     :: alb_wl(:) ! Wall thermal albedo, unset until resolved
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
tparams%NUTC_HOUR         = 3
tparams%XZ0_ROAD          = 0.05
tparams%XZ0_ROOF          = 0.15
tparams%XZ0_SNOW          = XZ0SN
tparams%XHC_ROOF          = 1580000.
tparams%XTC_ROOF          = 1.15
tparams%XHC_ROAD          = 1740000.
tparams%XTC_ROAD          = 0.82
tparams%XHC_WALL          = 1580000.
tparams%XTC_WALL          = 1.15
END SUBROUTINE set_namelist_defaults

!-------------------------------------------------------------------------------
SUBROUTINE TEB_INPUT_INFO(topts,keys,forms,widths,links)
! Return the ordered &tebparams fields for the selected layer counts.
! Use a single input cell to obtain actual profile extents. No model state,
! forcing or namelist text is needed. Local allocatables expire on return.
TYPE(TEB_OPTIONS_t), INTENT(IN)             :: topts     ! Material layer counts
CHARACTER(LEN=32), ALLOCATABLE, INTENT(OUT) :: keys(:)   ! Lowercase keys in traversal order
CHARACTER(LEN=12), ALLOCATABLE, INTENT(OUT) :: forms(:)  ! scalar, integer, cell, layer or direction
INTEGER, ALLOCATABLE, INTENT(OUT)           :: widths(:) ! Components per cell, one for non-profiles
INTEGER, OPTIONAL, ALLOCATABLE, INTENT(OUT) :: links(:)  ! Zero for local inputs, own index for maps,
                                                         ! or the competing longwave key's index
!
TYPE(TEB_PARAMS_INP_t) :: tparams ! One cell with the requested roof, road and wall dimensions
TYPE(BEM_PARAMS_INP_t) :: bparams ! Corresponding building inputs
INTEGER                :: n       ! Number of fields, including alternate thermal inputs
!
CALL ALLOC_TEB_PARAMS_INP(tparams,1,topts%NROOF_LAYER,topts%NROAD_LAYER,topts%NWALL_LAYER)
CALL ALLOC_BEM_PARAMS_INP(bparams,1,topts%NFLOOR_LAYER)
CALL TEB_INPUT_FIELDS(INSPECT_FIELDS,tparams,bparams,nfields=n)
ALLOCATE(keys(n),forms(n),widths(n))
IF (PRESENT(links)) ALLOCATE(links(n))
CALL TEB_INPUT_FIELDS(INSPECT_FIELDS,tparams,bparams,keys=keys,forms=forms,widths=widths,links=links)
END SUBROUTINE TEB_INPUT_INFO

!-------------------------------------------------------------------------------
SUBROUTINE TEB_APPLY_INPUT_MAPS(block,cell,topts,bopts,tparams,bparams,starts,counts,data)
! Resolve only requested maps in a one-cell working copy. A call without
! the three map arrays still diagnoses any unsatisfied request.
INTEGER, INTENT(IN)                   :: block     ! Host block for diagnostics
INTEGER, INTENT(IN)                   :: cell      ! Row of the host data, independent of the template
TYPE(TEB_OPTIONS_t), INTENT(IN)       :: topts     ! Active surfaces and building model
TYPE(BEM_OPTIONS_t), INTENT(IN)       :: bopts     ! Active HVAC components
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams   ! Resolve outdoor requests and deferred FAI
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: bparams   ! Resolve building requests, retaining initial inputs
INTEGER, OPTIONAL, INTENT(IN)         :: starts(:) ! First column by field, absent without maps
INTEGER, OPTIONAL, INTENT(IN)         :: counts(:) ! Columns per field, supplied with starts
REAL, OPTIONAL, INTENT(IN)            :: data(:,:) ! Physical values (host row, column), supplied with starts
!
CALL TEB_INPUT_FIELDS(APPLY_MAPS,tparams,bparams,topts=topts,bopts=bopts,host_cell=[block,cell], &
                      starts=starts,counts=counts,data=data)
END SUBROUTINE TEB_APPLY_INPUT_MAPS

!-------------------------------------------------------------------------------
SUBROUTINE TEB_INPUT_FIELDS(mode,tparams,bparams,path,a,alb_rf,alb_rd,alb_wl,nfields,keys,forms,widths,links, &
                            topts,bopts,host_cell,starts,counts,data)
!
!!    PURPOSE
!!    -------
!     Bind each dev parameter key once. Visit the same fields in every
!     pass, independent of switches, assignment order and input dimensions.
!
!!**  METHOD
!!    ------
!     Count or describe fields without reading data. Decode independent
!     inputs first, then apply profiles after the geometric FAI is known.
!     For a host call, resolve maps with the same visitor in the copied
!     column and recheck dependent values before deriving geometric FAI.
!     The local index always advances, even for an absent key.
!
!*    0.1   Arguments
!
INTEGER, INTENT(IN)                        :: mode         ! Inspect, read cells, read profiles or apply maps
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT)      :: tparams      ! Outdoor inputs, unchanged on inspection
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT)      :: bparams      ! Building inputs, unchanged on inspection
CHARACTER(LEN=*), OPTIONAL, INTENT(IN)     :: path         ! Source label when decoding assignments
TYPE(NML_ASSIGNMENT), OPTIONAL, INTENT(IN) :: a(:)         ! Omit to inspect the field list
REAL, OPTIONAL, INTENT(INOUT)              :: alb_rf(:)    ! First pass only, roof thermal albedo
REAL, OPTIONAL, INTENT(INOUT)              :: alb_rd(:)    ! First pass only, road thermal albedo
REAL, OPTIONAL, INTENT(INOUT)              :: alb_wl(:)    ! First pass only, wall thermal albedo
INTEGER, OPTIONAL, INTENT(OUT)             :: nfields      ! Total field count if requested
CHARACTER(LEN=*), OPTIONAL, INTENT(OUT)    :: keys(:)      ! Optional field names by index
CHARACTER(LEN=*), OPTIONAL, INTENT(OUT)    :: forms(:)     ! Input forms, supplied with keys
INTEGER, OPTIONAL, INTENT(OUT)             :: widths(:)    ! Profile widths, supplied with keys
INTEGER, OPTIONAL, INTENT(OUT)             :: links(:)     ! Registration constraints, omitted for ordinary inspection
TYPE(TEB_OPTIONS_t), OPTIONAL, INTENT(IN)  :: topts        ! Required for APPLY_MAPS, common surface switches
TYPE(BEM_OPTIONS_t), OPTIONAL, INTENT(IN)  :: bopts        ! Required for APPLY_MAPS, active HVAC components
INTEGER, OPTIONAL, INTENT(IN)              :: host_cell(2) ! Block and active cell for APPLY_MAPS
INTEGER, OPTIONAL, INTENT(IN)              :: starts(:)    ! First data column by key, absent without maps
INTEGER, OPTIONAL, INTENT(IN)              :: counts(:)    ! Component counts paired with starts
REAL, OPTIONAL, INTENT(IN)                 :: data(:,:)    ! Local (cell, column) data paired with starts
!
!*    0.2   Local variables
!
INTEGER :: k          ! One-based position in this traversal
INTEGER :: i          ! Active host row during substitution
LOGICAL :: mapped     ! At least one input came from a host map
LOGICAL :: derive_fai ! At least one input to the geometric FAI was mapped
LOGICAL :: bem        ! Building model enabled
LOGICAL :: cooling    ! BEM cooling active
LOGICAL :: heating    ! Finite-capacity heating active
TYPE(NML_ASSIGNMENT) :: none(0) ! Validation without a namelist location
!
INTERFACE FIELD
  PROCEDURE :: cell_field, scalar_field, integer_field, profile_field
END INTERFACE FIELD
!
!*    1.    The order below defines the indices within this library version.
!
k=0
IF(mode==APPLY_MAPS) THEN
  i=host_cell(2)
  mapped=.FALSE.
  derive_fai=.FALSE.
  bem=topts%CBEM=='BEM'
  cooling=bem .AND. bopts%LBEM_AC
  heating=bem .AND. bopts%CHEAT_COIL=='FINCAP'
END IF
CALL FIELD('urb_h_bld',            TPARAMS%XBLD_HEIGHT)
CALL FIELD('urb_fr_bld',           TPARAMS%XBLD, FAI_SOURCE)
CALL FIELD('fr_garden',            TPARAMS%XGARDEN)
CALL FIELD('urb_h2w',              TPARAMS%XCAN_HW_RATIO, FAI_SOURCE)
CALL FIELD('teb_road_dir',         TPARAMS%XROAD_DIR)
CALL FIELD('teb_ti_bld_init',      BPARAMS%XTI_BLD_INIT, LOCAL_ONLY)
CALL FIELD('teb_qi_bld_init',      BPARAMS%XQI_BLD_INIT, LOCAL_ONLY)

CALL FIELD('urb_alb_rf_so',        TPARAMS%XALB_ROOF, SOLAR_ALB)
CALL longwave('urb_alb_rf_th', 'urb_emis_rf', TPARAMS%XEMIS_ROOF, alb_rf)
CALL FIELD('urb_alb_rd_so',        TPARAMS%XALB_ROAD, SOLAR_ALB)
CALL longwave('urb_alb_rd_th', 'urb_emis_rd', TPARAMS%XEMIS_ROAD, alb_rd)
CALL FIELD('urb_alb_wl_so',        TPARAMS%XALB_WALL, SOLAR_ALB)
CALL longwave('urb_alb_wl_th', 'urb_emis_wl', TPARAMS%XEMIS_WALL, alb_wl)

CALL FIELD('teb_frac_gz',          BPARAMS%XGR)
CALL FIELD('teb_tcool_target',     BPARAMS%XTCOOL_TARGET, LOCAL_ONLY)
CALL FIELD('teb_theat_target',     BPARAMS%XTHEAT_TARGET, LOCAL_ONLY)
CALL FIELD('teb_zresidential',     TPARAMS%XRESIDENTIAL)
CALL FIELD('teb_dt_res',           TPARAMS%XDT_RES, LOCAL_ONLY)
CALL FIELD('teb_dt_off',           TPARAMS%XDT_OFF, LOCAL_ONLY)
CALL FIELD('teb_bem_inf',          BPARAMS%XINF, BEM_ONLY)
CALL FIELD('teb_bem_vent',         BPARAMS%XV_VENT, BEM_ONLY)
CALL FIELD('teb_bem_cop',          BPARAMS%XCOP_RAT, COOL_ONLY)
CALL FIELD('teb_cap_sys_rat',      BPARAMS%XCAP_SYS_RAT_INIT, LOCAL_ONLY)
CALL FIELD('teb_m_sys_rat',        BPARAMS%XM_SYS_RAT_INIT, LOCAL_ONLY)
CALL FIELD('teb_cap_sys_heat',     BPARAMS%XCAP_SYS_HEAT, HEAT_ONLY)
CALL FIELD('ahf_traffic',          TPARAMS%XH_TRAFFIC_MEAN)
CALL FIELD('ahf_industry',         TPARAMS%XH_INDUSTRY)

CALL FIELD('teb_frac_gr',          TPARAMS%XGREENROOF)
CALL FIELD('urb_z0_gdn',           TPARAMS%XZ0_GD, LOCAL_ONLY)
CALL FIELD('urb_alb_gdn',          TPARAMS%XALB_GD, LOCAL_ONLY)
CALL FIELD('urb_emis_gdn',         TPARAMS%XEMIS_GD, LOCAL_ONLY)
CALL FIELD('urb_z0_grf',           TPARAMS%XZ0_GR, LOCAL_ONLY)
CALL FIELD('urb_alb_grf',          TPARAMS%XALB_GR, LOCAL_ONLY)
CALL FIELD('urb_emis_grf',         TPARAMS%XEMIS_GR, LOCAL_ONLY)
CALL FIELD('proxy_phu_gdn',        TPARAMS%XPROXY_PHU_GDN)
CALL FIELD('proxy_phu_grf',        TPARAMS%XPROXY_PHU_GRF)

CALL FIELD('teb_fr_panel',         TPARAMS%XFRAC_PANEL)
CALL FIELD('teb_rd_irrig_start_m', TPARAMS%XRD_START_MONTH, IRRIG_ONLY)
CALL FIELD('teb_rd_irrig_end_m',   TPARAMS%XRD_END_MONTH, IRRIG_ONLY)
CALL FIELD('teb_rd_irrig_start_h', TPARAMS%XRD_START_HOUR, IRRIG_ONLY)
CALL FIELD('teb_rd_irrig_end_h',   TPARAMS%XRD_END_HOUR, IRRIG_ONLY)
CALL FIELD('teb_rd_irrig_sum',     TPARAMS%XRD_24H_IRRIG, IRRIG_ONLY)
CALL FIELD('teb_utc_hour',         TPARAMS%NUTC_HOUR)

CALL FIELD('urb_z0_rd',            TPARAMS%XZ0_ROAD, ROUGHNESS)
CALL FIELD('urb_z0_rf',            TPARAMS%XZ0_ROOF, ROUGHNESS)
CALL FIELD('urb_z0_snow',          TPARAMS%XZ0_SNOW, ROUGHNESS)

CALL FIELD('teb_fai',              TPARAMS%XFAI, 'direction')
CALL FIELD('urb_d_rf',             TPARAMS%XD_ROOF, 'layer')
CALL FIELD('urb_d_rd',             TPARAMS%XD_ROAD, 'layer')
CALL FIELD('urb_d_wl',             TPARAMS%XD_WALL, 'layer')
CALL FIELD('urb_hcap_rf',          TPARAMS%XHC_ROOF, 'layer')
CALL FIELD('urb_hcon_rf',          TPARAMS%XTC_ROOF, 'layer')
CALL FIELD('urb_hcap_rd',          TPARAMS%XHC_ROAD, 'layer')
CALL FIELD('urb_hcon_rd',          TPARAMS%XTC_ROAD, 'layer')
CALL FIELD('urb_hcap_wl',          TPARAMS%XHC_WALL, 'layer')
CALL FIELD('urb_hcon_wl',          TPARAMS%XTC_WALL, 'layer')
IF(PRESENT(nfields)) nfields=k
IF(mode==APPLY_MAPS) THEN
  IF(mapped) CALL check_parameter_values('',none,none,topts,bopts,tparams,bparams,host_cell=host_cell)
  ! Only an omitted FAI depending on a requested input was deferred.
  IF(derive_fai .AND. ALL(tparams%XFAI(1,:)==XUNDEF)) THEN
    tparams%XFAI(1,:)=TEB_DEFAULT_FAI(tparams%XCAN_HW_RATIO(1),tparams%XBLD(1),XPI)
  END IF
END IF
!
CONTAINS
  SUBROUTINE describe(key,form,width,role)
  ! Keep the index local to this call, including parallel library readers.
  CHARACTER(LEN=*), INTENT(IN) :: key   ! Namelist key
  CHARACTER(LEN=*), INTENT(IN) :: form  ! Permitted input shape
  INTEGER, INTENT(IN)          :: width ! Number of values in a complete profile
  INTEGER, INTENT(IN)          :: role  ! Handling of map requests for this input
  k=k+1
  IF(.NOT.PRESENT(keys)) RETURN
  IF(PRESENT(links)) THEN
    links(k)=k
    IF(role==LOCAL_ONLY) links(k)=0
    IF(role==THERM_ALB) links(k)=k+1
    IF(role==EMISSIVITY) links(k)=k-1
  END IF
  keys(k)=key
  forms(k)=form
  widths(k)=width
  END SUBROUTINE describe

  SUBROUTINE map_error(key,reason,component)
  ! Report the original host coordinate, even when the input has one row.
  CHARACTER(LEN=*), INTENT(IN)  :: key       ! Input name
  CHARACTER(LEN=*), INTENT(IN)  :: reason    ! Unresolved request or invalid data
  INTEGER, OPTIONAL, INTENT(IN) :: component ! Layer or direction for profiles only
  WRITE(*,'(A,I0,A,I0)',ADVANCE='NO') 'TEB_INTERFACE: '//key//': '//reason//' (block=',host_cell(1),', cell=',i
  IF(PRESENT(component)) WRITE(*,'(A,I0)',ADVANCE='NO') ', component=',component
  WRITE(*,'(A)') ')'
  ERROR STOP 1
  END SUBROUTINE map_error

  INTEGER FUNCTION first_column(key,width) RESULT(j)
  ! Check the selected span before subscripting a host-owned array.
  CHARACTER(LEN=*), INTENT(IN) :: key   ! Field requested at the current index
  INTEGER, INTENT(IN)          :: width ! Full profile width, one for a cell value
  IF(.NOT.PRESENT(starts)) CALL map_error(key,'-1 requests a map but TMAPS was not supplied')
  IF(k>SIZE(starts)) CALL map_error(key,'invalid map index table')
  j=starts(k)
  IF(j==0) CALL map_error(key,'requested map is not registered')
  IF(.NOT.PRESENT(data) .OR. .NOT.PRESENT(counts)) CALL map_error(key,'map storage is not allocated')
  IF(k>SIZE(counts)) CALL map_error(key,'invalid map width table')
  IF(counts(k)/=1 .AND. counts(k)/=width) CALL map_error(key,'invalid map width')
  IF(i<1 .OR. i>SIZE(data,1) .OR. j<1 .OR. j>SIZE(data,2)-counts(k)+1) CALL map_error(key,'invalid map extent')
  mapped=.TRUE.
  END FUNCTION first_column

  SUBROUTINE longwave(alb_key,emis_key,emis,alb)
  ! Only the reader has an albedo buffer. At run time both keys address
  ! the same stored emissivity, with distinct markers for the two sources.
  CHARACTER(LEN=*), INTENT(IN)  :: alb_key  ! Thermal albedo key
  CHARACTER(LEN=*), INTENT(IN)  :: emis_key ! Emissivity key
  REAL, INTENT(INOUT)           :: emis(:)  ! Dry emissivity or encoded request
  REAL, OPTIONAL, INTENT(INOUT) :: alb(:)   ! Thermal albedo during the first pass
  IF(mode==READ_CELLS) THEN
    CALL cell_field(alb_key,alb,THERM_ALB)
  ELSE
    CALL cell_field(alb_key,emis,THERM_ALB)
  END IF
  CALL cell_field(emis_key,emis,EMISSIVITY)
  END SUBROUTINE longwave

  SUBROUTINE cell_field(key,values,policy)
  CHARACTER(LEN=*), INTENT(IN)  :: key       ! Scalar or cell-list key
  REAL, INTENT(INOUT)           :: values(:) ! Read cells or resolve one copied value
  INTEGER, OPTIONAL, INTENT(IN) :: policy    ! Ordinary map unless this field has a special role
  INTEGER                       :: role      ! Effective map policy
  INTEGER                       :: j         ! Data column
  REAL                          :: x         ! Selected host value in namelist units
  role=CELL_MAP
  IF(PRESENT(policy)) role=policy
  CALL describe(key,'cell',1,role)
  IF(mode==READ_CELLS) CALL get_parameter(a,path,key,values)
  IF(mode/=APPLY_MAPS .OR. role==LOCAL_ONLY) RETURN
  ! Inactive schemes retain their signed, unused inputs.
  IF(role==BEM_ONLY .AND. .NOT.bem) RETURN
  IF(role==COOL_ONLY .AND. .NOT.cooling) RETURN
  IF(role==HEAT_ONLY .AND. .NOT.heating) RETURN
  IF(role==IRRIG_ONLY .AND. .NOT.topts%LROAD_IRRIG) RETURN
  IF(.NOT.IEEE_IS_FINITE(values(1))) CALL map_error(key,'nonfinite input')
  IF(values(1)/=MERGE(XMAP_TH,XMAP,role==THERM_ALB)) RETURN
  j=first_column(key,1)
  x=data(i,j)
  IF(.NOT.IEEE_IS_FINITE(x)) CALL map_error(key,'nonfinite map value')
  IF(x==XUNDEF .OR. x==XMAP) CALL map_error(key,'missing or reserved map value')
  SELECT CASE(role)
  CASE(FAI_SOURCE)
    derive_fai=.TRUE.
  CASE(SOLAR_ALB)
    IF(x<0. .OR. x>1.) CALL map_error(key,'expected shortwave albedo in [0,1]')
  CASE(THERM_ALB)
    IF(x<0. .OR. x>=1.) CALL map_error(key,'expected thermal albedo in [0,1)')
    x=1.-x
  CASE(EMISSIVITY)
    IF(x<=0. .OR. x>1.) CALL map_error(key,'expected emissivity in (0,1]')
    x=1.-(1.-x)
  CASE(ROUGHNESS)
    IF(x<=0.) CALL map_error(key,'expected positive roughness')
  END SELECT
  values(1)=x
  END SUBROUTINE cell_field

  SUBROUTINE scalar_field(key,value)
  CHARACTER(LEN=*), INTENT(IN) :: key   ! Shared real key
  REAL, INTENT(INOUT)          :: value ! One value for the block
  CALL describe(key,'scalar',1,LOCAL_ONLY)
  IF(mode==READ_CELLS) CALL get_parameter(a,path,key,value)
  END SUBROUTINE scalar_field

  SUBROUTINE integer_field(key,values)
  CHARACTER(LEN=*), INTENT(IN) :: key       ! Shared integer key
  INTEGER, INTENT(INOUT)       :: values(:) ! UTC offset (h) broadcast over the input cells
  INTEGER                      :: value     ! Scalar namelist value or default
  CALL describe(key,'integer',1,LOCAL_ONLY)
  IF(mode/=READ_CELLS) RETURN
  value=values(1)
  CALL get_parameter(a,path,key,value)
  values=value
  END SUBROUTINE integer_field

  SUBROUTINE profile_field(key,values,axis)
  ! A cell override replaces a complete profile, even when it precedes the base.
  CHARACTER(LEN=*), INTENT(IN) :: key         ! Profile key
  REAL, INTENT(INOUT)          :: values(:,:) ! Cell by layer or direction, retaining omitted defaults
  CHARACTER(LEN=*), INTENT(IN) :: axis        ! Profile coordinate
  INTEGER                      :: j           ! Assignment index or first data column
  INTEGER                      :: m           ! Layer or direction in this cell
  REAL                         :: x           ! Single component in physical units
  CALL describe(key,axis,SIZE(values,2),CELL_MAP)
  IF(mode==APPLY_MAPS) THEN
    IF(.NOT.ALL(IEEE_IS_FINITE(values(1,:)))) CALL map_error(key,'nonfinite profile')
    IF(.NOT.ANY(values(1,:)==XMAP)) RETURN
    IF(.NOT.ALL(values(1,:)==XMAP)) CALL map_error(key,'a map request must cover the complete profile')
    j=first_column(key,SIZE(values,2))
    DO m=1,SIZE(values,2)
      x=data(i,j+MIN(m,counts(k))-1)
      IF(.NOT.IEEE_IS_FINITE(x)) CALL map_error(key,'nonfinite map value',m)
      IF(x<=0. .OR. x==XUNDEF) CALL map_error(key,'expected positive defined map value',m)
      values(1,m)=x
    END DO
    RETURN
  END IF
  IF(mode/=READ_PROFILES) RETURN
  DO j=1,SIZE(a)
    IF(a(j)%name==key.AND.a(j)%profile_cell==0) CALL set_profile(a(j),values,path)
  END DO
  DO j=1,SIZE(a)
    IF(a(j)%name==key.AND.a(j)%profile_cell>0) CALL set_profile(a(j),values,path)
  END DO
  END SUBROUTINE profile_field
END SUBROUTINE TEB_INPUT_FIELDS

!-------------------------------------------------------------------------------
SUBROUTINE check_parameter_values(path,a,o,topts,bopts,tparams,bparams,missing,host_cell)
! Check physical values on the input grid. A one-column block uses the same
! tests. The assignments supply source locations only, never numeric inputs.
!
CHARACTER(LEN=*), INTENT(IN)       :: path         ! Source label
TYPE(NML_ASSIGNMENT), INTENT(IN)   :: a(:)         ! Parameter locations
TYPE(NML_ASSIGNMENT), INTENT(IN)   :: o(:)         ! Switch locations for cross-group errors
TYPE(TEB_OPTIONS_t), INTENT(IN)    :: topts        ! Active surfaces and schemes
TYPE(BEM_OPTIONS_t), INTENT(IN)    :: bopts        ! Building system switches
TYPE(TEB_PARAMS_INP_t), INTENT(IN) :: tparams      ! Outdoor cell values
TYPE(BEM_PARAMS_INP_t), INTENT(IN) :: bparams      ! Corresponding building values
REAL, OPTIONAL, INTENT(IN)         :: missing      ! Map request on input, omitted for a completed column
INTEGER, OPTIONAL, INTENT(IN)      :: host_cell(2) ! Block and cell for the completed column only
!
CALL check_geometry(path,a,o,tparams%XBLD_HEIGHT,tparams%XCAN_HW_RATIO,tparams%XBLD, &
                    tparams%XGARDEN,tparams%XGREENROOF,tparams%XFRAC_PANEL,bparams%XGR, &
                    topts%LGARDEN,topts%LGREENROOF,topts%LSOLAR_PANEL,topts%CBEM,missing,host_cell)
IF(.NOT.PRESENT(host_cell)) THEN
  CALL check_road_and_heat(path,a,tparams%XROAD_DIR,tparams%XH_TRAFFIC_MEAN,tparams%XH_INDUSTRY,missing=missing)
  CALL check_roughness(path,a,tparams%XZ0_ROAD,tparams%XZ0_ROOF,tparams%XZ0_SNOW,missing=missing)
  CALL check_values(path,a,'teb_theat_target',bparams%XTHEAT_TARGET)
  CALL check_values(path,a,'teb_dt_res',tparams%XDT_RES)
  CALL check_values(path,a,'teb_dt_off',tparams%XDT_OFF)
END IF
CALL check_building(path,a,topts%CBEM,bopts%LBEM_AC,bopts%CCOOL_COIL,bopts%CHEAT_COIL, &
  tparams%XRESIDENTIAL,bparams%XINF,bparams%XV_VENT,bparams%XCOP_RAT, &
  bparams%XCAP_SYS_RAT_INIT,bparams%XM_SYS_RAT_INIT,bparams%XCAP_SYS_HEAT,missing,host_cell)
CALL check_irrigation(path,a,topts%LROAD_IRRIG,tparams%XRD_START_MONTH,tparams%XRD_END_MONTH, &
  tparams%XRD_START_HOUR,tparams%XRD_END_HOUR,tparams%XRD_24H_IRRIG,missing,host_cell)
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
SUBROUTINE vegetation_defaults(external,z0,alb,emis,defaults)
! Retain the physical defaults for checking individual EXT requests.
LOGICAL, INTENT(IN) :: external   ! Enabled EXT or EXT_NEU surface
REAL, INTENT(INOUT) :: z0(:)      ! Momentum roughness (m) or host request
REAL, INTENT(INOUT) :: alb(:)     ! Shortwave albedo or host request
REAL, INTENT(INOUT) :: emis(:)    ! Longwave emissivity or host request
REAL, INTENT(OUT)   :: defaults(3) ! Uniform allocation defaults in argument order
!
defaults=[z0(1),alb(1),emis(1)]
IF(external) THEN
  z0=XTEB_USE_EXT
  alb=XTEB_USE_EXT
  emis=XTEB_USE_EXT
END IF
END SUBROUTINE vegetation_defaults

SUBROUTINE validate_vegetation(path,a,suffix,external,humidity,z0,alb,emis,defaults)
! Validate fixed values in their original cells. Leave the actual requests
! intact until the host provides the surface properties for the model step.
CHARACTER(LEN=*), INTENT(IN)     :: path        ! Source label
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)        ! Parameter locations
CHARACTER(LEN=*), INTENT(IN)     :: suffix      ! gdn or grf
LOGICAL, INTENT(IN)              :: external    ! Enabled EXT or EXT_NEU surface
REAL, INTENT(IN)                 :: humidity    ! Shared proxy relative humidity (-)
REAL, INTENT(IN)                 :: z0(:)       ! Roughness (m) or host request
REAL, INTENT(IN)                 :: alb(:)      ! Shortwave albedo or host request
REAL, INTENT(IN)                 :: emis(:)     ! Longwave emissivity or host request
REAL, INTENT(IN)                 :: defaults(3) ! Default z0, albedo and emissivity
CHARACTER(LEN=:), ALLOCATABLE    :: old_key     ! Retired ratio key
!
old_key='urb_z0_o_z0h_'//suffix
IF (supplied(a,old_key)) CALL fail(path,old_key,line_of(a,old_key), &
  'removed in src_dev. Please use &tebopts teb_ctype_z0_o_z0h_'//suffix)
IF (external) THEN
  CALL check_vegetation(path,a,suffix,MERGE(defaults(1),z0,z0==XTEB_USE_EXT), &
                        MERGE(defaults(2),alb,alb==XTEB_USE_EXT),MERGE(defaults(3),emis,emis==XTEB_USE_EXT), &
                        undef=XUNDEF,humidity=humidity)
ELSE
  CALL check_vegetation(path,a,suffix,z0,alb,emis,undef=XUNDEF,humidity=humidity)
END IF
END SUBROUTINE validate_vegetation

!-------------------------------------------------------------------------------
SUBROUTINE set_geometric_fai(tparams)
! Initialize all eight sectors from the validated geometry before overrides.
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams  ! Replace only the directional FAI (-)
INTEGER                               :: k        ! Cell in the supplied block
!
DO k=1,SIZE(tparams%XBLD)
  IF(tparams%XCAN_HW_RATIO(k)==XMAP .OR. tparams%XBLD(k)==XMAP) THEN
    tparams%XFAI(k,:)=XUNDEF
  ELSE
    tparams%XFAI(k,:)=TEB_DEFAULT_FAI(tparams%XCAN_HW_RATIO(k),tparams%XBLD(k),XPI)
  END IF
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
CALL check_values(path,o(:0),'teb_fai',tparams%XFAI(:,1),'expected finite positive FAI from geometry', &
                  0.,open_lo=.TRUE.,missing=XMAP)
DO k=1,SIZE(tparams%XBLD)
  IF(tparams%XBLD_HEIGHT(k)==XMAP .OR. tparams%XBLD(k)==XMAP) CYCLE
  IF(tparams%XFAI(k,1)==XMAP .OR. tparams%XFAI(k,1)==XUNDEF) CYCLE
  CALL URB_AERO_PARAMS(topts%TZ0_TOWN,topts%TZD_TOWN,tparams%XBLD_HEIGHT(k:k), &
                       tparams%XBLD(k:k),tparams%XFAI(k:k,:),z0,zd)
  CALL check_town_lengths(path,o,k,tparams%XBLD_HEIGHT(k),z0(1),zd(1))
END DO
END SUBROUTINE check_aerodynamics

!-------------------------------------------------------------------------------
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
    CALL read_profile_values(a,path,cells,XUNDEF,XMAP)
    IF(ANY(cells==XUNDEF)) CALL fail(path,a%name,a%line,'reserved XUNDEF in profile')
    target=SPREAD(cells,2,SIZE(target,2))
  END BLOCK
  RETURN
END IF
CALL read_profile_values(a,path,profile,XUNDEF,XMAP)
IF(ANY(profile==XUNDEF)) CALL fail(path,a%name,a%line,'reserved XUNDEF in profile')
IF(ANY(profile==XMAP) .AND. .NOT.ALL(profile==XMAP)) &
  CALL fail(path,a%name,a%line,'a map request must cover the complete profile')
IF(cell==0) THEN
  target=SPREAD(profile,1,SIZE(target,1))
ELSE
  target(cell,:)=profile
END IF
END SUBROUTINE set_profile

END MODULE TEB_PARAMS_IO
