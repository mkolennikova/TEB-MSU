!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!****  MODULE TEB_OFFLINE_NAMELISTS - Bind model inputs to the offline host
!!
!!    PURPOSE
!!    -------
!!    Read a parameter file once, resolve driver controls and pass the same
!!    source text to the library. Prepare physical emulator values and retain
!!    the file signature and original selectors for offline output and restart.
!!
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
!!        Delegate parameter decoding and validation to TEB_PARAMS_IO.
!!        Initialize surface proxies from the allocated forcing block.
!!        Initialize external garden state only for an enabled garden.
!-------------------------------------------------------------------------------
MODULE TEB_OFFLINE_NAMELISTS
USE TEB_OFFLINE_HOST, ONLY: BLOCK_CONFIG, TEB_BLOCK, allocate_block
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, line_of, read_offline_options
USE sfc_teb, ONLY: TEB_OPTIONS_t, BEM_OPTIONS_t, TEB_LOG_OPTIONS_t, XUNDEF => teb_undef
USE MODD_TEB_OPTION_n, ONLY: TEB_Z0H_RULE_t, XTEB_USE_EXT, TEB_DEFAULT_VEG_RATIO, TEB_EXTERNAL_SURFACE
USE TEB_OPTIONS_IO, ONLY: TEB_OPTIONS_FROM_ITEMS
USE TEB_PARAMS_IO, ONLY: TEB_SCAN_PARAMS, TEB_PARAMS_FROM_ITEMS
USE MODE_THERMOS, ONLY: QSAT
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INT32
IMPLICIT NONE
PRIVATE
PUBLIC :: READ_OFFLINE_PARAMETERS
CONTAINS

SUBROUTINE READ_OFFLINE_PARAMETERS(path,c,cfg,topts,bopts,z0h_specs,town_specs,logopts,log_lines)
! Initialize the base block in original cell order. Input errors are fatal.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)         :: path           ! Model parameter file
TYPE(TEB_BLOCK), INTENT(OUT)         :: c              ! Base inputs and emulator state
TYPE(BLOCK_CONFIG), INTENT(INOUT)    :: cfg            ! Keep test controls, set size, timestep, outputs and CRC
TYPE(TEB_OPTIONS_t), INTENT(OUT)     :: topts          ! Common schemes and layer counts
TYPE(BEM_OPTIONS_t), INTENT(OUT)     :: bopts          ! Building options
CHARACTER(LEN=16), INTENT(OUT)       :: z0h_specs(5)   ! Heat roughness rules for metadata
CHARACTER(LEN=16), INTENT(OUT)       :: town_specs(2)  ! Town roughness and displacement rules
TYPE(TEB_LOG_OPTIONS_t), INTENT(OUT) :: logopts        ! CSV switch and raw selectors
INTEGER, INTENT(OUT)                 :: log_lines(2)   ! Block and cell lines, zero for omitted selectors
!
!*    0.2   Local variables
!
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: o(:)   ! Options retained for cross-group diagnostics
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: a(:)   ! Parameter assignments on the original input grid
CHARACTER(LEN=:), ALLOCATABLE     :: text   ! Complete file, also used for the restart signature
INTEGER                           :: nvec   ! Host input cell count after the test override
INTEGER                           :: j      ! Character in the original file
INTEGER                           :: k      ! CRC bit
LOGICAL                           :: found  ! Missing &tebopts selects the default options
!
!*    1.    Resolve sizes before allocating the host block and filling its inputs.
!
CALL read_text(path,text)
CALL scan_group(text,'tebopts',o,found,path,.FALSE.)
CALL TEB_OPTIONS_FROM_ITEMS(path,o,topts,bopts,z0h_specs,town_specs,logopts)
log_lines=[line_of(o,'teb_log_block',1),line_of(o,'teb_log_cell',1)]
CALL read_offline_options(text,path,.FALSE.,nvec,cfg%dt,cfg%write_emu,cfg%write_runoff,cfg%test_dump, &
                          MERGE(cfg%nvec,0,cfg%test_mode))
cfg%nvec=nvec
CALL TEB_SCAN_PARAMS(text,path,a)
CALL allocate_block(c,nvec,topts)
CALL TEB_PARAMS_FROM_ITEMS(path,a,o,topts,bopts,c%TPARAMS,c%BPARAMS,c%urb_alb_rf_th,c%urb_alb_rd_th,c%urb_alb_wl_th)
!
!*    2.    Retain the original file signature and host settings.
!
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
!
!*    3.    Seed external surfaces independently of the stored source requests.
!
CALL init_vegetation(topts%TZ0H_GARDEN,c%TPARAMS%XZ0_GD,c%TPARAMS%XALB_GD,c%TPARAMS%XEMIS_GD, &
                     c%teb_z0_gd,c%teb_alb_gd,c%teb_emis_gd,c%teb_z0_o_z0h_gd)
CALL init_vegetation(topts%TZ0H_GREENROOF,c%TPARAMS%XZ0_GR,c%TPARAMS%XALB_GR,c%TPARAMS%XEMIS_GR, &
                     c%teb_z0_gr,c%teb_alb_gr,c%teb_emis_gr,c%teb_z0_o_z0h_gr)
c%teb_tch_gd=XUNDEF
c%teb_tcm_gd=XUNDEF
c%teb_ustar_town=0.2
c%teb_cd_greenroof_atm=XUNDEF
! Preserve ordinary-offline external-surface initialization and its call order.
c%FORC_IN%XTA=290.3
c%FORC_IN%XPS=98872.90000
c%teb_ts_gd=275.
c%teb_ts_gr=275.
c%teb_qs_gd=0.00380
c%teb_qs_gr=0.00380
IF (TEB_EXTERNAL_SURFACE(topts%LGARDEN, topts%CTYPE_GARDEN)) THEN
  c%teb_ts_gd=c%FORC_IN%XTA
  c%teb_qs_gd=c%TPARAMS%XPROXY_PHU_GDN*QSAT(c%teb_ts_gd,c%FORC_IN%XPS)
END IF
IF (TEB_EXTERNAL_SURFACE(topts%LGREENROOF, topts%CTYPE_GREENROOF)) THEN
  c%teb_ts_gr=c%FORC_IN%XTA
  c%teb_qs_gr=c%TPARAMS%XPROXY_PHU_GRF*QSAT(c%teb_ts_gr,c%FORC_IN%XPS)
END IF
END SUBROUTINE READ_OFFLINE_PARAMETERS

SUBROUTINE init_vegetation(rule,z0,alb,emis,host_z0,host_alb,host_emis,host_ratio)
! Keep physical allocation defaults where the input requests an EXT value.
TYPE(TEB_Z0H_RULE_t), INTENT(IN) :: rule           ! Shared heat roughness rule
REAL, INTENT(IN)                 :: z0(:)          ! Configured roughness (m) or host request
REAL, INTENT(IN)                 :: alb(:)         ! Configured albedo (-) or host request
REAL, INTENT(IN)                 :: emis(:)        ! Configured emissivity (-) or host request
REAL, INTENT(INOUT)              :: host_z0(:)     ! Apply fixed roughness overrides (m)
REAL, INTENT(INOUT)              :: host_alb(:)    ! Apply fixed solar albedo overrides (-)
REAL, INTENT(INOUT)              :: host_emis(:)   ! Apply fixed emissivity overrides (-)
REAL, INTENT(OUT)                :: host_ratio(:)  ! Uniform emulator z0/z0h (-)
!
WHERE (z0/=XTEB_USE_EXT) host_z0=z0
WHERE (alb/=XTEB_USE_EXT) host_alb=alb
WHERE (emis/=XTEB_USE_EXT) host_emis=emis
IF (rule%CFORM=='EXT') THEN
  host_ratio=TEB_DEFAULT_VEG_RATIO()
ELSE
  host_ratio=rule%XRATIO
END IF
END SUBROUTINE init_vegetation

END MODULE TEB_OFFLINE_NAMELISTS
