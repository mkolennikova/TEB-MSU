!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      11/2026 -- mvarentsov
!!        Validate split/legacy scalar namelists without owning model defaults.
!!        Reuse dev's strict literal/group syntax while retaining ctrl physics.
!!        Validate named common selectors while accepting legacy key lengths.
!!        Require the town roughness option under its new namelist key.
!!        Retire the monolithic parameter group.
!!      12/2026 -- mvarentsov
!!        Decode common layer profiles while retaining scalar inputs.
!!        Read and validate model input through the shared offline scanner.
!!        Resolve bare scalars and full profiles for FAI and all three
!!        material properties, including layer thickness.
!!        Check the control column count through the shared option reader.
!!        Leave scalar parameter assignment to the control driver.
!!        Read offline controls separately and validate one-cell CSV output.
!-------------------------------------------------------------------------------
MODULE TEB_CTRL_NAMELIST_INPUT
USE MODD_TEB_n, ONLY: TEB_MATERIAL_PROFILES_t, TEB_MATERIAL_LAYERS
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, &
                          is_profile, read_profile_values, read_offline_options, TEB_LOG_OPTIONS_t, &
                          read_log_options, line_of, fail
IMPLICIT NONE
PRIVATE
PUBLIC :: CTRL_PREPARE_NAMELISTS

CONTAINS

SUBROUTINE CTRL_PREPARE_NAMELISTS(path,o,a,materials,fai,undef,dt)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),ALLOCATABLE,INTENT(OUT)::o(:),a(:)
TYPE(TEB_MATERIAL_PROFILES_t),INTENT(OUT)::materials
REAL,INTENT(INOUT)::fai(8)
REAL,INTENT(IN)::undef
CHARACTER(LEN=:),ALLOCATABLE::text
LOGICAL::found
REAL, INTENT(OUT)        :: dt       ! Integration step from &teboffline (s)
TYPE(TEB_LOG_OPTIONS_t)  :: logopts  ! Only block 1, cell 1 is available in src_ctrl
INTEGER                  :: j        ! Parameter assignment
INTEGER                  :: n        ! Validated block length, always one
LOGICAL                  :: emu      ! Compatibility switch for emulator files
LOGICAL                  :: runoff   ! Compatibility switch for runoff files
LOGICAL                  :: dump     ! Test packets are unavailable in src_ctrl
REAL::profile(TEB_MATERIAL_LAYERS)
CALL read_text(path,text)
CALL scan_group(text,'tebopts',o,found,path,.TRUE.)
CALL scan_group(text,'tebparams',a,found,path,.TRUE.)
IF(.NOT.found) CALL fail(path,'tebparams',0,'missing namelist group')
CALL check_items(o,path,'tebopts',.TRUE.)
CALL check_items(a,path,'tebparams',.TRUE.)
CALL read_offline_options(text,path,.TRUE.,n,dt,emu,runoff,dump)
CALL read_log_options(o,path,logopts)
IF (.NOT.logopts%LWRITE_OUTPUT) CALL fail(path,'teb_lwrite_output',line_of(o,'teb_lwrite_output'), &
  'src_ctrl requires teb_lwrite_output=.TRUE. for TEB_output.csv')
IF (ANY(logopts%NLOG_BLOCK>1)) CALL fail(path,'teb_log_block',line_of(o,'teb_log_block'), &
  'src_ctrl supports block 1 or -1 only')
IF (ANY(logopts%NLOG_CELL>1)) CALL fail(path,'teb_log_cell',line_of(o,'teb_log_cell'), &
  'src_ctrl supports cell 1 or -1 only')
DO j=1,SIZE(a)
  IF(a(j)%name=='teb_fai') THEN
    CALL read_profile_values(a(j),path,fai,undef)
  ELSE IF(is_profile(a(j)%name)) THEN
    CALL read_profile_values(a(j),path,profile,undef)
    SELECT CASE(a(j)%name)
    CASE('urb_d_rf')
      materials%d_rf=profile
    CASE('urb_d_rd')
      materials%d_rd=profile
    CASE('urb_d_wl')
      materials%d_wl=profile
    CASE('urb_hcap_rf')
      materials%hcap_rf=profile
    CASE('urb_hcon_rf')
      materials%hcon_rf=profile
    CASE('urb_hcap_rd')
      materials%hcap_rd=profile
    CASE('urb_hcon_rd')
      materials%hcon_rd=profile
    CASE('urb_hcap_wl')
      materials%hcap_wl=profile
    CASE('urb_hcon_wl')
      materials%hcon_wl=profile
    END SELECT
  END IF
END DO
END SUBROUTINE CTRL_PREPARE_NAMELISTS

END MODULE TEB_CTRL_NAMELIST_INPUT
