!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      11/2026 -- Mikhail Varentsov (MV)
!!        Validate split/legacy scalar namelists without owning model defaults.
!!        Reuse dev's strict literal/group syntax while retaining ctrl physics.
!!        Validate named common selectors while accepting legacy key lengths.
!!      12/2026 -- OpenAI Codex
!!        Decode common layer profiles while retaining scalar inputs.
!!      11/2026 -- OpenAI Codex
!!        Require the town roughness option under its new namelist key.
!!        Retire the monolithic parameter group.
!!      12/2026 -- OpenAI Codex
!!        Read and validate model input through the shared offline scanner.
!!        Resolve bare scalars and full profiles for FAI and all three
!!        material properties, including layer thickness.
!!        Validate scalar literals before native assignment.
!-------------------------------------------------------------------------------
MODULE TEB_CTRL_NAMELIST_INPUT
USE MODD_TEB_n, ONLY: TEB_MATERIAL_PROFILES_t, TEB_MATERIAL_LAYERS
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, require_count, &
                          is_profile, read_profile_values, check_integer_range, read_scalar, check_parameter_values, fail
IMPLICIT NONE
PRIVATE
PUBLIC :: CTRL_PREPARE_NAMELISTS

CONTAINS

SUBROUTINE CTRL_PREPARE_NAMELISTS(path,o,a,materials,fai,undef)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),ALLOCATABLE,INTENT(OUT)::o(:),a(:)
TYPE(TEB_MATERIAL_PROFILES_t),INTENT(OUT)::materials
REAL,INTENT(INOUT)::fai(8)
REAL,INTENT(IN)::undef
CHARACTER(LEN=:),ALLOCATABLE::text
LOGICAL::found
INTEGER::j,n
REAL::profile(TEB_MATERIAL_LAYERS)
CALL read_text(path,text)
CALL scan_group(text,'tebopts',o,found,path,.TRUE.)
CALL scan_group(text,'tebparams',a,found,path,.TRUE.)
IF(.NOT.found) CALL fail(path,'tebparams',0,'missing namelist group')
CALL check_items(o,path,'tebopts',.TRUE.)
CALL check_items(a,path,'tebparams',.TRUE.)
DO j=1,SIZE(o)
  IF(o(j)%name/='nvec') CYCLE
  CALL read_scalar(o(j),path,n)
  CALL check_integer_range(path,o,'nvec',n,1,'src_ctrl supports nvec=1 only',1)
END DO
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
  ELSE
    CALL require_count(a(j),1,1,path)
    CALL check_parameter_values(a(j),path)
  END IF
END DO
END SUBROUTINE CTRL_PREPARE_NAMELISTS

END MODULE TEB_CTRL_NAMELIST_INPUT
