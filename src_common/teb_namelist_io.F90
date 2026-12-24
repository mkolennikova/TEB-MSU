!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!****  *TEB_NAMELIST_IO*
!!
!!    PURPOSE
!!    -------
!     Read offline namelists for the control and development drivers.
!     Keep the file positions of keys and values through conversion,
!     scalar expansion and physical checks. Invalid input is reported
!     by fail and stops the run before the affected values are used.
!
!!**  METHOD
!!    ------
!     Scan one group at a time into NML_ASSIGNMENT records. Decode keys
!     into the caller's initialized options and parameters. The shared
!     forcing reader returns one FORCING_NAMELIST for the entire block.
!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Share the offline namelist scanner and forcing validation between
!!        the development and reference drivers. Check numerical inputs after
!!        expansion with the same bounds and diagnostics in both drivers.
!!        Parse scalar and common profiles, cell lists and (i,:) overrides.
!!        Validate scalar and per-cell momentum roughness with one rule.
!!        Decode scalar options directly for both trees, preserving the
!!        input spelling of roughness rules and the source line of values.
!!        Decode parameter scalars, cell lists and profiles once, preserving
!!        source positions and expanding scalars to the destination shape.
!!        Decode one value per offline forcing key, sharing scalar reads,
!!        path, calendar and cadence checks between the two drivers.
!!        Separate driver controls from model options and decode block
!!        and cell lists for CSV output in both trees.
!!        Share canyon azimuth and heat release limits with both host APIs.
!!        Allow the development reader to defer checks for mapped inputs
!!        and report the host cell when validating resolved values.
!-------------------------------------------------------------------------------
MODULE TEB_NAMELIST_IO
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INT64
USE TEB_NAMELIST_LITERALS, ONLY: lower, parse_integer_literal, parse_real_literal, parse_logical_literal, &
                                 literal_ok, literal_nonfinite, literal_overflow, literal_underflow
IMPLICIT NONE
PRIVATE
PUBLIC :: NML_ASSIGNMENT, read_text, scan_group, supplied, line_of, fail
PUBLIC :: check_items, get_option, get_parameter, is_profile, read_profile_values
PUBLIC :: check_string_length, check_enum, read_scalar
PUBLIC :: check_values, check_integer_range, check_geometry, check_town_lengths, check_surface
PUBLIC :: check_road_and_heat, check_road_and_heat_column
PUBLIC :: check_roughness, check_timestep
PUBLIC :: read_offline_options, TEB_LOG_OPTIONS_t, read_log_options
PUBLIC :: check_vegetation, check_building, check_irrigation, check_initial_state, check_humidity
PUBLIC :: FORCING_NAMELIST, read_forcing_namelist, forcing_cadence, days_in_month

!*    Common roughness bounds for scalar and per-cell inputs.
INTERFACE check_roughness
  MODULE PROCEDURE check_roughness_scalar, check_roughness_cells
END INTERFACE check_roughness

!*    Read an option by name. An absent key leaves the default unchanged.
INTERFACE get_option
  MODULE PROCEDURE get_integer, get_real, get_logical, get_character
END INTERFACE get_option

!*    Keep defaults for absent parameters. Expand a scalar over input cells
!     when the caller provides an array.
INTERFACE get_parameter
  MODULE PROCEDURE get_integer, get_real, get_real_cells
END INTERFACE get_parameter

!*    Convert a single supplied value or stop at the source of the error.
INTERFACE read_scalar
  MODULE PROCEDURE read_integer, read_real, read_logical
END INTERFACE read_scalar

!*    Span of one list or profile token in NML_ASSIGNMENT%value.
TYPE NML_TOKEN
  INTEGER :: first  ! First character in the normalized value (1-based)
  INTEGER :: last   ! Last character of this token, inclusive
  INTEGER :: line   ! Line of the token in the input file (1-based)
END TYPE NML_TOKEN

!*    One assignment before conversion. A base assignment is bare or uses (:).
TYPE NML_ASSIGNMENT
  TYPE(NML_TOKEN), ALLOCATABLE  :: tokens(:)          ! Token spans for profiles and lists
  INTEGER                       :: value_line=0       ! Source line of the first value
  CHARACTER(LEN=64)             :: name=''            ! Lowercase key without a selector
  CHARACTER(LEN=:), ALLOCATABLE :: value              ! Tokens joined by a comma and a space
  INTEGER                       :: line=0             ! Source line of the key
  INTEGER                       :: count=0            ! Input values before scalar expansion
  LOGICAL                       :: cell_list=.FALSE.  ! True for (:) in input cell order
  INTEGER                       :: profile_cell=0     ! Cell i in (i,:), zero for a base assignment
END TYPE NML_ASSIGNMENT

!*    Selection before the host applies its active mask and stable IDs.
!     Two empty vectors mean the implicit default (block 1, cell 1).
TYPE TEB_LOG_OPTIONS_t
  LOGICAL              :: LWRITE_OUTPUT = .TRUE. ! Enable main CSV independently of auxiliary files
  INTEGER, ALLOCATABLE :: NLOG_BLOCK(:)          ! Block IDs from 1, or -1 alone for all blocks
  INTEGER, ALLOCATABLE :: NLOG_CELL(:)           ! Cell IDs from 1, or -1 alone for all active cells
END TYPE TEB_LOG_OPTIONS_t

!*    One location, UTC start time and record sequence for all offline cells.
TYPE FORCING_NAMELIST
  CHARACTER(LEN=:), ALLOCATABLE :: path        ! Directory of the ASCII forcing files
  REAL                          :: lon=1.3     ! Longitude (degrees east)
  REAL                          :: lat=43.484  ! Latitude (degrees north)
  REAL                          :: height=28.  ! Forcing height above roof level (m)
  REAL                          :: step        ! Time between consecutive records (s)
  INTEGER                       :: year        ! UTC start year
  INTEGER                       :: month       ! UTC start month (1 to 12)
  INTEGER                       :: day         ! UTC start day of the month
  INTEGER                       :: hour        ! UTC start hour (0 to 23)
  INTEGER                       :: minute      ! UTC start minute (0 to 59)
  INTEGER                       :: nsteps      ! Forcing records spanning nsteps - 1 intervals
  INTEGER                       :: step_line   ! Source line of the forc_step value
END TYPE FORCING_NAMELIST

!*    Only CSV selectors accept lists outside &tebparams.
CHARACTER(LEN=32), PARAMETER :: offline_items(*)=[CHARACTER(LEN=32) :: &
  'nvec','dt','teb_lwrite_emu','teb_lwrite_runoff','teb_lwrite_test_dump']
CHARACTER(LEN=32), PARAMETER :: log_lists(*)=[CHARACTER(LEN=32) :: 'teb_log_block','teb_log_cell']
!
CHARACTER(LEN=32), PARAMETER :: integer_options(*)=[CHARACTER(LEN=32) :: &
  'teb_nroof_layer','teb_nroad_layer','teb_nwall_layer','teb_nfloor_layer']
CHARACTER(LEN=32), PARAMETER :: real_options(*)=[CHARACTER(LEN=32) :: &
  'teb_cbs_hw_thresh','teb_cbs_hw_width']
CHARACTER(LEN=32), PARAMETER :: logical_options(*)=[CHARACTER(LEN=32) :: &
  'teb_lbem_ac','teb_lgarden','teb_lgreenroof','teb_lsolar_panel','teb_lroad_irrig','teb_lshade', &
  'teb_snow_check','teb_lcbs_scheme','teb_lwrite_output']
CHARACTER(LEN=32), PARAMETER :: options(*)=[CHARACTER(LEN=32) :: &
  integer_options, real_options, logical_options, log_lists, 'teb_ctype_bem', 'teb_ctype_natvent', &
  'teb_ctype_bem_cool', 'teb_ctype_bem_heat', 'teb_ctype_wind', 'teb_ctype_garden', &
  'teb_ctype_greenroof', 'teb_hroad_dir', 'teb_wall_opt', 'teb_ctype_exch_rd', 'teb_ctype_exch_rf', &
  'teb_ctype_exch_canyon', 'teb_ctype_z0_town', 'teb_ctype_zd_town', 'teb_ctype_z0_town_dyncorr', &
  'teb_ctype_zd_town_dyncorr', 'teb_ctype_z0_o_z0h_rd', 'teb_ctype_z0_o_z0h_rf', &
  'teb_ctype_z0_o_z0h_town', 'teb_ctype_z0_o_z0h_gdn', 'teb_ctype_z0_o_z0h_grf']

!*    Surface, building and initial state keys in &tebparams.
!
CHARACTER(LEN=32), PARAMETER :: parameters(*)=[CHARACTER(LEN=32) :: &
  'urb_d_rf', 'urb_d_rd', 'urb_d_wl', 'urb_h_bld', 'urb_fr_bld', 'fr_garden', 'urb_h2w', 'teb_road_dir', &
  'teb_ti_bld_init', 'teb_qi_bld_init', 'urb_alb_rf_so', 'urb_alb_rf_th', 'urb_emis_rf', 'urb_hcap_rf', &
  'urb_hcon_rf', 'urb_alb_rd_so', 'urb_alb_rd_th', 'urb_emis_rd', 'urb_hcap_rd', 'urb_hcon_rd', &
  'urb_alb_wl_so', 'urb_alb_wl_th', 'urb_emis_wl', 'urb_hcap_wl', 'urb_hcon_wl', 'teb_frac_gz', &
  'teb_tcool_target', 'teb_theat_target', 'teb_zresidential', 'teb_dt_res', 'teb_dt_off', 'teb_bem_inf', &
  'teb_bem_vent', 'teb_bem_cop', 'teb_cap_sys_rat', 'teb_m_sys_rat', 'teb_cap_sys_heat', 'ahf_traffic', &
  'ahf_industry', 'teb_fai', 'urb_z0_gdn', 'urb_z0_o_z0h_gdn', 'urb_alb_gdn', 'urb_emis_gdn', &
  'teb_frac_gr', 'urb_z0_grf', 'urb_z0_o_z0h_grf', 'urb_alb_grf', 'urb_emis_grf', 'proxy_phu_gdn', &
  'proxy_phu_grf', 'teb_fr_panel', 'teb_rd_irrig_start_m', 'teb_rd_irrig_end_m', 'teb_rd_irrig_start_h', &
  'teb_rd_irrig_end_h', 'teb_rd_irrig_sum', 'teb_utc_hour', 'urb_z0_rd', 'urb_z0_rf', 'urb_z0_snow']

!*    Only the three coordinates can be omitted from &tebforcing.
!
CHARACTER(LEN=32), PARAMETER :: forcing_required(*)=[CHARACTER(LEN=32) :: &
  'forcing_path', 'teb_year', 'teb_month', 'teb_day', 'teb_hour', 'teb_min', 'nsteps', 'forc_step']
CHARACTER(LEN=32), PARAMETER :: forcing_coordinates(*)=[CHARACTER(LEN=32) :: 'lon_teb', 'lat_teb', 'hlev_teb']
CHARACTER(LEN=32), PARAMETER :: forcing_items(*)=[CHARACTER(LEN=32) :: &
  forcing_required, forcing_coordinates]

!*    Parameter forms that need special handling in the block reader.
!
CHARACTER(LEN=32), PARAMETER :: scalar_keys(*)=[CHARACTER(LEN=32) :: &
  'teb_utc_hour', 'proxy_phu_gdn', 'proxy_phu_grf']
CHARACTER(LEN=32), PARAMETER :: profile_keys(*)=[CHARACTER(LEN=32) :: &
  'urb_d_rf', 'urb_d_rd', 'urb_d_wl', &
  'urb_hcap_rf', 'urb_hcon_rf', 'urb_hcap_rd', 'urb_hcon_rd', 'urb_hcap_wl', 'urb_hcon_wl', 'teb_fai']

!*    Options and parameters that are available only in src_dev.
!
CHARACTER(LEN=32), PARAMETER :: dev_only(*)=[CHARACTER(LEN=32) :: &
  'teb_cbs_hw_thresh', 'teb_cbs_hw_width', 'teb_ctype_z0_town_dyncorr', 'teb_ctype_zd_town_dyncorr', &
  'teb_nroad_layer', 'teb_nroof_layer', 'teb_nwall_layer', 'teb_nfloor_layer', 'proxy_phu_gdn', 'proxy_phu_grf', &
  'urb_z0_o_z0h_grf', 'teb_ctype_z0_o_z0h_gdn', 'teb_ctype_z0_o_z0h_grf']

CONTAINS

!-------------------------------------------------------------------------------
!*    File input and scanning
!-------------------------------------------------------------------------------
SUBROUTINE read_text(path,text)
!
!!    PURPOSE
!!    -------
!     Read a complete namelist file for one or more passes by scan_group.
!
!!**  METHOD
!!    ------
!     Join successive chunks of long records. Preserve line boundaries so
!     that a diagnostic can point to the original key or value.
!
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: IOSTAT_EOR, IOSTAT_END
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)               :: path  ! Namelist file to open
CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: text  ! File text with line feeds between records
!
!*    0.2   Local variables
!
CHARACTER(LEN=256) :: chunk  ! Partial record from a non-advancing read
INTEGER            :: unit   ! File unit assigned by OPEN
INTEGER            :: rc     ! I/O status, including end of record and end of file
INTEGER            :: n      ! Characters read into chunk on this pass
!
!*    1.    Open the file and assemble complete records.
!
text=''
OPEN(NEWUNIT=unit,FILE=path,STATUS='OLD',ACTION='READ',IOSTAT=rc)
IF(rc/=0) CALL fail(path,'file',0,'cannot open namelist')
DO
  READ(unit,'(A)',ADVANCE='NO',SIZE=n,IOSTAT=rc) chunk
  IF(n>0) text=text//chunk(:n)
  IF(rc==IOSTAT_EOR) text=text//ACHAR(10)
  IF(rc==IOSTAT_END) EXIT
  IF(rc/=0 .AND. rc/=IOSTAT_EOR) CALL fail(path,'file',0,'cannot read namelist')
END DO
CLOSE(unit)
END SUBROUTINE

SUBROUTINE skip_space(text,p,line)
! Skip blanks and comments outside quoted values, counting source lines.
!
CHARACTER(LEN=*), INTENT(IN) :: text  ! Namelist text
INTEGER, INTENT(INOUT)       :: p     ! Position advanced to the next token or past the end
INTEGER, INTENT(INOUT)       :: line  ! Source line updated for each line feed

DO WHILE(p<=LEN(text))
  SELECT CASE(text(p:p))
  CASE(' ',ACHAR(9),ACHAR(13))
    p=p+1
  CASE(ACHAR(10))
    p=p+1
    line=line+1
  CASE('!')
    DO WHILE(p<=LEN(text))
      IF(text(p:p)==ACHAR(10)) EXIT
      p=p+1
    END DO
  CASE DEFAULT
    EXIT
  END SELECT
END DO
END SUBROUTINE

LOGICAL FUNCTION name_char(c)
! Return true for an ASCII letter, digit or underscore within a name.
!
CHARACTER, INTENT(IN) :: c  ! Candidate character from the input
INTEGER               :: k  ! ASCII code of c

k=IACHAR(c)
name_char=(k>=65 .AND. k<=90) .OR. (k>=97 .AND. k<=122) .OR. (k>=48 .AND. k<=57) .OR. c=='_'
END FUNCTION

FUNCTION get_name(text,p) RESULT(name)
! Read a group or key name without consuming the delimiter.
!
CHARACTER(LEN=*), INTENT(IN)  :: text   ! Namelist text
INTEGER, INTENT(INOUT)        :: p      ! Start on entry, first unconsumed character on return
CHARACTER(LEN=:), ALLOCATABLE :: name   ! Lowercase name or an empty string if none was found
INTEGER                       :: start  ! First position of the name in text

start=p
DO WHILE(p<=LEN(text))
  IF(.NOT.name_char(text(p:p))) EXIT
  p=p+1
END DO
name=lower(text(start:p-1))
END FUNCTION

!-------------------------------------------------------------------------------
FUNCTION get_value(text,p,line,path,item,forcing) RESULT(value)
!
!!    PURPOSE
!!    -------
!     Extract one value, leaving the next delimiter for the group scanner.
!
!!**  METHOD
!!    ------
!     Keep quotes and doubled delimiters for subsequent string decoding.
!     Handle the optional repeat count of one only on numeric forcing input.
!
!*    0.1   Arguments and result
!
CHARACTER(LEN=*), INTENT(IN)  :: text     ! Namelist text
CHARACTER(LEN=*), INTENT(IN)  :: path     ! Position advanced past the token
CHARACTER(LEN=*), INTENT(IN)  :: item     ! Source line updated across quoted line breaks
INTEGER, INTENT(INOUT)        :: p        ! Input source for diagnostics
INTEGER, INTENT(INOUT)        :: line     ! Key or skipped group for error messages
LOGICAL, INTENT(IN)           :: forcing  ! Apply the special &tebforcing syntax
CHARACTER(LEN=:), ALLOCATABLE :: value    ! Token spelling including any surrounding quotes
!
!*    0.2   Local variables
!
CHARACTER :: quote       ! Opening quote or first character of a bare value
CHARACTER :: c           ! Character currently being examined
INTEGER   :: start       ! First character after any forcing repeat prefix
INTEGER   :: first_line  ! Line to report for an unterminated quoted value
!
!*    1.    Check the path delimiter or consume an allowed forcing prefix.
!
IF(forcing) THEN
  IF(item=='forcing_path') THEN
    IF(text(p:p)/="'" .AND. text(p:p)/='"') &
      CALL fail(path,item,line,"expected one quoted path, e.g. forcing_path='input/'")
  ELSE IF(p<LEN(text)) THEN
    ! Only a numeric forcing value may have the attached repeat count 1.
    IF(text(p:p+1)=='1*') THEN
      p=p+2
      IF(p>LEN(text)) CALL fail(path,item,line,'missing value after 1*')
      IF(INDEX(' ,/!&$'//ACHAR(9)//ACHAR(10)//ACHAR(13),text(p:p))>0) &
        CALL fail(path,item,line,'expected a numeric literal immediately after 1*')
    END IF
  END IF
END IF
!
!*    2.    Scan to the closing quote or the end of the bare token.
!
start=p
first_line=line
quote=text(p:p)
IF(quote=="'" .OR. quote=='"') THEN
  p=p+1
  DO WHILE(p<=LEN(text))
    c=text(p:p)
    IF(c==ACHAR(10)) line=line+1
    IF(c==quote) THEN
      IF(p<LEN(text)) THEN
        IF(text(p+1:p+1)==quote) THEN
          p=p+2
          CYCLE
        END IF
      END IF
      p=p+1
      value=text(start:p-1)
      RETURN
    END IF
    p=p+1
  END DO
  CALL fail(path,item,first_line,'unterminated quoted value')
ELSE
  DO WHILE(p<=LEN(text))
    c=text(p:p)
    IF(forcing .AND. c=='$') EXIT
    IF(forcing .AND. c=='*') CALL fail(path,item,line,'expected exactly 1 value, only the prefix 1* is allowed')
    IF(INDEX(' ,/=*&()!'//ACHAR(9)//ACHAR(10)//ACHAR(13),c)>0) EXIT
    p=p+1
  END DO
  IF(p==start) CALL fail(path,item,line,'repetitions, indexed assignments and null values are unsupported')
  value=text(start:p-1)
END IF
END FUNCTION

!-------------------------------------------------------------------------------
SUBROUTINE scan_group(text,group,a,found,path,reference)
!
!!    PURPOSE
!!    -------
!     Collect assignments for one group and preserve their source locations.
!
!!**  METHOD
!!    ------
!     Scan the whole file to detect a repeated group. Use lookahead to
!     distinguish a new key from another value without advancing the main
!     cursor. The caller checks key membership and converts the values.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)                   :: text       ! All groups in the source file
CHARACTER(LEN=*), INTENT(IN)                   :: group      ! Lowercase group name without &
CHARACTER(LEN=*), INTENT(IN)                   :: path       ! Input source for diagnostics
TYPE(NML_ASSIGNMENT), ALLOCATABLE, INTENT(OUT) :: a(:)       ! Assignments in source order
LOGICAL, INTENT(OUT)                           :: found      ! True even for a present but empty group
LOGICAL, INTENT(IN)                            :: reference  ! Use src_ctrl selector rules
!
!*    0.2   Local variables
!
TYPE(NML_ASSIGNMENT)          :: entry       ! Assignment under construction
CHARACTER(LEN=:), ALLOCATABLE :: name        ! Group currently being scanned
CHARACTER(LEN=:), ALLOCATABLE :: value       ! Token retained verbatim after prefix handling
CHARACTER(LEN=:), ALLOCATABLE :: probe       ! Candidate key before assignment or lookahead
INTEGER                       :: p           ! Current character in text (1-based)
INTEGER                       :: line        ! Current source line (1-based)
INTEGER                       :: q           ! Lookahead position, leaving p unchanged
INTEGER                       :: ql          ! Line at q, leaving line unchanged
INTEGER                       :: j           ! Earlier assignment checked for duplicates
INTEGER                       :: start       ! First character of the token in entry%value
INTEGER                       :: end_length  ! Length of the group terminator, zero if absent
INTEGER                       :: token_line  ! Source line at the start of the current token
LOGICAL                       :: comma       ! A comma has followed the preceding value
LOGICAL                       :: match       ! Current group is the requested group
LOGICAL                       :: forcing     ! Accept forcing delimiters and single-value syntax
!
!*    1.    Start with no assignments, even if the group is absent.
!
ALLOCATE(a(0))
found=.FALSE.
forcing=group=='tebforcing'
p=1
line=1
!
!*    2.    Locate the requested group and reject a second occurrence.
!
DO
  CALL skip_space(text,p,line)
  IF(p>LEN(text)) EXIT
  IF(text(p:p)/='&' .AND. .NOT.(forcing .AND. text(p:p)=='$')) &
    CALL fail(path,group,line,'expected a namelist group')
  p=p+1
  name=get_name(text,p)
  SELECT CASE(name)
  CASE('teboffline','tebopts','tebparams','tebforcing','block_test')
  CASE('tebparam')
    CALL fail(path,name,line,'&tebparam is no longer supported. Use &tebopts and &tebparams.')
  CASE DEFAULT
    CALL fail(path,name,line,'unknown namelist group')
  END SELECT
  match=name==group
  IF(match .AND. found) CALL fail(path,group,line,'duplicate namelist group')
  IF(match) found=.TRUE.
!
  !*  2.1   Recognize terminators before reading the next key.
!
  DO
    CALL skip_space(text,p,line)
    IF(p>LEN(text)) CALL fail(path,name,line,'missing terminating slash')
    end_length=namelist_end_length(text,p,forcing)
    IF(end_length>0) THEN
      ! A fraction such as 1/2 must be diagnosed by the reader of the
      ! owning group, even when scanning past &tebparams for &tebopts.
      IF(end_length==1 .AND. (match .OR. name=='tebparams')) THEN
        q=p+1
        ql=line
        CALL skip_space(text,q,ql)
        IF(q<=LEN(text) .AND. ql==line) THEN
          IF(INDEX('0123456789+-.',text(q:q))>0) THEN
            IF(.NOT.match) THEN
              p=p+1
              CYCLE
            END IF
            IF(SIZE(a)>0) CALL fail(path,a(SIZE(a))%name,line, &
              'unexpected text after /, arithmetic expressions are unsupported')
          END IF
        END IF
      END IF
      p=p+end_length
      EXIT
    END IF
    IF(.NOT.match) THEN
      ! Skip other groups with quote-aware handling of paths and H/3.
      IF(text(p:p)=="'" .OR. text(p:p)=='"') THEN
        value=get_value(text,p,line,path,name,.FALSE.)
      ELSE
        p=p+1
      END IF
      CYCLE
    END IF
!
    !* 2.2  Retain the key line for structural and migration errors.
!
    entry%line=line
    probe=get_name(text,p)
    IF(LEN(probe)>LEN(entry%name)) CALL fail(path,group,line,'parameter name is too long')
    entry%name=probe
    IF(LEN_TRIM(entry%name)==0) CALL fail(path,group,line,'expected parameter name')
    SELECT CASE(entry%name)
    CASE('urb_z0_town')
      CALL fail(path,group,line,'urb_z0_town is deprecated. Use teb_ctype_z0_town in &tebopts.')
    CASE('urb_zd_town')
      CALL fail(path,group,line,'urb_zd_town is deprecated. Use teb_ctype_zd_town in &tebopts.')
    CASE('teb_ctype_exch_road')
      CALL fail(path,group,line,'teb_ctype_exch_road is deprecated. Use teb_ctype_exch_rd in &tebopts.')
    CASE('teb_ctype_exch_roof')
      CALL fail(path,group,line,'teb_ctype_exch_roof is deprecated. Use teb_ctype_exch_rf in &tebopts.')
    CASE('teb_tau_hw_thresh')
      CALL fail(path,group,line,'teb_tau_hw_thresh is deprecated. Use teb_cbs_hw_thresh in &tebopts.')
    CASE('teb_tau_hw_width')
      CALL fail(path,group,line,'teb_tau_hw_width is deprecated. Use teb_cbs_hw_width in &tebopts.')
    CASE('teb_cbs_hw_thresh','teb_cbs_hw_width','teb_ctype_zd_town', &
         'teb_ctype_z0_town_dyncorr','teb_ctype_zd_town_dyncorr')
      IF(group/='tebopts') CALL fail(path,group,line,TRIM(entry%name)//' belongs in &tebopts.')
    END SELECT
    CALL skip_space(text,p,line)
    IF(p>LEN(text)) CALL fail(path,entry%name,line,'missing equals sign')
!
    !* 2.3  A key may have one base and one override per distinct cell.
!
    entry%profile_cell=0
    entry%cell_list=.FALSE.
    IF(text(p:p)=='(') THEN
      IF(forcing) THEN
        CALL read_forcing_selector(text,p,line,path,entry)
      ELSE IF(group=='tebparams') THEN
        CALL read_parameter_selector(text,p,line,path,entry,reference)
      END IF
    END IF
    IF(p>LEN(text)) CALL fail(path,entry%name,line,'missing equals sign')
    IF(text(p:p)/='=') CALL fail(path,entry%name,line,'expected =; indexed assignments are unsupported')
    DO j=1,SIZE(a)
      IF(a(j)%name/=entry%name) CYCLE
      IF(a(j)%profile_cell/=entry%profile_cell) CYCLE
      IF(a(j)%cell_list.NEQV.entry%cell_list) &
        CALL fail(path,entry%name,line,'cannot combine a bare value or profile with a (:) cell list')
      CALL fail(path,entry%name,line,'duplicate parameter')
    END DO
!
    !* 2.4  Collect values, preserving their individual source lines.
!
    p=p+1
    entry%value_line=line
    entry%value=''
    entry%tokens=[NML_TOKEN ::]
    entry%count=0
    comma=.FALSE.
    DO
      CALL skip_space(text,p,line)
      IF(p>LEN(text)) CALL fail(path,entry%name,line,'missing terminating slash')
      IF(namelist_end_length(text,p,forcing)>0) EXIT
      IF(text(p:p)==',') THEN
        IF(comma .OR. entry%count==0) CALL fail(path,entry%name,line,'null values are unsupported')
        comma=.TRUE.
        p=p+1
        CYCLE
      END IF
      ! Probe for a new assignment without consuming its name.
      q=p
      ql=line
      probe=get_name(text,q)
      IF(LEN(probe)>0) THEN
        CALL skip_space(text,q,ql)
        IF(q<=LEN(text)) THEN
          IF(text(q:q)=='=' .OR. text(q:q)=='(') EXIT
        END IF
      END IF
      token_line=line
      IF(entry%count==0) entry%value_line=line
      value=get_value(text,p,line,path,entry%name,forcing)
      IF(entry%count>0) entry%value=entry%value//', '
      start=LEN(entry%value)+1
      entry%value=entry%value//value
      IF(group=='tebparams' .OR. ANY(entry%name==log_lists)) &
        entry%tokens=[entry%tokens,NML_TOKEN(start,LEN(entry%value),token_line)]
      entry%count=entry%count+1
      comma=.FALSE.
    END DO
    IF(entry%count==0) CALL fail(path,entry%name,entry%line,'missing value')
    a=[a,entry]
  END DO
END DO
END SUBROUTINE

LOGICAL FUNCTION is_profile(key)
! Return true for keys that accept a layer or wind direction profile.
!
CHARACTER(LEN=*), INTENT(IN) :: key  ! Lowercase parameter name without a selector

is_profile=ANY(key==profile_keys)
END FUNCTION is_profile

!-------------------------------------------------------------------------------
SUBROUTINE read_parameter_selector(text,p,line,path,entry,reference)
!
!!    PURPOSE
!!    -------
!     Decode a cell list (:) or a profile for one input cell (i,:).
!
!!**  METHOD
!!    ------
!     Only src_dev accepts selectors. The upper cell bound and the list
!     length depend on the block size and are checked by the caller.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)        :: text       ! Namelist text
CHARACTER(LEN=*), INTENT(IN)        :: path       ! Input source for diagnostics
INTEGER, INTENT(INOUT)              :: p          ! From the opening parenthesis to the next token
INTEGER, INTENT(INOUT)              :: line       ! Source line updated while scanning the selector
TYPE(NML_ASSIGNMENT), INTENT(INOUT) :: entry      ! Keep the key and record its cell list or override
LOGICAL, INTENT(IN)                 :: reference  ! Reject indexed model parameters in src_ctrl
!
!*    0.2   Local variables
!
INTEGER                       :: start     ! First digit of the input cell index
INTEGER                       :: rc        ! Status of the integer index conversion
CHARACTER(LEN=:), ALLOCATABLE :: key       ! Key used in selector diagnostics
CHARACTER(LEN=:), ALLOCATABLE :: expected  ! Valid selector forms for the current key
!
!*    1.    Determine which selectors the key accepts.
!
key=TRIM(entry%name)
IF(ANY(key==scalar_keys)) CALL fail(path,key,line,'scalar only. Remove the indices.')
expected='expected (:) for a cell list'
IF(is_profile(key)) expected=expected//' or (i,:) for the profile of cell i'
p=p+1
CALL skip_space(text,p,line)
IF(p>LEN(text)) CALL fail(path,key,line,expected)
!
!*    2.    Distinguish the cell axis from a profile for a single cell.
!
IF(text(p:p)==':') THEN
  p=p+1
  CALL skip_space(text,p,line)
  IF(p>LEN(text)) CALL fail(path,key,line,expected)
  IF(text(p:p)==',') CALL fail(path,key,line,'deprecated selector (:,i). Use '//key//'(i,:) in src_dev.')
  entry%cell_list=.TRUE.
ELSE
  IF(.NOT.is_profile(key)) CALL fail(path,key,line,expected)
  start=p
  DO WHILE(p<=LEN(text))
    IF(INDEX('0123456789',text(p:p))==0) EXIT
    p=p+1
  END DO
  IF(p==start) CALL fail(path,key,line,expected)
  CALL parse_integer_literal(text(start:p-1),entry%profile_cell,rc)
  IF(rc/=literal_ok) CALL fail(path,key,line,'invalid cell index')
  IF(entry%profile_cell<1) CALL fail(path,key,line,'expected a positive cell index')
  CALL skip_space(text,p,line)
  IF(p>LEN(text)) CALL fail(path,key,line,expected)
  IF(text(p:p)/=',') CALL fail(path,key,line,expected)
  p=p+1
  CALL skip_space(text,p,line)
  IF(p>LEN(text)) CALL fail(path,key,line,expected)
  IF(text(p:p)/=':') CALL fail(path,key,line,expected)
  p=p+1
  CALL skip_space(text,p,line)
END IF
IF(p>LEN(text)) CALL fail(path,key,line,expected)
IF(text(p:p)/=')') CALL fail(path,key,line,expected)
IF(reference) CALL fail(path,key,line,'src_ctrl accepts only unindexed input. Use '//key//' = ...')
p=p+1
CALL skip_space(text,p,line)
END SUBROUTINE read_parameter_selector

INTEGER FUNCTION namelist_end_length(text,p,forcing) RESULT(length)
! Return the length of the group terminator at p, or zero if absent.
!
CHARACTER(LEN=*), INTENT(IN) :: text     ! Namelist text
INTEGER, INTENT(IN)          :: p        ! Position of the possible terminator
LOGICAL, INTENT(IN)          :: forcing  ! Also recognize &end and $end
CHARACTER(LEN=4)             :: token    ! Lowercase candidate for a four-character terminator

length=0
IF(text(p:p)=='/') THEN
  length=1
  RETURN
END IF
! The former native forcing reads also accepted &end and $end.
IF(.NOT.forcing .OR. p+3>LEN(text)) RETURN
token=lower(text(p:p+3))
IF(token/='&end' .AND. token/='$end') RETURN
IF(p+4<=LEN(text)) THEN
  IF(name_char(text(p+4:p+4))) RETURN
END IF
length=4
END FUNCTION namelist_end_length

!-------------------------------------------------------------------------------
SUBROUTINE read_forcing_selector(text,p,line,path,entry)
!
!!    PURPOSE
!!    -------
!     Accept legacy subscripts of the three forcing coordinates.
!
!!**  METHOD
!!    ------
!     Each coordinate was once an array of size one. A section selecting
!     element one still denotes a single value shared by the entire block.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)     :: text   ! Namelist text
CHARACTER(LEN=*), INTENT(IN)     :: path   ! Input source for diagnostics
INTEGER, INTENT(INOUT)           :: p      ! From the opening parenthesis to the next token
INTEGER, INTENT(INOUT)           :: line   ! Source line updated while reading the section
TYPE(NML_ASSIGNMENT), INTENT(IN) :: entry  ! Coordinate key and its original line
!
!*    0.2   Local variables
!
INTEGER :: field   ! Index or lower bound, upper bound and stride in turn
INTEGER :: start   ! Start of the signed integer field
INTEGER :: number  ! Value of the current explicit field
INTEGER :: status  ! Status of the integer conversion
!
CHARACTER(LEN=*), PARAMETER :: expected='expected index 1 or a section selecting only element 1'  ! Selector error

!*    1.    Only coordinates retain the former array syntax.
!
IF (entry%name=='forcing_path') &
  CALL fail(path,entry%name,entry%line,"substrings are unsupported. Use forcing_path='input/'")
IF (.NOT.ANY(entry%name==forcing_coordinates)) &
  CALL fail(path,entry%name,entry%line,'scalar only. Remove the indices.')
p=p+1
!
!*    2.    Check each explicit bound and the optional stride.
!
DO field=1,3
  CALL skip_space(text,p,line)
  start=p
  DO WHILE (p<=LEN(text))
    IF (INDEX('+-0123456789',text(p:p))==0) EXIT
    p=p+1
  END DO
  IF (p>LEN(text)) CALL fail(path,entry%name,entry%line,'unclosed subscript')
  IF (p>start) THEN
    CALL parse_integer_literal(text(start:p-1),number,status)
    IF (status/=literal_ok) CALL fail(path,entry%name,entry%line,expected)
    IF (field<3 .AND. number/=1) CALL fail(path,entry%name,entry%line,expected)
    IF (field==3 .AND. number==0) CALL fail(path,entry%name,entry%line,'section stride must be nonzero')
  ELSE
    ! Allow (:), (1:) and (:1). An explicit stride needs an upper bound.
    IF (.NOT.((field==1 .AND. text(p:p)==':') .OR. (field==2 .AND. text(p:p)==')'))) &
      CALL fail(path,entry%name,entry%line,expected)
  END IF
  IF (text(p:p)/=':' .OR. field==3) EXIT
  p=p+1
END DO
CALL skip_space(text,p,line)
IF (p>LEN(text)) CALL fail(path,entry%name,entry%line,'unclosed subscript')
IF (text(p:p)/=')') CALL fail(path,entry%name,entry%line,expected)
p=p+1
CALL skip_space(text,p,line)
END SUBROUTINE read_forcing_selector

!-------------------------------------------------------------------------------
!*    Source locations and scalar conversions
!-------------------------------------------------------------------------------
LOGICAL FUNCTION supplied(a,name)
! Return true if the key occurs with any allowed selector.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)  ! Assignments in the group
CHARACTER(LEN=*), INTENT(IN)     :: name  ! Lowercase key, regardless of selector

supplied=ANY(a%name==name)
END FUNCTION

INTEGER FUNCTION line_of(a,name,element) RESULT(line)
! Return the value line for options and forcing, or zero for an absent key.
! For parameters prefer the base assignment, else use the last override.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)     ! Assignments in input order
CHARACTER(LEN=*), INTENT(IN)     :: name     ! Lowercase key to locate
INTEGER, OPTIONAL, INTENT(IN)    :: element  ! Parameter element (1-based), else the key line
INTEGER                          :: j        ! Assignment being examined

line=0
DO j=1,SIZE(a)
  IF(a(j)%name/=name) CYCLE
  ! Structural checks use the key line directly. Scalar ranges use the value.
  IF (ANY(name==offline_items) .OR. ANY(name==forcing_items) .OR. &
      (ANY(name==options) .AND. .NOT.ANY(name==log_lists))) THEN
    line=a(j)%value_line
    RETURN
  END IF
  ! The base assignment may follow a cell-specific override.
  line=a(j)%line
  IF(PRESENT(element) .AND. ALLOCATED(a(j)%tokens)) THEN
    IF(SIZE(a(j)%tokens)>0) line=a(j)%tokens(MIN(element,SIZE(a(j)%tokens)))%line
  END IF
  IF(a(j)%profile_cell==0) RETURN
END DO
END FUNCTION line_of

SUBROUTINE read_integer(a,path,value)
! Distinguish integer overflow from an invalid spelling.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a       ! One integer assignment
CHARACTER(LEN=*), INTENT(IN)     :: path    ! Input source for diagnostics
INTEGER, INTENT(OUT)             :: value   ! Converted model integer
INTEGER                          :: status  ! Integer syntax or range status

CALL parse_integer_literal(a%value,value,status)
IF (status==literal_overflow) CALL fail(path,a%name,a%value_line,'integer overflow (input='//a%value//')')
IF (status/=literal_ok) CALL fail(path,a%name,a%value_line,'expected an integer (input='//a%value//')')
END SUBROUTINE read_integer

SUBROUTINE read_logical(a,path,value)
! Accept a switch only if the entire token is a logical literal.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a       ! One logical assignment
CHARACTER(LEN=*), INTENT(IN)     :: path    ! Input source for diagnostics
LOGICAL, INTENT(OUT)             :: value   ! Converted logical switch
INTEGER                          :: status  ! Logical spelling status

CALL parse_logical_literal(a%value,value,status)
IF (status/=literal_ok) CALL fail(path,a%name,a%value_line,'expected a logical value (input='//a%value//')')
END SUBROUTINE read_logical

SUBROUTINE read_real(a,path,value)
! Use the same real conversion and diagnostics as for profile elements.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a       ! One real assignment
CHARACTER(LEN=*), INTENT(IN)     :: path    ! Input source for diagnostics
REAL, INTENT(OUT)                :: value   ! Finite real in the units of the key
INTEGER                          :: status  ! Real conversion status

CALL parse_real_literal(a%value,value,status)
IF (status/=literal_ok) CALL fail_real(path,a,a%value_line,a%value,status)
END SUBROUTINE read_real

!-------------------------------------------------------------------------------
SUBROUTINE fail_real(path,a,line,token,status,axis,i,rule)
!
!!    PURPOSE
!!    -------
!     Report a real conversion failure at the source token and stop.
!
!!**  METHOD
!!    ------
!     Distinguish syntax, range and finiteness errors. A profile override
!     may require both a cell number and a layer or direction index.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)           :: path    ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)           :: token   ! Original numeric spelling
TYPE(NML_ASSIGNMENT), INTENT(IN)       :: a       ! Key and optional profile override
INTEGER, INTENT(IN)                    :: line    ! Source line of the invalid token
INTEGER, INTENT(IN)                    :: status  ! Reason for conversion failure
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: axis    ! Index label when supplied with i
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: rule    ! Override for the default nonfinite-value message
INTEGER, OPTIONAL, INTENT(IN)          :: i       ! Index along axis, omitted for a scalar
!
!*    0.2   Local variables
!
CHARACTER(LEN=:), ALLOCATABLE :: message  ! Reason reported to the user
CHARACTER(LEN=:), ALLOCATABLE :: detail   ! Offending input and any cell or profile indices

!
!*    1.    Translate the conversion status, retaining the input spelling.
!
detail='input='//token
SELECT CASE (status)
CASE (literal_underflow)
  message='nonzero real number underflows to zero'
CASE (literal_overflow)
  message='real number overflow'
CASE (literal_nonfinite)
  message='expected a finite value'
  IF (a%name=='hlev_teb' .OR. a%name=='forc_step') message='expected a finite positive value'
  IF (PRESENT(rule)) message=rule
  message=message//' (non-finite input)'
  detail='value='//token
CASE DEFAULT
  message='expected a real number'
END SELECT
!
!*    2.    Add the position within a cell list or profile when known.
!
IF (PRESENT(axis) .AND. PRESENT(i)) THEN
  detail=detail//', '//axis//'='//int_text(i)
ELSE IF (ANY(a%name==parameters)) THEN
  ! Keep the same location for scalar and one-column parameter inputs.
  detail=detail//', cell=1'
END IF
IF (a%profile_cell>0) detail=detail//', cell='//int_text(a%profile_cell)
CALL fail(path,a%name,line,message//' ('//detail//')')
END SUBROUTINE fail_real

! The caller checks the extent before decoding. A single value fills
! the whole destination, whether it spans cells, layers or directions.
SUBROUTINE read_parameter_values(a,path,values,axis,rule)
TYPE(NML_ASSIGNMENT), INTENT(IN)       :: a          ! Scalar, cell list or profile of known size
CHARACTER(LEN=*), INTENT(IN)           :: path       ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)           :: axis       ! Index label for a cell, layer or wind direction
REAL, INTENT(OUT)                      :: values(:)  ! Destination in the requested input order
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: rule       ! Optional message for nonfinite input
INTEGER                                :: i          ! Position of a supplied token before expansion
INTEGER                                :: status     ! Conversion status of this token

DO i=1,a%count
  ASSOCIATE (pos=>a%tokens(i))
    ASSOCIATE (token=>a%value(pos%first:pos%last))
      CALL parse_real_literal(token,values(i),status)
      IF (status/=literal_ok) CALL fail_real(path,a,pos%line,token,status,axis,i,rule)
    END ASSOCIATE
  END ASSOCIATE
END DO
IF (a%count==1) values=values(1)
END SUBROUTINE read_parameter_values

!-------------------------------------------------------------------------------
!*    Key membership, lookup and decoding
!-------------------------------------------------------------------------------
SUBROUTINE check_items(a,path,group,reference)
!
!!    PURPOSE
!!    -------
!     Check group membership, availability in each tree and scalar counts.
!
!!**  METHOD
!!    ------
!     The readers check list and profile lengths once their extents are known.
!
!*    0.1   Arguments
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)       ! Assignments from the requested group
CHARACTER(LEN=*), INTENT(IN)     :: path       ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: group      ! Expected group without the leading &
LOGICAL, INTENT(IN)              :: reference  ! Apply src_ctrl restrictions on keys and counts
!
!*    0.2   Local variables
!
CHARACTER(LEN=:), ALLOCATABLE :: expected  ! Group owning this key, empty for an unknown key
INTEGER                       :: j         ! Assignment in input order
!
!*    1.    Identify the owning group before interpreting the value count.
!
DO j=1,SIZE(a)
  expected=''
  IF(ANY(a(j)%name==offline_items)) expected='teboffline'
  IF(ANY(a(j)%name==options)) expected='tebopts'
  IF(ANY(a(j)%name==parameters)) expected='tebparams'
  IF(ANY(a(j)%name==forcing_items)) expected='tebforcing'
  IF(expected=='') CALL fail(path,a(j)%name,a(j)%line,'unknown parameter in &'//group)
  IF(expected/=group) CALL fail(path,'&'//group,a(j)%line,TRIM(a(j)%name)//' belongs in &'//expected//'.')
  IF(reference .AND. ANY(a(j)%name==dev_only)) &
    CALL fail(path,a(j)%name,a(j)%line,'supported only in src_dev')
  IF(a(j)%count==1 .OR. ANY(a(j)%name==log_lists)) CYCLE
  IF(group/='tebparams') &
    CALL fail(path,a(j)%name,a(j)%line,'received '//int_text(a(j)%count)//' values, expected exactly 1')
  IF(group=='tebparams' .AND. .NOT.is_profile(a(j)%name)) THEN
    IF(reference .OR. ANY(a(j)%name==scalar_keys)) &
      CALL fail(path,a(j)%name,a(j)%line,'received '//int_text(a(j)%count)//' values, expected one scalar')
  END IF
END DO
END SUBROUTINE check_items

! Options and ordinary parameters have at most one assignment per key.
! Profiles are processed separately because a cell override may precede the base.
INTEGER FUNCTION assignment_index(a,key) RESULT(idx)
! Return the first matching assignment index (1-based), or zero if absent.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)  ! Assignments in source order
CHARACTER(LEN=*), INTENT(IN)     :: key   ! Lowercase key to look up
INTEGER                          :: j     ! Candidate assignment index

idx=0
DO j=1,SIZE(a)
  IF (a(j)%name==key) THEN
    idx=j
    RETURN
  END IF
END DO
END FUNCTION assignment_index

SUBROUTINE read_offline_options(text,path,reference,nvec,dt,emu,runoff,dump,expected_nvec)
! Read the optional driver group once, retaining the same defaults in both trees.
! A supplied test block size must agree with the model file.
CHARACTER(LEN=*), INTENT(IN)  :: text          ! Complete parameter file
CHARACTER(LEN=*), INTENT(IN)  :: path          ! Source label for diagnostics
LOGICAL, INTENT(IN)           :: reference     ! Enforce the single-column control driver limits
INTEGER, INTENT(OUT)          :: nvec          ! Number of columns in one block
REAL, INTENT(OUT)             :: dt            ! Model time step (s)
LOGICAL, INTENT(OUT)          :: emu           ! Write emulator diagnostics
LOGICAL, INTENT(OUT)          :: runoff        ! Write runoff diagnostics
LOGICAL, INTENT(OUT)          :: dump          ! Write binary test records
INTEGER, OPTIONAL, INTENT(IN) :: expected_nvec ! Test block size, unchecked if omitted or zero
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: a(:)     ! Driver assignments with source positions
LOGICAL                           :: found    ! Group present in the parameter file

CALL scan_group(text,'teboffline',a,found,path,reference)
CALL check_items(a,path,'teboffline',reference)
nvec=1
dt=300.
emu=.TRUE.
runoff=.TRUE.
dump=.FALSE.
CALL get_option(a,path,'nvec',nvec)
CALL get_option(a,path,'dt',dt)
CALL get_option(a,path,'teb_lwrite_emu',emu)
CALL get_option(a,path,'teb_lwrite_runoff',runoff)
CALL get_option(a,path,'teb_lwrite_test_dump',dump)
CALL check_timestep(path,a,dt)
IF (reference) THEN
  CALL check_integer_range(path,a,'nvec',nvec,1,'src_ctrl supports nvec=1 only',1)
  IF (.NOT.emu) CALL fail(path,'teb_lwrite_emu',line_of(a,'teb_lwrite_emu'), &
    'src_ctrl requires teb_lwrite_emu=.TRUE. for compatibility and does not write emulator diagnostics')
  IF (.NOT.runoff) CALL fail(path,'teb_lwrite_runoff',line_of(a,'teb_lwrite_runoff'), &
    'src_ctrl requires teb_lwrite_runoff=.TRUE. for compatibility and does not write runoff diagnostics')
  IF (dump) CALL fail(path,'teb_lwrite_test_dump',line_of(a,'teb_lwrite_test_dump'),'src_ctrl does not support block dumps')
ELSE
  CALL check_integer_range(path,a,'nvec',nvec,1,'must be positive')
END IF
IF (PRESENT(expected_nvec)) THEN
  IF (expected_nvec>0 .AND. nvec/=expected_nvec) CALL fail(path,'nvec',line_of(a,'nvec'),'differs from block_test nvec')
END IF
END SUBROUTINE read_offline_options

SUBROUTINE read_log_indices(o,path,key,indices)
! Preserve scalar and list lengths. A wildcard represents a complete axis.
TYPE(NML_ASSIGNMENT), INTENT(IN)  :: o(:)       ! Validated &tebopts assignments
CHARACTER(LEN=*), INTENT(IN)      :: path       ! Source label for diagnostics
CHARACTER(LEN=*), INTENT(IN)      :: key        ! Block or cell selector
INTEGER, ALLOCATABLE, INTENT(OUT) :: indices(:) ! Original order, [1] if omitted
INTEGER                           :: j          ! Assignment index, zero if absent
INTEGER                           :: i          ! List position
INTEGER                           :: status     ! Literal conversion status

j=assignment_index(o,key)
IF (j==0) THEN
  indices=[1]
  RETURN
END IF
ALLOCATE(indices(o(j)%count))
DO i=1,SIZE(indices)
  ASSOCIATE (pos=>o(j)%tokens(i))
    ASSOCIATE (token=>o(j)%value(pos%first:pos%last))
      CALL parse_integer_literal(token,indices(i),status)
      IF (status==literal_overflow) CALL fail(path,key,pos%line,'integer overflow (input='//token//')')
      IF (status/=literal_ok) CALL fail(path,key,pos%line,'expected an integer (input='//token//')')
    END ASSOCIATE
    IF (indices(i)==-1 .AND. SIZE(indices)==1) CYCLE
    IF (indices(i)<1) CALL fail(path,key,pos%line,'expected positive indices or -1 alone')
  END ASSOCIATE
END DO
END SUBROUTINE read_log_indices

SUBROUTINE read_log_options(o,path,logopts)
! Validate both axes before the host knows its grid. Scalar selectors apply
! to the entire opposite list. Repeated values on one axis alone are valid.
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)    ! Validated &tebopts assignments
CHARACTER(LEN=*), INTENT(IN)     :: path    ! Source label for diagnostics
TYPE(TEB_LOG_OPTIONS_t), INTENT(OUT) :: logopts ! CSV switch and unexpanded selectors
INTEGER :: nb  ! Length of the block list
INTEGER :: nc  ! Length of the cell list
INTEGER :: i   ! Current pair
INTEGER :: j   ! Earlier pair compared with i

CALL get_option(o,path,'teb_lwrite_output',logopts%LWRITE_OUTPUT)
! Preserve the distinction between a default target and an explicit
! request for (1,1) even when no source location is available to the host.
IF (.NOT.supplied(o,'teb_log_block') .AND. .NOT.supplied(o,'teb_log_cell')) THEN
  ALLOCATE(logopts%NLOG_BLOCK(0),logopts%NLOG_CELL(0))
  RETURN
END IF
CALL read_log_indices(o,path,'teb_log_block',logopts%NLOG_BLOCK)
CALL read_log_indices(o,path,'teb_log_cell',logopts%NLOG_CELL)
nb=SIZE(logopts%NLOG_BLOCK)
nc=SIZE(logopts%NLOG_CELL)
IF (nb/=nc .AND. MIN(nb,nc)>1) CALL fail(path,'teb_log_cell',line_of(o,'teb_log_cell',1), &
  'teb_log_block and teb_log_cell require equal lengths or one scalar')
ASSOCIATE (blocks=>logopts%NLOG_BLOCK, cells=>logopts%NLOG_CELL)
  DO i=2,MAX(nb,nc)
    DO j=1,i-1
      IF (blocks(MIN(i,nb))/=blocks(MIN(j,nb)) .OR. cells(MIN(i,nc))/=cells(MIN(j,nc))) CYCLE
      IF (nc==1) CALL fail(path,'teb_log_block',line_of(o,'teb_log_block',i),'duplicate block/cell pair')
      CALL fail(path,'teb_log_cell',line_of(o,'teb_log_cell',i),'duplicate block/cell pair')
    END DO
  END DO
END ASSOCIATE
END SUBROUTINE read_log_options

SUBROUTINE get_integer(o,path,key,value)
! Read an optional integer from the selected group.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)   ! Assignments in the selected group
CHARACTER(LEN=*), INTENT(IN)     :: path   ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: key    ! Integer key to look up
INTEGER, INTENT(INOUT)           :: value  ! Replace the initial value only when the key is present
INTEGER                          :: j      ! Assignment index or zero if absent

j=assignment_index(o,key)
IF (j>0) CALL read_scalar(o(j),path,value)
END SUBROUTINE get_integer

SUBROUTINE get_real_cells(a,path,key,values)
! Fill the block from one scalar or from an explicit (:) list.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)       ! Assignments from &tebparams
CHARACTER(LEN=*), INTENT(IN)     :: path       ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: key        ! Cell-dependent parameter name
REAL, INTENT(INOUT)              :: values(:)  ! Input cell order, unchanged if the key is absent
INTEGER                          :: j          ! Assignment index or zero if absent

j=assignment_index(a,key)
IF (j==0) RETURN
CALL check_cell_count(a(j),path,SIZE(values))
CALL read_parameter_values(a(j),path,values,'cell')
END SUBROUTINE get_real_cells

SUBROUTINE get_real(o,path,key,value)
! Read an optional real scalar from the selected group.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)   ! Assignments in the selected group
CHARACTER(LEN=*), INTENT(IN)     :: path   ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: key    ! Real key to look up
REAL, INTENT(INOUT)              :: value  ! Replace the initial value only when the key is present
INTEGER                          :: j      ! Assignment index or zero if absent

j=assignment_index(o,key)
IF (j>0) CALL read_scalar(o(j),path,value)
END SUBROUTINE get_real

SUBROUTINE get_logical(o,path,key,value)
! Apply a logical switch to the current option settings.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)   ! Assignments from the selected group
CHARACTER(LEN=*), INTENT(IN)     :: path   ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: key    ! Logical switch to look up
LOGICAL, INTENT(INOUT)           :: value  ! Retain the initial switch when the key is absent
INTEGER                          :: j      ! Assignment index or zero if absent

j=assignment_index(o,key)
IF (j>0) CALL read_scalar(o(j),path,value)
END SUBROUTINE get_logical

!-------------------------------------------------------------------------------
SUBROUTINE get_character(o,path,key,value,line)
!
!!    PURPOSE
!!    -------
!     Read a character option without truncating its decoded value.
!
!!**  METHOD
!!    ------
!     Check the destination width before conversion. Preserve unquoted
!     numeric rules for the length and roughness parsers.
!
!*    0.1   Arguments
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)   ! Assignments from the selected group
CHARACTER(LEN=*), INTENT(IN)     :: path   ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: key    ! Character option to look up
CHARACTER(LEN=*), INTENT(INOUT)  :: value  ! Decoded option or the unchanged default if absent
INTEGER, OPTIONAL, INTENT(OUT)   :: line   ! If requested, source line of the value or zero if absent
!
!*    0.2   Local variables
!
INTEGER :: j   ! Assignment index or zero if absent
INTEGER :: rc  ! I/O status of the quoted string conversion

!*    1.    Locate the option and check the decoded length.
!
IF (PRESENT(line)) line=0
j=assignment_index(o,key)
IF (j==0) RETURN
IF (PRESENT(line)) line=o(j)%value_line
CALL check_string_length(o(j),path,LEN(value))
!
!*    2.    Decode quoted names or retain the numeric rule as written.
!
ASSOCIATE (token=>o(j)%value)
  IF (token(1:1)=="'" .OR. token(1:1)=='"') THEN
    READ(token,*,IOSTAT=rc) value
    IF (rc/=0) CALL fail_read(path,o(j),'invalid quoted value')
  ELSE
    ! Preserve the spelling of bare numbers, including an exponent or
    ! a height suffix. Named schemes require quotes as in NAMELIST input.
    IF (INDEX('0123456789+-.',token(1:1))==0) CALL fail_read(path,o(j),'expected a quoted string')
    value=token
  END IF
END ASSOCIATE
CALL check_enum(o(j),path,value)
END SUBROUTINE get_character

SUBROUTINE check_string_length(a,path,limit)
! Count decoded characters, treating each doubled quote as one character.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a      ! Single character assignment
CHARACTER(LEN=*), INTENT(IN)     :: path   ! Input source for diagnostics
INTEGER, INTENT(IN)              :: limit  ! Destination width in characters
INTEGER                          :: n      ! Length after removing quotes and decoding quote pairs
INTEGER                          :: p      ! Character position inside the quoted token
CHARACTER                        :: quote  ! First character, possibly a quote delimiter

n=LEN(a%value)
quote=a%value(1:1)
IF(quote=="'" .OR. quote=='"') THEN
  n=n-2
  p=2
  DO WHILE(p<LEN(a%value))
    IF(a%value(p:p)==quote) THEN
      n=n-1
      p=p+1
    END IF
    p=p+1
  END DO
END IF
IF(n>limit) CALL fail(path,a%name,a%value_line,'character value exceeds supported length')
END SUBROUTINE check_string_length

SUBROUTINE check_enum(a,path,value)
! Check options with a fixed set of names. Roughness rules have separate parsers.
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a      ! Option and its source location
CHARACTER(LEN=*), INTENT(IN)     :: path   ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: value  ! Decoded spelling to check

SELECT CASE(a%name)
CASE('teb_ctype_bem')
  CALL require_enum('BEM or DEF',['BEM','DEF'])
CASE('teb_ctype_natvent')
  CALL require_enum('NONE, MANU, AUTO or MECH',['NONE','MANU','AUTO','MECH'])
CASE('teb_ctype_bem_cool')
  CALL require_enum('IDEAL or DXCOIL',[CHARACTER(LEN=6)::'IDEAL','DXCOIL'])
CASE('teb_ctype_bem_heat')
  CALL require_enum('IDEAL or FINCAP',[CHARACTER(LEN=6)::'IDEAL','FINCAP'])
CASE('teb_ctype_wind')
  CALL require_enum('DEF or WANG',[CHARACTER(LEN=4)::'DEF','WANG'])
CASE('teb_ctype_garden','teb_ctype_greenroof')
  CALL require_enum('PROXY_OLD, PROXY_NEW, EXT or EXT_NEU', &
    [CHARACTER(LEN=9)::'PROXY_OLD','PROXY_NEW','EXT','EXT_NEU'])
CASE('teb_ctype_exch_rd','teb_ctype_exch_rf','teb_ctype_exch_canyon')
  CALL require_enum('MASC95 or DELAGE',['MASC95','DELAGE'])
CASE('teb_hroad_dir')
  CALL require_enum('UNIF or ORIE',['UNIF','ORIE'])
CASE('teb_wall_opt')
  CALL require_enum('UNIF or TWO',[CHARACTER(LEN=4)::'UNIF','TWO'])
END SELECT
CONTAINS
  SUBROUTINE require_enum(description,choices)
  ! Report a mismatch at the value line of the enclosing option.
  !
  CHARACTER(LEN=*), INTENT(IN) :: description  ! Expected choices for the diagnostic
  CHARACTER(LEN=*), INTENT(IN) :: choices(:)   ! Allowed values for the enclosing option

  IF (.NOT. ANY(value==choices)) CALL fail(path,a%name,a%value_line,'expected '//description)
  END SUBROUTINE require_enum
END SUBROUTINE check_enum

FUNCTION int_text(n) RESULT(text)
! Format an integer for a namelist diagnostic.
!
INTEGER, INTENT(IN)           :: n     ! Integer to display
CHARACTER(LEN=:), ALLOCATABLE :: text  ! Result without trailing blanks
CHARACTER(LEN=32)             :: buf   ! Internal file for integer formatting

WRITE(buf,'(I0)') n
text=TRIM(buf)
END FUNCTION int_text

FUNCTION real_text(x) RESULT(text)
! Format a real value for a namelist diagnostic.
!
REAL, INTENT(IN)              :: x     ! Real value to display
CHARACTER(LEN=:), ALLOCATABLE :: text  ! Result without trailing blanks
CHARACTER(LEN=48)             :: buf   ! Internal file for general numeric formatting

WRITE(buf,'(G0)') x
text=TRIM(buf)
END FUNCTION real_text

!-------------------------------------------------------------------------------
!*    Bounds, block sizes and profiles
!-------------------------------------------------------------------------------
SUBROUTINE check_integer_range(path,a,key,value,lo,rule,hi)
! Check an integer against the supplied inclusive bounds.
!
CHARACTER(LEN=*), INTENT(IN)     :: path     ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: key      ! Lowercase integer key
CHARACTER(LEN=*), INTENT(IN)     :: rule     ! Constraint reported on failure
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)     ! Source assignments for the lookup
INTEGER, INTENT(IN)              :: value    ! Decoded integer
INTEGER, INTENT(IN)              :: lo       ! Inclusive lower bound
INTEGER, INTENT(IN), OPTIONAL    :: hi       ! Inclusive upper bound, unbounded if omitted
LOGICAL                          :: invalid  ! True if either supplied bound is violated

invalid=value<lo
IF(PRESENT(hi)) invalid=invalid .OR. value>hi
IF(invalid) CALL fail(path,key,line_of(a,key),rule//' (value='//int_text(value)//')')
END SUBROUTINE check_integer_range

!-------------------------------------------------------------------------------
SUBROUTINE check_values(path,a,key,values,rule,lo,hi,open_lo,open_hi,axis,enabled,missing,host_cell)
!
!!    PURPOSE
!!    -------
!     Check decoded real values in their original input order.
!
!!**  METHOD
!!    ------
!     Test finiteness even for inactive schemes. Apply bounds to active,
!     non-missing values and report the first failure at its source line.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)           :: path       ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)           :: key        ! Name of the quantity being checked
TYPE(NML_ASSIGNMENT), INTENT(IN)       :: a(:)       ! Assignments used to locate the offending value
REAL, INTENT(IN)                       :: values(:)  ! Values along axis in input order
CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: rule       ! Optional constraint in the error message
CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: axis       ! Index label, 'cell' by default, '' for none
REAL, INTENT(IN), OPTIONAL             :: lo         ! Lower bound, omitted if unbounded
REAL, INTENT(IN), OPTIONAL             :: hi         ! Upper bound, omitted if unbounded
REAL, INTENT(IN), OPTIONAL             :: missing    ! Optional sentinel exempt from bounds
LOGICAL, INTENT(IN), OPTIONAL          :: open_lo    ! Exclude lo if true, include it by default
LOGICAL, INTENT(IN), OPTIONAL          :: open_hi    ! Exclude hi if true, include it by default
LOGICAL, INTENT(IN), OPTIONAL          :: enabled    ! Apply bounds if true (default)
INTEGER, INTENT(IN), OPTIONAL          :: host_cell(2) ! Host block and cell instead of a namelist location
!
!*    0.2   Local variables
!
LOGICAL                       :: strict_lo  ! Lower endpoint excluded
LOGICAL                       :: strict_hi  ! Upper endpoint excluded
LOGICAL                       :: active     ! Range checks in effect for the selected scheme
LOGICAL                       :: finite     ! IEEE finiteness of the current element
LOGICAL                       :: invalid    ! True for a violation of the active range
CHARACTER(LEN=:), ALLOCATABLE :: detail     ! Failed constraint and nonfinite flag
CHARACTER(LEN=:), ALLOCATABLE :: location   ! Value and indices used to locate the failure
INTEGER                       :: i          ! Position along the selected axis (1-based)
!
!*    1.    Default to inclusive bounds and an active scheme.
!
strict_lo=.FALSE.
strict_hi=.FALSE.
active=.TRUE.
IF(PRESENT(open_lo)) strict_lo=open_lo
IF(PRESENT(open_hi)) strict_hi=open_hi
IF(PRESENT(enabled)) active=enabled
!
!*    2.    Skip range tests only after checking finiteness.
!
DO i=1,SIZE(values)
  finite=IEEE_IS_FINITE(values(i))
  IF(finite) THEN
    IF(.NOT.active) CYCLE
    IF(PRESENT(missing)) THEN
      IF(values(i)==missing) CYCLE
    END IF
    invalid=.FALSE.
    IF(PRESENT(lo)) invalid=values(i)<lo .OR. (strict_lo .AND. values(i)==lo)
    IF(PRESENT(hi)) invalid=invalid .OR. values(i)>hi .OR. (strict_hi .AND. values(i)==hi)
    IF(.NOT.invalid) CYCLE
  END IF
!
  !*  2.1   Locate the offending value before any reordering of cells.
!
  detail='expected a finite value'
  IF(active .AND. PRESENT(rule)) detail=rule
  IF(.NOT.finite) detail=detail//' (non-finite input)'
  IF(PRESENT(host_cell)) THEN
    WRITE(*,'(A)') 'TEB_INTERFACE: '//key//': '//detail//' (value='//real_text(values(i))// &
                   ', block='//int_text(host_cell(1))//', cell='//int_text(host_cell(2))//')'
    ERROR STOP 1
  END IF
  location='cell'
  IF(PRESENT(axis)) location=axis
  IF(location/='') location=', '//location//'='//int_text(i)
  IF(SIZE(a)==1) THEN
    IF(a(1)%profile_cell>0) location=location//', cell='//int_text(a(1)%profile_cell)
  END IF
  CALL fail(path,key,line_of(a,key,i),detail//' (value='//real_text(values(i))//location//')')
END DO
END SUBROUTINE check_values

!-------------------------------------------------------------------------------
SUBROUTINE check_road_and_heat(path,a,azimuth,traffic,industry,host_cell,missing)
! Check all supplied azimuths, including UNIF, and the two sensible heat sources.
CHARACTER(LEN=*), INTENT(IN)     :: path         ! Source label for namelist errors
REAL, OPTIONAL, INTENT(IN)       :: missing      ! If supplied, defer this value until host data are available
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)         ! Parameter locations, empty for a host column
REAL, INTENT(IN)                 :: azimuth(:)   ! Canyon direction clockwise from north (degrees)
REAL, INTENT(IN)                 :: traffic(:)   ! Mean traffic heat release (W m-2)
REAL, INTENT(IN)                 :: industry(:)  ! Industrial heat release (W m-2)
INTEGER, OPTIONAL, INTENT(IN)    :: host_cell(2) ! Block and cell for API errors, absent for file input
!
CALL check_values(path,a,'teb_road_dir',azimuth,'expected 0..360 degrees',0.,360.,host_cell=host_cell,missing=missing)
CALL check_values(path,a,'ahf_traffic',traffic,'expected >= 0 W/m2',0.,host_cell=host_cell,missing=missing)
CALL check_values(path,a,'ahf_industry',industry,'expected >= 0 W/m2',0.,host_cell=host_cell,missing=missing)
END SUBROUTINE check_road_and_heat

SUBROUTINE check_road_and_heat_column(block,cell,azimuth,traffic,industry)
! Apply the same bounds to one column supplied directly by a host.
INTEGER, INTENT(IN)  :: block     ! Host block number
INTEGER, INTENT(IN)  :: cell      ! Original position within this block
REAL, INTENT(IN)     :: azimuth   ! Canyon direction clockwise from north (degrees)
REAL, INTENT(IN)     :: traffic   ! Mean traffic heat release (W m-2)
REAL, INTENT(IN)     :: industry  ! Industrial heat release (W m-2)
TYPE(NML_ASSIGNMENT) :: none(0)   ! No file locations for programmatic inputs
!
CALL check_road_and_heat('',none,[azimuth],[traffic],[industry],[block,cell])
END SUBROUTINE check_road_and_heat_column

SUBROUTINE check_timestep(path,o,dt)
! Require a positive model time step before computing the forcing cadence.
!
CHARACTER(LEN=*), INTENT(IN)     :: path  ! Input source for diagnostics
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)  ! Options containing the time step
REAL, INTENT(IN)                 :: dt    ! Model integration time step (s)

CALL check_values(path,o,'dt',[dt],'must be finite and positive',0.,open_lo=.TRUE.,axis='')
END SUBROUTINE check_timestep

SUBROUTINE check_roughness_scalar(path,a,road,roof,snow)
! Use the cell checks without adding a cell index to scalar diagnostics.
!
CHARACTER(LEN=*), INTENT(IN)     :: path  ! Input source for diagnostics
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)  ! Surface parameters from &tebparams
REAL, INTENT(IN)                 :: road  ! Road momentum roughness length (m)
REAL, INTENT(IN)                 :: roof  ! Roof momentum roughness length (m)
REAL, INTENT(IN)                 :: snow  ! Snow momentum roughness length (m)

CALL check_roughness_cells(path,a,[road],[roof],[snow],axis='')
END SUBROUTINE check_roughness_scalar

SUBROUTINE check_roughness_cells(path,a,road,roof,snow,axis,missing)
! Check momentum roughness before the model applies any geometric limit.
!
CHARACTER(LEN=*), INTENT(IN)           :: path     ! Input source for diagnostics
REAL, OPTIONAL, INTENT(IN)             :: missing  ! If supplied, defer this value until host data are available
TYPE(NML_ASSIGNMENT), INTENT(IN)       :: a(:)     ! Surface parameters from &tebparams
REAL, INTENT(IN)                       :: road(:)  ! Road momentum roughness by cell (m)
REAL, INTENT(IN)                       :: roof(:)  ! Roof momentum roughness by cell (m)
REAL, INTENT(IN)                       :: snow(:)  ! Snow momentum roughness by cell (m)
CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: axis     ! Index label, 'cell' by default, '' for none
!
CHARACTER(LEN=*), PARAMETER :: rule='expected a finite positive roughness in m'  ! Shared error text

CALL check_values(path,a,'urb_z0_rd',road,rule,0.,open_lo=.TRUE.,axis=axis,missing=missing)
CALL check_values(path,a,'urb_z0_rf',roof,rule,0.,open_lo=.TRUE.,axis=axis,missing=missing)
CALL check_values(path,a,'urb_z0_snow',snow,rule,0.,open_lo=.TRUE.,axis=axis,missing=missing)
END SUBROUTINE check_roughness_cells

SUBROUTINE check_cell_count(a,path,nvec)
! Require one unindexed value or exactly one value per cell with (:).
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a     ! Base assignment and its selector
CHARACTER(LEN=*), INTENT(IN)     :: path  ! Input source for diagnostics
INTEGER, INTENT(IN)              :: nvec  ! Number of input cells in the block
CHARACTER(LEN=:), ALLOCATABLE    :: key   ! Parameter name for the input hint

key=TRIM(a%name)
IF(a%cell_list) THEN
  IF(a%count/=nvec) CALL fail(path,key,a%line,'received '//int_text(a%count)//' values. Expected exactly '// &
    int_text(nvec)//' values in '//key//'(:). Use '//key//' = ... for a common value or profile.')
ELSE IF(a%count/=1) THEN
  CALL fail(path,key,a%line,'multiple values require '//key//'(:) for cell-dependent input')
END IF
END SUBROUTINE check_cell_count

!-------------------------------------------------------------------------------
SUBROUTINE read_profile_values(a,path,profile,undef,missing)
!
!!    PURPOSE
!!    -------
!     Decode one assignment of layer properties or directional FAI.
!
!!**  METHOD
!!    ------
!     For (:) the vector has one element per cell. For a common profile
!     or an (i,:) override it has one element per layer or wind direction.
!     The selector resolves equal extents. The caller combines the base
!     assignment with any individual cell overrides.
!
!*    0.1   Arguments
!
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a           ! Base profile, cell list or single-cell override
CHARACTER(LEN=*), INTENT(IN)     :: path        ! Input source for diagnostics
REAL, OPTIONAL, INTENT(IN)       :: missing     ! If supplied, defer this value until host data are available
REAL, INTENT(OUT)                :: profile(:)  ! Layer, wind direction or cell values in input order
REAL, INTENT(IN)                 :: undef       ! Reserved marker for an unset depth
!
!*    0.2   Local variables
!
INTEGER                       :: i       ! Element of the expanded vector
CHARACTER(LEN=:), ALLOCATABLE :: rule    ! Positivity constraint for the selected quantity
CHARACTER(LEN=:), ALLOCATABLE :: axis    ! Index label used in diagnostics
CHARACTER(LEN=:), ALLOCATABLE :: detail  ! Expected extent or reserved-value diagnostic
!
!*    1.    Validate the extent before filling the destination.
!
IF(a%cell_list) THEN
  CALL check_cell_count(a,path,SIZE(profile))
ELSE IF(a%count/=1 .AND. a%count/=SIZE(profile)) THEN
  detail='received '//int_text(a%count)//' values. Expected 1 or '//int_text(SIZE(profile))
  IF(a%profile_cell>0) THEN
    detail=detail//' for cell='//int_text(a%profile_cell)
  ELSE
    detail=detail//'. Use '//TRIM(a%name)//'(:) for a cell list in src_dev.'
  END IF
  CALL fail(path,a%name,a%line,detail)
END IF
!
!*    2.    Select the physical bound and the index used in diagnostics.
!
axis='layer'
IF(a%name=='teb_fai') THEN
  rule='expected finite positive FAI'
  axis='direction'
ELSE IF(INDEX(a%name,'urb_d_')==1) THEN
  rule='layer depths must be finite and positive'
ELSE
  rule='expected finite positive material values'
END IF
IF(a%cell_list .OR. (a%count==1 .AND. a%profile_cell==0)) axis='cell'
CALL read_parameter_values(a,path,profile,TRIM(axis),rule)
CALL check_values(path,[a],a%name,profile,rule,0.,open_lo=.TRUE.,axis=axis,missing=missing)
!
!*    3.    A positive XUNDEF must not be used as a layer thickness.
!
IF(INDEX(a%name,'urb_d_')==1) THEN
  DO i=1,SIZE(profile)
    IF(profile(i)/=undef) CYCLE
    detail='reserved XUNDEF at '//axis//'='//int_text(i)
    IF(a%profile_cell>0) detail=detail//', cell='//int_text(a%profile_cell)
    CALL fail(path,a%name,a%tokens(MIN(i,a%count))%line,detail)
  END DO
END IF
END SUBROUTINE read_profile_values

!-------------------------------------------------------------------------------
!*    Surface, building and initial state checks
!-------------------------------------------------------------------------------
SUBROUTINE resolve_emissivity(path,a,surface,emis,alb,default_alb,missing)
!
!!    PURPOSE
!!    -------
!     Resolve the longwave properties of an opaque surface.
!
!!**  METHOD
!!    ------
!     Accept at most one of emissivity and thermal albedo. They sum to
!     one in each cell. With neither key present, use the surface default.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)     :: path         ! Input source for diagnostics
REAL, OPTIONAL, INTENT(IN)       :: missing      ! If supplied, defer this value until host data are available
CHARACTER(LEN=*), INTENT(IN)     :: surface      ! Surface suffix (rf, rd or wl)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)         ! Surface parameters in source order
REAL, INTENT(INOUT)              :: emis(:)      ! Supplied or derived emissivity by cell (-)
REAL, INTENT(INOUT)              :: alb(:)       ! Supplied or derived thermal albedo by cell (-)
REAL, INTENT(IN)                 :: default_alb  ! Thermal albedo used if neither key was supplied (-)
!
!*    0.2   Local variables
!
CHARACTER(LEN=:), ALLOCATABLE :: emis_key   ! Emissivity key for this surface
CHARACTER(LEN=:), ALLOCATABLE :: alb_key    ! Thermal albedo key for this surface
INTEGER                       :: emis_line  ! Emissivity assignment line or zero if omitted
INTEGER                       :: alb_line   ! Thermal albedo assignment line or zero if omitted
!
!*    1.    Check which of the two equivalent inputs was supplied.
!
emis_key='urb_emis_'//surface
alb_key='urb_alb_'//surface//'_th'
emis_line=line_of(a,emis_key)
alb_line=line_of(a,alb_key)
IF(emis_line>0 .AND. alb_line>0) &
  CALL fail(path,emis_key,emis_line,'both emissivity and thermal albedo supplied ('//alb_key//')')
!
!*    2.    Keep the supplied quantity and derive its complement.
!
IF(emis_line>0) THEN
  CALL check_values(path,a,emis_key,emis,'expected 0 < emissivity <= 1',0.,1.,open_lo=.TRUE.,missing=missing)
  alb=1.-emis
ELSE IF(alb_line>0) THEN
  CALL check_values(path,a,alb_key,alb,'expected 0 <= thermal albedo < 1',0.,1.,open_hi=.TRUE.,missing=missing)
  emis=1.-alb
ELSE
  alb=default_alb
  emis=1.-default_alb
END IF
END SUBROUTINE resolve_emissivity

SUBROUTINE check_surface(path,a,surface,solar,emis,thermal,default_alb,missing)
! Check solar albedo and resolve longwave properties for roof, road or wall.
!
CHARACTER(LEN=*), INTENT(IN)     :: path         ! Input source for diagnostics
REAL, OPTIONAL, INTENT(IN)       :: missing      ! If supplied, defer this value until host data are available
CHARACTER(LEN=*), INTENT(IN)     :: surface      ! Surface suffix (rf, rd or wl)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)         ! Surface parameters in source order
REAL, INTENT(IN)                 :: solar(:)     ! Shortwave albedo by cell (-)
REAL, INTENT(IN)                 :: default_alb  ! Fallback thermal albedo (-)
REAL, INTENT(INOUT)              :: emis(:)      ! Retain or derive emissivity by cell (-)
REAL, INTENT(INOUT)              :: thermal(:)   ! Retain or derive thermal albedo by cell (-)

CALL check_values(path,a,'urb_alb_'//surface//'_so',solar,'expected 0..1',0.,1.,missing=missing)
CALL resolve_emissivity(path,a,surface,emis,thermal,default_alb,missing)
END SUBROUTINE check_surface

SUBROUTINE check_vegetation(path,a,surface,z0,alb,emis,ratio,undef,humidity)
!
!!    PURPOSE
!!    -------
!     Check garden or green roof properties supplied by the calling tree.
!
!!**  METHOD
!!    ------
!     Check the ratio and proxy humidity only when present. Some callers
!     reserve XUNDEF as an upper limit on the roughness inputs.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)     :: path      ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: surface   ! Garden (gdn) or green roof (grf)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)      ! Surface parameters in source order
REAL, INTENT(IN)                 :: z0(:)     ! Momentum roughness length by cell (m)
REAL, INTENT(IN)                 :: alb(:)    ! Shortwave albedo by cell (-)
REAL, INTENT(IN)                 :: emis(:)   ! Longwave emissivity by cell (-)
REAL, OPTIONAL, INTENT(IN)       :: ratio(:)  ! Optional z0/z0h ratio by cell (-)
REAL, OPTIONAL, INTENT(IN)       :: undef     ! Optional exclusive upper limit for z0 and ratio
REAL, OPTIONAL, INTENT(IN)       :: humidity  ! Optional shared proxy relative humidity (fraction)
!
!*    0.2   Local variables
!
CHARACTER(LEN=:), ALLOCATABLE :: z0_rule     ! Roughness constraint for the current tree
CHARACTER(LEN=:), ALLOCATABLE :: ratio_rule  ! Roughness ratio constraint for the current tree
!
!*    1.    Select the upper bounds used by the calling tree.
!
z0_rule='expected a finite positive roughness in m'
ratio_rule='expected a finite ratio >= 1'
IF(PRESENT(undef)) THEN
  z0_rule=z0_rule//' below XUNDEF'
  ratio_rule=ratio_rule//' below XUNDEF'
END IF
!
!*    2.    Check surface properties in input cell order.
!
CALL check_values(path,a,'urb_z0_'//surface,z0,z0_rule,0.,undef,open_lo=.TRUE.,open_hi=.TRUE.)
CALL check_values(path,a,'urb_alb_'//surface,alb,'expected 0 <= albedo < 1',0.,1.,open_hi=.TRUE.)
CALL check_values(path,a,'urb_emis_'//surface,emis,'expected 0 < emissivity <= 1',0.,1.,open_lo=.TRUE.)
IF(PRESENT(ratio)) CALL check_values(path,a,'urb_z0_o_z0h_'//surface,ratio,ratio_rule,1.,undef,open_hi=.TRUE.)
IF(PRESENT(humidity)) CALL check_values(path,a,'proxy_phu_'//surface,[humidity], &
  'expected 0 < humidity <= 1',0.,1.,open_lo=.TRUE.,axis='')
END SUBROUTINE check_vegetation

!-------------------------------------------------------------------------------
SUBROUTINE check_geometry(path,a,o,height,hw,bld,garden,greenroof,panel,glazing,lgarden,lgreenroof,lpanel,bem,missing,host_cell)
!
!!    PURPOSE
!!    -------
!     Check the urban geometry and the fractions of each active surface.
!
!!**  METHOD
!!    ------
!     Only building footprints and gardens subtract from the road area.
!     Roof and facade fractions refer to their respective surfaces.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)     :: path          ! Input source for diagnostics
REAL, OPTIONAL, INTENT(IN)       :: missing       ! If supplied, defer this value until host data are available
INTEGER, OPTIONAL, INTENT(IN)    :: host_cell(2)  ! Host block and cell for resolved values, absent on input
CHARACTER(LEN=*), INTENT(IN)     :: bem           ! Building energy scheme (DEF or BEM)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)          ! Parameters defining geometry and cover fractions
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)          ! Options controlling the active surfaces
REAL, INTENT(IN)                 :: height(:)     ! Building height by cell (m)
REAL, INTENT(IN)                 :: hw(:)         ! Canyon height-to-width ratio by cell (-)
REAL, INTENT(IN)                 :: bld(:)        ! Building footprint fraction of the urban tile (-)
REAL, INTENT(IN)                 :: garden(:)     ! Garden fraction of the urban tile (-)
REAL, INTENT(IN)                 :: greenroof(:)  ! Vegetated fraction of the roof (-)
REAL, INTENT(IN)                 :: panel(:)      ! Solar panel fraction of the roof (-)
REAL, INTENT(IN)                 :: glazing(:)    ! Glazed fraction of the facade (-)
LOGICAL, INTENT(IN)              :: lgarden       ! Garden scheme enabled
LOGICAL, INTENT(IN)              :: lgreenroof    ! Green roof scheme enabled
LOGICAL, INTENT(IN)              :: lpanel        ! Solar panel scheme enabled
!
!*    0.2   Local variables
!
CHARACTER(LEN=16) :: key  ! Later of the two conflicting cover fraction keys
INTEGER           :: i    ! Input cell whose road fraction is being checked
!
!*    1.    Check canyon dimensions and consistency with surface switches.
!
CALL check_values(path,a,'urb_h_bld',height,'urban geometry requires positive height',0.,open_lo=.TRUE., &
                  missing=missing,host_cell=host_cell)
CALL check_values(path,a,'urb_h2w',hw,'urban geometry requires positive H/W',0.,open_lo=.TRUE., &
                  missing=missing,host_cell=host_cell)
CALL check_values(path,a,'urb_fr_bld',bld,'expected 0 < fraction < 1',0.,1.,.TRUE.,.TRUE.,missing=missing,host_cell=host_cell)
CALL fraction('fr_garden',garden,lgarden,'teb_lgarden')
CALL fraction('teb_frac_gr',greenroof,lgreenroof,'teb_lgreenroof')
CALL fraction('teb_fr_panel',panel,lpanel,'teb_lsolar_panel')
CALL fraction('teb_frac_gz',glazing,bem=='BEM','teb_ctype_bem')
!
!*    2.    Require positive road area and identify the later input key.
!
DO i=1,SIZE(bld)
  IF(PRESENT(missing)) THEN
    IF(bld(i)==missing .OR. garden(i)==missing) CYCLE
  END IF
  IF(bld(i)+garden(i)>=1.) THEN
    IF(PRESENT(host_cell)) THEN
      WRITE(*,'(A,I0,A,I0)') 'TEB_INTERFACE: expected urb_fr_bld + fr_garden < 1, block=',host_cell(1),', cell=',host_cell(2)
      ERROR STOP 1
    END IF
    key='urb_fr_bld'
    IF(line_of(a,'fr_garden')>line_of(a,'urb_fr_bld')) key='fr_garden'
    CALL fail(path,key,line_of(a,key), &
      'expected urb_fr_bld + fr_garden < 1 (urb_fr_bld='//real_text(bld(i))// &
      ', fr_garden='//real_text(garden(i))//', cell='//int_text(i)//')')
  END IF
END DO
CONTAINS
SUBROUTINE fraction(key,values,enabled,option)
! For a nonzero default on a disabled surface, report the controlling option.
! For an explicit fraction, point to the supplied parameter.
!
CHARACTER(LEN=*), INTENT(IN) :: key        ! Fraction key in &tebparams
CHARACTER(LEN=*), INTENT(IN) :: option     ! Controlling switch or scheme in &tebopts
REAL, INTENT(IN)             :: values(:)  ! Fractions in input cell order (-)
LOGICAL, INTENT(IN)          :: enabled    ! False requires a zero fraction in every cell
INTEGER                      :: k          ! Input cell with a nonzero disabled fraction

CALL check_values(path,a,key,values,'expected 0..1',0.,1.,missing=missing,host_cell=host_cell)
IF(enabled) RETURN
DO k=1,SIZE(values)
  IF(values(k)==0.) CYCLE
  IF(PRESENT(missing)) THEN
    IF(values(k)==missing) CYCLE
  END IF
  IF(PRESENT(host_cell)) THEN
    WRITE(*,'(A,I0,A,I0)') 'TEB_INTERFACE: '//key//' must be zero with current '//option//', block=', &
                           host_cell(1),', cell=',host_cell(2)
    ERROR STOP 1
  END IF
  IF(supplied(a,key)) THEN
    CALL fail(path,key,line_of(a,key),'expected zero with current &tebopts '//option// &
      ' (value='//real_text(values(k))//', cell='//int_text(k)//')')
  ELSE
    CALL fail(path,option,line_of(o,option),'requires &tebparams '//key//'=0 (default='//real_text(values(k))//')')
  END IF
END DO
END SUBROUTINE fraction
END SUBROUTINE check_geometry

SUBROUTINE check_town_lengths(path,o,cell,height,z0,zd,host_cell)
!
!!    PURPOSE
!!    -------
!     Check resolved town roughness and displacement for one input cell.
!
!!**  METHOD
!!    ------
!     Keep H - zd sufficiently above z0 to avoid a vanishing logarithm
!     in the surface exchange calculation.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)     :: path         ! Input source for diagnostics
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)         ! Town length rules from &tebopts
INTEGER, INTENT(IN)              :: cell         ! Input cell number (1-based)
REAL, INTENT(IN)                 :: height       ! Building height H (m)
REAL, INTENT(IN)                 :: z0           ! Resolved town momentum roughness length (m)
REAL, INTENT(IN)                 :: zd           ! Resolved town displacement height (m)
INTEGER, OPTIONAL, INTENT(IN)    :: host_cell(2) ! Original block and cell for a resolved host column
!
!*    0.2   Local variables
!
CHARACTER(LEN=*), PARAMETER :: rough='teb_ctype_z0_town'  ! Option selecting z0
CHARACTER(LEN=*), PARAMETER :: disp='teb_ctype_zd_town'   ! Option selecting zd
!
CHARACTER(LEN=:), ALLOCATABLE :: detail  ! Failed physical or numerical condition
CHARACTER(LEN=:), ALLOCATABLE :: key     ! Option named in the error message
!
!*    1.    Check each length before testing their combined effect.
!
IF(.NOT.IEEE_IS_FINITE(z0)) THEN
  key=rough
  detail='expected finite z0'
ELSE IF(.NOT.IEEE_IS_FINITE(zd)) THEN
  key=disp
  detail='expected finite zd'
ELSE IF(z0<=0. .OR. z0>0.5*height) THEN
  key=rough
  detail='expected 0 < z0 <= 0.5*H'
ELSE IF(zd<0. .OR. zd>=height) THEN
  key=disp
  detail='expected 0 <= zd < H'
ELSE IF(height-zd-z0<=SPACING(height)) THEN
  key=disp
  IF(.NOT.PRESENT(host_cell) .AND. .NOT.supplied(o,disp)) key=rough
  detail=rough//' and '//disp//' require H - zd - z0 > SPACING(H)'
ELSE
  RETURN
END IF
!
!*    2.    Identify the rule and the resulting lengths for this cell.
!
IF(PRESENT(host_cell)) THEN
  WRITE(*,'(A,I0,A,I0)') 'TEB_INTERFACE: '//TRIM(key)//': '//detail//', block=',host_cell(1),', cell=',host_cell(2)
  ERROR STOP 1
END IF
CALL fail(path,key,line_of(o,key),detail//' (H='//real_text(height)//', z0='//real_text(z0)// &
  ', zd='//real_text(zd)//' m, cell='//int_text(cell)//')')
END SUBROUTINE check_town_lengths

!-------------------------------------------------------------------------------
SUBROUTINE check_building(path,a,bem,ac,cool,heat,residential,inf,vent,cop,capacity,flow,heating,missing,host_cell)
!
!!    PURPOSE
!!    -------
!     Validate building and HVAC inputs in cell order.
!
!!**  METHOD
!!    ------
!     Apply bounds according to the active building, cooling and heating
!     schemes. All values must be finite even for an inactive scheme.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)     :: path            ! Input source for diagnostics
REAL, OPTIONAL, INTENT(IN)       :: missing         ! If supplied, defer this value until host data are available
INTEGER, OPTIONAL, INTENT(IN)    :: host_cell(2)    ! Host block and cell for resolved values, absent on input
CHARACTER(LEN=*), INTENT(IN)     :: bem             ! Building energy scheme (DEF or BEM)
CHARACTER(LEN=*), INTENT(IN)     :: cool            ! Cooling scheme (IDEAL or DXCOIL)
CHARACTER(LEN=*), INTENT(IN)     :: heat            ! Heating scheme (IDEAL or FINCAP)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)            ! Building parameters in source order
LOGICAL, INTENT(IN)              :: ac              ! Air conditioning enabled
REAL, INTENT(IN)                 :: residential(:)  ! Residential fraction of building use (-)
REAL, INTENT(IN)                 :: inf(:)          ! Infiltration rate (air changes per hour)
REAL, INTENT(IN)                 :: vent(:)         ! Ventilation rate (air changes per hour)
REAL, INTENT(IN)                 :: cop(:)          ! Rated cooling coefficient of performance (-)
REAL, INTENT(IN)                 :: capacity(:)     ! Rated cooling capacity per floor area (W/m2)
REAL, INTENT(IN)                 :: flow(:)         ! Rated air mass flow per footprint (kg/m2/s)
REAL, INTENT(IN)                 :: heating(:)      ! Heating capacity per building footprint (W/m2)
!
!*    0.2   Local variables
!
LOGICAL :: active  ! True when the building energy model is selected
!
!*    1.    Check building use and air exchange.
!
active=bem=='BEM'
CALL check_values(path,a,'teb_zresidential',residential,'expected 0..1',0.,1.,missing=missing,host_cell=host_cell)
CALL check_values(path,a,'teb_bem_inf',inf,'expected >= 0 for BEM',0.,enabled=active,missing=missing,host_cell=host_cell)
CALL check_values(path,a,'teb_bem_vent',vent,'expected >= 0 for BEM',0.,enabled=active,missing=missing,host_cell=host_cell)
!
!*    2.    Check the inputs needed by each HVAC scheme.
!
CALL check_values(path,a,'teb_bem_cop',cop,'expected > 0 for BEM cooling',0.,open_lo=.TRUE.,enabled=active.AND.ac, &
                  missing=missing,host_cell=host_cell)
! The host has already initialized the evolving HVAC state before the step.
IF(.NOT.PRESENT(host_cell)) THEN
  CALL check_values(path,a,'teb_cap_sys_rat',capacity, &
    'expected > 0 for DXCOIL',0.,open_lo=.TRUE.,enabled=active.AND.ac.AND.cool=='DXCOIL')
  ! Mixing and heating use the air flow even when cooling is disabled.
  CALL check_values(path,a,'teb_m_sys_rat',flow,'expected > 0 for BEM',0.,open_lo=.TRUE.,enabled=active)
END IF
CALL check_values(path,a,'teb_cap_sys_heat',heating,'expected >= 0 for FINCAP',0.,enabled=active.AND.heat=='FINCAP', &
                  missing=missing,host_cell=host_cell)
END SUBROUTINE check_building

SUBROUTINE check_irrigation(path,a,active,start_m,end_m,start_h,end_h,amount,missing,host_cell)
! Check the road watering schedule and daily amount for each input cell.
!
CHARACTER(LEN=*), INTENT(IN)     :: path         ! Input source for diagnostics
REAL, OPTIONAL, INTENT(IN)       :: missing      ! If supplied, defer this value until host data are available
INTEGER, OPTIONAL, INTENT(IN)    :: host_cell(2) ! Host block and cell for resolved values, absent on input
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)         ! Road watering parameters in source order
LOGICAL, INTENT(IN)              :: active       ! Apply schedule and amount bounds when enabled
REAL, INTENT(IN)                 :: start_m(:)   ! First watering month, inclusive (1 to 12)
REAL, INTENT(IN)                 :: end_m(:)     ! Last watering month, inclusive (1 to 12)
REAL, INTENT(IN)                 :: start_h(:)   ! Start of daily watering, inclusive (h)
REAL, INTENT(IN)                 :: end_h(:)     ! End of daily watering, exclusive (h)
REAL, INTENT(IN)                 :: amount(:)    ! Daily water supplied per unit road area (L/m2/day)

CALL check_values(path,a,'teb_rd_irrig_start_m',start_m,'expected 1..12',1.,12.,enabled=active, &
                  missing=missing,host_cell=host_cell)
CALL check_values(path,a,'teb_rd_irrig_end_m',end_m,'expected 1..12',1.,12.,enabled=active,missing=missing,host_cell=host_cell)
CALL check_values(path,a,'teb_rd_irrig_start_h',start_h,'expected 0..24',0.,24.,enabled=active, &
                  missing=missing,host_cell=host_cell)
CALL check_values(path,a,'teb_rd_irrig_end_h',end_h,'expected 0..24',0.,24.,enabled=active,missing=missing,host_cell=host_cell)
CALL check_values(path,a,'teb_rd_irrig_sum',amount,'expected >= 0',0.,enabled=active,missing=missing,host_cell=host_cell)
END SUBROUTINE check_irrigation

!-------------------------------------------------------------------------------
SUBROUTINE check_initial_state(path,a,ti,qi,tcool,undef,default_ti)
!
!!    PURPOSE
!!    -------
!     Check the initial indoor state and fill missing temperatures by cell.
!
!!**  METHOD
!!    ------
!     A missing temperature uses the local cooling target. Leave missing
!     humidity for the first time step, when air pressure is available.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)     :: path        ! Input source for diagnostics
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)        ! Initial state and cooling targets
REAL, INTENT(INOUT)              :: ti(:)       ! Replace missing indoor temperatures by tcool (K)
REAL, INTENT(IN)                 :: qi(:)       ! Indoor specific humidity or undef (kg/kg)
REAL, INTENT(IN)                 :: tcool(:)    ! Cooling target used as the temperature fallback (K)
REAL, INTENT(IN)                 :: undef       ! Marker for a missing initial temperature or humidity
LOGICAL, OPTIONAL, INTENT(OUT)   :: default_ti  ! Optional flag for any use of tcool as default
!
!*    0.2   Local variables
!
INTEGER :: i  ! Input cell whose initial temperature needs a default
!
!*    1.    Check supplied values before filling missing temperatures.
!
CALL check_values(path,a,'teb_tcool_target',tcool)
CALL check_values(path,a,'teb_ti_bld_init',ti,'expected 150..350 K',150.,350.,missing=undef)
IF(PRESENT(default_ti)) default_ti=ANY(ti==undef)
!
!*    2.    Apply the temperature bounds to the target only where used.
!
DO i=1,SIZE(ti)
  IF(ti(i)/=undef) CYCLE
  ti(i)=tcool(i)
  IF(ti(i)<150. .OR. ti(i)>350.) CALL fail(path,'teb_tcool_target',line_of(a,'teb_tcool_target'), &
    'expected 150..350 K when used as teb_ti_bld_init (value='//real_text(ti(i))//', cell='//int_text(i)//')')
END DO
CALL check_values(path,a,'teb_qi_bld_init',qi,'expected 0..0.2 kg/kg',0.,0.2,missing=undef)
END SUBROUTINE check_initial_state

! At the first time step the pressure-dependent default is finally known.
SUBROUTINE check_humidity(path,qi,ids)
! Report invalid indoor humidity using the original input cell number.
!
CHARACTER(LEN=*), INTENT(IN)  :: path    ! Input source for diagnostics
REAL, INTENT(IN)              :: qi(:)   ! Indoor specific humidity in current storage order (kg/kg)
INTEGER, INTENT(IN), OPTIONAL :: ids(:)  ! Optional map from storage positions to input cell numbers
INTEGER                       :: i       ! Current storage position, used as the cell if ids is absent
INTEGER                       :: cell    ! Input cell number reported on failure

DO i=1,SIZE(qi)
  IF(IEEE_IS_FINITE(qi(i))) THEN
    IF(qi(i)>=0. .AND. qi(i)<=0.2) CYCLE
  END IF
  cell=i
  IF(PRESENT(ids)) cell=ids(i)
  CALL fail(path,'teb_qi_bld_init',0,'expected 0..0.2 kg/kg after 0.5*QSAT (value='// &
    real_text(qi(i))//', cell='//int_text(cell)//')')
END DO
END SUBROUTINE check_humidity

!-------------------------------------------------------------------------------
!*    Offline forcing and calendar
!-------------------------------------------------------------------------------
SUBROUTINE read_forcing_path(a,path,directory)
! Decode the quoted forcing directory and check its full trimmed length.
!
TYPE(NML_ASSIGNMENT), INTENT(IN)           :: a          ! One quoted forcing_path assignment
CHARACTER(LEN=*), INTENT(IN)               :: path       ! Namelist file used in diagnostics
CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: directory  ! Forcing directory without trailing blanks
CHARACTER(LEN=LEN(a%value))                :: decoded    ! Buffer as long as the original token
INTEGER                                    :: rc         ! I/O status of the path conversion

! The scanner has isolated one quoted string. Decode doubled quotes before
! testing the trimmed length, without truncating the input to the limit.
READ(a%value,*,IOSTAT=rc) decoded
IF (rc/=0) CALL fail(path,a%name,a%value_line,'invalid quoted path')
IF (LEN_TRIM(decoded)==0) CALL fail(path,a%name,a%value_line,'expected a nonempty path')
IF (LEN_TRIM(decoded)>512) CALL fail(path,a%name,a%value_line,'path is too long (maximum 512 characters)')
directory=TRIM(decoded)
END SUBROUTINE read_forcing_path

!-------------------------------------------------------------------------------
SUBROUTINE read_forcing_namelist(path,reference,forcing)
!
!!    PURPOSE
!!    -------
!     Read and validate the common offline forcing for all input cells.
!
!!**  METHOD
!!    ------
!     Require the complete start date and time, directory, record count
!     and interval. Omitted coordinates retain the type defaults. Check
!     compatibility with the model time step separately in forcing_cadence.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)        :: path       ! File containing the &tebforcing group
LOGICAL, INTENT(IN)                 :: reference  ! Select src_ctrl when true, src_dev otherwise
TYPE(FORCING_NAMELIST), INTENT(OUT) :: forcing    ! Common location, UTC start and record timing
!
!*    0.2   Local variables
!
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: a(:)      ! Forcing assignments in file order
CHARACTER(LEN=:), ALLOCATABLE     :: text      ! Full text of the forcing namelist file
INTEGER                           :: j         ! Index in the list of mandatory keys
INTEGER                           :: last_day  ! Number of days in the selected month
LOGICAL                           :: found     ! True if the forcing group occurs in the file

!*    1.    Check the group, key counts and required inputs.
!
CALL read_text(path,text)
CALL scan_group(text,'tebforcing',a,found,path,reference)
IF (.NOT.found) CALL fail(path,'&tebforcing',0,'missing namelist group')
CALL check_items(a,path,'tebforcing',reference)
DO j=1,SIZE(forcing_required)
  IF (.NOT.supplied(a,forcing_required(j))) &
    CALL fail(path,forcing_required(j),0,'required in &tebforcing')
END DO

!*    2.    Decode one value per key and retain the interval source line.
!
CALL read_forcing_path(a(assignment_index(a,'forcing_path')),path,forcing%path)
CALL get_real(a,path,'lon_teb',forcing%lon)
CALL get_real(a,path,'lat_teb',forcing%lat)
CALL get_real(a,path,'hlev_teb',forcing%height)
CALL get_integer(a,path,'teb_year',forcing%year)
CALL get_integer(a,path,'teb_month',forcing%month)
CALL get_integer(a,path,'teb_day',forcing%day)
CALL get_integer(a,path,'teb_hour',forcing%hour)
CALL get_integer(a,path,'teb_min',forcing%minute)
CALL get_integer(a,path,'nsteps',forcing%nsteps)
CALL get_real(a,path,'forc_step',forcing%step)
forcing%step_line=line_of(a,'forc_step')

!*    3.    Check the calendar before using the month as an array index.
!
CALL check_integer_range(path,a,'teb_year',forcing%year,1,'expected a positive year')
CALL check_integer_range(path,a,'teb_month',forcing%month,1,'expected 1..12',12)
last_day=days_in_month(forcing%year,forcing%month)
CALL check_integer_range(path,a,'teb_day',forcing%day,1,'invalid day of forcing month, expected 1..'//int_text(last_day),last_day)
CALL check_integer_range(path,a,'teb_hour',forcing%hour,0,'expected 0..23',23)
CALL check_integer_range(path,a,'teb_min',forcing%minute,0,'expected 0..59',59)
CALL check_integer_range(path,a,'nsteps',forcing%nsteps,2,'expected at least two forcing records')
CALL check_values(path,a,'lon_teb',[forcing%lon],'expected -360..360 degrees',-360.,360.,axis='')
CALL check_values(path,a,'lat_teb',[forcing%lat],'expected -90..90 degrees',-90.,90.,axis='')
CALL check_values(path,a,'hlev_teb',[forcing%height],'expected a finite positive value',0.,open_lo=.TRUE.,axis='')
CALL check_values(path,a,'forc_step',[forcing%step],'expected a finite positive value',0.,open_lo=.TRUE.,axis='')
END SUBROUTINE read_forcing_namelist

!-------------------------------------------------------------------------------
INTEGER FUNCTION forcing_cadence(path,forcing,dt) RESULT(cadence)
!
!!    PURPOSE
!!    -------
!     Determine the number of model steps between forcing records.
!
!!**  METHOD
!!    ------
!     Require an exact multiple of dt. Check that the cadence, total
!     step count and duration in days fit the driver integer ranges.
!
!*    0.1   Arguments and result
!
!     cadence   Model steps per forcing interval (-)
!
CHARACTER(LEN=*), INTENT(IN)       :: path     ! Forcing namelist file used in diagnostics
TYPE(FORCING_NAMELIST), INTENT(IN) :: forcing  ! Record count, record spacing and line of forc_step
REAL, INTENT(IN)                   :: dt       ! Positive model time step from &teboffline (s)

!*    1.    Check the step ratio and the total model step count.
!
! Both drivers check dt in &teboffline before evaluating the cadence.
IF(dt<=forcing%step/REAL(HUGE(cadence))) CALL invalid('forcing cadence exceeds integer range')
IF(MOD(forcing%step,dt)/=0.) CALL invalid('forcing step must be divisible by dt')
cadence=NINT(forcing%step/dt)
IF(cadence<1 .OR. INT(forcing%nsteps-1,INT64)*cadence>HUGE(cadence)) &
  CALL invalid('invalid forcing cadence or total model step count')
!
!*    2.    Guard conversion of the run duration to calendar days.
!
! Check before converting the total duration to integer seconds and days.
! Leave room for the start time to carry over into the next day.
IF(forcing%step>=86400.*REAL(HUGE(cadence))/REAL(forcing%nsteps-1)) &
  CALL invalid('forcing duration exceeds integer day range')
CONTAINS
SUBROUTINE invalid(reason)
! Report both time steps and the record count at the forc_step value.
!
CHARACTER(LEN=*), INTENT(IN) :: reason  ! Failed interval or duration constraint

CALL fail(path,'forc_step',forcing%step_line,reason//' (forc_step='//real_text(forcing%step)// &
  ', dt='//real_text(dt)//', nsteps='//int_text(forcing%nsteps)//')')
END SUBROUTINE invalid
END FUNCTION forcing_cadence

PURE INTEGER FUNCTION days_in_month(year,month) RESULT(days)
! Return the number of days in the given Gregorian month.
!
INTEGER, INTENT(IN) :: year   ! Calendar year used for the leap year test
INTEGER, INTENT(IN) :: month  ! Calendar month, already checked to lie in 1 to 12
!
INTEGER, PARAMETER :: lengths(12)=[31,28,31,30,31,30,31,31,30,31,30,31]  ! Days per month in a non-leap year

days=lengths(month)
IF(month==2 .AND. MOD(year,4)==0) THEN
  IF(MOD(year,100)/=0 .OR. MOD(year,400)==0) days=29
END IF
END FUNCTION days_in_month

!-------------------------------------------------------------------------------
!*    Fatal input diagnostics
!-------------------------------------------------------------------------------
SUBROUTINE fail_read(path,a,message)
! Append the original value to a character conversion error and stop.
!
CHARACTER(LEN=*), INTENT(IN)     :: path     ! Input source for diagnostics
CHARACTER(LEN=*), INTENT(IN)     :: message  ! Explanation of the conversion error
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a        ! Assignment whose spelling is appended to the error
INTEGER                          :: line     ! Value line for an option, key line otherwise

line=a%line
IF (ANY(a%name==options) .OR. ANY(a%name==offline_items)) line=a%value_line
CALL fail(path,a%name,line,TRIM(message)//' (input='//TRIM(a%value)//')')
END SUBROUTINE fail_read

SUBROUTINE fail(path,item,line,message)
! Print the input location, owning group if known and error, then stop.
!
CHARACTER(LEN=*), INTENT(IN)  :: path     ! Namelist file or source label
CHARACTER(LEN=*), INTENT(IN)  :: item     ! Key, group or input component in error
CHARACTER(LEN=*), INTENT(IN)  :: message  ! Constraint or parse failure reported to the user
INTEGER, INTENT(IN)           :: line     ! Source line (1-based), zero if unavailable
CHARACTER(LEN=:), ALLOCATABLE :: group    ! Owning namelist group when the key is recognized

group=''
IF(ANY(offline_items==item)) group='&teboffline '
IF(ANY(options==item)) group='&tebopts '
IF(ANY(parameters==item)) group='&tebparams '
IF(ANY(forcing_items==item)) group='&tebforcing '
WRITE(*,'(A,A,A,I0,A,A,A,A,A)') 'ERROR namelist ',TRIM(path),':',line,': ',group,TRIM(item),': ',TRIM(message)
ERROR STOP 1
END SUBROUTINE
END MODULE TEB_NAMELIST_IO
