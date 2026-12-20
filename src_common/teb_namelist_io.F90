!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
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
!!        Require explicit forcing record counts and intervals in both trees.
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
PUBLIC :: check_roughness, check_timestep
PUBLIC :: check_vegetation, check_building, check_irrigation, check_initial_state, check_humidity
PUBLIC :: FORCING_NAMELIST, read_forcing_namelist, forcing_cadence, days_in_month

INTERFACE check_roughness
  MODULE PROCEDURE check_roughness_scalar, check_roughness_cells
END INTERFACE check_roughness

INTERFACE get_option
  MODULE PROCEDURE get_integer, get_real, get_logical, get_character
END INTERFACE get_option

INTERFACE get_parameter
  MODULE PROCEDURE get_integer, get_real, get_real_cells
END INTERFACE get_parameter

INTERFACE read_scalar
  MODULE PROCEDURE read_integer, read_real, read_logical
END INTERFACE read_scalar

! Positions in the normalized list, with line numbers from the source file.
TYPE NML_TOKEN
  INTEGER :: first,last,line
END TYPE NML_TOKEN

TYPE NML_ASSIGNMENT
  TYPE(NML_TOKEN), ALLOCATABLE :: tokens(:)
  INTEGER :: value_line=0
  CHARACTER(LEN=64) :: name=''
  CHARACTER(LEN=:), ALLOCATABLE :: value, subscript
  INTEGER :: line=0, count=0
  ! A base assignment is either bare or a (:) cell list. Only (i,:) sets i.
  LOGICAL :: cell_list=.FALSE.
  INTEGER :: profile_cell=0
END TYPE NML_ASSIGNMENT

TYPE FORCING_NAMELIST
  CHARACTER(LEN=:), ALLOCATABLE :: path
  REAL :: lon, lat, height, step
  INTEGER :: year, month, day, hour, minute, nsteps
  INTEGER :: step_line
END TYPE FORCING_NAMELIST

CHARACTER(LEN=32),PARAMETER :: integer_options(*)=[CHARACTER(LEN=32) :: &
  'nvec','teb_nroof_layer','teb_nroad_layer','teb_nwall_layer']
CHARACTER(LEN=32),PARAMETER :: real_options(*)=[CHARACTER(LEN=32) :: &
  'dt','teb_cbs_hw_thresh','teb_cbs_hw_width']
CHARACTER(LEN=32),PARAMETER :: logical_options(*)=[CHARACTER(LEN=32) :: &
  'teb_lbem_ac','teb_lgarden','teb_lgreenroof','teb_lsolar_panel','teb_lroad_irrig','teb_lshade', &
  'teb_snow_check','teb_lcbs_scheme','teb_lwrite_output','teb_lwrite_emu','teb_lwrite_runoff','teb_lwrite_test_dump']
CHARACTER(LEN=32),PARAMETER :: options(*)=[CHARACTER(LEN=32) :: &
  integer_options, real_options, logical_options, 'teb_ctype_bem', 'teb_ctype_natvent', &
  'teb_ctype_bem_cool', 'teb_ctype_bem_heat', 'teb_ctype_wind', 'teb_ctype_garden', &
  'teb_ctype_greenroof', 'teb_hroad_dir', 'teb_wall_opt', 'teb_ctype_exch_rd', 'teb_ctype_exch_rf', &
  'teb_ctype_exch_canyon', 'teb_ctype_z0_town', 'teb_ctype_zd_town', 'teb_ctype_z0_town_dyncorr', &
  'teb_ctype_zd_town_dyncorr', 'teb_ctype_z0_o_z0h_rd', 'teb_ctype_z0_o_z0h_rf', &
  'teb_ctype_z0_o_z0h_town', 'teb_ctype_z0_o_z0h_gdn', 'teb_ctype_z0_o_z0h_grf']
CHARACTER(LEN=32),PARAMETER :: parameters(*)=[CHARACTER(LEN=32) :: &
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
CHARACTER(LEN=32),PARAMETER :: forcing_integers(*)=[CHARACTER(LEN=32) :: &
  'teb_year', 'teb_month', 'teb_day', 'teb_hour', 'teb_min', 'nsteps']
CHARACTER(LEN=32),PARAMETER :: forcing_items(*)=[CHARACTER(LEN=32) :: &
  'forcing_path', 'lon_teb', 'lat_teb', 'hlev_teb', 'forc_step', forcing_integers]
CHARACTER(LEN=32),PARAMETER :: scalar_keys(*)=[CHARACTER(LEN=32) :: &
  'teb_utc_hour', 'proxy_phu_gdn', 'proxy_phu_grf']
CHARACTER(LEN=32),PARAMETER :: profile_keys(*)=[CHARACTER(LEN=32) :: &
  'urb_d_rf', 'urb_d_rd', 'urb_d_wl', &
  'urb_hcap_rf', 'urb_hcon_rf', 'urb_hcap_rd', 'urb_hcon_rd', 'urb_hcap_wl', 'urb_hcon_wl', 'teb_fai']
CHARACTER(LEN=32),PARAMETER :: dev_only(*)=[CHARACTER(LEN=32) :: &
  'teb_cbs_hw_thresh', 'teb_cbs_hw_width', 'teb_ctype_z0_town_dyncorr', 'teb_ctype_zd_town_dyncorr', &
  'teb_nroad_layer', 'teb_nroof_layer', 'teb_nwall_layer', 'proxy_phu_gdn', 'proxy_phu_grf', &
  'urb_z0_o_z0h_grf', 'teb_ctype_z0_o_z0h_gdn', 'teb_ctype_z0_o_z0h_grf']
CHARACTER(LEN=32),PARAMETER :: forcing_required(*)=[CHARACTER(LEN=32) :: &
  'forcing_path', 'teb_year', 'teb_month', 'teb_day', 'teb_hour', 'teb_min', 'nsteps', 'forc_step']

CONTAINS

SUBROUTINE read_text(path,text)
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: IOSTAT_EOR, IOSTAT_END
CHARACTER(LEN=*),INTENT(IN)::path
CHARACTER(LEN=:),ALLOCATABLE,INTENT(OUT)::text
CHARACTER(LEN=256)::chunk
INTEGER::unit,rc,n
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
CHARACTER(LEN=*),INTENT(IN)::text
INTEGER,INTENT(INOUT)::p,line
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
CHARACTER,INTENT(IN)::c
INTEGER::k
k=IACHAR(c)
name_char=(k>=65 .AND. k<=90) .OR. (k>=97 .AND. k<=122) .OR. (k>=48 .AND. k<=57) .OR. c=='_'
END FUNCTION

FUNCTION get_name(text,p) RESULT(name)
CHARACTER(LEN=*),INTENT(IN)::text
INTEGER,INTENT(INOUT)::p
CHARACTER(LEN=:),ALLOCATABLE::name
INTEGER::start
start=p
DO WHILE(p<=LEN(text))
  IF(.NOT.name_char(text(p:p))) EXIT
  p=p+1
END DO
name=lower(text(start:p-1))
END FUNCTION

FUNCTION get_value(text,p,line,path,item) RESULT(value)
CHARACTER(LEN=*),INTENT(IN)::text,path,item
INTEGER,INTENT(INOUT)::p,line
CHARACTER(LEN=:),ALLOCATABLE::value
CHARACTER::quote,c
INTEGER::start
start=p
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
  CALL fail(path,item,line,'unterminated quoted value')
ELSE
  DO WHILE(p<=LEN(text))
    c=text(p:p)
    IF(INDEX(' ,/=*&()!'//ACHAR(9)//ACHAR(10)//ACHAR(13),c)>0) EXIT
    p=p+1
  END DO
  IF(p==start) CALL fail(path,item,line,'repetitions, indexed assignments and null values are unsupported')
  value=text(start:p-1)
END IF
END FUNCTION

SUBROUTINE scan_group(text,group,a,found,path,reference)
CHARACTER(LEN=*),INTENT(IN)::text,group,path
TYPE(NML_ASSIGNMENT),ALLOCATABLE,INTENT(OUT)::a(:)
LOGICAL,INTENT(OUT)::found
LOGICAL,INTENT(IN)::reference
TYPE(NML_ASSIGNMENT)::entry
CHARACTER(LEN=:),ALLOCATABLE::name,value,probe
INTEGER::p,line,q,ql,j,start,end_length,token_line
LOGICAL::comma,match,native_values
ALLOCATE(a(0))
found=.FALSE.
native_values=group=='tebforcing'
p=1
line=1
DO
  CALL skip_space(text,p,line)
  IF(p>LEN(text)) EXIT
  IF(text(p:p)/='&' .AND. .NOT.(native_values .AND. text(p:p)=='$')) &
    CALL fail(path,group,line,'expected a namelist group')
  p=p+1
  name=get_name(text,p)
  SELECT CASE(name)
  CASE('tebopts','tebparams','tebforcing','block_test')
  CASE('tebparam')
    CALL fail(path,name,line,'&tebparam is no longer supported. Use &tebopts and &tebparams.')
  CASE DEFAULT
    CALL fail(path,name,line,'unknown namelist group')
  END SELECT
  match=name==group
  IF(match .AND. found) CALL fail(path,group,line,'duplicate namelist group')
  IF(match) found=.TRUE.
  DO
    CALL skip_space(text,p,line)
    IF(p>LEN(text)) CALL fail(path,name,line,'missing terminating slash')
    end_length=namelist_end_length(text,p,native_values)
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
        value=get_value(text,p,line,path,name)
      ELSE
        p=p+1
      END IF
      CYCLE
    END IF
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
    entry%profile_cell=0
    entry%cell_list=.FALSE.
    entry%subscript=''
    IF(text(p:p)=='(') THEN
      IF(native_values) THEN
        ! Preserve native subscripts on the forcing reader's size-one arrays.
        start=p
        q=INDEX(text(p:),')')
        IF(q==0) CALL fail(path,entry%name,entry%line,'unclosed subscript')
        p=p+q
        entry%subscript=text(start:p-1)
        CALL skip_space(text,p,line)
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
    p=p+1
    entry%value_line=line
    IF(native_values) THEN
      CALL read_native_rhs(text,p,line,path,entry)
      a=[a,entry]
      CYCLE
    END IF
    entry%value=''
    entry%tokens=[NML_TOKEN ::]
    entry%count=0
    comma=.FALSE.
    DO
      CALL skip_space(text,p,line)
      IF(p>LEN(text)) CALL fail(path,entry%name,line,'missing terminating slash')
      IF(text(p:p)=='/') EXIT
      IF(text(p:p)==',') THEN
        IF(comma .OR. entry%count==0) CALL fail(path,entry%name,line,'null values are unsupported')
        comma=.TRUE.
        p=p+1
        CYCLE
      END IF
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
      value=get_value(text,p,line,path,entry%name)
      IF(entry%count>0) entry%value=entry%value//', '
      start=LEN(entry%value)+1
      entry%value=entry%value//value
      IF(group=='tebparams') entry%tokens=[entry%tokens,NML_TOKEN(start,LEN(entry%value),token_line)]
      entry%count=entry%count+1
      comma=.FALSE.
    END DO
    IF(entry%count==0) CALL fail(path,entry%name,entry%line,'missing value')
    a=[a,entry]
  END DO
END DO
END SUBROUTINE

LOGICAL FUNCTION is_profile(key)
CHARACTER(LEN=*),INTENT(IN)::key
is_profile=ANY(key==profile_keys)
END FUNCTION is_profile

SUBROUTINE read_parameter_selector(text,p,line,path,entry,reference)
CHARACTER(LEN=*),INTENT(IN)::text,path
INTEGER,INTENT(INOUT)::p,line
TYPE(NML_ASSIGNMENT),INTENT(INOUT)::entry
LOGICAL,INTENT(IN)::reference
INTEGER::start,rc
CHARACTER(LEN=:),ALLOCATABLE::key,expected
key=TRIM(entry%name)
IF(ANY(key==scalar_keys)) CALL fail(path,key,line,'scalar only. Remove the indices.')
expected='expected (:) for a cell list'
IF(is_profile(key)) expected=expected//' or (i,:) for the profile of cell i'
p=p+1
CALL skip_space(text,p,line)
IF(p>LEN(text)) CALL fail(path,key,line,expected)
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

INTEGER FUNCTION namelist_end_length(text,p,native_values) RESULT(length)
CHARACTER(LEN=*),INTENT(IN)::text
INTEGER,INTENT(IN)::p
LOGICAL,INTENT(IN)::native_values
CHARACTER(LEN=4)::token
length=0
IF(text(p:p)=='/') THEN
  length=1
  RETURN
END IF
! The former native forcing reads also accepted &end and $end.
IF(.NOT.native_values .OR. p+3>LEN(text)) RETURN
token=lower(text(p:p+3))
IF(token/='&end' .AND. token/='$end') RETURN
IF(p+4<=LEN(text)) THEN
  IF(name_char(text(p+4:p+4))) RETURN
END IF
length=4
END FUNCTION namelist_end_length

SUBROUTINE read_native_rhs(text,p,line,path,entry)
CHARACTER(LEN=*),INTENT(IN)::text,path
INTEGER,INTENT(INOUT)::p,line
TYPE(NML_ASSIGNMENT),INTENT(INOUT)::entry
INTEGER::start,q,ql
CHARACTER(LEN=:),ALLOCATABLE::word
start=p
DO
  CALL skip_space(text,p,line)
  IF(p>LEN(text)) CALL fail(path,entry%name,entry%line,'missing terminating slash')
  IF(namelist_end_length(text,p,.TRUE.)>0) EXIT
  IF(text(p:p)=="'" .OR. text(p:p)=='"') THEN
    word=get_value(text,p,line,path,entry%name)
    CYCLE
  END IF
  q=p
  ql=line
  word=get_name(text,q)
  IF(LEN(word)>0) THEN
    CALL skip_space(text,q,ql)
    IF(q<=LEN(text)) THEN
      IF(text(q:q)=='=' .OR. text(q:q)=='(') EXIT
    END IF
    p=p+LEN(word)
  ELSE
    p=p+1
  END IF
END DO
entry%value=text(start:p-1)
IF(LEN_TRIM(entry%value)==0) CALL fail(path,entry%name,entry%line,'missing value')
END SUBROUTINE read_native_rhs

LOGICAL FUNCTION supplied(a,name)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
CHARACTER(LEN=*),INTENT(IN)::name
supplied=ANY(a%name==name)
END FUNCTION

INTEGER FUNCTION line_of(a,name,element) RESULT(line)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
CHARACTER(LEN=*),INTENT(IN)::name
INTEGER,OPTIONAL,INTENT(IN)::element
INTEGER::j
line=0
DO j=1,SIZE(a)
  IF(a(j)%name/=name) CYCLE
  ! Structural errors refer to the key. Option checks refer to its value.
  IF (ANY(name==options)) THEN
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
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a
CHARACTER(LEN=*), INTENT(IN) :: path
INTEGER, INTENT(OUT) :: value
INTEGER :: status
CALL parse_integer_literal(a%value,value,status)
IF (status==literal_overflow) CALL fail(path,a%name,a%value_line,'integer overflow (input='//a%value//')')
IF (status/=literal_ok) CALL fail(path,a%name,a%value_line,'expected an integer (input='//a%value//')')
END SUBROUTINE read_integer

SUBROUTINE read_logical(a,path,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a
CHARACTER(LEN=*), INTENT(IN) :: path
LOGICAL, INTENT(OUT) :: value
INTEGER :: status
CALL parse_logical_literal(a%value,value,status)
IF (status/=literal_ok) CALL fail(path,a%name,a%value_line,'expected a logical value (input='//a%value//')')
END SUBROUTINE read_logical

SUBROUTINE read_real(a,path,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a
CHARACTER(LEN=*), INTENT(IN) :: path
REAL, INTENT(OUT) :: value
INTEGER :: status
CALL parse_real_literal(a%value,value,status)
IF (status/=literal_ok) CALL fail_real(path,a,a%value_line,a%value,status)
END SUBROUTINE read_real

SUBROUTINE fail_real(path,a,line,token,status,axis,i,rule)
CHARACTER(LEN=*), INTENT(IN) :: path,token
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a
INTEGER, INTENT(IN) :: line,status
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: axis,rule
INTEGER, OPTIONAL, INTENT(IN) :: i
CHARACTER(LEN=:), ALLOCATABLE :: message,detail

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
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a
CHARACTER(LEN=*), INTENT(IN) :: path,axis
REAL, INTENT(OUT) :: values(:)
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: rule
INTEGER :: i,status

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

SUBROUTINE check_items(a,path,group,reference)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
CHARACTER(LEN=*),INTENT(IN)::path,group
LOGICAL,INTENT(IN)::reference
CHARACTER(LEN=:),ALLOCATABLE::expected
INTEGER::j
DO j=1,SIZE(a)
  expected=''
  IF(ANY(a(j)%name==options)) expected='tebopts'
  IF(ANY(a(j)%name==parameters)) expected='tebparams'
  IF(ANY(a(j)%name==forcing_items)) expected='tebforcing'
  IF(expected=='') CALL fail(path,a(j)%name,a(j)%line,'unknown parameter in &'//group)
  IF(expected/=group) CALL fail(path,a(j)%name,a(j)%line,'belongs in &'//expected//'.')
  IF(reference .AND. ANY(a(j)%name==dev_only)) &
    CALL fail(path,a(j)%name,a(j)%line,'supported only in src_dev')
  IF(a(j)%count==1) CYCLE
  IF(group=='tebopts') &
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
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)
CHARACTER(LEN=*), INTENT(IN) :: key
INTEGER :: j

idx=0
DO j=1,SIZE(a)
  IF (a(j)%name==key) THEN
    idx=j
    RETURN
  END IF
END DO
END FUNCTION assignment_index

! A missing key leaves the initialized destination unchanged.
SUBROUTINE get_integer(o,path,key,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
INTEGER, INTENT(INOUT) :: value
INTEGER :: j

j=assignment_index(o,key)
IF (j>0) CALL read_scalar(o(j),path,value)
END SUBROUTINE get_integer

SUBROUTINE get_real_cells(a,path,key,values)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
REAL, INTENT(INOUT) :: values(:)
INTEGER :: j

j=assignment_index(a,key)
IF (j==0) RETURN
CALL check_cell_count(a(j),path,SIZE(values))
CALL read_parameter_values(a(j),path,values,'cell')
END SUBROUTINE get_real_cells

SUBROUTINE get_real(o,path,key,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
REAL, INTENT(INOUT) :: value
INTEGER :: j

j=assignment_index(o,key)
IF (j>0) CALL read_scalar(o(j),path,value)
END SUBROUTINE get_real

SUBROUTINE get_logical(o,path,key,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
LOGICAL, INTENT(INOUT) :: value
INTEGER :: j

j=assignment_index(o,key)
IF (j>0) CALL read_scalar(o(j),path,value)
END SUBROUTINE get_logical

SUBROUTINE get_character(o,path,key,value,line)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
CHARACTER(LEN=*), INTENT(INOUT) :: value
INTEGER, OPTIONAL, INTENT(OUT) :: line
INTEGER :: j,rc

IF (PRESENT(line)) line=0
j=assignment_index(o,key)
IF (j==0) RETURN
IF (PRESENT(line)) line=o(j)%value_line
CALL check_string_length(o(j),path,LEN(value))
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
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a
CHARACTER(LEN=*), INTENT(IN) :: path
INTEGER, INTENT(IN) :: limit
INTEGER :: n,p
CHARACTER :: quote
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
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
CHARACTER(LEN=*),INTENT(IN)::path,value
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
  CHARACTER(LEN=*), INTENT(IN) :: description,choices(:)
  IF (.NOT. ANY(value==choices)) CALL fail(path,a%name,a%value_line,'expected '//description)
  END SUBROUTINE require_enum
END SUBROUTINE check_enum

FUNCTION int_text(n) RESULT(text)
INTEGER,INTENT(IN)::n
CHARACTER(LEN=:),ALLOCATABLE::text
CHARACTER(LEN=32)::buf
WRITE(buf,'(I0)') n
text=TRIM(buf)
END FUNCTION int_text

FUNCTION real_text(x) RESULT(text)
REAL,INTENT(IN)::x
CHARACTER(LEN=:),ALLOCATABLE::text
CHARACTER(LEN=48)::buf
WRITE(buf,'(G0)') x
text=TRIM(buf)
END FUNCTION real_text

SUBROUTINE check_integer_range(path,a,key,value,lo,rule,hi)
CHARACTER(LEN=*),INTENT(IN)::path,key,rule
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
INTEGER,INTENT(IN)::value,lo
INTEGER,INTENT(IN),OPTIONAL::hi
LOGICAL::invalid
invalid=value<lo
IF(PRESENT(hi)) invalid=invalid .OR. value>hi
IF(invalid) CALL fail(path,key,line_of(a,key),rule//' (value='//int_text(value)//')')
END SUBROUTINE check_integer_range

! Check decoded values in original input order.
! Always test finiteness before comparisons, including in inactive schemes.
SUBROUTINE check_values(path,a,key,values,rule,lo,hi,open_lo,open_hi,axis,enabled,missing)
CHARACTER(LEN=*),INTENT(IN)::path,key
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
REAL,INTENT(IN)::values(:)
CHARACTER(LEN=*),INTENT(IN),OPTIONAL::rule,axis
REAL,INTENT(IN),OPTIONAL::lo,hi,missing
LOGICAL,INTENT(IN),OPTIONAL::open_lo,open_hi,enabled
LOGICAL::strict_lo,strict_hi,active,finite,invalid
CHARACTER(LEN=:),ALLOCATABLE::detail,location
INTEGER::i
strict_lo=.FALSE.
strict_hi=.FALSE.
active=.TRUE.
IF(PRESENT(open_lo)) strict_lo=open_lo
IF(PRESENT(open_hi)) strict_hi=open_hi
IF(PRESENT(enabled)) active=enabled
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
  detail='expected a finite value'
  IF(active .AND. PRESENT(rule)) detail=rule
  IF(.NOT.finite) detail=detail//' (non-finite input)'
  location='cell'
  IF(PRESENT(axis)) location=axis
  IF(location/='') location=', '//location//'='//int_text(i)
  IF(SIZE(a)==1) THEN
    IF(a(1)%profile_cell>0) location=location//', cell='//int_text(a(1)%profile_cell)
  END IF
  CALL fail(path,key,line_of(a,key,i),detail//' (value='//real_text(values(i))//location//')')
END DO
END SUBROUTINE check_values

SUBROUTINE check_timestep(path,o,dt)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),INTENT(IN)::o(:)
REAL,INTENT(IN)::dt
CALL check_values(path,o,'dt',[dt],'must be finite and positive',0.,open_lo=.TRUE.,axis='')
END SUBROUTINE check_timestep

SUBROUTINE check_roughness_scalar(path,a,road,roof,snow)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
REAL,INTENT(IN)::road,roof,snow
CALL check_roughness_cells(path,a,[road],[roof],[snow],axis='')
END SUBROUTINE check_roughness_scalar

SUBROUTINE check_roughness_cells(path,a,road,roof,snow,axis)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
REAL,INTENT(IN)::road(:),roof(:),snow(:)
CHARACTER(LEN=*),INTENT(IN),OPTIONAL::axis
CHARACTER(LEN=*),PARAMETER::rule='expected a finite positive roughness in m'
CALL check_values(path,a,'urb_z0_rd',road,rule,0.,open_lo=.TRUE.,axis=axis)
CALL check_values(path,a,'urb_z0_rf',roof,rule,0.,open_lo=.TRUE.,axis=axis)
CALL check_values(path,a,'urb_z0_snow',snow,rule,0.,open_lo=.TRUE.,axis=axis)
END SUBROUTINE check_roughness_cells

SUBROUTINE check_cell_count(a,path,nvec)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
CHARACTER(LEN=*),INTENT(IN)::path
INTEGER,INTENT(IN)::nvec
CHARACTER(LEN=:),ALLOCATABLE::key
key=TRIM(a%name)
IF(a%cell_list) THEN
  IF(a%count/=nvec) CALL fail(path,key,a%line,'received '//int_text(a%count)//' values. Expected exactly '// &
    int_text(nvec)//' values in '//key//'(:). Use '//key//' = ... for a common value or profile.')
ELSE IF(a%count/=1) THEN
  CALL fail(path,key,a%line,'multiple values require '//key//'(:) for cell-dependent input')
END IF
END SUBROUTINE check_cell_count

SUBROUTINE read_profile_values(a,path,profile,undef)
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
CHARACTER(LEN=*),INTENT(IN)::path
REAL,INTENT(OUT)::profile(:)
REAL,INTENT(IN)::undef
INTEGER::i
CHARACTER(LEN=:),ALLOCATABLE::rule,axis,detail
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
CALL check_values(path,[a],a%name,profile,rule,0.,open_lo=.TRUE.,axis=axis)
IF(INDEX(a%name,'urb_d_')==1) THEN
  DO i=1,SIZE(profile)
    IF(profile(i)/=undef) CYCLE
    detail='reserved XUNDEF at '//axis//'='//int_text(i)
    IF(a%profile_cell>0) detail=detail//', cell='//int_text(a%profile_cell)
    CALL fail(path,a%name,a%tokens(MIN(i,a%count))%line,detail)
  END DO
END IF
END SUBROUTINE read_profile_values

SUBROUTINE resolve_emissivity(path,a,surface,emis,alb,default_alb)
CHARACTER(LEN=*),INTENT(IN)::path,surface
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
REAL,INTENT(INOUT)::emis(:),alb(:)
REAL,INTENT(IN)::default_alb
CHARACTER(LEN=:),ALLOCATABLE::emis_key,alb_key
INTEGER::emis_line,alb_line
emis_key='urb_emis_'//surface
alb_key='urb_alb_'//surface//'_th'
emis_line=line_of(a,emis_key)
alb_line=line_of(a,alb_key)
IF(emis_line>0 .AND. alb_line>0) &
  CALL fail(path,emis_key,emis_line,'both emissivity and thermal albedo supplied ('//alb_key//')')
IF(emis_line>0) THEN
  CALL check_values(path,a,emis_key,emis,'expected 0 < emissivity <= 1',0.,1.,open_lo=.TRUE.)
  alb=1.-emis
ELSE IF(alb_line>0) THEN
  CALL check_values(path,a,alb_key,alb,'expected 0 <= thermal albedo < 1',0.,1.,open_hi=.TRUE.)
  emis=1.-alb
ELSE
  alb=default_alb
  emis=1.-default_alb
END IF
END SUBROUTINE resolve_emissivity

SUBROUTINE check_surface(path,a,surface,solar,emis,thermal,default_alb)
CHARACTER(LEN=*),INTENT(IN)::path,surface
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
REAL,INTENT(IN)::solar(:),default_alb
REAL,INTENT(INOUT)::emis(:),thermal(:)
CALL check_values(path,a,'urb_alb_'//surface//'_so',solar,'expected 0..1',0.,1.)
CALL resolve_emissivity(path,a,surface,emis,thermal,default_alb)
END SUBROUTINE check_surface

SUBROUTINE check_vegetation(path,a,surface,z0,alb,emis,ratio,undef,humidity)
CHARACTER(LEN=*),INTENT(IN)::path,surface
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
REAL,INTENT(IN)::z0(:),alb(:),emis(:)
REAL,OPTIONAL,INTENT(IN)::ratio(:),undef,humidity
CHARACTER(LEN=:),ALLOCATABLE::z0_rule,ratio_rule
z0_rule='expected a finite positive roughness in m'
ratio_rule='expected a finite ratio >= 1'
IF(PRESENT(undef)) THEN
  z0_rule=z0_rule//' below XUNDEF'
  ratio_rule=ratio_rule//' below XUNDEF'
END IF
CALL check_values(path,a,'urb_z0_'//surface,z0,z0_rule,0.,undef,open_lo=.TRUE.,open_hi=.TRUE.)
CALL check_values(path,a,'urb_alb_'//surface,alb,'expected 0 <= albedo < 1',0.,1.,open_hi=.TRUE.)
CALL check_values(path,a,'urb_emis_'//surface,emis,'expected 0 < emissivity <= 1',0.,1.,open_lo=.TRUE.)
IF(PRESENT(ratio)) CALL check_values(path,a,'urb_z0_o_z0h_'//surface,ratio,ratio_rule,1.,undef,open_hi=.TRUE.)
IF(PRESENT(humidity)) CALL check_values(path,a,'proxy_phu_'//surface,[humidity], &
  'expected 0 < humidity <= 1',0.,1.,open_lo=.TRUE.,axis='')
END SUBROUTINE check_vegetation

SUBROUTINE check_geometry(path,a,o,height,hw,bld,garden,greenroof,panel,glazing,lgarden,lgreenroof,lpanel,bem)
CHARACTER(LEN=*),INTENT(IN)::path,bem
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:),o(:)
REAL,INTENT(IN)::height(:),hw(:),bld(:),garden(:),greenroof(:),panel(:),glazing(:)
LOGICAL,INTENT(IN)::lgarden,lgreenroof,lpanel
CHARACTER(LEN=16)::key
INTEGER::i
CALL check_values(path,a,'urb_h_bld',height,'urban geometry requires positive height',0.,open_lo=.TRUE.)
CALL check_values(path,a,'urb_h2w',hw,'urban geometry requires positive H/W',0.,open_lo=.TRUE.)
CALL check_values(path,a,'urb_fr_bld',bld,'expected 0 < fraction < 1',0.,1.,.TRUE.,.TRUE.)
CALL fraction('fr_garden',garden,lgarden,'teb_lgarden')
CALL fraction('teb_frac_gr',greenroof,lgreenroof,'teb_lgreenroof')
CALL fraction('teb_fr_panel',panel,lpanel,'teb_lsolar_panel')
CALL fraction('teb_frac_gz',glazing,bem=='BEM','teb_ctype_bem')
DO i=1,SIZE(bld)
  IF(bld(i)+garden(i)>=1.) THEN
    key='urb_fr_bld'
    IF(line_of(a,'fr_garden')>line_of(a,'urb_fr_bld')) key='fr_garden'
    CALL fail(path,key,line_of(a,key), &
      'expected urb_fr_bld + fr_garden < 1 (urb_fr_bld='//real_text(bld(i))// &
      ', fr_garden='//real_text(garden(i))//', cell='//int_text(i)//')')
  END IF
END DO
CONTAINS
SUBROUTINE fraction(key,values,enabled,option)
CHARACTER(LEN=*),INTENT(IN)::key,option
REAL,INTENT(IN)::values(:)
LOGICAL,INTENT(IN)::enabled
INTEGER::k
CALL check_values(path,a,key,values,'expected 0..1',0.,1.)
IF(enabled) RETURN
DO k=1,SIZE(values)
  IF(values(k)==0.) CYCLE
  IF(supplied(a,key)) THEN
    CALL fail(path,key,line_of(a,key),'expected zero with current &tebopts '//option// &
      ' (value='//real_text(values(k))//', cell='//int_text(k)//')')
  ELSE
    CALL fail(path,option,line_of(o,option),'requires &tebparams '//key//'=0 (default='//real_text(values(k))//')')
  END IF
END DO
END SUBROUTINE fraction
END SUBROUTINE check_geometry

SUBROUTINE check_town_lengths(path,o,cell,height,z0,zd)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),INTENT(IN)::o(:)
INTEGER,INTENT(IN)::cell
REAL,INTENT(IN)::height,z0,zd
CHARACTER(LEN=*),PARAMETER::rough='teb_ctype_z0_town',disp='teb_ctype_zd_town'
CHARACTER(LEN=:),ALLOCATABLE::detail,key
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
  IF(.NOT.supplied(o,disp)) key=rough
  detail=rough//' and '//disp//' require H - zd - z0 > SPACING(H)'
ELSE
  RETURN
END IF
CALL fail(path,key,line_of(o,key),detail//' (H='//real_text(height)//', z0='//real_text(z0)// &
  ', zd='//real_text(zd)//' m, cell='//int_text(cell)//')')
END SUBROUTINE check_town_lengths

SUBROUTINE check_building(path,a,bem,ac,cool,heat,residential,inf,vent,cop,capacity,flow,heating)
CHARACTER(LEN=*),INTENT(IN)::path,bem,cool,heat
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
LOGICAL,INTENT(IN)::ac
REAL,INTENT(IN)::residential(:),inf(:),vent(:),cop(:),capacity(:),flow(:),heating(:)
LOGICAL::active
active=bem=='BEM'
CALL check_values(path,a,'teb_zresidential',residential,'expected 0..1',0.,1.)
CALL check_values(path,a,'teb_bem_inf',inf,'expected >= 0 for BEM',0.,enabled=active)
CALL check_values(path,a,'teb_bem_vent',vent,'expected >= 0 for BEM',0.,enabled=active)
CALL check_values(path,a,'teb_bem_cop',cop,'expected > 0 for BEM cooling',0.,open_lo=.TRUE.,enabled=active.AND.ac)
CALL check_values(path,a,'teb_cap_sys_rat',capacity, &
  'expected > 0 for DXCOIL',0.,open_lo=.TRUE.,enabled=active.AND.ac.AND.cool=='DXCOIL')
! Mixing and heating use the air flow even when cooling is disabled.
CALL check_values(path,a,'teb_m_sys_rat',flow,'expected > 0 for BEM',0.,open_lo=.TRUE.,enabled=active)
CALL check_values(path,a,'teb_cap_sys_heat',heating,'expected >= 0 for FINCAP',0.,enabled=active.AND.heat=='FINCAP')
END SUBROUTINE check_building

SUBROUTINE check_irrigation(path,a,active,start_m,end_m,start_h,end_h,amount)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
LOGICAL,INTENT(IN)::active
REAL,INTENT(IN)::start_m(:),end_m(:),start_h(:),end_h(:),amount(:)
CALL check_values(path,a,'teb_rd_irrig_start_m',start_m,'expected 1..12',1.,12.,enabled=active)
CALL check_values(path,a,'teb_rd_irrig_end_m',end_m,'expected 1..12',1.,12.,enabled=active)
CALL check_values(path,a,'teb_rd_irrig_start_h',start_h,'expected 0..24',0.,24.,enabled=active)
CALL check_values(path,a,'teb_rd_irrig_end_h',end_h,'expected 0..24',0.,24.,enabled=active)
CALL check_values(path,a,'teb_rd_irrig_sum',amount,'expected >= 0',0.,enabled=active)
END SUBROUTINE check_irrigation

SUBROUTINE check_initial_state(path,a,ti,qi,tcool,undef,default_ti)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(NML_ASSIGNMENT),INTENT(IN)::a(:)
REAL,INTENT(INOUT)::ti(:)
REAL,INTENT(IN)::qi(:),tcool(:),undef
LOGICAL,OPTIONAL,INTENT(OUT)::default_ti
INTEGER::i
CALL check_values(path,a,'teb_tcool_target',tcool)
CALL check_values(path,a,'teb_ti_bld_init',ti,'expected 150..350 K',150.,350.,missing=undef)
IF(PRESENT(default_ti)) default_ti=ANY(ti==undef)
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
CHARACTER(LEN=*),INTENT(IN)::path
REAL,INTENT(IN)::qi(:)
INTEGER,INTENT(IN),OPTIONAL::ids(:)
INTEGER::i,cell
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

FUNCTION assignment_text(group,a) RESULT(text)
CHARACTER(LEN=*),INTENT(IN)::group
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
CHARACTER(LEN=:),ALLOCATABLE::text
text='&'//group//ACHAR(10)//TRIM(a%name)//a%subscript//'='//a%value//ACHAR(10)//'/'//ACHAR(10)
END FUNCTION assignment_text

SUBROUTINE check_forcing_value(a,path)
! Keep the native single-element array subscripts and path handling. For
! numeric assignments accept one literal, optionally prefixed with 1*.
TYPE(NML_ASSIGNMENT), INTENT(IN) :: a
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(NML_ASSIGNMENT) :: scalar
INTEGER :: p,line,n,number
REAL :: x

IF (a%name=='forcing_path') RETURN
scalar%name=a%name
p=1
line=a%value_line
ASSOCIATE (rhs=>a%value)
  n=LEN(rhs)
  CALL skip_space(rhs,p,line)
  IF (p<n) THEN
    IF (rhs(p:p+1)=='1*') p=p+2
  END IF
  IF (p>n) CALL fail(path,a%name,line,'missing numeric value (input='//TRIM(rhs)//')')
  IF (INDEX(' ,!'//ACHAR(9)//ACHAR(10)//ACHAR(13),rhs(p:p))>0) &
    CALL fail(path,a%name,line,'missing numeric value (input='//TRIM(rhs)//')')
  scalar%value_line=line
  scalar%value=get_value(rhs,p,line,path,a%name)
  CALL skip_space(rhs,p,line)
  IF (p<=n) THEN
    IF (rhs(p:p)==',') p=p+1
    CALL skip_space(rhs,p,line)
  END IF
  IF (p<=n) CALL fail(path,a%name,line,'expected one numeric value (input='//TRIM(rhs)//')')
END ASSOCIATE
IF (ANY(a%name==forcing_integers)) THEN
  CALL read_scalar(scalar,path,number)
ELSE
  CALL read_scalar(scalar,path,x)
END IF
END SUBROUTINE check_forcing_value

SUBROUTINE read_forcing_namelist(path,reference,forcing)
CHARACTER(LEN=*),INTENT(IN)::path
LOGICAL,INTENT(IN)::reference
TYPE(FORCING_NAMELIST),INTENT(OUT)::forcing
TYPE(NML_ASSIGNMENT),ALLOCATABLE::a(:)
CHARACTER(LEN=:),ALLOCATABLE::text,body,forcing_path
CHARACTER(LEN=512)::message
REAL::lon_teb(1),lat_teb(1),hlev_teb(1),forc_step
INTEGER::teb_year,teb_month,teb_day,teb_hour,teb_min,nsteps,j,rc,path_limit,last_day
LOGICAL::found
NAMELIST /tebforcing/ forcing_path,lon_teb,lat_teb,hlev_teb,teb_year,teb_month,teb_day,teb_hour,teb_min, &
  nsteps,forc_step

CALL read_text(path,text)
CALL scan_group(text,'tebforcing',a,found,path,reference)
IF(.NOT.found) CALL fail(path,'&tebforcing',0,'missing namelist group')
CALL check_items(a,path,'tebforcing',reference)
DO j=1,SIZE(forcing_required)
  IF(.NOT.supplied(a,forcing_required(j))) &
    CALL fail(path,forcing_required(j),0,'required in &tebforcing')
END DO

ALLOCATE(CHARACTER(LEN=LEN(text))::forcing_path)
forcing_path(:)=' '
lon_teb=1.3
lat_teb=43.484
hlev_teb=28.
teb_year=0
teb_month=0
teb_day=0
teb_hour=-1
teb_min=-1
nsteps=0
forc_step=0.
path_limit=MERGE(100,512,reference)

DO j=1,SIZE(a)
  CALL check_forcing_value(a(j),path)
  body=assignment_text('tebforcing',a(j))
  READ(body,NML=tebforcing,IOSTAT=rc,IOMSG=message)
  IF(rc/=0) CALL fail_read(path,a(j),message)
END DO
IF(LEN_TRIM(forcing_path)==0) CALL fail(path,'forcing_path',line_of(a,'forcing_path'),'expected a nonempty path')
IF(LEN_TRIM(forcing_path)>path_limit) CALL fail(path,'forcing_path',line_of(a,'forcing_path'),'path is too long')
IF(reference) THEN
  CALL check_integer_range(path,a,'teb_year',teb_year,1900,'expected 1900..2200',2200)
ELSE
  CALL check_integer_range(path,a,'teb_year',teb_year,1,'expected a positive year')
END IF
CALL check_integer_range(path,a,'teb_month',teb_month,1,'expected 1..12',12)
last_day=days_in_month(teb_year,teb_month)
CALL check_integer_range(path,a,'teb_day',teb_day,1,'invalid day of forcing month, expected 1..'//int_text(last_day),last_day)
CALL check_integer_range(path,a,'teb_hour',teb_hour,0,'expected 0..23',23)
CALL check_integer_range(path,a,'teb_min',teb_min,0,'expected 0..59',59)
CALL check_integer_range(path,a,'nsteps',nsteps,2,'expected at least two forcing records')
CALL check_values(path,a,'lon_teb',lon_teb,'expected -360..360 degrees',-360.,360.,axis='')
CALL check_values(path,a,'lat_teb',lat_teb,'expected -90..90 degrees',-90.,90.,axis='')
CALL check_values(path,a,'hlev_teb',hlev_teb,'expected a finite positive value',0.,open_lo=.TRUE.,axis='')
CALL check_values(path,a,'forc_step',[forc_step],'expected a finite positive value',0.,open_lo=.TRUE.,axis='')

forcing%path=TRIM(forcing_path)
forcing%lon=lon_teb(1)
forcing%lat=lat_teb(1)
forcing%height=hlev_teb(1)
forcing%year=teb_year
forcing%month=teb_month
forcing%day=teb_day
forcing%hour=teb_hour
forcing%minute=teb_min
forcing%nsteps=nsteps
forcing%step=forc_step
forcing%step_line=line_of(a,'forc_step')
END SUBROUTINE read_forcing_namelist

INTEGER FUNCTION forcing_cadence(path,forcing,dt) RESULT(cadence)
CHARACTER(LEN=*),INTENT(IN)::path
TYPE(FORCING_NAMELIST),INTENT(IN)::forcing
REAL,INTENT(IN)::dt
! Both drivers check dt in &tebopts before evaluating the cadence.
IF(dt<=forcing%step/REAL(HUGE(cadence))) CALL invalid('forcing cadence exceeds integer range')
IF(MOD(forcing%step,dt)/=0.) CALL invalid('forcing step must be divisible by dt')
cadence=NINT(forcing%step/dt)
IF(cadence<1 .OR. INT(forcing%nsteps-1,INT64)*cadence>HUGE(cadence)) &
  CALL invalid('invalid forcing cadence or total model step count')
! Check before converting the total duration to integer seconds and days.
! Leave room for the start time to carry over into the next day.
IF(forcing%step>=86400.*REAL(HUGE(cadence))/REAL(forcing%nsteps-1)) &
  CALL invalid('forcing duration exceeds integer day range')
CONTAINS
SUBROUTINE invalid(reason)
CHARACTER(LEN=*),INTENT(IN)::reason
CALL fail(path,'forc_step',forcing%step_line,reason//' (forc_step='//real_text(forcing%step)// &
  ', dt='//real_text(dt)//', nsteps='//int_text(forcing%nsteps)//')')
END SUBROUTINE invalid
END FUNCTION forcing_cadence

PURE INTEGER FUNCTION days_in_month(year,month) RESULT(days)
INTEGER,INTENT(IN)::year,month
INTEGER,PARAMETER::lengths(12)=[31,28,31,30,31,30,31,31,30,31,30,31]
days=lengths(month)
IF(month==2 .AND. MOD(year,4)==0) THEN
  IF(MOD(year,100)/=0 .OR. MOD(year,400)==0) days=29
END IF
END FUNCTION days_in_month

SUBROUTINE fail_read(path,a,message)
CHARACTER(LEN=*),INTENT(IN)::path,message
TYPE(NML_ASSIGNMENT),INTENT(IN)::a
INTEGER :: line
line=a%line
IF (ANY(a%name==options)) line=a%value_line
CALL fail(path,a%name,line,TRIM(message)//' (input='//TRIM(a%value)//')')
END SUBROUTINE fail_read

SUBROUTINE fail(path,item,line,message)
CHARACTER(LEN=*),INTENT(IN)::path,item,message
INTEGER,INTENT(IN)::line
CHARACTER(LEN=:),ALLOCATABLE::group
group=''
IF(ANY(options==item)) group='&tebopts '
IF(ANY(parameters==item)) group='&tebparams '
IF(ANY(forcing_items==item)) group='&tebforcing '
WRITE(*,'(A,A,A,I0,A,A,A,A,A)') 'ERROR namelist ',TRIM(path),':',line,': ',group,TRIM(item),': ',TRIM(message)
ERROR STOP 1
END SUBROUTINE
END MODULE TEB_NAMELIST_IO
