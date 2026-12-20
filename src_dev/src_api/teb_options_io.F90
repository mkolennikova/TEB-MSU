!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- OpenAI Codex
!!        Read and resolve shared TEB and BEM options in the library.
!!        Decode scalar assignments directly into the initialized options.
!!        Resolve neutral lengths and heat roughness before the first step.
!-------------------------------------------------------------------------------
MODULE TEB_OPTIONS_IO
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, &
                           check_string_length, check_enum, fail, fail_read, check_values
USE MODD_TEB_OPTION_n, ONLY: TEB_OPTIONS_t, TEB_OPTIONS_INIT, TEB_Z0H_RULE_t, TEB_PARSE_Z0H, &
                             TEB_TOWN_LENGTH_RULE_t, TEB_PARSE_TOWN_LENGTH, TEB_PARSE_TOWN_DYNCORR, &
                             CTEB_Z0_TOWN_DEFAULT, CTEB_ZD_TOWN_DEFAULT, CTEB_Z0H_DEFAULT, CTEB_Z0H_VEG_DEFAULT
USE MODD_BEM_OPTION_n, ONLY: BEM_OPTIONS_t, BEM_OPTIONS_INIT
IMPLICIT NONE
PRIVATE
PUBLIC :: teb_read_options, teb_parse_options
PUBLIC :: TEB_OPTIONS_FROM_ITEMS, get_option

INTERFACE get_option
  MODULE PROCEDURE get_integer, get_real, get_logical, get_character
END INTERFACE get_option

CONTAINS

!> Read shared physics options from a parameter file.
SUBROUTINE teb_read_options(path, topts, bopts)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
CHARACTER(LEN=:), ALLOCATABLE :: text

CALL read_text(path,text)
CALL teb_parse_options(text,topts,bopts,path)
END SUBROUTINE teb_read_options

!> Parse text containing the &tebopts group, with an optional diagnostic label.
SUBROUTINE teb_parse_options(text, topts, bopts, source)
CHARACTER(LEN=*), INTENT(IN) :: text
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: source
CHARACTER(LEN=:), ALLOCATABLE :: path
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: items(:)
LOGICAL :: found

path='<tebopts text>'
IF (PRESENT(source)) path=source
CALL scan_group(text,'tebopts',items,found,path,.FALSE.)
CALL TEB_OPTIONS_FROM_ITEMS(path,items,topts,bopts)
END SUBROUTINE teb_parse_options

!> A missing scalar leaves the initialized destination unchanged.
INTEGER FUNCTION option_index(o,key) RESULT(idx)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: key
INTEGER :: j

idx=0
DO j=1,SIZE(o)
  IF (o(j)%name==key) THEN
    idx=j
    RETURN
  END IF
END DO
END FUNCTION option_index

SUBROUTINE get_integer(o,path,key,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
INTEGER, INTENT(INOUT) :: value
INTEGER :: j,rc

j=option_index(o,key)
IF (j==0) RETURN
READ(o(j)%value,*,IOSTAT=rc) value
IF (rc/=0) CALL fail_read(path,o(j),'expected an integer')
END SUBROUTINE get_integer

SUBROUTINE get_real(o,path,key,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
REAL, INTENT(INOUT) :: value
INTEGER :: j,rc

j=option_index(o,key)
IF (j==0) RETURN
READ(o(j)%value,*,IOSTAT=rc) value
IF (rc/=0) CALL fail_read(path,o(j),'expected a real number')
END SUBROUTINE get_real

SUBROUTINE get_logical(o,path,key,value)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
LOGICAL, INTENT(INOUT) :: value
INTEGER :: j,rc

j=option_index(o,key)
IF (j==0) RETURN
READ(o(j)%value,*,IOSTAT=rc) value
IF (rc/=0) CALL fail_read(path,o(j),'expected a logical value')
END SUBROUTINE get_logical

SUBROUTINE get_character(o,path,key,value,line)
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
CHARACTER(LEN=*), INTENT(IN) :: path,key
CHARACTER(LEN=*), INTENT(INOUT) :: value
INTEGER, OPTIONAL, INTENT(OUT) :: line
INTEGER :: j,rc

IF (PRESENT(line)) line=0
j=option_index(o,key)
IF (j==0) RETURN
IF (PRESENT(line)) line=o(j)%line
CALL check_string_length(o(j),path,LEN(value))
ASSOCIATE (token=>o(j)%value)
  IF (token(1:1)=="'" .OR. token(1:1)=='"') THEN
    READ(token,*,IOSTAT=rc) value
    IF (rc/=0) CALL fail_read(path,o(j),'invalid quoted value')
  ELSE
    ! Preserve the spelling of bare numbers, including an exponent or
    ! a height suffix. Named schemes require quotes as in NAMELIST input.
    value=token
    IF (INDEX('0123456789+-.',token(1:1))==0) CALL fail_read(path,o(j),'expected a quoted string')
  END IF
END ASSOCIATE
CALL check_enum(o(j),path,value)
END SUBROUTINE get_character

!> Shared input has already been scanned by the offline host or text API.
!! Preserve the original length and ratio spellings only for offline I/O.
SUBROUTINE TEB_OPTIONS_FROM_ITEMS(path,o,topts,bopts,z0h_specs,town_specs)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: z0h_specs(5),town_specs(2)
CHARACTER(LEN=16) :: heat(5),town(2)

CALL check_items(o,path,'tebopts',.FALSE.)
CALL TEB_OPTIONS_INIT(TOPTS)
CALL BEM_OPTIONS_INIT(BOPTS)

CALL get_option(o,path,'teb_ctype_bem',        TOPTS%CBEM)
CALL get_option(o,path,'teb_lgarden',          TOPTS%LGARDEN)
CALL get_option(o,path,'teb_ctype_garden',     TOPTS%CTYPE_GARDEN)
CALL get_option(o,path,'teb_lgreenroof',       TOPTS%LGREENROOF)
CALL get_option(o,path,'teb_ctype_greenroof',  TOPTS%CTYPE_GREENROOF)
TOPTS%LGREENROOF_EXT=TOPTS%CTYPE_GREENROOF=='EXT' .OR. TOPTS%CTYPE_GREENROOF=='EXT_NEU'
CALL get_option(o,path,'teb_hroad_dir',        TOPTS%CROAD_DIR)
CALL get_option(o,path,'teb_wall_opt',         TOPTS%CWALL_OPT)
CALL get_option(o,path,'teb_ctype_wind',       TOPTS%CTYPE_WIND)
CALL get_option(o,path,'teb_lsolar_panel',     TOPTS%LSOLAR_PANEL)
CALL get_option(o,path,'teb_lroad_irrig',      TOPTS%LROAD_IRRIG)
CALL get_option(o,path,'teb_snow_check',       TOPTS%LSNOW_CHECK)
CALL get_option(o,path,'teb_lcbs_scheme',      TOPTS%LCBS_SCHEME)
CALL get_option(o,path,'teb_cbs_hw_thresh',    TOPTS%XTAU_HW_THRESH)
CALL get_option(o,path,'teb_cbs_hw_width',     TOPTS%XTAU_HW_WIDTH)
CALL check_values(path,o,'teb_cbs_hw_thresh',[TOPTS%XTAU_HW_THRESH],axis='')
CALL check_values(path,o,'teb_cbs_hw_width',[TOPTS%XTAU_HW_WIDTH],axis='')
CALL get_option(o,path,'teb_ctype_exch_rd',    TOPTS%CEXCH_ROAD)
CALL get_option(o,path,'teb_ctype_exch_rf',    TOPTS%CEXCH_ROOF)
CALL get_option(o,path,'teb_ctype_exch_canyon',TOPTS%CEXCH_CANYON)

CALL get_option(o,path,'teb_ctype_bem_cool',BOPTS%CCOOL_COIL)
CALL get_option(o,path,'teb_ctype_bem_heat',BOPTS%CHEAT_COIL)
CALL get_option(o,path,'teb_lbem_ac',       BOPTS%LBEM_AC)
CALL get_option(o,path,'teb_ctype_natvent', BOPTS%CNATVENT)
CALL get_option(o,path,'teb_lshade',        BOPTS%LSHADE)

town=[CHARACTER(LEN=16) :: CTEB_Z0_TOWN_DEFAULT,CTEB_ZD_TOWN_DEFAULT]
CALL read_town_rule('teb_ctype_z0_town',town(1),TOPTS%TZ0_TOWN)
CALL read_town_rule('teb_ctype_zd_town',town(2),TOPTS%TZD_TOWN)
CALL read_correction('teb_ctype_z0_town_dyncorr',TOPTS%CTYPE_Z0_TOWN_DYNCORR)
CALL read_correction('teb_ctype_zd_town_dyncorr',TOPTS%CTYPE_ZD_TOWN_DYNCORR)

! Resolve EXTERNAL only after reading both surface switches and models.
heat(1:3)=CTEB_Z0H_DEFAULT
heat(4:5)=CTEB_Z0H_VEG_DEFAULT
CALL read_z0h_rule('teb_ctype_z0_o_z0h_rd',heat(1),TOPTS%TZ0H_ROAD)
CALL read_z0h_rule('teb_ctype_z0_o_z0h_rf',heat(2),TOPTS%TZ0H_ROOF)
CALL read_z0h_rule('teb_ctype_z0_o_z0h_town',heat(3),TOPTS%TZ0H_TOWN)
CALL read_z0h_rule('teb_ctype_z0_o_z0h_gdn',heat(4),TOPTS%TZ0H_GARDEN,TOPTS%CTYPE_GARDEN,TOPTS%LGARDEN)
CALL read_z0h_rule('teb_ctype_z0_o_z0h_grf',heat(5),TOPTS%TZ0H_GREENROOF,TOPTS%CTYPE_GREENROOF,TOPTS%LGREENROOF)
IF (PRESENT(z0h_specs)) z0h_specs=heat
IF (PRESENT(town_specs)) town_specs=town

CONTAINS

  SUBROUTINE read_town_rule(key,spec,rule)
  CHARACTER(LEN=*), INTENT(IN) :: key
  CHARACTER(LEN=*), INTENT(INOUT) :: spec
  TYPE(TEB_TOWN_LENGTH_RULE_t), INTENT(INOUT) :: rule
  LOGICAL :: valid
  INTEGER :: line

  CALL get_option(o,path,key,spec,line)
  IF (line==0) RETURN
  CALL TEB_PARSE_TOWN_LENGTH(spec,rule,valid)
  IF (.NOT. valid) CALL fail(path,key,line, &
    'expected a length, fraction of H, H/n, MAC1998 or MAC1998SQ, got '//TRIM(spec))
  END SUBROUTINE read_town_rule

  SUBROUTINE read_correction(key,mode)
  CHARACTER(LEN=*), INTENT(IN) :: key
  CHARACTER(LEN=*), INTENT(INOUT) :: mode
  CHARACTER(LEN=16) :: spec
  LOGICAL :: valid
  INTEGER :: line

  CALL get_option(o,path,key,spec,line)
  IF (line==0) RETURN
  CALL TEB_PARSE_TOWN_DYNCORR(spec,mode,valid)
  IF (.NOT. valid) CALL fail(path,key,line,'expected OFF or ZIL2008')
  END SUBROUTINE read_correction

  SUBROUTINE read_z0h_rule(key,spec,rule,model,enabled)
  CHARACTER(LEN=*), INTENT(IN) :: key
  CHARACTER(LEN=*), INTENT(INOUT) :: spec
  TYPE(TEB_Z0H_RULE_t), INTENT(INOUT) :: rule
  CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: model
  LOGICAL, OPTIONAL, INTENT(IN) :: enabled
  LOGICAL :: valid
  INTEGER :: line

  CALL get_option(o,path,key,spec,line)
  IF (line==0) RETURN
  CALL TEB_PARSE_Z0H(spec,rule,valid,model,enabled)
  IF (valid) RETURN
  IF (PRESENT(model)) THEN
    CALL fail(path,key,line, &
      'expected a finite ratio >= 1 below XUNDEF or EXTERNAL for an enabled EXT or EXT_NEU surface, got '//TRIM(spec))
  ELSE
    CALL fail(path,key,line,'expected a finite ratio >= 1, KANDA07 or BRUT82, got '//TRIM(spec))
  END IF
  END SUBROUTINE read_z0h_rule

END SUBROUTINE TEB_OPTIONS_FROM_ITEMS

END MODULE TEB_OPTIONS_IO
