!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Read and resolve shared TEB and BEM options in the library.
!!        Decode scalar assignments directly into the initialized options.
!!        Resolve neutral lengths and heat roughness before the first step.
!!        Read scalar physics options through the common option reader.
!!        Read layer counts and a separate CSV selection for the host.
!!        Set ratio defaults from each vegetation switch and scheme.
!-------------------------------------------------------------------------------
MODULE TEB_OPTIONS_IO
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, &
                           get_option, fail, check_values, check_integer_range, TEB_LOG_OPTIONS_t, read_log_options
USE MODD_TEB_OPTION_n, ONLY: TEB_EXTERNAL_SURFACE, TEB_OPTIONS_t, TEB_OPTIONS_INIT, TEB_Z0H_RULE_t, TEB_PARSE_Z0H, &
                             TEB_TOWN_LENGTH_RULE_t, TEB_PARSE_TOWN_LENGTH, TEB_PARSE_TOWN_DYNCORR, &
                             CTEB_Z0_TOWN_DEFAULT, CTEB_ZD_TOWN_DEFAULT, CTEB_Z0H_DEFAULT, CTEB_Z0H_VEG_DEFAULT
USE MODD_BEM_OPTION_n, ONLY: BEM_OPTIONS_t, BEM_OPTIONS_INIT
IMPLICIT NONE
PRIVATE
PUBLIC :: teb_read_options, teb_parse_options
PUBLIC :: TEB_OPTIONS_FROM_ITEMS, TEB_LOG_OPTIONS_t, TEB_LOG_SELECT

CONTAINS

!> Read shared options from a parameter file.
SUBROUTINE teb_read_options(path, topts, bopts, logopts)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
TYPE(TEB_LOG_OPTIONS_t), OPTIONAL, INTENT(OUT) :: logopts ! Validate and discard CSV settings if omitted
CHARACTER(LEN=:), ALLOCATABLE :: text

CALL read_text(path,text)
CALL teb_parse_options(text,topts,bopts,path,logopts)
END SUBROUTINE teb_read_options

!> Parse text containing the &tebopts group, with an optional diagnostic label.
SUBROUTINE teb_parse_options(text, topts, bopts, source, logopts)
CHARACTER(LEN=*), INTENT(IN) :: text
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
TYPE(TEB_LOG_OPTIONS_t), OPTIONAL, INTENT(OUT) :: logopts ! Validate and discard CSV settings if omitted
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: source
CHARACTER(LEN=:), ALLOCATABLE :: path
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: items(:)
LOGICAL :: found

path='<tebopts text>'
IF (PRESENT(source)) path=source
CALL scan_group(text,'tebopts',items,found,path,.FALSE.)
CALL TEB_OPTIONS_FROM_ITEMS(path,items,topts,bopts,logopts=logopts)
END SUBROUTINE teb_parse_options

!> Shared input has already been scanned by the offline host or text API.
!! Preserve the original length and ratio spellings only for offline I/O.
SUBROUTINE TEB_OPTIONS_FROM_ITEMS(path,o,topts,bopts,z0h_specs,town_specs,logopts)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
TYPE(TEB_LOG_OPTIONS_t), OPTIONAL, INTENT(OUT) :: logopts ! Validate and discard CSV settings if omitted
CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: z0h_specs(5),town_specs(2)
CHARACTER(LEN=16) :: heat(5),town(2)
TYPE(TEB_LOG_OPTIONS_t) :: unused_log ! Maintain validation for callers requesting physics only

CALL check_items(o,path,'tebopts',.FALSE.)
CALL TEB_OPTIONS_INIT(TOPTS)
CALL BEM_OPTIONS_INIT(BOPTS)
IF (PRESENT(logopts)) THEN
  CALL read_log_options(o,path,logopts)
ELSE
  CALL read_log_options(o,path,unused_log)
END IF

CALL get_option(o,path,'teb_nroof_layer', TOPTS%NROOF_LAYER)
CALL get_option(o,path,'teb_nroad_layer', TOPTS%NROAD_LAYER)
CALL get_option(o,path,'teb_nwall_layer', TOPTS%NWALL_LAYER)
CALL get_option(o,path,'teb_nfloor_layer',TOPTS%NFLOOR_LAYER)
CALL check_integer_range(path,o,'teb_nroof_layer', TOPTS%NROOF_LAYER,1,'must be positive')
CALL check_integer_range(path,o,'teb_nroad_layer', TOPTS%NROAD_LAYER,1,'must be positive')
CALL check_integer_range(path,o,'teb_nwall_layer', TOPTS%NWALL_LAYER,1,'must be positive')
CALL check_integer_range(path,o,'teb_nfloor_layer',TOPTS%NFLOOR_LAYER,5,'floor requires five layers',5)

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

! Select the default source after reading both switches and scheme names.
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
  IF (line==0) THEN
    IF (.NOT. PRESENT(model)) RETURN
    IF (.NOT. TEB_EXTERNAL_SURFACE(enabled,model)) RETURN
    spec='EXT'
  END IF
  IF (PRESENT(model) .AND. spec=='EXTERNAL') &
    CALL fail(path,key,line,"EXTERNAL is no longer supported. Use 'EXT' or -1.")
  CALL TEB_PARSE_Z0H(spec,rule,valid,model,enabled)
  IF (valid) RETURN
  IF (PRESENT(model)) THEN
    CALL fail(path,key,line, &
      'expected a finite ratio >= 1 below XUNDEF or EXT (-1) for an enabled EXT or EXT_NEU surface, got '//TRIM(spec))
  ELSE
    CALL fail(path,key,line,'expected a finite ratio >= 1, KANDA07 or BRUT82, got '//TRIM(spec))
  END IF
  END SUBROUTINE read_z0h_rule

END SUBROUTINE TEB_OPTIONS_FROM_ITEMS

SUBROUTINE TEB_LOG_SELECT(logopts,ids,active,blocks,cells,source,lines)
!
!!    PURPOSE
!!    -------
!     Resolve validated CSV selectors once, after host masks and restart.
!     Return pairs of block and stable cell IDs for all CSV streams.
!     The main switch affects opening files, never the auxiliary selection.
!
!*    0.1   Arguments
!
TYPE(TEB_LOG_OPTIONS_t), INTENT(IN)    :: logopts   ! Unexpanded selectors from &tebopts
INTEGER, INTENT(IN)                    :: ids(:,:)  ! Stable cell ID at (storage slot,block)
LOGICAL, INTENT(IN)                    :: active(:,:) ! Urban cells inside each block window
INTEGER, ALLOCATABLE, INTENT(OUT)      :: blocks(:) ! Selected block numbers (1-based)
INTEGER, ALLOCATABLE, INTENT(OUT)      :: cells(:)  ! Corresponding stable cell IDs
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: source    ! Diagnostic label, default &tebopts
INTEGER, OPTIONAL, INTENT(IN)          :: lines(2)  ! Block/cell lines, zero for implicit defaults
!
!*    0.2   Local variables
!
CHARACTER(LEN=:), ALLOCATABLE :: path           ! Input file or source label
LOGICAL, ALLOCATABLE          :: selected(:,:)  ! Mask in host storage order
INTEGER                       :: loc(2)         ! Diagnostic locations, if available
INTEGER                       :: nb             ! Length of block selector
INTEGER                       :: nc             ! Length of cell selector
INTEGER                       :: i              ! Requested pair after scalar expansion
INTEGER                       :: b              ! Current block
INTEGER                       :: j              ! Storage slot within block b
INTEGER                       :: block          ! Requested block, -1 for all
INTEGER                       :: cell           ! Requested stable cell ID, -1 for all
INTEGER                       :: k              ! Output pair index
CHARACTER(LEN=96)             :: message        ! Identify a missing or masked target
!
!*    1.    Validate the grid and expand wildcards over active cells.
!
path='&tebopts'
IF (PRESENT(source)) path=source
loc=0
IF (PRESENT(lines)) loc=lines
IF (ANY(SHAPE(ids)/=SHAPE(active))) ERROR STOP 'TEB_LOG_SELECT: inconsistent grid shapes'
IF (.NOT.ALLOCATED(logopts%NLOG_BLOCK) .OR. .NOT.ALLOCATED(logopts%NLOG_CELL)) &
  ERROR STOP 'TEB_LOG_SELECT: read log options before selection'
nb=SIZE(logopts%NLOG_BLOCK)
nc=SIZE(logopts%NLOG_CELL)
IF (nb/=nc .AND. MIN(nb,nc)/=1) ERROR STOP 'TEB_LOG_SELECT: invalid list lengths'
ALLOCATE(selected(SIZE(ids,1),SIZE(ids,2)),SOURCE=.FALSE.)
DO i=1,MAX(1,nb,nc)
  block=1
  cell=1
  IF (nb>0) block=logopts%NLOG_BLOCK(MIN(i,nb))
  IF (nc>0) cell=logopts%NLOG_CELL(MIN(i,nc))
  IF (block/=-1 .AND. (block<1 .OR. block>SIZE(ids,2))) THEN
    WRITE(message,'(A,I0)') 'unknown block ',block
    CALL fail(path,'teb_log_block',loc(1),message)
  END IF
  DO b=1,SIZE(ids,2)
    IF (block/=-1 .AND. block/=b) CYCLE
    IF (cell==-1) THEN
      selected(:,b)=active(:,b)
      CYCLE
    END IF
    j=FINDLOC(ids(:,b),cell,DIM=1)
    IF (j>0) THEN
      IF (active(j,b)) THEN
        selected(j,b)=.TRUE.
        CYCLE
      END IF
      ! A wildcard block selection skips masked copies of a requested ID.
      IF (block==-1) CYCLE
    END IF
    IF (nb==0) THEN
      WRITE(*,'(A)') 'WARNING: default CSV target (1,1) is inactive. No cell CSV will be written.'
      CYCLE
    END IF
    WRITE(message,'(A,I0,A,I0)') 'missing or inactive cell ',cell,' in block ',b
    CALL fail(path,'teb_log_cell',MERGE(loc(2),loc(1),loc(2)>0),message)
  END DO
END DO
!
!*    2.    Return matching pairs in storage order, retaining stable IDs.
!
ALLOCATE(blocks(COUNT(selected)),cells(COUNT(selected)))
k=0
DO b=1,SIZE(ids,2)
  DO j=1,SIZE(ids,1)
    IF (.NOT.selected(j,b)) CYCLE
    k=k+1
    blocks(k)=b
    cells(k)=ids(j,b)
  END DO
END DO
END SUBROUTINE TEB_LOG_SELECT

END MODULE TEB_OPTIONS_IO
