!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- OpenAI Codex
!!        Read and resolve shared TEB and BEM options in the library.
!-------------------------------------------------------------------------------
MODULE TEB_OPTIONS_IO
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, read_text, scan_group, check_items, &
                           assignment_text, line_of, fail, fail_read, check_values
USE MODD_TEB_OPTION_n, ONLY: TEB_OPTIONS_t, TEB_OPTIONS_INIT, TEB_Z0H_RULE_t, TEB_PARSE_Z0H, &
                             TEB_TOWN_LENGTH_VALID, TEB_PARSE_TOWN_DYNCORR, &
                             CTEB_EXCH_DEFAULT, CTEB_Z0H_DEFAULT, CTEB_Z0H_VEG_DEFAULT, CTEB_TOWN_DYNCORR_DEFAULT
USE MODD_BEM_OPTION_n, ONLY: BEM_OPTIONS_t, BEM_OPTIONS_INIT
IMPLICIT NONE
PRIVATE
PUBLIC :: teb_read_options, teb_parse_options
PUBLIC :: TEB_OPTIONS_FROM_ITEMS, TEB_IS_OFFLINE_OPTION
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

!> These fields are read and validated by the offline host.
PURE LOGICAL FUNCTION TEB_IS_OFFLINE_OPTION(key) RESULT(offline)
CHARACTER(LEN=*), INTENT(IN) :: key
SELECT CASE (key)
CASE ('dt','nvec','teb_nroof_layer','teb_nroad_layer','teb_nwall_layer', &
      'teb_lwrite_output','teb_lwrite_emu','teb_lwrite_runoff','teb_lwrite_test_dump')
  offline=.TRUE.
CASE DEFAULT
  offline=.FALSE.
END SELECT
END FUNCTION TEB_IS_OFFLINE_OPTION

!> The offline driver already has assignments from the full parameter file.
!! Keep the original heat-roughness spellings for its metadata.
SUBROUTINE TEB_OPTIONS_FROM_ITEMS(path,o,topts,bopts,z0h_specs)
CHARACTER(LEN=*), INTENT(IN) :: path
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: topts
TYPE(BEM_OPTIONS_t), INTENT(OUT) :: bopts
CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: z0h_specs(5)
TYPE(NML_ASSIGNMENT) :: item
CHARACTER(LEN=:), ALLOCATABLE :: body
CHARACTER(LEN=1024) :: message
INTEGER :: j, rc
LOGICAL :: valid, teb_snow_check
CHARACTER(LEN=7) :: z0_town_dyncorr, zd_town_dyncorr
TYPE(TEB_Z0H_RULE_t) :: r_rd, r_rf, r_town, r_gdn, r_grf
CHARACTER(LEN=3) :: teb_ctype_bem
CHARACTER(LEN=4) :: teb_ctype_natvent
CHARACTER(LEN=6) :: teb_ctype_bem_cool
CHARACTER(LEN=6) :: teb_ctype_bem_heat
CHARACTER(LEN=4) :: teb_ctype_wind
CHARACTER(LEN=6) :: teb_ctype_exch_rd, teb_ctype_exch_rf, teb_ctype_exch_canyon
CHARACTER(LEN=9) :: teb_ctype_garden
CHARACTER(LEN=9) :: teb_ctype_greenroof
CHARACTER(LEN=16) :: teb_ctype_z0_town, teb_ctype_zd_town
CHARACTER(LEN=16) :: teb_ctype_z0_town_dyncorr, teb_ctype_zd_town_dyncorr
CHARACTER(LEN=16) :: teb_ctype_z0_o_z0h_rd, teb_ctype_z0_o_z0h_rf, teb_ctype_z0_o_z0h_town
CHARACTER(LEN=16) :: teb_ctype_z0_o_z0h_gdn, teb_ctype_z0_o_z0h_grf
CHARACTER(LEN=4) :: teb_hroad_dir
CHARACTER(LEN=4) :: teb_wall_opt
LOGICAL :: teb_lbem_ac
LOGICAL :: teb_lgarden
LOGICAL :: teb_lgreenroof
LOGICAL :: teb_lsolar_panel
LOGICAL :: teb_lroad_irrig
LOGICAL :: teb_lshade
LOGICAL :: teb_lcbs_scheme
REAL :: teb_cbs_hw_thresh, teb_cbs_hw_width
NAMELIST /tebopts/ &
  teb_lbem_ac, teb_lgarden, teb_lgreenroof, teb_lsolar_panel, teb_lroad_irrig, &
  teb_lshade, teb_snow_check, teb_lcbs_scheme, teb_cbs_hw_thresh, teb_cbs_hw_width, &
  teb_ctype_bem, teb_ctype_natvent, teb_ctype_bem_cool, teb_ctype_bem_heat, &
  teb_ctype_wind, teb_ctype_garden, teb_ctype_greenroof, teb_hroad_dir, teb_wall_opt, &
  teb_ctype_exch_rd, teb_ctype_exch_rf, teb_ctype_exch_canyon, &
  teb_ctype_z0_town, teb_ctype_zd_town, teb_ctype_z0_town_dyncorr, teb_ctype_zd_town_dyncorr, &
  teb_ctype_z0_o_z0h_rd, teb_ctype_z0_o_z0h_rf, teb_ctype_z0_o_z0h_town, &
  teb_ctype_z0_o_z0h_gdn, teb_ctype_z0_o_z0h_grf

teb_hroad_dir='UNIF'
teb_wall_opt='UNIF'
teb_ctype_bem='BEM'
teb_lbem_ac=.TRUE.
teb_ctype_natvent='NONE'
teb_ctype_bem_cool='IDEAL '
teb_ctype_bem_heat='IDEAL '
teb_ctype_wind='DEF'
teb_lgarden=.TRUE.
teb_ctype_garden='PROXY_NEW'
teb_lgreenroof=.FALSE.
teb_ctype_greenroof='PROXY_NEW'
teb_lsolar_panel=.FALSE.
teb_lroad_irrig=.FALSE.
teb_lshade=.TRUE.
teb_ctype_z0_town='0.1H'
teb_ctype_zd_town='H/3'
teb_ctype_z0_town_dyncorr=CTEB_TOWN_DYNCORR_DEFAULT
teb_ctype_zd_town_dyncorr=CTEB_TOWN_DYNCORR_DEFAULT
teb_lcbs_scheme=.FALSE.
teb_cbs_hw_thresh=0.5
teb_cbs_hw_width=0.25
teb_snow_check=.FALSE.
teb_ctype_exch_rd=CTEB_EXCH_DEFAULT
teb_ctype_exch_rf=CTEB_EXCH_DEFAULT
teb_ctype_exch_canyon=CTEB_EXCH_DEFAULT
teb_ctype_z0_o_z0h_rd=CTEB_Z0H_DEFAULT
teb_ctype_z0_o_z0h_rf=CTEB_Z0H_DEFAULT
teb_ctype_z0_o_z0h_town=CTEB_Z0H_DEFAULT
teb_ctype_z0_o_z0h_gdn=CTEB_Z0H_VEG_DEFAULT
teb_ctype_z0_o_z0h_grf=CTEB_Z0H_VEG_DEFAULT

CALL check_items(o,path,'tebopts',.FALSE.)
DO j=1,SIZE(o)
  IF (TEB_IS_OFFLINE_OPTION(o(j)%name)) CYCLE
  item=o(j)
  ! Quote a bare numeric token before the CHARACTER namelist read.
  IF (INDEX(item%name,'teb_ctype_z0_o_z0h_')==1) THEN
    IF (VERIFY(item%value,'0123456789+-.eEdD')==0) item%value="'"//item%value//"'"
  END IF
  body=assignment_text('tebopts',item)
  READ(body,NML=tebopts,IOSTAT=rc,IOMSG=message)
  IF (rc/=0) CALL fail_read(path,item,message)
END DO
CALL check_values(path,o,'teb_cbs_hw_thresh',[teb_cbs_hw_thresh],axis='')
CALL check_values(path,o,'teb_cbs_hw_width',[teb_cbs_hw_width],axis='')
IF (.NOT. TEB_TOWN_LENGTH_VALID(teb_ctype_z0_town)) &
  CALL fail(path,'teb_ctype_z0_town',line_of(o,'teb_ctype_z0_town'), &
    'expected a length, fraction of H, H/n or a Macdonald scheme, got '//TRIM(teb_ctype_z0_town))
IF (.NOT. TEB_TOWN_LENGTH_VALID(teb_ctype_zd_town)) &
  CALL fail(path,'teb_ctype_zd_town',line_of(o,'teb_ctype_zd_town'), &
    'expected a length, fraction of H, H/n or a Macdonald scheme, got '//TRIM(teb_ctype_zd_town))
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_rd',teb_ctype_z0_o_z0h_rd,r_rd)
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_rf',teb_ctype_z0_o_z0h_rf,r_rf)
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_town',teb_ctype_z0_o_z0h_town,r_town)
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_gdn',teb_ctype_z0_o_z0h_gdn,r_gdn,teb_ctype_garden,teb_lgarden)
CALL read_z0h_rule(path,o,'teb_ctype_z0_o_z0h_grf',teb_ctype_z0_o_z0h_grf,r_grf,teb_ctype_greenroof,teb_lgreenroof)
CALL TEB_PARSE_TOWN_DYNCORR(teb_ctype_z0_town_dyncorr,z0_town_dyncorr,valid)
IF (.NOT. valid) &
  CALL fail(path,'teb_ctype_z0_town_dyncorr',line_of(o,'teb_ctype_z0_town_dyncorr'),'expected OFF or ZIL2008')
CALL TEB_PARSE_TOWN_DYNCORR(teb_ctype_zd_town_dyncorr,zd_town_dyncorr,valid)
IF (.NOT. valid) &
  CALL fail(path,'teb_ctype_zd_town_dyncorr',line_of(o,'teb_ctype_zd_town_dyncorr'),'expected OFF or ZIL2008')
CALL TEB_OPTIONS_INIT(TOPTS)
CALL BEM_OPTIONS_INIT(BOPTS)
TOPTS%CBEM                  = teb_ctype_bem
TOPTS%LGARDEN               = teb_lgarden
TOPTS%CTYPE_GARDEN          = teb_ctype_garden
TOPTS%LGREENROOF            = teb_lgreenroof
TOPTS%CTYPE_GREENROOF       = teb_ctype_greenroof
TOPTS%LGREENROOF_EXT        = teb_ctype_greenroof=='EXT' .OR. teb_ctype_greenroof=='EXT_NEU'
TOPTS%CROAD_DIR             = teb_hroad_dir
TOPTS%CWALL_OPT             = teb_wall_opt
TOPTS%CTYPE_WIND            = teb_ctype_wind
TOPTS%LSOLAR_PANEL          = teb_lsolar_panel
TOPTS%LROAD_IRRIG           = teb_lroad_irrig
TOPTS%LSNOW_CHECK           = teb_snow_check
TOPTS%LCBS_SCHEME           = teb_lcbs_scheme
TOPTS%XTAU_HW_THRESH        = teb_cbs_hw_thresh
TOPTS%XTAU_HW_WIDTH         = teb_cbs_hw_width
TOPTS%CEXCH_ROAD            = teb_ctype_exch_rd
TOPTS%CEXCH_ROOF            = teb_ctype_exch_rf
TOPTS%CEXCH_CANYON          = teb_ctype_exch_canyon
TOPTS%TZ0H_ROAD             = r_rd
TOPTS%TZ0H_ROOF             = r_rf
TOPTS%TZ0H_TOWN             = r_town
TOPTS%TZ0H_GARDEN           = r_gdn
TOPTS%TZ0H_GREENROOF        = r_grf
TOPTS%CTYPE_Z0_TOWN         = teb_ctype_z0_town
TOPTS%CTYPE_ZD_TOWN         = teb_ctype_zd_town
TOPTS%CTYPE_Z0_TOWN_DYNCORR = z0_town_dyncorr
TOPTS%CTYPE_ZD_TOWN_DYNCORR = zd_town_dyncorr
!
BOPTS%CCOOL_COIL = teb_ctype_bem_cool
BOPTS%CHEAT_COIL = teb_ctype_bem_heat
BOPTS%LBEM_AC    = teb_lbem_ac
BOPTS%CNATVENT   = teb_ctype_natvent
BOPTS%LSHADE     = teb_lshade
IF (PRESENT(z0h_specs)) z0h_specs=[teb_ctype_z0_o_z0h_rd,teb_ctype_z0_o_z0h_rf,teb_ctype_z0_o_z0h_town, &
                                   teb_ctype_z0_o_z0h_gdn,teb_ctype_z0_o_z0h_grf]
END SUBROUTINE TEB_OPTIONS_FROM_ITEMS

SUBROUTINE read_z0h_rule(path,o,key,spec,rule,model,enabled)
CHARACTER(LEN=*), INTENT(IN) :: path,key,spec
TYPE(NML_ASSIGNMENT), INTENT(IN) :: o(:)
TYPE(TEB_Z0H_RULE_t), INTENT(OUT) :: rule
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: model
LOGICAL, OPTIONAL, INTENT(IN) :: enabled
LOGICAL :: valid

CALL TEB_PARSE_Z0H(spec,rule,valid,model,enabled)
IF (valid) RETURN
IF (PRESENT(model)) THEN
  CALL fail(path,key,line_of(o,key), &
    'expected a finite ratio >= 1 below XUNDEF or EXTERNAL for an enabled EXT or EXT_NEU surface, got '//TRIM(spec))
ELSE
  CALL fail(path,key,line_of(o,key),'expected a finite ratio >= 1, KANDA07 or BRUT82, got '//TRIM(spec))
END IF
END SUBROUTINE read_z0h_rule

END MODULE TEB_OPTIONS_IO
