!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt  
!SFX_LIC for details. version 1.
!     ################
      MODULE MODD_TEB_OPTION_n
!     ################
!
!!****  *MODD_TEB_n - declaration of surface parameters for urban surface
!!
!!    PURPOSE
!!    -------
!     Declaration of surface parameters
!
!!
!!**  IMPLICIT ARGUMENTS
!!    ------------------
!!      None 
!!
!!    REFERENCE
!!    ---------
!!
!!    AUTHOR
!!    ------
!!      V. Masson   *Meteo France*
!!
!!    MODIFICATIONS
!!    -------------
!!      Original       01/2004
!!      A. Lemonsu      07/2012         Key for urban hydrology
!!      V. Masson       06/2013         splits module
!
!*       0.   DECLARATIONS
!!      TEB-MSU development
!!      09/2026 -- mvarentsov
!!        Add CBS and diagnostic surface-model selection, configurable
!!        aerodynamics and thermal-roughness options.
!!      11/2026 -- mvarentsov
!!        Configure road, roof and canyon exchange independently.
!!        Configure thermal roughness independently of the exchange algorithm.
!!        Store the named canyon wind scheme in the TEB options.
!!        Set independent stratification corrections to town roughness and
!!        displacement height.
!!      12/2026 -- mvarentsov
!!        Decode town-length expressions before geometry is applied.
!!        Separate the five heat roughness rules from exchange methods.
!!        Move the traffic UTC offset to the column parameters.
!!        Keep the time step in the host and select DOE-2 exterior
!!        convection with a logical flag.
!!        Set the four material layer counts before allocating the state.
!!        Store the town length rules, road watering and trace snow settings.
!!        Initialize the model defaults and resolve neutral town length
!!        expressions and Macdonald aliases before entering physics.
!!        Share strict numeric parsing of length and heat roughness rules.
!!        Select host ratios for enabled external vegetation surfaces.
!             ------------
!
USE MODD_SURF_PAR, ONLY : XUNDEF
!
!
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
IMPLICIT NONE

CHARACTER(LEN=6), PARAMETER :: CTEB_EXCH_DEFAULT = 'MASC95'
CHARACTER(LEN=7), PARAMETER :: CTEB_TOWN_DYNCORR_DEFAULT = 'OFF'

CHARACTER(LEN=*), PARAMETER :: CTEB_Z0H_DEFAULT = '200'
CHARACTER(LEN=*), PARAMETER :: CTEB_Z0H_VEG_DEFAULT = '4'
REAL, PARAMETER :: XTEB_USE_EXT = -1.  ! Request a property of the coupled vegetation surface

CHARACTER(LEN=*), PARAMETER :: CTEB_Z0_TOWN_DEFAULT = '0.1H'
CHARACTER(LEN=*), PARAMETER :: CTEB_ZD_TOWN_DEFAULT = 'H/3'

! XVALUE is a length in metres, a multiplier or a divisor. Named rules
! depend only on the geometry provided when the rule is applied.
TYPE TEB_TOWN_LENGTH_RULE_t
  CHARACTER(LEN=16) :: CFORM = ''
  REAL :: XVALUE = 0.
END TYPE TEB_TOWN_LENGTH_RULE_t

! Only a fixed RATIO carries a number. EXT obtains it from the host.
TYPE TEB_Z0H_RULE_t
  CHARACTER(LEN=8) :: CFORM = ''
  REAL :: XRATIO = 0.
END TYPE TEB_Z0H_RULE_t

TYPE TEB_OPTIONS_t
!* CONTRACT (checked by python_tests/container_fields_inventory.py):
!*   param    - host-owned options, read-only in physics
!*   reserved - SURFEX interface kept for future features, unused in TEB-MSU
!*              (CBLD_ATYPE, CTREE, LHYDRO)
! TEB scheme option
!
  INTEGER                        :: NROOF_LAYER  ! Roof material layers
  INTEGER                        :: NROAD_LAYER  ! Road material layers
  INTEGER                        :: NWALL_LAYER  ! Material layers in each wall
  INTEGER                        :: NFLOOR_LAYER ! Floor and internal mass layers (five)
  LOGICAL                        :: LCANOPY     ! T: SBL scheme within the canopy
                                                ! F: no atmospheric layers below forcing level      
  LOGICAL                        :: LGARDEN     ! T: Urban green areas (call ISBA from TEB)
                                                ! F: No urban green areas
  CHARACTER(LEN=4)               :: CROAD_DIR   ! TEB option for road directions
                                                ! 'UNIF' : no specific direction
                                                ! 'ORIE' : many road ORIEntations
                                                ! ( one per TEB patch)
  CHARACTER(LEN=4)               :: CWALL_OPT   ! TEB option for walls
                                                ! 'UNIF' : uniform walls
                                                ! 'TWO ' : two separated walls
  CHARACTER(LEN=3)               :: CBLD_ATYPE  ! Type of averaging for walls
                                                ! 'ARI'  : Characteristics are
                                                !          linearly averaged
                                                ! 'MAJ ' : Majoritary building in
                                                !          grid mesh is chosen
  CHARACTER(LEN=6)               :: CEXCH_ROAD = CTEB_EXCH_DEFAULT
  CHARACTER(LEN=6)               :: CEXCH_ROOF = CTEB_EXCH_DEFAULT
  CHARACTER(LEN=6)               :: CEXCH_CANYON = CTEB_EXCH_DEFAULT
  TYPE(TEB_TOWN_LENGTH_RULE_t)   :: TZ0_TOWN
  TYPE(TEB_TOWN_LENGTH_RULE_t)   :: TZD_TOWN
  CHARACTER(LEN=7)               :: CTYPE_Z0_TOWN_DYNCORR = CTEB_TOWN_DYNCORR_DEFAULT
  CHARACTER(LEN=7)               :: CTYPE_ZD_TOWN_DYNCORR = CTEB_TOWN_DYNCORR_DEFAULT
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_ROAD
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_ROOF
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_TOWN
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_GARDEN
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_GREENROOF
  ! DOE-2 exterior convection for the roof and walls.
  LOGICAL                        :: LCCH_DOE2 = .FALSE.
  CHARACTER(LEN=3)               :: CBEM        ! TEB option for the building energy model
                                                ! 'DEF':  DEFault version force-restore model from Masson et al. 2002
                                                ! 'BEM':  Building Energy Model Bueno et al. 2011

  CHARACTER(LEN=3)               :: CTREE         ! TEB option for the high vegetation
                                                  ! 'DEF':  DEFault version without radiative, dynamic effects or turbulent fluxes
                                                  ! 'RAD':  only RADiative effects 
                                                  ! 'DYN':  radiative and DYNamic effects 
                                                  ! 'FLX':  radiative, dynamic effects, and turbulent fluxes 
  LOGICAL                        :: LGREENROOF    ! T: green roofs (call ISBA from TEB)
  LOGICAL                        :: LHYDRO        ! T: urban subsoil and hydrology processes
  LOGICAL                        :: LSOLAR_PANEL  ! T: solar panels on roofs
  LOGICAL                        :: LROAD_IRRIG   ! T: prescribed road watering
  LOGICAL                        :: LSNOW_CHECK = .FALSE. ! T: filter trace snow on bare surfaces
! type of the garden model (namelist teb_type_garden):
!   'PROXY_OLD' : fixed Bowen-ratio proxy (the historical scheme)
!   'PROXY_NEW' : diagnostic closed surface energy balance (default)
!   'EXT'       : external garden model (fluxes provided by an external model),
!                 the diagnostic garden coefficients of URBAN_DRAG use the full
!                 URBAN_EXCH_COEF set (Richardson number, z0h)
!   'EXT_NEU'   : same external garden, but the coefficients use the neutral
!                 formulation of the internal garden (no stratification, the same
!                 thermal roughness z0h)
  CHARACTER(LEN=9)               :: CTYPE_GARDEN  ! TEB option for the garden model
!   'PROXY_OLD' : fixed Bowen-ratio proxy (the historical scheme)
!   'PROXY_NEW' : diagnostic closed surface energy balance (default); the
!                 greenroof is a ROOF surface and exchanges only with the air of
!                 the forcing level (no canyon branch and no tau split)
  CHARACTER(LEN=9)               :: CTYPE_GREENROOF  ! TEB option for the greenroof model
  LOGICAL                        :: LGREENROOF_EXT  ! T: the greenroof is an external model

! CBS scheme for the road: the actual road fluxes are the weighted mean of the
! road/canyon and road/forcing-level fluxes, with the weights tau and 1-tau,
! tau being a tanh relaxation of the canyon H/W ratio (see CBS_TAU in
! TEB_GARDEN): tau -> 0 for very sparse building (H/W -> 0, the road exchanges
! directly with the air of the forcing level) and tau = 1 for dense canyons
! (H/W above the threshold, the road exchanges with the canyon air only).
!
  LOGICAL                        :: LCBS_SCHEME     ! T: CBS scheme activated
  REAL                           :: XTAU_HW_THRESH  ! H/W giving tau = 0.5       (-)
  REAL                           :: XTAU_HW_WIDTH   ! width of the tanh relaxation (-)
! 
!
  CHARACTER(LEN=4)               :: CTYPE_WIND  ! 'DEF' or 'WANG'
!
END TYPE TEB_OPTIONS_t



CONTAINS
!----------------------------------------------------------------------------

!




ELEMENTAL LOGICAL FUNCTION TEB_Z0_RATIO_VALID(PRATIO)
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY : IEEE_IS_FINITE
REAL, INTENT(IN) :: PRATIO

TEB_Z0_RATIO_VALID = .FALSE.
IF (IEEE_IS_FINITE(PRATIO)) TEB_Z0_RATIO_VALID = PRATIO >= 1.
END FUNCTION TEB_Z0_RATIO_VALID

ELEMENTAL LOGICAL FUNCTION TEB_VEG_RATIO_VALID(PRATIO)
REAL, INTENT(IN) :: PRATIO
TEB_VEG_RATIO_VALID = TEB_Z0_RATIO_VALID(PRATIO)
IF (TEB_VEG_RATIO_VALID) TEB_VEG_RATIO_VALID = PRATIO < XUNDEF
END FUNCTION TEB_VEG_RATIO_VALID

PURE LOGICAL FUNCTION TEB_EXTERNAL_SURFACE(OENABLED, HMODEL) RESULT(LEXT)
!! A scheme name alone does not activate an external vegetation surface.
LOGICAL, INTENT(IN)          :: OENABLED  ! Garden or green roof enabled
CHARACTER(LEN=*), INTENT(IN) :: HMODEL    ! Scheme of the same surface
!
LEXT = OENABLED .AND. (HMODEL == 'EXT' .OR. HMODEL == 'EXT_NEU')
END FUNCTION TEB_EXTERNAL_SURFACE

REAL FUNCTION TEB_DEFAULT_VEG_RATIO() RESULT(ZRATIO)
!! Physical z0/z0h (-) shared by internal vegetation and offline emulators.
USE TEB_NAMELIST_LITERALS, ONLY: parse_real_literal, literal_ok
INTEGER :: IOS  ! Status of the built-in numeric option
!
CALL parse_real_literal(CTEB_Z0H_VEG_DEFAULT,ZRATIO,IOS)
IF (IOS /= literal_ok) ERROR STOP 'Invalid default vegetation z0/z0h'
IF (.NOT. TEB_VEG_RATIO_VALID(ZRATIO)) ERROR STOP 'Default vegetation z0/z0h out of range'
END FUNCTION TEB_DEFAULT_VEG_RATIO

SUBROUTINE TEB_PARSE_Z0H(HSPEC, YRULE, OVALID, HSURFACE, OENABLED)
USE TEB_NAMELIST_LITERALS, ONLY: parse_real_literal, literal_ok
CHARACTER(LEN=*), INTENT(IN) :: HSPEC
TYPE(TEB_Z0H_RULE_t), INTENT(OUT) :: YRULE
LOGICAL, INTENT(OUT) :: OVALID
! Supply the model and its switch together for garden or greenroof.
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: HSURFACE
LOGICAL, OPTIONAL, INTENT(IN) :: OENABLED
CHARACTER(LEN=LEN(HSPEC)) :: CSPEC
REAL :: ZRATIO
INTEGER :: IOS

OVALID = .FALSE.
IF (PRESENT(HSURFACE) .NEQV. PRESENT(OENABLED)) RETURN
CSPEC = ADJUSTL(HSPEC)
SELECT CASE (CSPEC)
CASE ('KANDA07','BRUT82')
  IF (PRESENT(HSURFACE)) RETURN
  YRULE%CFORM = CSPEC
CASE DEFAULT
  IF (CSPEC == 'EXT') THEN
    ZRATIO = XTEB_USE_EXT
  ELSE
    CALL parse_real_literal(TRIM(CSPEC),ZRATIO,IOS)
    IF (IOS /= literal_ok) RETURN
  END IF
  IF (PRESENT(HSURFACE)) THEN
    IF (ZRATIO == XTEB_USE_EXT) THEN
      IF (.NOT. TEB_EXTERNAL_SURFACE(OENABLED, HSURFACE)) RETURN
      YRULE%CFORM = 'EXT'
      OVALID = .TRUE.
      RETURN
    END IF
    IF (.NOT. TEB_VEG_RATIO_VALID(ZRATIO)) RETURN
  ELSE
    IF (.NOT. TEB_Z0_RATIO_VALID(ZRATIO)) RETURN
  END IF
  YRULE%XRATIO = ZRATIO
  YRULE%CFORM = 'RATIO'
END SELECT
OVALID = .TRUE.
END SUBROUTINE TEB_PARSE_Z0H

SUBROUTINE TEB_PARSE_TOWN_LENGTH(spec,rule,valid)
! Resolve the namelist spelling once. Preserve H/n as division.
USE TEB_NAMELIST_LITERALS, ONLY: parse_town_length_literal, literal_ok
CHARACTER(LEN=*), INTENT(IN) :: spec
TYPE(TEB_TOWN_LENGTH_RULE_t), INTENT(OUT) :: rule
LOGICAL, INTENT(OUT) :: valid
CHARACTER(LEN=16) :: scheme
CHARACTER :: form
INTEGER :: status

valid=.FALSE.
CALL parse_town_length_literal(spec,rule%XVALUE,form,scheme,status)
IF (form=='S') THEN
  SELECT CASE (scheme)
  CASE ('MAC1998','MACDONALD1998','MACDONALD','MACDONALD98')
    rule%CFORM='MAC1998'
  CASE ('MAC1998SQ','MACDONALD1998SQ','MACDONALD98SQ')
    rule%CFORM='MAC1998SQ'
  CASE DEFAULT
    RETURN
  END SELECT
ELSE
  IF (status/=literal_ok) RETURN
  SELECT CASE (form)
  CASE ('M')
    rule%CFORM='METRES'
  CASE ('H')
    rule%CFORM='MULTIPLY_H'
  CASE ('/')
    rule%CFORM='DIVIDE_H'
  END SELECT
END IF
valid=TEB_TOWN_LENGTH_VALID(rule)
END SUBROUTINE TEB_PARSE_TOWN_LENGTH

PURE LOGICAL FUNCTION TEB_TOWN_LENGTH_VALID(rule) RESULT(valid)
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
TYPE(TEB_TOWN_LENGTH_RULE_t), INTENT(IN) :: rule

SELECT CASE (rule%CFORM)
CASE ('METRES','MULTIPLY_H','DIVIDE_H')
  valid=IEEE_IS_FINITE(rule%XVALUE)
  IF (valid .AND. rule%CFORM=='DIVIDE_H') valid=rule%XVALUE/=0.
CASE ('MAC1998','MAC1998SQ')
  valid=.TRUE.
CASE DEFAULT
  valid=.FALSE.
END SELECT
END FUNCTION TEB_TOWN_LENGTH_VALID

PURE LOGICAL FUNCTION TEB_EXCH_VALID(HEXCH)
CHARACTER(LEN=*), INTENT(IN) :: HEXCH
TEB_EXCH_VALID = HEXCH == CTEB_EXCH_DEFAULT .OR. HEXCH == 'DELAGE'
END FUNCTION TEB_EXCH_VALID

PURE SUBROUTINE TEB_PARSE_TOWN_DYNCORR(HSPEC, HMODE, OVALID)
CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: HSPEC
CHARACTER(LEN=7), INTENT(OUT) :: HMODE
LOGICAL, INTENT(OUT) :: OVALID
CHARACTER(LEN=7) :: CSPEC
INTEGER :: J, ICODE

HMODE = CTEB_TOWN_DYNCORR_DEFAULT
OVALID = .TRUE.
IF (.NOT. PRESENT(HSPEC)) RETURN
OVALID = .FALSE.
IF (LEN_TRIM(ADJUSTL(HSPEC)) > LEN(CSPEC)) RETURN
CSPEC = ADJUSTL(HSPEC)
DO J = 1, LEN_TRIM(CSPEC)
  ICODE = IACHAR(CSPEC(J:J))
  IF (ICODE >= IACHAR('a') .AND. ICODE <= IACHAR('z')) &
    CSPEC(J:J) = ACHAR(ICODE - IACHAR('a') + IACHAR('A'))
END DO
OVALID = CSPEC == CTEB_TOWN_DYNCORR_DEFAULT .OR. CSPEC == 'ZIL2008'
IF (OVALID) HMODE = CSPEC
END SUBROUTINE TEB_PARSE_TOWN_DYNCORR

SUBROUTINE TEB_OPTIONS_INIT(YTEB_OPTIONS)
TYPE(TEB_OPTIONS_t), INTENT(OUT) :: YTEB_OPTIONS
REAL(KIND=JPRB) :: ZHOOK_HANDLE
LOGICAL :: valid
IF (LHOOK) CALL DR_HOOK("MODD_TEB_N:TEB_OPTIONS_INIT",0,ZHOOK_HANDLE)
YTEB_OPTIONS%NROOF_LAYER=5
YTEB_OPTIONS%NROAD_LAYER=5
YTEB_OPTIONS%NWALL_LAYER=5
YTEB_OPTIONS%NFLOOR_LAYER=5
YTEB_OPTIONS%LCANOPY=.FALSE.
YTEB_OPTIONS%LGARDEN=.TRUE.
YTEB_OPTIONS%CROAD_DIR='UNIF'
YTEB_OPTIONS%CWALL_OPT='UNIF'
YTEB_OPTIONS%CBLD_ATYPE=' '
YTEB_OPTIONS%CEXCH_ROAD=CTEB_EXCH_DEFAULT
YTEB_OPTIONS%CEXCH_ROOF=CTEB_EXCH_DEFAULT
YTEB_OPTIONS%CEXCH_CANYON=CTEB_EXCH_DEFAULT
CALL TEB_PARSE_TOWN_LENGTH(CTEB_Z0_TOWN_DEFAULT,YTEB_OPTIONS%TZ0_TOWN,valid)
IF (.NOT. valid) ERROR STOP 'Invalid default town roughness'
CALL TEB_PARSE_TOWN_LENGTH(CTEB_ZD_TOWN_DEFAULT,YTEB_OPTIONS%TZD_TOWN,valid)
IF (.NOT. valid) ERROR STOP 'Invalid default displacement height'
YTEB_OPTIONS%CTYPE_Z0_TOWN_DYNCORR=CTEB_TOWN_DYNCORR_DEFAULT
YTEB_OPTIONS%CTYPE_ZD_TOWN_DYNCORR=CTEB_TOWN_DYNCORR_DEFAULT
CALL TEB_PARSE_Z0H(CTEB_Z0H_DEFAULT,YTEB_OPTIONS%TZ0H_ROAD,valid)
IF (.NOT. valid) ERROR STOP 'Invalid default dry surface z0/z0h'
YTEB_OPTIONS%TZ0H_ROOF=YTEB_OPTIONS%TZ0H_ROAD
YTEB_OPTIONS%TZ0H_TOWN=YTEB_OPTIONS%TZ0H_ROAD
YTEB_OPTIONS%TZ0H_GARDEN=TEB_Z0H_RULE_t('RATIO',TEB_DEFAULT_VEG_RATIO())
YTEB_OPTIONS%TZ0H_GREENROOF=YTEB_OPTIONS%TZ0H_GARDEN
YTEB_OPTIONS%LCCH_DOE2=.FALSE.
YTEB_OPTIONS%CBEM='BEM'
YTEB_OPTIONS%CTREE=' '
YTEB_OPTIONS%LGREENROOF=.FALSE.
YTEB_OPTIONS%LGREENROOF_EXT=.FALSE.
YTEB_OPTIONS%CTYPE_GARDEN='PROXY_NEW'
YTEB_OPTIONS%CTYPE_GREENROOF='PROXY_NEW'
YTEB_OPTIONS%LHYDRO=.FALSE.
YTEB_OPTIONS%LSOLAR_PANEL=.FALSE.
YTEB_OPTIONS%LROAD_IRRIG=.FALSE.
YTEB_OPTIONS%LSNOW_CHECK=.FALSE.
YTEB_OPTIONS%LCBS_SCHEME=.FALSE.
YTEB_OPTIONS%XTAU_HW_THRESH=0.5
YTEB_OPTIONS%XTAU_HW_WIDTH=0.25
YTEB_OPTIONS%CTYPE_WIND='DEF'
IF (LHOOK) CALL DR_HOOK("MODD_TEB_N:TEB_OPTIONS_INIT",1,ZHOOK_HANDLE)
END SUBROUTINE TEB_OPTIONS_INIT


!----------------------------------------------------------------------------
END MODULE MODD_TEB_OPTION_n
