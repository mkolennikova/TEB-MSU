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
!!      09/2026 -- Mikhail Varentsov (MV)
!!        Add CBS and diagnostic surface-model selection, configurable
!!        aerodynamics and thermal-roughness options.
!!      11/2026 -- OpenAI Codex
!!        Configure road, roof and canyon exchange independently.
!!      11/2026 -- OpenAI Codex
!!        Configure thermal roughness independently of the exchange algorithm.
!!      11/2026 -- OpenAI Codex
!!        Store the named canyon wind scheme in the TEB options.
!!      11/2026 -- OpenAI Codex
!!        Set independent stratification corrections to town roughness and
!!        displacement height.
!!      12/2026 -- OpenAI Codex
!!        Decode town-length expressions before geometry is applied.
!!        Separate the five heat roughness rules from exchange methods.
!             ------------
!
USE MODD_TYPE_DATE_SURF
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

! Only a fixed RATIO carries a number. EXTERNAL obtains it from the host.
TYPE TEB_Z0H_RULE_t
  CHARACTER(LEN=8) :: CFORM = ''
  REAL :: XRATIO = 0.
END TYPE TEB_Z0H_RULE_t

TYPE TEB_OPTIONS_t
!* CONTRACT (checked by python_tests/container_fields_inventory.py):
!*   param    - switches, types and parameters of the namelist, set once by the
!*              driver (LCANOPY ... NWALL_LAYER, TZ0H_*, LCBS_SCHEME,
!*              CEXCH_ROAD, CEXCH_ROOF, CEXCH_CANYON, CTYPE_Z0_TOWN_DYNCORR,
!*              CTYPE_ZD_TOWN_DYNCORR)
!*   work     - updated on every step by the driver (TTIME, XTSTEP)
!*   reserved - SURFEX interface kept for future features, unused in TEB-MSU
!*              (CBLD_ATYPE, CTREE, LHYDRO)
! TEB scheme option
!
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
  CHARACTER(LEN=7)               :: CTYPE_Z0_TOWN_DYNCORR = CTEB_TOWN_DYNCORR_DEFAULT
  CHARACTER(LEN=7)               :: CTYPE_ZD_TOWN_DYNCORR = CTEB_TOWN_DYNCORR_DEFAULT
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_ROAD
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_ROOF
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_TOWN
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_GARDEN
  TYPE(TEB_Z0H_RULE_t)           :: TZ0H_GREENROOF
  CHARACTER(LEN=5)               :: CCH_BEM     ! BEM option for roof/wall outside convective coefficient
                                                ! 'DOE-2' : DOE-2 model from
                                                ! EnergyPlus Engineering reference, p65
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
! Number of layers
!
  INTEGER                       :: NROOF_LAYER  ! number of layers in roofs
  INTEGER                       :: NROAD_LAYER  ! number of layers in roads
  INTEGER                       :: NWALL_LAYER  ! number of layers in walls
  CHARACTER(LEN=4)               :: CTYPE_WIND  ! 'DEF' or 'WANG'
  INTEGER                        :: NUTC_HOUR   ! UTC hour for the traffic daily cycle
!
! Date:
!
  TYPE (DATE_TIME)              :: TTIME  ! current date and time
!
! Time-step:
!
  REAL                          :: XTSTEP  ! time step for TEB
!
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

SUBROUTINE TEB_PARSE_Z0H(HSPEC, YRULE, OVALID, HSURFACE, OENABLED)
CHARACTER(LEN=*), INTENT(IN) :: HSPEC
TYPE(TEB_Z0H_RULE_t), INTENT(OUT) :: YRULE
LOGICAL, INTENT(OUT) :: OVALID
! Supply the model and its switch together for garden or greenroof.
CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: HSURFACE
LOGICAL, OPTIONAL, INTENT(IN) :: OENABLED
CHARACTER(LEN=LEN(HSPEC)) :: CSPEC
REAL :: ZRATIO
INTEGER :: IOS, J

OVALID = .FALSE.
IF (PRESENT(HSURFACE) .NEQV. PRESENT(OENABLED)) RETURN
CSPEC = ADJUSTL(HSPEC)
SELECT CASE (CSPEC)
CASE ('KANDA07','BRUT82')
  IF (PRESENT(HSURFACE)) RETURN
  YRULE%CFORM = CSPEC
CASE ('EXTERNAL')
  IF (.NOT. PRESENT(HSURFACE)) RETURN
  IF (.NOT. OENABLED) RETURN
  IF (HSURFACE /= 'EXT' .AND. HSURFACE /= 'EXT_NEU') RETURN
  YRULE%CFORM = 'EXTERNAL'
CASE DEFAULT
  ! Accept one numeric literal. List-directed READ alone ignores extra tokens.
  IF (VERIFY(TRIM(CSPEC),'0123456789+-.eEdD') /= 0) RETURN
  IF (SCAN(CSPEC,'0123456789') == 0) RETURN
  ! A sign after the mantissa must follow an exponent marker. Some
  ! list-directed readers otherwise interpret expressions like 2+3 as 2E3.
  DO J=2,LEN_TRIM(CSPEC)
    IF (INDEX('+-',CSPEC(J:J))>0 .AND. INDEX('eEdD',CSPEC(J-1:J-1))==0) RETURN
  END DO
  READ(CSPEC,*,IOSTAT=IOS) ZRATIO
  IF (IOS /= 0) RETURN
  IF (PRESENT(HSURFACE)) THEN
    IF (.NOT. TEB_VEG_RATIO_VALID(ZRATIO)) RETURN
  ELSE
    IF (.NOT. TEB_Z0_RATIO_VALID(ZRATIO)) RETURN
  END IF
  YRULE%XRATIO = ZRATIO
  YRULE%CFORM = 'RATIO'
END SELECT
OVALID = .TRUE.
END SUBROUTINE TEB_PARSE_Z0H

SUBROUTINE TEB_PARSE_TOWN_LENGTH(spec,value,form,scheme)
! Return metres (M), a height multiplier (H), a height divisor (/), or a name (S).
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
CHARACTER(LEN=*),INTENT(IN)::spec
REAL,INTENT(OUT)::value
CHARACTER,INTENT(OUT)::form
CHARACTER(LEN=*),INTENT(OUT)::scheme
CHARACTER(LEN=16)::token,number
CHARACTER::numeric_form
INTEGER::j,n,code,rc
token=ADJUSTL(spec)
n=LEN_TRIM(token)
DO j=1,n
  code=IACHAR(token(j:j))
  IF(code>=IACHAR('a') .AND. code<=IACHAR('z')) token(j:j)=ACHAR(code-32)
END DO
scheme=token
form='S'
value=0.
IF(n==0) RETURN
numeric_form='M'
number=token
IF(token(1:2)=='H/') THEN
  numeric_form='/'
  number=token(3:)
ELSE IF(token(n:n)=='H') THEN
  numeric_form='H'
  number=token(:n-1)
ELSE IF(token(n:n)=='M') THEN
  number=token(:n-1)
END IF
number=ADJUSTL(number)
IF(SCAN(number,'0123456789')==0 .OR. VERIFY(TRIM(number),'0123456789+-.eEdD')/=0) RETURN
READ(number,*,IOSTAT=rc) value
IF(rc/=0) RETURN
IF(.NOT.IEEE_IS_FINITE(value)) RETURN
IF(numeric_form=='/' .AND. value==0.) RETURN
form=numeric_form
END SUBROUTINE TEB_PARSE_TOWN_LENGTH

LOGICAL FUNCTION TEB_TOWN_LENGTH_VALID(spec) RESULT(valid)
CHARACTER(LEN=*),INTENT(IN)::spec
CHARACTER(LEN=16)::scheme
CHARACTER::form
REAL::value
CALL TEB_PARSE_TOWN_LENGTH(spec,value,form,scheme)
valid=form/='S'
SELECT CASE(scheme)
CASE('MACDONALD1998','MACDONALD','MACDONALD98','MACDONALD1998SQ','MACDONALD98SQ')
  valid=.TRUE.
END SELECT
END FUNCTION TEB_TOWN_LENGTH_VALID

PURE LOGICAL FUNCTION TEB_EXCH_VALID(HEXCH)
CHARACTER(LEN=*), INTENT(IN) :: HEXCH
TEB_EXCH_VALID = HEXCH == CTEB_EXCH_DEFAULT .OR. HEXCH == 'DELAGE'
END FUNCTION TEB_EXCH_VALID

FUNCTION TEB_EXCH_METHOD(HEXCH, HKEY) RESULT(CMETHOD)
CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: HEXCH
CHARACTER(LEN=*), INTENT(IN) :: HKEY
CHARACTER(LEN=6) :: CMETHOD

CMETHOD = CTEB_EXCH_DEFAULT
IF (PRESENT(HEXCH)) THEN
  IF (.NOT. TEB_EXCH_VALID(HEXCH)) &
    ERROR STOP 'Invalid '//HKEY//': expected MASC95 or DELAGE'
  CMETHOD = HEXCH
END IF
END FUNCTION TEB_EXCH_METHOD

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
TYPE(TEB_OPTIONS_t), INTENT(INOUT) :: YTEB_OPTIONS
REAL(KIND=JPRB) :: ZHOOK_HANDLE
IF (LHOOK) CALL DR_HOOK("MODD_TEB_N:TEB_OPTIONS_INIT",0,ZHOOK_HANDLE)
YTEB_OPTIONS%LCANOPY=.FALSE.
YTEB_OPTIONS%LGARDEN=.FALSE.
YTEB_OPTIONS%CROAD_DIR=' '
YTEB_OPTIONS%CWALL_OPT=' '
YTEB_OPTIONS%CBLD_ATYPE=' '
YTEB_OPTIONS%CEXCH_ROAD=CTEB_EXCH_DEFAULT
YTEB_OPTIONS%CEXCH_ROOF=CTEB_EXCH_DEFAULT
YTEB_OPTIONS%CEXCH_CANYON=CTEB_EXCH_DEFAULT
YTEB_OPTIONS%CTYPE_Z0_TOWN_DYNCORR=CTEB_TOWN_DYNCORR_DEFAULT
YTEB_OPTIONS%CTYPE_ZD_TOWN_DYNCORR=CTEB_TOWN_DYNCORR_DEFAULT
YTEB_OPTIONS%TZ0H_ROAD=TEB_Z0H_RULE_t()
YTEB_OPTIONS%TZ0H_ROOF=TEB_Z0H_RULE_t()
YTEB_OPTIONS%TZ0H_TOWN=TEB_Z0H_RULE_t()
YTEB_OPTIONS%TZ0H_GARDEN=TEB_Z0H_RULE_t()
YTEB_OPTIONS%TZ0H_GREENROOF=TEB_Z0H_RULE_t()
YTEB_OPTIONS%CCH_BEM=' '
YTEB_OPTIONS%CBEM=' '
YTEB_OPTIONS%CTREE=' '
YTEB_OPTIONS%LGREENROOF=.FALSE.
YTEB_OPTIONS%LGREENROOF_EXT=.FALSE.
YTEB_OPTIONS%CTYPE_GARDEN='PROXY_NEW'
YTEB_OPTIONS%CTYPE_GREENROOF='PROXY_NEW'
YTEB_OPTIONS%LHYDRO=.FALSE.
YTEB_OPTIONS%LSOLAR_PANEL=.FALSE.
YTEB_OPTIONS%LCBS_SCHEME=.FALSE.
YTEB_OPTIONS%XTAU_HW_THRESH=0.5
YTEB_OPTIONS%XTAU_HW_WIDTH=0.25
YTEB_OPTIONS%NROOF_LAYER=0
YTEB_OPTIONS%NROAD_LAYER=0
YTEB_OPTIONS%NWALL_LAYER=0
YTEB_OPTIONS%CTYPE_WIND='DEF'
YTEB_OPTIONS%NUTC_HOUR=0
YTEB_OPTIONS%XTSTEP=0.
IF (LHOOK) CALL DR_HOOK("MODD_TEB_N:TEB_OPTIONS_INIT",1,ZHOOK_HANDLE)
END SUBROUTINE TEB_OPTIONS_INIT


!----------------------------------------------------------------------------
END MODULE MODD_TEB_OPTION_n
