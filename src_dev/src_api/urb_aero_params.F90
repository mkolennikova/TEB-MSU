!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!     ##############################
       MODULE MODI_URB_AERO_PARAMS
!     ##############################
!!
!!****  *MODI_URB_AERO_PARAMS* - z0 and zd of the urban surface from the namelist
!!
!!    PURPOSE
!!    -------
!!    Resolves the specifications for the roughness length z0 and the
!!    displacement height zd. The offline namelist supplies them as
!!    teb_ctype_z0_town and teb_ctype_zd_town.
!!
!!    Moved out of MODI_CALL_DRIVER (P-C1b) so that the container layer TEB_HOST
!!    can derive the aerodynamic parameters in TEB_FILL_DERIVED.
!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- Mikhail Varentsov (MV)
!!        Extract configurable urban roughness/displacement calculations,
!!        including Macdonald (1998), from the driver into a shared module.
!!      12/2026 -- OpenAI Codex
!!        Apply the resolved neutral town length rules for each column.
!!        Leave expression parsing and Macdonald aliases to the option reader.
!!------------------------------------------------------------------------------
USE MODD_CSTS, ONLY : XKARMAN
USE MODD_TEB_OPTION_n, ONLY : TEB_TOWN_LENGTH_RULE_t
!
IMPLICIT NONE
!
CONTAINS
!
SUBROUTINE URB_AERO_PARAMS(TZ0, TZD, PBLD_HEIGHT, PBLD_FRAC, PFAI, PZ0, PZD)
! Apply independent rules to one column. The Macdonald roughness formula
! computes its own displacement, independently of the selected TZD rule.
TYPE(TEB_TOWN_LENGTH_RULE_t), INTENT(IN) :: TZ0, TZD
REAL, DIMENSION(:),   INTENT(IN)  :: PBLD_HEIGHT, PBLD_FRAC
REAL, DIMENSION(:,:), INTENT(IN)  :: PFAI
REAL, DIMENSION(:),   INTENT(OUT) :: PZ0, PZD

CHARACTER(LEN=6) :: CLAYOUT
REAL :: ZLAMBDA_P, ZLAMBDA_F

CALL URB_AERO_ONE(TZ0, PBLD_HEIGHT, PZ0, CLAYOUT)
IF (CLAYOUT /= ' ') THEN
  ! Isotropic frontal area index, averaged over the eight directions.
  ZLAMBDA_P = SUM(PBLD_FRAC) / REAL(SIZE(PBLD_FRAC))
  ZLAMBDA_F = SUM(PFAI) / REAL(SIZE(PFAI))
  PZ0 = URB_Z0_MACDONALD(PBLD_HEIGHT, ZLAMBDA_P, ZLAMBDA_F, CLAYOUT)
END IF

CALL URB_AERO_ONE(TZD, PBLD_HEIGHT, PZD, CLAYOUT)
IF (CLAYOUT /= ' ') THEN
  ZLAMBDA_P = SUM(PBLD_FRAC) / REAL(SIZE(PBLD_FRAC))
  PZD = URB_ZD_MACDONALD(PBLD_HEIGHT, ZLAMBDA_P, CLAYOUT)
END IF
END SUBROUTINE URB_AERO_PARAMS

SUBROUTINE URB_AERO_ONE(RULE, PBLD_HEIGHT, PVALUE, CLAYOUT)
! Return the length directly or select the layout for the Macdonald formula.
TYPE(TEB_TOWN_LENGTH_RULE_t), INTENT(IN) :: RULE
REAL, DIMENSION(:), INTENT(IN)  :: PBLD_HEIGHT
REAL, DIMENSION(:), INTENT(OUT) :: PVALUE
CHARACTER(LEN=*),   INTENT(OUT) :: CLAYOUT

CLAYOUT = ' '
SELECT CASE (RULE%CFORM)
CASE ('METRES')
  PVALUE = RULE%XVALUE
CASE ('MULTIPLY_H')
  PVALUE = RULE%XVALUE * PBLD_HEIGHT
CASE ('DIVIDE_H')
  PVALUE = PBLD_HEIGHT / RULE%XVALUE
CASE ('MAC1998')
  CLAYOUT = 'STAG'
CASE ('MAC1998SQ')
  CLAYOUT = 'SQUARE'
CASE DEFAULT
  ERROR STOP 'URB_AERO_ONE: invalid town length rule'
END SELECT
END SUBROUTINE URB_AERO_ONE

FUNCTION URB_ZD_MACDONALD(PBLD_HEIGHT, PLAMBDA_P, CWHERE) RESULT(PZD)
! Displacement height after Macdonald et al. (1998), eq. (23):
!   d/H = 1 + A^(-lambda_p) * (lambda_p - 1)
! with A = 4.43 for staggered arrays and A = 3.59 for square arrays.
! DOI 10.1016/S1352-2310(97)00403-2
REAL, DIMENSION(:), INTENT(IN) :: PBLD_HEIGHT  ! building height (m)
REAL,             INTENT(IN)   :: PLAMBDA_P    ! plan area index (-)
CHARACTER(LEN=*), INTENT(IN)   :: CWHERE       ! 'STAG' or 'SQUARE'
REAL, DIMENSION(SIZE(PBLD_HEIGHT)) :: PZD

REAL :: ZA

ZA = 4.43
IF (TRIM(CWHERE) == 'SQUARE') ZA = 3.59

! degenerate cases: no buildings, or a fully built-up surface
IF (PLAMBDA_P <= 0.) THEN
  PZD(:) = 0.
  RETURN
ENDIF
IF (PLAMBDA_P >= 1.) THEN
  PZD(:) = PBLD_HEIGHT
  RETURN
ENDIF

PZD = PBLD_HEIGHT * (1. + ZA**(-PLAMBDA_P) * (PLAMBDA_P - 1.))
END FUNCTION URB_ZD_MACDONALD

FUNCTION URB_Z0_MACDONALD(PBLD_HEIGHT, PLAMBDA_P, PLAMBDA_F, CWHERE) RESULT(PZ0)
! Roughness length after Macdonald et al. (1998), eq. (22):
!   z0/H = (1 - d/H) * exp( -( 0.5*beta*(Cd/kappa**2)*(1 - d/H)*lambda_f )**(-0.5) )
! with Cd = 1.2, kappa = 0.4 (von Karman) and beta = 1.0 for staggered arrays
! or beta = 0.55 for square arrays.
! DOI 10.1016/S1352-2310(97)00403-2
REAL, DIMENSION(:), INTENT(IN) :: PBLD_HEIGHT  ! building height (m)
REAL,             INTENT(IN)   :: PLAMBDA_P    ! plan area index (-)
REAL,             INTENT(IN)   :: PLAMBDA_F    ! frontal area index (-)
CHARACTER(LEN=*), INTENT(IN)   :: CWHERE       ! 'STAG' or 'SQUARE'
REAL, DIMENSION(SIZE(PBLD_HEIGHT)) :: PZ0

REAL :: ZBETA, ZCD, ZKAPPA, ZLAMBDA
REAL, DIMENSION(SIZE(PBLD_HEIGHT)) :: ZD, ZONE_MINUS_D, ZINNER

ZBETA  = 1.0
IF (TRIM(CWHERE) == 'SQUARE') ZBETA = 0.55
ZCD    = 1.2
ZKAPPA = XKARMAN

! degenerate cases: no buildings or no frontal area -> smooth surface
IF (PLAMBDA_P <= 0. .OR. PLAMBDA_F <= 0.) THEN
  PZ0(:) = 1.E-3
  RETURN
ENDIF
ZLAMBDA = MIN(PLAMBDA_P, 0.999)

! displacement height and the factor (1 - d/H)
ZD           = URB_ZD_MACDONALD(PBLD_HEIGHT, ZLAMBDA, CWHERE)
ZONE_MINUS_D = 1. - ZD / PBLD_HEIGHT
IF (MINVAL(ZONE_MINUS_D) <= 0.) THEN
  PZ0(:) = 1.E-3
  RETURN
ENDIF

! inner expression of eq. (22)
ZINNER = 0.5 * ZBETA * (ZCD / ZKAPPA**2) * ZONE_MINUS_D * PLAMBDA_F
IF (MINVAL(ZINNER) <= 0.) THEN
  PZ0(:) = 1.E-3
  RETURN
ENDIF

PZ0 = PBLD_HEIGHT * ZONE_MINUS_D * EXP(-(ZINNER**(-0.5)))
END FUNCTION URB_Z0_MACDONALD

!
END MODULE MODI_URB_AERO_PARAMS
