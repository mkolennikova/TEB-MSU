!auto_modi:spll_urban_exch_coef.D
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      11/2026 -- OpenAI Codex
!!        Declare the optional exchange algorithm in the explicit interface.
!!      12/2026 -- OpenAI Codex
!!        Require a heat roughness rule and an exchange method.
MODULE MODI_URBAN_EXCH_COEF
INTERFACE
SUBROUTINE URBAN_EXCH_COEF(YZ0H, PTG, PQS, PEXNS, PEXNA, PTA, PQA,   &
                           PZREF, PUREF, PVMOD, PZ0,                            &
                           PRI, PCD, PCDN, PAC, PRA, PCH, ZZ0H, ilmo, HEXCH)
USE MODD_TEB_OPTION_n, ONLY : TEB_Z0H_RULE_t
IMPLICIT NONE
TYPE(TEB_Z0H_RULE_t), INTENT(IN)  :: YZ0H  ! thermal roughness rule
CHARACTER(LEN=6), INTENT(IN)      :: HEXCH ! exchange algorithm
REAL, DIMENSION(:), INTENT(IN)    :: PTG        ! surface temperature
REAL, DIMENSION(:), INTENT(IN)    :: PQS        ! surface specific humidity
REAL, DIMENSION(:), INTENT(IN)    :: PEXNS      ! surface exner function
REAL, DIMENSION(:), INTENT(IN)    :: PTA        ! temperature at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PQA        ! specific humidity
REAL, DIMENSION(:), INTENT(IN)    :: PEXNA      ! exner function
REAL, DIMENSION(:), INTENT(IN)    :: PVMOD      ! module of the horizontal wind
REAL, DIMENSION(:), INTENT(IN)    :: PZ0        ! roughness length for momentum
REAL, DIMENSION(:), INTENT(IN)    :: PZREF      ! reference height of the first
REAL, DIMENSION(:), INTENT(IN)    :: PUREF      ! reference height of the wind
REAL, DIMENSION(:), INTENT(OUT)   :: PRI        ! Richardson number
REAL, DIMENSION(:), INTENT(OUT)   :: PCD        ! drag coefficient for momentum
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN       ! neutral drag coefficient for momentum
REAL, DIMENSION(:), INTENT(OUT)   :: PAC        ! aerodynamical conductance
REAL, DIMENSION(:), INTENT(OUT)   :: PRA        ! aerodynamical resistance
REAL, DIMENSION(:), INTENT(OUT)   :: PCH        ! drag coefficient for heat
REAL, DIMENSION(:), INTENT(OUT)   :: ZZ0H       !
REAL, DIMENSION(:), INTENT(OUT)   :: ilmo       ! 1/length of Monin-Obukov

END SUBROUTINE URBAN_EXCH_COEF
END INTERFACE
END MODULE MODI_URBAN_EXCH_COEF
