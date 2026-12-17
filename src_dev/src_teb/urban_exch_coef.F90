!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt  
!SFX_LIC for details. version 1.
!     #########
SUBROUTINE URBAN_EXCH_COEF(YZ0H, PTG, PQS, PEXNS, PEXNA, PTA, PQA,   &
                           PZREF, PUREF, PVMOD, PZ0,                            &
                           PRI, PCD, PCDN, PAC, PRA, PCH, ZZ0H, ilmo, HEXCH)
!          #######################################################################
!
!!****  *URBAN_DRAG*  
!!
!!    PURPOSE
!!    -------
!
!     Computes the surface drag coefficients over roof, road or town
!     according several scientific formulations
!         
!     
!!**  METHOD
!!    ------
!
!
!
!
!!    EXTERNAL
!!    --------
!!
!!
!!    IMPLICIT ARGUMENTS
!!    ------------------
!!
!!      
!!    REFERENCE
!!    ---------
!!
!!      
!!    AUTHOR
!!    ------
!!
!!      V. Masson           * Meteo-France *
!!
!!    MODIFICATIONS
!!    -------------
!!      Original    01/2009    from urban_drag.f90 (modified by S.  Leroyer at CMC)
!         01/2009 (S. Leroyer) option (HZ0H) for z0h applied on roof, road and town
!!      B. Decharme    06/2009 limitation of Ri
!!      B. Decharme    09/2009 limitation of Ri in surface_ri.F90
!!      TEB-MSU development
!!      11/2026 -- OpenAI Codex
!!        Select the exchange algorithm independently of thermal roughness.
!!      12/2026 -- OpenAI Codex
!!        Compute heat roughness separately from the required exchange method.
!
!-------------------------------------------------------------------------------

USE MODD_TEB_OPTION_n, ONLY : TEB_Z0H_RULE_t
USE MODI_SURFACE_RI
USE MODI_SURFACE_CD
USE MODI_SURFACE_AERO_COND
USE MODI_WIND_THRESHOLD
!
USE MODD_CSTS, ONLY : XKARMAN
!
!
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
USE MODI_FLXSURF3BX
!
IMPLICIT NONE
!
TYPE(TEB_Z0H_RULE_t), INTENT(IN)  :: YZ0H  ! thermal roughness rule
CHARACTER(LEN=6), INTENT(IN)      :: HEXCH ! exchange algorithm
REAL, DIMENSION(:), INTENT(IN)    :: PTG        ! surface temperature
REAL, DIMENSION(:), INTENT(IN)    :: PQS        ! surface specific humidity
REAL, DIMENSION(:), INTENT(IN)    :: PEXNS      ! surface exner function
REAL, DIMENSION(:), INTENT(IN)    :: PTA        ! temperature at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PQA        ! specific humidity
                                                ! at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PEXNA      ! exner function
                                                ! at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PVMOD      ! module of the horizontal wind
!
REAL, DIMENSION(:), INTENT(IN)    :: PZ0    ! roughness length for momentum
REAL, DIMENSION(:), INTENT(IN)    :: PZREF  ! reference height of the first
                                            ! atmospheric level
REAL, DIMENSION(:), INTENT(IN)    :: PUREF  ! reference height of the wind
!                                             ! NOTE this is different from ZZREF
!                                             ! ONLY in stand-alone/forced mode,
!                                             ! NOT when coupled to a model (MesoNH)
REAL, DIMENSION(:), INTENT(OUT)   :: PRI  ! Richardson number
!
REAL, DIMENSION(:), INTENT(OUT)   :: PCD   ! drag coefficient for momentum
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN  ! neutral drag coefficient for momentum
REAL, DIMENSION(:), INTENT(OUT)   :: PAC   ! aerodynamical conductance
REAL, DIMENSION(:), INTENT(OUT)   :: PRA   ! aerodynamical resistance
REAL, DIMENSION(:), INTENT(OUT)   :: PCH   ! drag coefficient for heat
REAL, DIMENSION(:), INTENT(OUT)   :: ZZ0H  ! roughness length for heat
REAL, DIMENSION(:), INTENT(OUT)   :: ilmo  ! 1/length of Monin-Obukov
!
!* local variables
!
REAL,DIMENSION(SIZE(PTA)) :: CMU, CTU, FTEMP, FVAP
REAL,DIMENSION(SIZE(PTA)) :: UE, FCOR, HBL, LZZ0, LZZ0T, FM, FH
REAL,DIMENSION(SIZE(PTA)) :: ZTA, ZTG, ZVMOD, ZDIRCOSZW
INTEGER :: N
REAL(KIND=JPRB) :: ZHOOK_HANDLE
!-------------------------------------------------------------------------------
!
IF (LHOOK) CALL DR_HOOK('URBAN_EXCH_COEF',0,ZHOOK_HANDLE)
!
!*      1.     Thermal roughness
!              -----------------
!
! Use the same thresholded wind for a Reynolds-number rule and DELAGE.
ZVMOD = PVMOD
IF (YZ0H%CFORM /= 'RATIO' .OR. HEXCH == 'DELAGE') ZVMOD = WIND_THRESHOLD(PVMOD,PUREF)
CALL COMPUTE_Z0H(YZ0H, PZ0, PUREF, ZVMOD, ZZ0H)
!
!*      2.     Exchange coefficients at the specified roughness
!              ------------------------------------------------
!
SELECT CASE (HEXCH)
CASE ('MASC95')
  ZDIRCOSZW=1.           ! no orography slope effect taken into account in TEB
  CALL SURFACE_RI(PTG, PQS, PEXNS, PEXNA, PTA, PQA,   &
                  PZREF, PUREF, ZDIRCOSZW, PVMOD, PRI )
  CALL SURFACE_CD(PRI, PZREF, PUREF, PZ0, ZZ0H, PCD, PCDN)
  CALL SURFACE_AERO_COND(PRI, PZREF, PUREF, PVMOD, PZ0, ZZ0H, PAC, PRA, PCH)
CASE ('DELAGE')
  FCOR(:)=1.0372462E-04
  N=SIZE(PTA)
  ZTA = PTA/PEXNA
  ZTG = PTG/PEXNS
  CALL FLXSURF3BX( CMU, CTU, PRI, FTEMP, FVAP, ILMO,  &
                    UE, FCOR, ZTA, PQA,                &
                    PUREF, PZREF, ZVMOD, ZTG, PQS,      &
                    HBL, PZ0, ZZ0H,                   &
                    LZZ0, LZZ0T, FM, FH, N             )
  PCD(:) = (CMU(:)/UE(:))**2
  PCDN(:) = (XKARMAN/LOG(PUREF(:)/PZ0(:)))**2
  PAC(:) = (CMU(:)*CTU(:)/UE(:)**2) * ZVMOD(:)
  PRA(:) = 1. / PAC(:)
  PCH(:) = 1. / (PRA(:) * ZVMOD(:))
CASE DEFAULT
  ERROR STOP 'URBAN_EXCH_COEF: expected MASC95 or DELAGE for HEXCH'
END SELECT
IF (LHOOK) CALL DR_HOOK('URBAN_EXCH_COEF',1,ZHOOK_HANDLE)


CONTAINS

SUBROUTINE COMPUTE_Z0H(YRULE, PZ0M, PHEIGHT, PWIND, PZ0H)
TYPE(TEB_Z0H_RULE_t), INTENT(IN) :: YRULE
REAL, DIMENSION(:), INTENT(IN) :: PZ0M, PHEIGHT, PWIND
REAL, DIMENSION(:), INTENT(OUT) :: PZ0H
REAL, DIMENSION(SIZE(PZ0M)) :: ZUSTAR

SELECT CASE (YRULE%CFORM)
CASE ('RATIO')
  PZ0H = PZ0M / YRULE%XRATIO
CASE ('BRUT82','KANDA07')
  ! Neutral first guess of u* for the roughness Reynolds number.
  ZUSTAR(:) = 0.4 * PWIND(:) / LOG( PHEIGHT/PZ0M(:) )
  IF (YRULE%CFORM=='KANDA07') THEN
    PZ0H(:) = PZ0M(:) * 7.4 * EXP( - 1.29 *( PZ0M(:)*ZUSTAR(:)/1.461e-5)**0.25)
  ELSE
    PZ0H(:) = PZ0M(:) * 7.4 * EXP( - 2.46 *( PZ0M(:)*ZUSTAR(:)/1.461e-5)**0.25)
  END IF
CASE DEFAULT
  ERROR STOP 'COMPUTE_Z0H: expected RATIO, BRUT82 or KANDA07'
END SELECT
END SUBROUTINE COMPUTE_Z0H

END SUBROUTINE URBAN_EXCH_COEF
