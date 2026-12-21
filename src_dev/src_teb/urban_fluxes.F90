!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt  
!SFX_LIC for details. version 1.
!     #########
    SUBROUTINE URBAN_FLUXES(TOPTS, TSTATE, BSTATE, DMT, HIMPLICIT_WIND, PT_CANYON, PPEW_A_COEF, PPEW_B_COEF,      &
                            PEXNS, PRHOA, PVMOD, PH_TRAFFIC, PLE_TRAFFIC, PAC_WL, PCD, PDF_RF,        &
                            PDN_RF, PDF_RD, PDN_RD, PRNSN_RF, PHSN_RF, PLESN_RF, PGSN_RF,             &
                            PRNSN_RD, PHSN_RD, PLESN_RD, PGSN_RD, PMELT_RF, PDQS_RF, PMELT_RD_TILE,   &
                            PDQS_RD, PDQS_WL_A, PDQS_WL_B, PFLX_BLD_RF, PFLX_BLD_WL_A,                &
                            PFLX_BLD_WL_B, PFLX_BLD_FL, PFLX_BLD_MA, PE_SHADING, PLEW_RF,             &
                            PRN_GR, PH_GR, PLE_GR, PGFLUX_GR,                                         &
                            PLEW_RD, PLE_WL_A, PLE_WL_B, PMELT_BLT, PUSTAR_TWN                        , TPARAMS, BPARAMS)
!   ##########################################################################
!
!!****  *URBAN_FLUXES* computes fluxes on urbanized surfaces  
!!
!!    PURPOSE
!!    -------
!         
!     
!!**  METHOD
!     ------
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
!!    MODD_CST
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
!!      Original    23/01/98 
!!                     12/02 (A. Lemonsu) modifications of emissivity and Tstown
!!                     07/07 (P. LeMoigne) expression of latent heat fluxes as 
!!                           functions of w'theta' instead of w'T'
!!                     17/10 (G. Pigeon)  computation of anthropogenic heat due
!!                            to domestic heating
!!      Modified    09/2012 : B. Decharme New wind implicitation
!!      TEB-MSU development
!!      09/2026 -- mvarentsov
!!        Make road-puddle and roof-water flux aggregation consistent with the
!!        shared water reservoirs and snowmelt transfer.
!!      10/2026 -- mvarentsov
!!        Separate static TEB/BEM parameters from prognostic state and pass the
!!        parameter/state containers explicitly.
!!      11/2026 -- mvarentsov
!!        Add opt-in upstream-consistency comparison paths for validation of
!!        inherited formulas.
!!      12/2026 -- mvarentsov
!!        Read building parameters when computing surface fluxes.
!-------------------------------------------------------------------------------
!
!*       0.     DECLARATIONS
!               ------------
!
USE MODD_TEB_OPTION_n, ONLY : TEB_OPTIONS_t
USE MODD_TEB_n, ONLY : TEB_t
USE MODD_BEM_n, ONLY : BEM_t
USE MODD_DIAG_MISC_TEB_n, ONLY : DIAG_MISC_TEB_t
!
USE MODD_SURF_PAR, ONLY : XUNDEF
USE MODD_CSTS,     ONLY : XCPD
!
USE YOMHOOK   ,ONLY : LHOOK,   DR_HOOK
USE PARKIND1  ,ONLY : JPRB
!
USE MODD_TEB_PARAMS_n, ONLY : TEB_PARAMS_t
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_t
IMPLICIT NONE
TYPE(TEB_PARAMS_t), INTENT(IN) :: TPARAMS
TYPE(BEM_PARAMS_t), INTENT(IN) :: BPARAMS  ! Building inputs and indoor geometry

!
!*      0.1    declarations of arguments
!
TYPE(TEB_OPTIONS_t), INTENT(IN)    :: TOPTS
TYPE(TEB_t), INTENT(INOUT) :: TSTATE
TYPE(BEM_t), INTENT(INOUT) :: BSTATE
TYPE(DIAG_MISC_TEB_t), INTENT(INOUT) :: DMT
!
CHARACTER(LEN=*),     INTENT(IN)  :: HIMPLICIT_WIND  ! wind implicitation option
!                                                     ! 'OLD' = direct
!                                                     ! 'NEW' = Taylor serie, order 1
REAL, DIMENSION(:), INTENT(IN)    :: PT_CANYON  ! canyon air temperature

REAL, DIMENSION(:), INTENT(IN)    :: PPEW_A_COEF  ! implicit coefficients
REAL, DIMENSION(:), INTENT(IN)    :: PPEW_B_COEF  ! for wind coupling
REAL, DIMENSION(:), INTENT(IN)    :: PEXNS        ! surface exner function

REAL, DIMENSION(:), INTENT(IN)    :: PRHOA       ! air density
                                                 ! at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PVMOD       ! module of the horizontal wind
REAL, DIMENSION(:), INTENT(IN)    :: PH_TRAFFIC  ! anthropogenic sensible
!                                                  ! heat fluxes due to traffic
REAL, DIMENSION(:), INTENT(IN)    :: PLE_TRAFFIC  ! anthropogenic latent
!                                                  ! heat fluxes due to traffic
REAL, DIMENSION(:), INTENT(IN)    :: PAC_WL  ! surface conductance
!                                                 ! for heat transfer
!                                                 ! between wall and canyon
REAL, DIMENSION(:), INTENT(IN)    :: PCD     ! drag coefficient
REAL, DIMENSION(:), INTENT(IN)    :: PDF_RF  ! snow-free    roof fraction
REAL, DIMENSION(:), INTENT(IN)    :: PDN_RF  ! snow-covered roof fraction
REAL, DIMENSION(:), INTENT(IN)    :: PDF_RD  ! snow-free    road fraction
REAL, DIMENSION(:), INTENT(IN)    :: PDN_RD  ! snow-covered road fraction
!
REAL, DIMENSION(:), INTENT(IN)    :: PRNSN_RF  ! net radiation over snow
REAL, DIMENSION(:), INTENT(IN)    :: PHSN_RF   ! sensible heat flux over snow
REAL, DIMENSION(:), INTENT(IN)    :: PLESN_RF  ! latent heat flux over snow
REAL, DIMENSION(:), INTENT(IN)    :: PGSN_RF   ! flux under the snow
REAL, DIMENSION(:), INTENT(IN)    :: PRNSN_RD  ! net radiation over snow
REAL, DIMENSION(:), INTENT(IN)    :: PHSN_RD   ! sensible heat flux over snow
REAL, DIMENSION(:), INTENT(IN)    :: PLESN_RD  ! latent heat flux over snow
REAL, DIMENSION(:), INTENT(IN)    :: PGSN_RD   ! flux under the snow
!
REAL, DIMENSION(:), INTENT(IN)    :: PMELT_RF       ! snow melting on roof
REAL, DIMENSION(:), INTENT(IN)    :: PDQS_RF        ! storage inside roofs
REAL, DIMENSION(:), INTENT(IN)    :: PMELT_RD_TILE  ! road snow melt (kg/m2 road/s)
REAL, DIMENSION(:), INTENT(IN)    :: PDQS_RD        ! storage inside roads
REAL, DIMENSION(:), INTENT(IN)    :: PDQS_WL_A      ! storage inside walls
REAL, DIMENSION(:), INTENT(IN)    :: PDQS_WL_B      ! storage inside walls
REAL, DIMENSION(:), INTENT(IN)    :: PFLX_BLD_RF    ! heat flx from bld to roof
REAL, DIMENSION(:), INTENT(IN)    :: PFLX_BLD_WL_A  ! heat flx from bld to wall A
REAL, DIMENSION(:), INTENT(IN)    :: PFLX_BLD_WL_B  ! heat flx from bld to wall B
REAL, DIMENSION(:), INTENT(IN)    :: PFLX_BLD_FL    ! heat flx from bld to floor
REAL, DIMENSION(:), INTENT(IN)    :: PFLX_BLD_MA    ! heat flx from bld to mass
REAL, DIMENSION(:), INTENT(IN)    :: PE_SHADING     ! energy not ref., nor absorbed, nor
                                                    !trans. by glazing [W
                                                    !m-2(win)]
!
REAL, DIMENSION(:), INTENT(IN)   :: PLEW_RF     ! latent heat flux over snow-free roof
REAL, DIMENSION(:), INTENT(IN)   :: PLEW_RD     ! latent heat flux of snow-free road
REAL, DIMENSION(:), INTENT(IN)    :: PRN_GR     ! net radiation over greenroof
REAL, DIMENSION(:), INTENT(IN)    :: PH_GR      ! sensible heat flux over greenroof
REAL, DIMENSION(:), INTENT(IN)    :: PLE_GR     ! latent heat flux over greenroof
REAL, DIMENSION(:), INTENT(IN)    :: PGFLUX_GR  ! flux through the greenroof
!
REAL, DIMENSION(:), INTENT(OUT)   :: PLE_WL_A  ! latent heat flux over wall
REAL, DIMENSION(:), INTENT(OUT)   :: PLE_WL_B  ! latent heat flux over wall
!
REAL, DIMENSION(:), INTENT(OUT)   :: PMELT_BLT  ! snow melting for town
!
REAL, DIMENSION(:), INTENT(OUT)   :: PUSTAR_TWN  ! friction velocity over town
!
!*      0.2    declarations of local variables
!
REAL, DIMENSION(SIZE(PRHOA)) :: ZH_RF_SNFREE
REAL, DIMENSION(SIZE(PRHOA)) :: ZRN_RF_SNFREE
REAL, DIMENSION(SIZE(PRHOA)) :: ZUSTAR2  ! square of friction velocity (m2/s2)
REAL, DIMENSION(SIZE(PRHOA)) :: ZVMOD    ! Wind
REAL, DIMENSIOn(SIZE(PRHOA)) :: ZINTER
!
REAL(KIND=JPRB) :: ZHOOK_HANDLE
!
!-------------------------------------------------------------------------------
IF (LHOOK) CALL DR_HOOK('URBAN_FLUXES',0,ZHOOK_HANDLE)
!
!*      1.     Fluxes at snow-free roofs
!              -------------------------
!
!                                            net radiation
!
!
ZRN_RF_SNFREE(:) = DMT%XABS_SW_ROOF(:) + DMT%XABS_LW_ROOF(:)
!
!                                            sensible heat flux
!
ZH_RF_SNFREE(:) = DMT%XH_ROOF(:)
!
!-------------------------------------------------------------------------------
!
!*      2.     Fluxes at snow-free roads
!              -------------------------
!
!                                            net radiation
!
DMT%XRN_ROAD(:) = DMT%XABS_SW_ROAD(:) + DMT%XABS_LW_ROAD(:)
!
!-------------------------------------------------------------------------------
!
!*      3.     Fluxes at walls
!              ---------------
!
!                                            net radiation
!
DMT%XRN_WALL_A(:) = DMT%XABS_SW_WALL_A(:) + DMT%XABS_LW_WALL_A(:)
DMT%XRN_WALL_B(:) = DMT%XABS_SW_WALL_B(:) + DMT%XABS_LW_WALL_B(:)
!
IF (TOPTS%CBEM=="BEM") THEN
  ZINTER(:) = DMT%XABS_SW_WIN (:) + DMT%XABS_LW_WIN (:)
  DMT%XRN_WALL_A(:) = DMT%XRN_WALL_A(:) * (1.-BPARAMS%XGR(:))  + ZINTER(:) * BPARAMS%XGR(:)
  DMT%XRN_WALL_B(:) = DMT%XRN_WALL_B(:) * (1.-BPARAMS%XGR(:))  + ZINTER(:) * BPARAMS%XGR(:)
ENDIF
!
!                                            heat flux into the ground
!
DMT%XGFLUX_WALL_A(:) = DMT%XRN_WALL_A(:) - DMT%XH_WALL_A(:)            
DMT%XGFLUX_WALL_B(:) = DMT%XRN_WALL_B(:) - DMT%XH_WALL_B(:)            
!
!                                            sensible heat flux
!
!before -> PH_WL in [W.m-2(wall)]
ZINTER(:) = PAC_WL(:)*XCPD*PRHOA(:)/PEXNS(:) * (BSTATE%XT_WIN1(:)-PT_CANYON(:)) + PE_SHADING(:)
!
DMT%XH_WALL_A(:) = (1. - BPARAMS%XGR(:)) * DMT%XH_WALL_A(:) + BPARAMS%XGR(:) * ZINTER(:)
DMT%XH_WALL_B(:) = (1. - BPARAMS%XGR(:)) * DMT%XH_WALL_B(:) + BPARAMS%XGR(:) * ZINTER(:)
!
IF (TOPTS%CBEM=="BEM") THEN
  ZINTER(:) = BPARAMS%XF_WASTE_CAN(:) * DMT%XH_WASTE(:) / TPARAMS%XWALL_O_HOR(:)
  DMT%XH_WALL_A(:) = DMT%XH_WALL_A(:) + ZINTER(:)
  DMT%XH_WALL_B(:) = DMT%XH_WALL_B(:) + ZINTER(:)
ENDIF
!
IF (TOPTS%CBEM=="BEM") THEN
  !after PH_WALL in [W.m-2(facade=wall + win)]
  ZINTER(:) = BPARAMS%XF_WASTE_CAN(:) * DMT%XLE_WASTE(:) / TPARAMS%XWALL_O_HOR(:)
ELSE
  ZINTER(:) = 0.
ENDIF
PLE_WL_A(:) = ZINTER(:)
PLE_WL_B(:) = ZINTER(:)
!
!-------------------------------------------------------------------------------
!
!*      4.     Snow-free and snow-covered surfaces averaging
!              ---------------------------------------------
!
!* the road energy budget (ROAD_LAYER_E_BUDGET) is written in the tile-mean
!* formulation: its outputs DMT%XH_ROAD and PLEW_RD are per m2 of ROAD (the
!* snow-free fraction 1-PDN_RD is already inside ZRHO_ACF_R/ZRHO_ACF_R_WAT of
!* the budget), so no PDF_RD weight is applied to them here. The snow fluxes
!* PHSN_RD/PLESN_RD/PGSN_RD are per m2 of SNOW and are combined with one PDN_RD
!* weight only. DMT%XRN_ROAD is per m2 of snow-free surface here (re-shuffled
!* below), so it keeps its PDF_RD weight in the ground heat flux.
!*      4.1    Roads
!              -----
!
!                                            heat flux into the ground
!
#ifdef TEB_UPSTREAM_CONS_BUGS
! D3: reproduce the second snow-free weight on road turbulent fluxes.
DMT%XGFLUX_ROAD (:) = PDF_RD(:) * (DMT%XRN_ROAD(:) - DMT%XH_ROAD(:) - PLEW_RD(:)) &
  + PDN_RD(:) * PGSN_RD(:)
#else
DMT%XGFLUX_ROAD (:) =  PDF_RD(:) * DMT%XRN_ROAD(:) - DMT%XH_ROAD (:) - PLEW_RD(:) &
  + PDN_RD(:) * PGSN_RD(:)
#endif
!
!                                            net radiation
!
DMT%XRN_ROAD(:) = DMT%XRN_ROAD(:) * PDF_RD(:) + PRNSN_RD(:) * PDN_RD(:)
!
!                                            sensible heat flux
!                                            total latent heat of evaporation from
!                                            the road (snow free + snow)
!
! sensible heat flux
!

#ifdef TEB_UPSTREAM_CONS_BUGS
DMT%XH_ROAD  (:) = DMT%XH_ROAD (:) * PDF_RD(:) + PHSN_RD(:) * PDN_RD(:)
#else
DMT%XH_ROAD  (:) = DMT%XH_ROAD (:)          + PHSN_RD(:) * PDN_RD(:)
#endif
! total latent heat of evaporation from  the road (snow free + snow)
!
#ifdef TEB_UPSTREAM_CONS_BUGS
DMT%XLE_ROAD (:) = PLEW_RD(:) * PDF_RD(:) + PLESN_RD(:) * PDN_RD(:)
#else
DMT%XLE_ROAD (:) = PLEW_RD(:)               + PLESN_RD(:) * PDN_RD(:)
#endif
!
!*      4.2    Roofs
!              -----
!
!                                            heat flux into the ground
!
  
DMT%XGFLUX_STRLROOF(:) =  PDF_RF(:) * (ZRN_RF_SNFREE(:) - ZH_RF_SNFREE(:) - PLEW_RF(:)) + PDN_RF(:) *  PGSN_RF(:)  
DMT%XGFLUX_ROOF    (:) = (1.-TPARAMS%XGREENROOF(:)) * DMT%XGFLUX_STRLROOF(:) + TPARAMS%XGREENROOF(:) * PGFLUX_GR(:)
!
!
!                                            net radiation
! 
DMT%XRN_STRLROOF   (:) = ZRN_RF_SNFREE(:) * PDF_RF(:) + PRNSN_RF(:) * PDN_RF(:)
DMT%XRN_ROOF       (:) = (1.-TPARAMS%XGREENROOF(:)) * DMT%XRN_STRLROOF(:) + TPARAMS%XGREENROOF(:) * PRN_GR(:)
!
!                                            sensible heat flux
!                                            total latent heat of evaporation from
!                                            the roof (snow free + snow)
!
! sensible heat flux
!
DMT%XH_STRLROOF    (:) = DMT%XH_ROOF(:) * PDF_RF(:) + PHSN_RF(:)  * PDN_RF(:)
DMT%XH_ROOF        (:) = (1.-TPARAMS%XGREENROOF(:)) * DMT%XH_STRLROOF(:) + TPARAMS%XGREENROOF(:) * PH_GR(:)
!
!
  
! total latent heat of evaporation from the roof (snow free + snow)
!
DMT%XLE_STRLROOF   (:) = PLEW_RF(:) * PDF_RF(:)  + PLESN_RF(:) * PDN_RF(:)
DMT%XLE_ROOF       (:) = (1.-TPARAMS%XGREENROOF(:)) * DMT%XLE_STRLROOF(:) + TPARAMS%XGREENROOF(:) * PLE_GR(:) 
!
IF (TOPTS%CBEM=="BEM") THEN
  DMT%XH_ROOF (:) = DMT%XH_ROOF (:) + (1 - BPARAMS%XF_WASTE_CAN(:)) * DMT%XH_WASTE (:)/TPARAMS%XBLD(:)
  DMT%XLE_ROOF(:) = DMT%XLE_ROOF(:) + (1 - BPARAMS%XF_WASTE_CAN(:)) * DMT%XLE_WASTE(:)/TPARAMS%XBLD(:)
ENDIF

!-------------------------------------------------------------------------------
!
!*      5.     Momentum fluxes
!              ---------------
!
PUSTAR_TWN(:) = XUNDEF
!
IF (.NOT. TOPTS%LCANOPY) THEN
  !
  ZUSTAR2(:) = 0.0
  ZVMOD  (:) = PVMOD(:)
  !
  IF(HIMPLICIT_WIND=='OLD')THEN 
    ! old implicitation
    ZUSTAR2(:) = (PCD(:)*PVMOD(:)*PPEW_B_COEF(:))/ (1.0-PRHOA(:)*PCD(:)*PVMOD(:)*PPEW_A_COEF(:))
  ELSE
    ! new implicitation
    ZUSTAR2(:) = (PCD(:)*PVMOD(:)*(2.*PPEW_B_COEF(:)-PVMOD(:)))/ &
      (1.0-2.0*PRHOA(:)*PCD(:)*PVMOD(:)*PPEW_A_COEF(:))
    !                   
    ZVMOD(:) = PRHOA(:)*PPEW_A_COEF(:)*ZUSTAR2(:) + PPEW_B_COEF(:)
    ZVMOD(:) = MAX(ZVMOD(:),0.)
    !
    WHERE(PPEW_A_COEF(:)/= 0.)
      ZUSTAR2(:) = MAX( ( ZVMOD(:) - PPEW_B_COEF(:) ) / (PRHOA(:)*PPEW_A_COEF(:)), 0.)
    ENDWHERE
    !               
  ENDIF
  !
  PUSTAR_TWN(:) = SQRT(ZUSTAR2(:))     
  !  
ENDIF
!
!-------------------------------------------------------------------------------
!
!*      6.     Averaged fluxes
!              ---------------
!
!*      6.1    Built fraction
!              --------------
!
DMT%XRN_BLT (:)    = ( TPARAMS%XBLD(:)        * DMT%XRN_ROOF(:)        &
                       +     TPARAMS%XROAD(:)       * DMT%XRN_ROAD(:)        &
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * DMT%XRN_WALL_A(:)      &
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * DMT%XRN_WALL_B(:))     &
  / (TPARAMS%XROAD(:) + TPARAMS%XBLD(:))
!
DMT%XH_BLT  (:)    = ( TPARAMS%XBLD(:)        * DMT%XH_ROOF(:)         &
                       +     TPARAMS%XROAD(:)       * DMT%XH_ROAD(:)         &
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * DMT%XH_WALL_A(:)       &   
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * DMT%XH_WALL_B(:))      &   
  / (TPARAMS%XROAD(:) + TPARAMS%XBLD(:))
!
DMT%XLE_BLT (:)    = ( TPARAMS%XBLD(:)        * DMT%XLE_ROOF (:)       &
                       +     TPARAMS%XROAD(:)       * DMT%XLE_ROAD (:)       &
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * PLE_WL_A (:)     & 
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * PLE_WL_B (:))    & 
  / (TPARAMS%XROAD(:) + TPARAMS%XBLD(:))
!
DMT%XGFLUX_BLT (:) = ( TPARAMS%XBLD(:)        * DMT%XGFLUX_ROOF (:)    &
                       +     TPARAMS%XROAD(:)       * DMT%XGFLUX_ROAD (:)    &
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * DMT%XGFLUX_WALL_A (:)  &
                       + 0.5*TPARAMS%XWALL_O_HOR(:) * DMT%XGFLUX_WALL_B (:)) &
  / (TPARAMS%XROAD(:) + TPARAMS%XBLD(:))
!
PMELT_BLT  (:) = (     TPARAMS%XBLD(:)         * PMELT_RF(:) * PDN_RF(:)  &
                       +    TPARAMS%XROAD(:)        * PMELT_RD_TILE(:))       &
  / (TPARAMS%XROAD(:) + TPARAMS%XBLD(:))
!
DMT%XDQS_TOWN  (:) = (  TPARAMS%XBLD(:)         * PDQS_RF (:)      &
                        +      TPARAMS%XROAD(:)      * PDQS_RD (:)      &
                        + 0.5*TPARAMS%XWALL_O_HOR(:) * PDQS_WL_A (:)    &
                        + 0.5*TPARAMS%XWALL_O_HOR(:) * PDQS_WL_B (:) )  &
  / (TPARAMS%XROAD(:) + TPARAMS%XBLD(:))
!
IF (TOPTS%CBEM == "DEF") THEN
  DMT%XQF_BLD(:) = ( ZH_RF_SNFREE(:) + PLEW_RF(:) +          & 
                     PDQS_RF(:) - ZRN_RF_SNFREE(:)  ) * PDF_RF(:) &
    + ( PDQS_RF(:) - PGSN_RF      (:)  ) * PDN_RF(:) &
    + 0.5*TPARAMS%XWALL_O_HOR(:)/TPARAMS%XBLD(:) * ( DMT%XH_WALL_A(:) + PLE_WL_A(:) + PDQS_WL_A(:) - DMT%XRN_WALL_A(:) ) &
    + 0.5*TPARAMS%XWALL_O_HOR(:)/TPARAMS%XBLD(:) * ( DMT%XH_WALL_B(:) + PLE_WL_B(:) + PDQS_WL_B(:) - DMT%XRN_WALL_B(:) )
  DMT%XFLX_BLD(:)= XUNDEF
ELSEIF (TOPTS%CBEM == "BEM") THEN
  DMT%XQF_BLD(:) = DMT%XQIN(:)*BPARAMS%XN_FLOOR(:) + DMT%XHVAC_COOL(:) + DMT%XHVAC_HEAT(:)
  DMT%XFLX_BLD(:)=  PFLX_BLD_RF(:) + 0.5*TPARAMS%XWALL_O_HOR(:)/TPARAMS%XBLD(:)*PFLX_BLD_WL_A(:) &
    +                    0.5*TPARAMS%XWALL_O_HOR(:)/TPARAMS%XBLD(:)*PFLX_BLD_WL_B(:) &
    + PFLX_BLD_FL(:) + PFLX_BLD_MA(:)  
ENDIF
!
DMT%XQF_TOWN(:)= TPARAMS%XBLD(:)*DMT%XQF_BLD(:) + PH_TRAFFIC(:) + TPARAMS%XH_INDUSTRY(:) + PLE_TRAFFIC(:) + TPARAMS%XLE_INDUSTRY(:)
!
!Flux from the building to its structure -> we need to add the component to the
!floor, the mass and the window
!
!
IF (LHOOK) CALL DR_HOOK('URBAN_FLUXES',1,ZHOOK_HANDLE)
!
END SUBROUTINE URBAN_FLUXES
