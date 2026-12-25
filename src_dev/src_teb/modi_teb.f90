!auto_modi:spll_teb.D
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      Pre-repository -- Maria Tarasova (MT)
!!        Extend the explicit TEB interface for the inherited host-coupling
!!        implementation.
!!      09-10/2026 -- mvarentsov
!!        Update the explicit TEB interface for diagnostic/CBS surface coupling
!!        and the parameter/state reorganization.
!!      12/2026 -- mvarentsov
!!        Pass resolved vegetation ratios to urban drag.
!!        Pass greenroof humidity to urban drag and retain runoff for
!!        the water budget.
!!        Accept the full UTC timestamp for road watering.
!!        Declare BPARAMS read-only in the TEB interface.
!!------------------------------------------------------------------------------
MODULE MODI_TEB
INTERFACE
    SUBROUTINE TEB  (icell, iblock, TOPTS, TSTATE, BOPTS, BSTATE, TIR, DMT, HIMPLICIT_WIND, PBEM_AC, PTSUN,                   &
                     PT_CANYON, PQ_CANYON, PU_CANYON, PT_LOWCAN, PQ_LOWCAN, PU_LOWCAN,  &
                     PZ_LOWCAN, PPEW_A_COEF, PPEW_B_COEF, PPEW_A_COEF_LOWCAN,           &
                     PPEW_B_COEF_LOWCAN, PZ0_GARDEN_EXT, PZ0_GR_EXT, PZ0_O_Z0H_GD, PZ0_O_Z0H_GR, &
                     PPS, PPA, PEXNS, PEXNA, PTA, PQA, PRHOA,       &
                     PLW_RAD, PRR, PSR, PZREF, PUREF, PVMOD, PH_TRAFFIC, PLE_TRAFFIC,   &
                     PTSTEP, PDF_RF, PDN_RF, PDF_RD, PDN_RD, PQSAT_RF, PQSAT_RD,        &
                     PDELT_RF, PDELT_RD, PTS_GARDEN, PQS_GARDEN, PLEW_RF, PUW_GR, PLEW_RD, PLE_WL_A,&
                     PLE_WL_B, PRNSN_RF, PHSN_RF, PLESN_RF, PGSN_RF, PMELT_RF, PRN_GR, &
                     PH_GR, PLE_GR, PGFLUX_GR, PDRAIN_GR, PTSRAD_GR, PQS_GREENROOF, PRUNOFF_GR, PRNSN_RD, &
                     PHSN_RD, PLESN_RD, PGSN_RD, PMELT_RD, PUW_RD, PUW_RF, PDUWDU_RD,   &
                     PHSN_RD_CAN, PHSN_RD_ATM, PLESN_RD_CAN, PLESN_RD_ATM,   &
                     PDUWDU_RF, PUSTAR_TWN, PCD, PCDN, PCH_TWN, PRI_TWN, PRESA_TWN,     &
                     PAC_RF, PAC_RD, PAC_WL, PAC_TOP, PAC_GARDEN, PAC_RF_WAT,           &
                     PAC_RD_WAT, PLW_WA_TO_WB, PLW_WA_TO_R, PLW_WB_TO_R, PLW_WA_TO_NR,  &
                     PLW_WB_TO_NR, PLW_R_TO_WA, PLW_R_TO_WB, PLW_G_TO_WA, PLW_G_TO_WB,  &
                     PLW_S_TO_WA, PLW_S_TO_WB, PLW_S_TO_R, PLW_S_TO_NR, PLW_NR_TO_WA,   &
                     PLW_NR_TO_WB, PLW_NR_TO_WIN, PLW_WA_TO_WIN, PLW_WB_TO_WIN,         &
                     PLW_G_TO_WIN, PLW_R_TO_WIN, PLW_S_TO_WIN, PLW_WIN_TO_WA,           &
                     PLW_WIN_TO_WB, PLW_WIN_TO_R, PLW_WIN_TO_NR, TTIME, PEMIT_LW_FAC, &
                     PEMIT_LW_RD, PT_RAD_IND, PHU_BLD, PE_SHADING, PMELT_BLT,    &
                     PSNOWD_RF, PSNOWD_RD, PCH_GARDEN, PCD_GARDEN, PCH_ROAD, PCH_ROOF,  &
                     PCH_WALL, PCH_TOP, ILMO_ROAD, ILMO_ROOF, ILMO_TOP, PCD_GARDEN_ATM,      &
                     PCH_GARDEN_ATM ,                         &
                     PCD_ROAD_CAN, PCDN_ROAD_CAN, PRI_ROAD_CAN, ZZ0H_ROAD_CAN, &
                     PAC_ROAD_ATM, PCH_ROAD_ATM, PCD_ROAD_ATM, PCDN_ROAD_ATM, &
                     PRI_ROAD_ATM, ZZ0H_ROAD_ATM, PCDN_GARDEN_CAN, PRI_GARDEN_CAN, &
                     ZZ0H_GARDEN_CAN, PAC_GARDEN_ATM, PCDN_GARDEN_ATM, PRI_GARDEN_ATM, ZZ0H_GARDEN_ATM, &
                     PAC_GREENROOF_ATM, PCD_GREENROOF_ATM, PCDN_GREENROOF_ATM, PCH_GREENROOF_ATM, &
                     PRI_GREENROOF_ATM, ZZ0H_GREENROOF_ATM, &
                     PH_ROAD_CAN, PLE_ROAD_CAN, PH_ROAD_ATM, PLE_ROAD_ATM, &
                     PTAU, PH_ROAD, PLE_ROAD, PAC_ROAD_ATM_WAT, LE_ROAD_WAT, LE_ROAD_SNOW, &
                     LE_ROOF_WAT, LE_ROOF_SNOW, TPARAMS, BPARAMS)
USE MODD_TEB_OPTION_n, ONLY : TEB_OPTIONS_t
USE MODD_TEB_n, ONLY : TEB_t
USE MODD_BEM_OPTION_n, ONLY : BEM_OPTIONS_t
USE MODD_BEM_n, ONLY : BEM_t
USE MODD_TEB_IRRIG_n, ONLY : TEB_IRRIG_t
USE MODD_TYPE_DATE_SURF, ONLY : DATE_TIME
USE MODD_DIAG_MISC_TEB_n, ONLY : DIAG_MISC_TEB_t
USE MODD_TEB_PARAMS_n, ONLY : TEB_PARAMS_t
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_t
IMPLICIT NONE
TYPE(TEB_PARAMS_t), INTENT(IN) :: TPARAMS
TYPE(BEM_PARAMS_t), INTENT(IN) :: BPARAMS  ! Building inputs and indoor geometry



INTEGER                           :: icell
INTEGER                           :: iblock 
TYPE(TEB_OPTIONS_t), INTENT(IN)    :: TOPTS
TYPE(TEB_t), INTENT(INOUT) :: TSTATE
TYPE(BEM_OPTIONS_t), INTENT(IN)    :: BOPTS
TYPE(BEM_t), INTENT(INOUT) :: BSTATE
TYPE(TEB_IRRIG_t), INTENT(INOUT) :: TIR
TYPE(DIAG_MISC_TEB_t), INTENT(INOUT) :: DMT
!
CHARACTER(LEN=*),     INTENT(IN)  :: HIMPLICIT_WIND  ! wind implicitation option
!                                                     ! 'OLD' = direct
!                                                     ! 'NEW' = Taylor serie, order 1
LOGICAL,INTENT(IN)                :: PBEM_AC             ! Flag to use air conditioners
REAL, DIMENSION(:),   INTENT(IN)  :: PTSUN               ! solar time   (s from midnight)
REAL, DIMENSION(:), INTENT(INOUT) :: PT_CANYON           ! canyon air temperature
REAL, DIMENSION(:), INTENT(INOUT) :: PQ_CANYON           ! canyon air specific humidity
REAL, DIMENSION(:), INTENT(IN)    :: PU_CANYON           ! canyon hor. wind
REAL, DIMENSION(:), INTENT(IN)    :: PU_LOWCAN           ! wind near the road
REAL, DIMENSION(:), INTENT(IN)    :: PT_LOWCAN           ! temp. near the road
REAL, DIMENSION(:), INTENT(IN)    :: PQ_LOWCAN           ! hum. near the road
REAL, DIMENSION(:), INTENT(IN)    :: PZ_LOWCAN           ! height of atm. var. near the road
REAL, DIMENSION(:), INTENT(IN)    :: PPEW_A_COEF         ! implicit coefficients
REAL, DIMENSION(:), INTENT(IN)    :: PPEW_B_COEF         ! for wind coupling
REAL, DIMENSION(:), INTENT(IN)    :: PPEW_A_COEF_LOWCAN  ! implicit coefficients for wind coupling
REAL, DIMENSION(:), INTENT(IN)    :: PPEW_B_COEF_LOWCAN  ! between low canyon wind and road
REAL, DIMENSION(:), INTENT(IN)    :: PPS                 ! pressure at the surface
REAL, DIMENSION(:), INTENT(IN)    :: PPA                 ! pressure at the first atmospheric level
REAL, DIMENSION(:), INTENT(IN)    :: PEXNS               ! surface exner function
REAL, DIMENSION(:), INTENT(IN)    :: PTA                 ! temperature at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PQA                 ! specific humidity
                                                         ! at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PVMOD               ! module of the horizontal wind
REAL, DIMENSION(:), INTENT(IN)    :: PH_TRAFFIC          ! anthropogenic sensible
!                                                  ! heat fluxes due to traffic
REAL, DIMENSION(:), INTENT(IN)    :: PLE_TRAFFIC  ! anthropogenic latent
!                                                  ! heat fluxes due to traffic
REAL, DIMENSION(:), INTENT(IN)    :: PEXNA    ! exner function
                                              ! at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PRHOA    ! air density
                                              ! at the lowest level
REAL, DIMENSION(:), INTENT(IN)    :: PLW_RAD  ! atmospheric infrared radiation
REAL, DIMENSION(:), INTENT(IN)    :: PRR      ! rain rate
REAL, DIMENSION(:), INTENT(IN)    :: PSR      ! snow rate
REAL, DIMENSION(:), INTENT(IN)    :: PZREF    ! reference height of the first
                                              ! atmospheric level (temperature)
REAL, DIMENSION(:), INTENT(IN)    :: PUREF    ! reference height of the first
                                              ! atmospheric level (wind)
REAL,               INTENT(IN)    :: PTSTEP   ! time step
!
REAL, DIMENSION(:), INTENT(INOUT) :: PDF_RF    ! snow-free    fraction on roofs
REAL, DIMENSION(:), INTENT(INOUT) :: PDN_RF    ! snow-covered fraction on roofs
REAL, DIMENSION(:), INTENT(INOUT) :: PDF_RD    ! snow-free    fraction on roads
REAL, DIMENSION(:), INTENT(INOUT) :: PDN_RD    ! snow-covered fraction on roads
REAL, DIMENSION(:), INTENT(OUT)   :: PQSAT_RF  ! hum at saturation over roof
REAL, DIMENSION(:), INTENT(OUT)   :: PQSAT_RD  ! hum at saturation over road
REAL, DIMENSION(:), INTENT(OUT)   :: PDELT_RF  ! water fraction on roof
REAL, DIMENSION(:), INTENT(OUT)   :: PDELT_RD  ! water fraction on road
!
REAL, DIMENSION(:), INTENT(IN)    :: PTS_GARDEN  ! GARDEN area surf temp.
REAL, DIMENSION(:), INTENT(IN)    :: PQS_GARDEN  ! GARDEN area surf hum.
! greenroof
REAL, DIMENSION(:), INTENT(OUT)   :: PLEW_RF   ! latent heat flux over roof (snow)
REAL, DIMENSION(:), INTENT(OUT)   :: PLEW_RD   ! latent heat flux over road (snow)
REAL, DIMENSION(:), INTENT(OUT)   :: PLE_WL_A  ! latent heat flux over wall
REAL, DIMENSION(:), INTENT(OUT)   :: PLE_WL_B  ! latent heat flux over wall
!
REAL, DIMENSION(:), INTENT(IN)    :: PUW_GR  ! Momentum flux for greenroofs
!
REAL, DIMENSION(:), INTENT(OUT)   :: PRNSN_RF  ! net radiation over snow
REAL, DIMENSION(:), INTENT(OUT)   :: PHSN_RF   ! sensible heat flux over snow
REAL, DIMENSION(:), INTENT(OUT)   :: PLESN_RF  ! latent heat flux over snow
REAL, DIMENSION(:), INTENT(OUT)   :: PGSN_RF   ! flux under the snow
REAL, DIMENSION(:), INTENT(OUT)   :: PMELT_RF  ! snow melt
REAL, DIMENSION(:), INTENT(OUT)   :: PRNSN_RD  ! net radiation over snow
REAL, DIMENSION(:), INTENT(OUT)   :: PHSN_RD   ! sensible heat flux over snow
REAL, DIMENSION(:), INTENT(OUT)   :: PLESN_RD  ! latent heat flux over snow
REAL, DIMENSION(:), INTENT(OUT)   :: PHSN_RD_CAN   ! sensible heat flux over snow, snow -> canyon air
REAL, DIMENSION(:), INTENT(OUT)   :: PHSN_RD_ATM   ! sensible heat flux over snow, snow -> forcing level
REAL, DIMENSION(:), INTENT(OUT)   :: PLESN_RD_CAN  ! latent heat flux over snow, snow -> canyon air
REAL, DIMENSION(:), INTENT(OUT)   :: PLESN_RD_ATM  ! latent heat flux over snow, snow -> forcing level
REAL, DIMENSION(:), INTENT(OUT)   :: PGSN_RD       ! flux under the snow
REAL, DIMENSION(:), INTENT(OUT)   :: PMELT_RD      ! snow melt
!
REAL, DIMENSION(:), INTENT(OUT)   :: PUW_RD      ! Momentum flux for roads
REAL, DIMENSION(:), INTENT(OUT)   :: PUW_RF      ! Momentum flux for roofs
REAL, DIMENSION(:), INTENT(OUT)   :: PDUWDU_RD   !
REAL, DIMENSION(:), INTENT(OUT)   :: PDUWDU_RF   !
REAL, DIMENSION(:), INTENT(OUT)   :: PUSTAR_TWN  ! friciton velocity over town
!
REAL, DIMENSION(:), INTENT(IN)    :: PRN_GR      ! net radiation over greenroof
REAL, DIMENSION(:), INTENT(IN)    :: PH_GR       ! sensible heat flux over greenroof
REAL, DIMENSION(:), INTENT(IN)    :: PLE_GR      ! latent heat flux over greenroof
REAL, DIMENSION(:), INTENT(IN)    :: PGFLUX_GR   ! flux through the greenroof
REAL, DIMENSION(:), INTENT(IN)    :: PTSRAD_GR     ! Greenroof radiative temperature (K)
REAL, DIMENSION(:), INTENT(IN)    :: PQS_GREENROOF ! External greenroof specific humidity (kg/kg)
REAL, DIMENSION(:), INTENT(IN)    :: PRUNOFF_GR    ! Greenroof runoff rate (kg/m2/s)
REAL, DIMENSION(:), INTENT(IN)    :: PDRAIN_GR   ! outlet drainage at base of green roofs
!
REAL, DIMENSION(:), INTENT(OUT)   :: PCD      ! town averaged drag coefficient
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN     ! town averaged neutral drag coefficient
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_TWN  ! town averaged heat transfer
!                                                 ! coefficient
REAL, DIMENSION(:), INTENT(OUT)   :: PRI_TWN     ! town averaged Richardson number
REAL, DIMENSION(:), INTENT(OUT)   :: PRESA_TWN   ! town aerodynamical resistance
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_RF      ! roof conductance
REAL, DIMENSION(:), INTENT(INOUT) :: PAC_RD      ! road conductance
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_WL      ! wall conductance
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_TOP     ! top conductance
REAL, DIMENSION(:), INTENT(INOUT) :: PAC_GARDEN  ! garden conductance
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_RF_WAT  ! roof water conductance
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_RD_WAT  ! roof water conductance
!
REAL, DIMENSION(:), INTENT(IN)    :: PLW_WA_TO_WB    ! LW contrib. wall A (orB) -> wall B (or A)
REAL, DIMENSION(:), INTENT(IN)    :: PLW_WA_TO_R     ! LW contrib. wall       -> road
REAL, DIMENSION(:), INTENT(IN)    :: PLW_WB_TO_R     ! LW contrib. wall       -> road
REAL, DIMENSION(:), INTENT(IN)    :: PLW_WA_TO_NR    ! LW contrib. wall       -> road(snow)
REAL, DIMENSION(:), INTENT(IN)    :: PLW_WB_TO_NR    ! LW contrib. wall       -> road(snow)
REAL, DIMENSION(:), INTENT(IN)    :: PLW_R_TO_WA     ! LW contrib. road       -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_R_TO_WB     ! LW contrib. road       -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_G_TO_WA     ! LW contrib. GARDEN     -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_G_TO_WB     ! LW contrib. GARDEN     -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_NR_TO_WA    ! LW contrib. road(snow) -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_NR_TO_WB    ! LW contrib. road(snow) -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_S_TO_WA     ! LW contrib. sky        -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_S_TO_WB     ! LW contrib. sky        -> wall
REAL, DIMENSION(:), INTENT(IN)    :: PLW_S_TO_R      ! LW contrib. sky        -> road
REAL, DIMENSION(:), INTENT(IN)    :: PLW_S_TO_NR     ! LW contrib. sky        -> road(snow)
REAL, DIMENSION(:), INTENT(IN)    :: PZ0_GARDEN_EXT  ! garden roughness length (extrenal model)
REAL, DIMENSION(:), INTENT(IN)    :: PZ0_GR_EXT      ! greenroof roughness length (extrenal model)
REAL, INTENT(IN)                  :: PZ0_O_Z0H_GD, PZ0_O_Z0H_GR  ! resolved z0/z0h (-)
!
! new arguments after BEM
!
TYPE(DATE_TIME),    INTENT(IN)     :: TTIME        ! UTC date and time at the end of the step
REAL, DIMENSION(:), INTENT(IN)   :: PLW_WA_TO_WIN  ! Radiative heat trasfer coeff wall-window 
                                                   ! [W K-1 m-2] 
REAL, DIMENSION(:), INTENT(IN)   :: PLW_WB_TO_WIN  ! Radiative heat trasfer coeff wall-window 
                                                   ! [W K-1 m-2] 
REAL, DIMENSION(:), INTENT(IN)   :: PLW_G_TO_WIN   ! Radiative heat trasfer coeff garden-window 
                                                   ! [W K-1 m-2]
REAL, DIMENSION(:), INTENT(IN)   :: PLW_R_TO_WIN   ! Radiative heat trasfer coeff road-window 
                                                   ! [W K-1 m-2] 
REAL, DIMENSION(:), INTENT(IN)   :: PLW_S_TO_WIN   ! Radiative heat trasfer coeff window-sky 
                                                   ! [W K-1 m-2]
REAL, DIMENSION(:), INTENT(IN)   :: PLW_WIN_TO_WA  ! Radiative heat trasfer coeff window-wall
                                                   ! [W K-1 m-2] 
REAL, DIMENSION(:), INTENT(IN)   :: PLW_WIN_TO_WB  ! Radiative heat trasfer coeff window-wall
                                                   ! [W K-1 m-2] 
REAL, DIMENSION(:), INTENT(IN)   :: PLW_WIN_TO_R   ! Radiative heat trasfer coeff window-road 
                                                   ! [W K-1 m-2]
REAL, DIMENSION(:), INTENT(IN)   :: PLW_NR_TO_WIN  ! Radiative heat trasfer coeff road(snow)-win 
                                                   ! [W K-1 m-2]
REAL, DIMENSION(:), INTENT(IN)   :: PLW_WIN_TO_NR  ! Radiative heat trasfer coeff win-road(snow) 
                                                   ! [W K-1 m-2]
!new argument for PET calculation
REAL, DIMENSION(:), INTENT(OUT) :: PEMIT_LW_RD   ! LW fluxes emitted by road (W/m2 surf road)
REAL, DIMENSION(:), INTENT(OUT) :: PEMIT_LW_FAC  ! LW fluxes emitted by wall (W/m2 surf wall)
REAL, DIMENSION(:), INTENT(OUT) :: PT_RAD_IND    ! Indoor mean radiant temperature [K]
REAL, DIMENSION(:), INTENT(OUT) :: PHU_BLD       ! Indoor relative humidity 0 < (-) < 1
REAL, DIMENSION(:), INTENT(IN)  :: PE_SHADING    !energy not ref., nor absorbed, nor
REAL, DIMENSION(:), INTENT(OUT) :: PMELT_BLT     ! Snow melt for built & impervious part
REAL, DIMENSION(:), INTENT(OUT)   :: PSNOWD_RF   ! snow depth on roofs
REAL, DIMENSION(:), INTENT(OUT)   :: PSNOWD_RD   ! snow depth on roads
REAL, DIMENSION(:), INTENT(INOUT) :: PCH_GARDEN  ! drag coeifficient for heat
REAL, DIMENSION(:), INTENT(INOUT) :: PCD_GARDEN  ! garden  surf. exchange coefficient
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_ROAD    ! drag coeifficient for heat
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_ROOF    ! drag coeifficient for heat
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_WALL    ! drag coeifficient for heat
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_TOP     ! drag coeifficient for heat
REAL, DIMENSION(:), INTENT(OUT)   :: ILMO_ROAD   ! 1/length of Monin-Obukov
REAL, DIMENSION(:), INTENT(OUT)   :: ILMO_ROOF   ! 1/length of Monin-Obukov
REAL, DIMENSION(:), INTENT(OUT)   :: ILMO_TOP    ! 1/length of Monin-Obukov
REAL, DIMENSION(:), INTENT(OUT)   :: PCD_GARDEN_ATM
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_GARDEN_ATM
REAL, DIMENSION(:), INTENT(OUT)   :: PH_ROAD_ATM   ! sensible heat flux, road -> forcing level [W m-2]
REAL, DIMENSION(:), INTENT(OUT)   :: PLE_ROAD_ATM  ! latent heat flux, road -> forcing level [W m-2]
REAL, DIMENSION(:), INTENT(OUT)   :: PH_ROAD_CAN   ! sensible heat flux, road -> canyon air [W m-2]
REAL, DIMENSION(:), INTENT(OUT)   :: PH_ROAD   ! road sensible heat flux, CBS scheme [W m-2]
REAL, DIMENSION(:), INTENT(OUT)   :: PLE_ROAD  ! road latent heat flux, CBS scheme [W m-2]
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_ROAD_ATM_WAT  ! road water conductance, road -> forcing level (water-limited)
REAL, DIMENSION(:), INTENT(OUT)   :: LE_ROAD_WAT       ! road latent heat flux of the snow-free road (W/m2 road)
REAL, DIMENSION(:), INTENT(OUT)   :: LE_ROAD_SNOW      ! road latent heat flux of the snow-covered road (W/m2 road)
REAL, DIMENSION(:), INTENT(OUT)   :: LE_ROOF_WAT      ! roof latent heat flux of the snow-free roof (W/m2 roof)
REAL, DIMENSION(:), INTENT(OUT)   :: LE_ROOF_SNOW     ! roof latent heat flux of the snow-covered roof (W/m2 roof)
REAL, DIMENSION(:), INTENT(IN)    :: PTAU             ! CBS scheme weight of the canyon path (-)
REAL, DIMENSION(:), INTENT(OUT)   :: PLE_ROAD_CAN     ! latent heat flux, road -> canyon air [W m-2]
REAL, DIMENSION(:), INTENT(OUT)   :: PCD_ROAD_CAN     ! road   drag coefficient (canyon)
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN_ROAD_CAN    ! road   neutral drag coefficient (canyon)
REAL, DIMENSION(:), INTENT(OUT)   :: PRI_ROAD_CAN     ! road   Richardson number (canyon)
REAL, DIMENSION(:), INTENT(OUT)   :: ZZ0H_ROAD_CAN    ! road   roughness length for heat (canyon)
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_ROAD_ATM     ! road   aerodynamical conductance (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_ROAD_ATM     ! road   drag coefficient for heat (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCD_ROAD_ATM     ! road   drag coefficient (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN_ROAD_ATM    ! road   neutral drag coefficient (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PRI_ROAD_ATM     ! road   Richardson number (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: ZZ0H_ROAD_ATM    ! road   roughness length for heat (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN_GARDEN_CAN  ! garden neutral drag coefficient (canyon)
REAL, DIMENSION(:), INTENT(OUT)   :: PRI_GARDEN_CAN   ! garden Richardson number (canyon)
REAL, DIMENSION(:), INTENT(OUT)   :: ZZ0H_GARDEN_CAN  ! garden roughness length for heat (canyon)
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_GARDEN_ATM   ! garden aerodynamical conductance (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN_GARDEN_ATM  ! garden neutral drag coefficient (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PRI_GARDEN_ATM   ! garden Richardson number (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: ZZ0H_GARDEN_ATM  ! garden roughness length for heat (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PAC_GREENROOF_ATM   ! greenroof aerodynamical conductance (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCD_GREENROOF_ATM   ! greenroof drag coefficient (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCDN_GREENROOF_ATM  ! greenroof neutral drag coefficient (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PCH_GREENROOF_ATM   ! greenroof drag coefficient for heat (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: PRI_GREENROOF_ATM   ! greenroof Richardson number (atm.)
REAL, DIMENSION(:), INTENT(OUT)   :: ZZ0H_GREENROOF_ATM  ! greenroof roughness length for heat (atm.)

END SUBROUTINE TEB
END INTERFACE
END MODULE MODI_TEB
