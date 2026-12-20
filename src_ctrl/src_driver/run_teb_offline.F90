!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      Pre-repository -- Maria Tarasova (MT)
!!        Extract a standalone host for the COSMO-style TEB interface, with
!!        namelist configuration and atmospheric forcing.
!!      09-10/2026 -- mvarentsov
!!        Integrate shared forcing-aware CSV output, strict namelist
!!        configuration and configurable cold-start inputs for reference/dev
!!        comparisons.
!!      11/2026 -- mvarentsov
!!        Read split options/parameters with strict scalar input, retaining the
!!        reference defaults, physical inputs and time integration.
!!        Translate common named scheme selectors to the existing API and
!!        read the timestep from options; retain the legacy flat format.
!!        Read independent surface-exchange algorithms from the split namelist.
!!        Read surface z0 and honor explicit split garden roughness.
!!        Read the town roughness rule from tebopts.
!!        Read thermal roughness rules and the external garden ratio.
!!        Read the split parameter file through a single path.
!!      12/2026 -- mvarentsov
!!        Forward offline material profiles and record the applied layers.
!!        Read and validate model and forcing input through the shared scanner.
!!        Check numerical inputs before the first physics call.
!!        Supply the rated HVAC capacity and air flow before namelist input.
!!        Route FAI and material inputs through the common profile reader.
!!        Derive omitted FAI from the validated canyon geometry.
!!        Read options and single-column parameters directly into the
!!        control driver through the shared namelist readers.
!!------------------------------------------------------------------------------
PROGRAM run_teb_offline

USE sfc_teb,        ONLY : teb_interface
USE MODD_TEB_n,     ONLY : TEB_MATERIAL_PROFILES_t, TEB_MATERIAL_LAYERS
USE TEB_GEOMETRY, ONLY: TEB_DEFAULT_FAI
USE TEB_CTRL_NAMELIST_INPUT, ONLY : CTRL_PREPARE_NAMELISTS
USE TEB_NAMELIST_IO, ONLY: NML_ASSIGNMENT, FORCING_NAMELIST, read_forcing_namelist, forcing_cadence, &
                          days_in_month, line_of, supplied, fail, check_values, check_geometry, &
                          check_roughness, check_timestep, get_option, get_parameter, &
                          check_vegetation, check_building, check_surface, check_irrigation, check_initial_state, &
                          check_town_lengths, check_humidity
USE MODI_OL_READ_ATM
USE MODI_OL_TIME_INTERP_ATM
USE MODD_SURF_PAR, ONLY: XUNDEF, teb_snow_check
USE MODD_TEB_OPTION_n, ONLY: CTEB_EXCH_DEFAULT, TEB_RESOLVE_TOWN_LENGTH, TEB_Z0H_RULE_t, &
                             TEB_PARSE_Z0H, TZ0H_OFFLINE
USE MODD_CSTS,     ONLY : XCPD, XSTEFAN, XPI, XDAY, XKARMAN,   &
                          XLVTT, XLSTT, XLMTT, XRV, XRD, XG, XP00
USE MODE_THERMOS,  ONLY : QSAT
!* The control tree keeps surface parameters and the resolved town
!* displacement height in MODD_PROXI_SVAT_PAR.
USE MODD_PROXI_SVAT_PAR, ONLY : urb_z0_town, urb_zd_town,                        &
                                urb_z0_gdn, urb_alb_gdn, urb_emis_gdn,           &
                                urb_z0_grf, urb_alb_grf, urb_emis_grf,           &
                                teb_type_garden, teb_type_greenroof,           &
                                urb_z0_rd, urb_z0_rf, XZ0_GD_FRICTION, urb_z0_o_z0h_gdn
USE MODD_SNOW_PAR, ONLY : XZ0SN
USE MODD_FORC_ATM, ONLY: CSV         ,&  ! name of all scalar variables
                         XDIR_ALB    ,&  ! direct albedo for each band
                         XSCA_ALB    ,&  ! diffuse albedo for each band
                         XEMIS       ,&  ! emissivity
                         XTSRAD      ,&  ! radiative temperature
                         XTSUN       ,&  ! solar time (s from midnight)
                         XZS         ,&  ! orography               (m)
                         XZREF       ,&  ! height of T,q forcing   (m)
                         XUREF       ,&  ! height of wind forcing  (m)
                         XTA         ,&  ! air temperature forcing (K)
                         XQA         ,&  ! air humidity forcing    (kg/m3)
                         XSV         ,&  ! scalar variables
                         XU          ,&  ! zonal wind              (m/s)
                         XV          ,&  ! meridian wind           (m/s)
                         XDIR_SW     ,&  ! direct  solar radiation (on horizontal surf.)
                         XSCA_SW     ,&  ! diffuse solar radiation (on horizontal surf.)
                         XSW_BANDS   ,&  ! mean wavelength of each shortwave band (m)
                         XZENITH     ,&  ! zenithal angle  (radian from the vertical)
                         XZENITH2    ,&  ! zenithal angle  (radian from the vertical)
                         XAZIM       ,&  ! azimuthal angle (radian from North, clockwise)
                         XLW         ,&  ! longwave radiation (on horizontal surf.)
                         XPS         ,&  ! pressure at atmospheric model surface (Pa)
                         XPA         ,&  ! pressure at forcing level      (Pa)
                         XRHOA       ,&  ! density at forcing level       (kg/m3)
                         XCO2        ,&  ! CO2 concentration in the air   (kg/m3)
                         XSNOW       ,&  ! snow precipitation             (kg/m2/s)
                         XRAIN       ,&  ! liquid precipitation           (kg/m2/s)
                         XSFTH       ,&  ! flux of heat                   (W/m2)
                         XSFTQ       ,&  ! flux of water vapor            (kg/m2/s)
                         XSFU        ,&  ! zonal momentum flux            (m/s)
                         XSFV        ,&  ! meridian momentum flux         (m/s)
                         XSFCO2      ,&  ! flux of CO2                    (kg/m2/s)
                         XSFTS       ,&  ! flux of scalar var.            (kg/m2/s)
                         XPEW_A_COEF ,&  ! implicit coefficients
                         XPEW_B_COEF ,&  !
                         XPET_A_COEF ,&
                         XPEQ_A_COEF ,&
                         XPET_B_COEF ,&
                         XPEQ_B_COEF

INTEGER :: nsteps      !IN Number of timesteps
INTEGER :: JSURF_STEP  ! Driver loop index
INTEGER :: INB_ATM     ! number time the driver calls the TEB
!                                            ! routines during a forcing time-step
!                                            ! --> it defines the time-step for TEB
INTEGER :: kstep_model          ! 0-based model sub-step index
INTEGER :: nstep                !IN timestep 
INTEGER, PARAMETER :: nvec = 1  !IN array dimensions
INTEGER :: ivstart              !IN optional start index                  
INTEGER :: ivend                !IN optional end   index                  
INTEGER :: iblock               !IN number of block             

INTEGER :: teb_year                    !IN Current year (UTC)
INTEGER :: teb_month                   !IN Current month (UTC)
INTEGER :: teb_day                     !IN Current day (UTC)
INTEGER :: teb_hour                    !IN Current hour (UTC)
INTEGER :: teb_min                     !IN Current minute (UTC)
INTEGER :: teb_sec                     !IN Current seconds (UTC)
REAL,DIMENSION(1) :: teb_hour_seconds  !IN Current duration since start of the run(s)

REAL ,DIMENSION(nvec) :: lon_teb   !IN Longitude (deg)				
REAL ,DIMENSION(nvec) :: lat_teb   !IN Latitude (deg)
REAL ,DIMENSION(nvec) :: hlev_teb  !IN Atm. Forcing height above roof level
REAL ,DIMENSION(nvec) :: sa_uc     !IN fraction of urban area (need for AHF_TRAFFIC calculation)   
REAL, DIMENSION(1)    :: dt        !IN integration timestep

! Input forcing
REAL,DIMENSION(nvec) :: u         !IN zonal wind speed
REAL,DIMENSION(nvec) :: v         !IN meridional wind speed 
REAL,DIMENSION(nvec) :: t         !IN temperature                            (  K  )
REAL,DIMENSION(nvec) :: qv        !IN specific water vapor content           (kg/kg)
REAL,DIMENSION(nvec) :: ps        !IN surface pressure                       ( Pa  )
REAL,DIMENSION(nvec) :: rho       !IN air density                            ( kg/m3  )
REAL,DIMENSION(nvec) :: prr_con   !IN precipitation rate of rain, convective       (kg/m2*s)
REAL,DIMENSION(nvec) :: prs_con   !IN precipitation rate of snow, convective       (kg/m2*s)
REAL,DIMENSION(nvec) :: prr_gsp   !IN precipitation rate of rain, grid-scale       (kg/m2*s)
REAL,DIMENSION(nvec) :: prs_gsp   !IN precipitation rate of snow, grid-scale       (kg/m2*s)
REAL,DIMENSION(nvec) :: prg_gsp   !IN precipitation rate of graupel, grid-scale    (kg/m2*s)
REAL,DIMENSION(nvec) :: lwd_s     !IN downward comp. of long  wave rad. flux
REAL,DIMENSION(nvec) :: swdir_s   !IN direct comp. of solar radiative flux at surface 
REAL,DIMENSION(nvec) :: swdifd_s  !IN diffuse downward comp. of short wave rad. flux

! Input urban parameters
INTEGER, PARAMETER :: teb_nwall_layer                = TEB_MATERIAL_LAYERS
INTEGER, PARAMETER :: teb_nroof_layer                = TEB_MATERIAL_LAYERS
INTEGER, PARAMETER :: teb_nroad_layer                = TEB_MATERIAL_LAYERS
INTEGER, PARAMETER :: teb_nfloor_layer               = 5  !IN number of floor layers      
REAL ,DIMENSION(nvec) :: urb_fr_bld                       !IN Building area fraction with respect to urban tile    (  -  )
REAL ,DIMENSION(nvec) :: fr_garden                        !IN Garden area fraction with respect to urban tile    (  -  )
REAL ,DIMENSION(nvec) :: urb_h2w                          !IN Street canyon H/W ratio   ( m/m )
REAL ,DIMENSION(nvec) :: urb_h_bld                        !IN Building height  (  m  )
CHARACTER(LEN=4)      :: teb_hroad_dir                    !IN road direction option :                      
                                                          ! 'UNIF' : uniform roads                       
                                                          ! 'ORIE' : specified road orientation          
CHARACTER(LEN=4)      :: teb_wall_opt                     !IN Wall option                                  
                                                          ! 'UNIF' : uniform walls                       
                                                          ! 'TWO ' : 2 opposite  walls
REAL,DIMENSION(nvec)  :: teb_road_dir                     !IN road direction (° from North, clockwise)													   
REAL ,DIMENSION(nvec) :: urb_hcap_rd                      !IN Volumetric heat capacity of road material (Jm-3K-1)
REAL ,DIMENSION(nvec) :: urb_hcap_rf                      !IN Volumetric heat capacity of roof material (Jm-3K-1)
REAL ,DIMENSION(nvec) :: urb_hcap_wl                      !IN Volumetric heat capacity of wall material (Jm-3K-1)
REAL ,DIMENSION(nvec) :: urb_hcon_rd                      !IN heat conductivity of road material
REAL ,DIMENSION(nvec) :: urb_hcon_rf                      !IN heat conductivity of roof material
REAL ,DIMENSION(nvec) :: urb_hcon_wl                      !IN heat conductivity of wall material
REAL ,DIMENSION(nvec) :: urb_alb_rd_so                    !IN road material solar albedo
REAL ,DIMENSION(nvec) :: urb_alb_rf_so                    !IN roof material solar albedo
REAL ,DIMENSION(nvec) :: urb_alb_wl_so                    !IN wall material solar albedo
REAL ,DIMENSION(nvec) :: urb_alb_rd_th                    !IN road material thermal albedo
REAL ,DIMENSION(nvec) :: urb_alb_rf_th                    !IN roof material thermal albedo
REAL ,DIMENSION(nvec) :: urb_alb_wl_th                    !IN wall material thermal albedo
REAL ,DIMENSION(nvec) :: urb_emis_rd                      !IN road material emissivity (primary item; alb_th = 1 - emis)
REAL ,DIMENSION(nvec) :: urb_emis_rf                      !IN roof material emissivity (primary item; alb_th = 1 - emis)
REAL ,DIMENSION(nvec) :: urb_emis_wl                      !IN wall material emissivity (primary item; alb_th = 1 - emis)
REAL ,DIMENSION(nvec) :: ahf_traffic                      !IN Anthropogenic heat flux by traffic (annual mean)
REAL ,DIMENSION(nvec) :: ahf_industry                     !IN Anthropogenic heat flux by industry (annual mean)
INTEGER               :: teb_utc_hour                     !IN Time zone for traffic daily cycle calculation                  
	
! Input parameters for BEM 
CHARACTER(LEN=3)  :: teb_itype_bem         !IN Building Energy model 'DEF' or 'BEM'       
LOGICAL           :: teb_lbem_ac           !IN Flag to use air conditioners
LOGICAL, DIMENSION(1) :: teb_lshade        !IN Flag to use window shading
CHARACTER(LEN=4)  :: teb_itype_natvent     !IN Natural ventilation 'NONE', 'AUTO', 'MECH', 'MANU'
CHARACTER(LEN=6)  :: teb_itype_bem_cool    !IN option for cooling device type 'DXCOIL','IDEAL '
CHARACTER(LEN=6)  :: teb_itype_bem_heat    !IN option for heating device type 'FINCAP','IDEAL '
REAL ,DIMENSION(nvec) :: teb_frac_gz       !IN Glazing ratio   
REAL ,DIMENSION(nvec) :: teb_tcool_target  !IN Cooling setpoint of HVAC system [K]        
REAL ,DIMENSION(nvec) :: teb_theat_target  !IN Heating setpoint of HVAC system [K]
REAL ,DIMENSION(nvec) :: teb_bem_vent      !IN Ventilation flow rate [AC/H]
REAL ,DIMENSION(nvec) :: teb_bem_inf       !IN Infiltration flow rate [AC/H]
REAL ,DIMENSION(nvec) :: teb_bem_cop       !IN Rated COP of the cooling system
REAL, DIMENSION(nvec) :: teb_zresidential  !IN Fraction of residential use in buildings(-)
REAL, DIMENSION(nvec) :: teb_dt_res        !IN target temperature change when unoccupied (K) (residential buildings)                
REAL, DIMENSION(nvec) :: teb_dt_off        !IN target temperature change when unoccupied (K) (office buildings)                     
REAL, DIMENSION(nvec) :: teb_cap_sys_heat  !IN Capacity of the heating system [W m-2(bld)]

! Input parameters for Wind calculation
INTEGER  :: teb_itype_wind             !IN TEB option for camyon wond calculation:
                                       ! 0 - default; 1 - Wang scheme
REAL ,DIMENSION(nvec, 1:8) :: teb_fai  !IN Frontal area index                 

! Input parameters for Greenroof from TERRA
LOGICAL  :: teb_lgreenroof              !IN Flag to use a green roofs scheme
LOGICAL  :: teb_lgreenroof_ext          !IN Flag to use external green roofs scheme
REAL ,DIMENSION(nvec) :: teb_frac_gr    !IN fraction of greenroofs on roofs             
REAL ,DIMENSION(nvec) :: teb_alb_gr     !IN green roof albedo
REAL ,DIMENSION(nvec) :: teb_emis_gr    !IN green roof emissivity 
REAL ,DIMENSION(nvec) :: teb_ts_gr      !IN greenroof radiative surface temp. (snow free)
REAL ,DIMENSION(nvec) :: teb_shfl_gr    !IN sensible heat flux over greenroofs 
REAL ,DIMENSION(nvec) :: teb_lhfl_gr    !IN latent heat flux over greenroofs 
REAL ,DIMENSION(nvec) :: teb_qvfl_gr    !IN total evaporation over greenroofs (kg/m2/s)
REAL ,DIMENSION(nvec) :: teb_runoff_gr  !IN greenroof surface runoff

! Input parameters for Garden from TERRA           
LOGICAL  :: teb_lgarden                 !IN Flag to use a garden scheme
LOGICAL  :: teb_lgarden_ext             !IN Flag to use external garden scheme
REAL ,DIMENSION(nvec) :: teb_z0_gd      !IN garden roughness length
REAL ,DIMENSION(nvec) :: teb_alb_gd     !IN garden albedo
REAL ,DIMENSION(nvec) :: teb_emis_gd    !IN garden emissivity 
REAL ,DIMENSION(nvec) :: teb_ts_gd      !IN garden radiative surface temp. (snow free)
REAL ,DIMENSION(nvec) :: teb_qs_gd      !IN garden specific humidity
REAL ,DIMENSION(nvec) :: teb_shfl_gd    !IN sensible heat flux over garden 
REAL ,DIMENSION(nvec) :: teb_lhfl_gd    !IN latent heat flux over garden 
REAL ,DIMENSION(nvec) :: teb_qvfl_gd    !IN total evaporation over garden (kg/m2/s)
REAL ,DIMENSION(nvec) :: teb_runoff_gd  !IN garden surface runoff

! Input parameters for Solar Panels module           
LOGICAL  :: teb_lsolar_panel           !IN Flag to use a solar panels on roofs
REAL ,DIMENSION(nvec) :: teb_fr_panel  !IN fraction of solar panels on roofs

! Input parameters for Irrigation
LOGICAL               :: teb_lroad_irrig       !IN Flag for road watering
REAL, DIMENSION(nvec) :: teb_rd_irrig_start_m  !IN start month for watering of roads(included)
REAL, DIMENSION(nvec) :: teb_rd_irrig_end_m    !IN end   month for watering of roads(included)
REAL, DIMENSION(nvec) :: teb_rd_irrig_start_h  !IN start hour  for watering of roads(included)
REAL, DIMENSION(nvec) :: teb_rd_irrig_end_h    !IN end   hour  for watering of roads(excluded)
REAL, DIMENSION(nvec) :: teb_rd_irrig_sum      !IN 24h quantity of water used for road watering (liter/m2)               

! Input/Output semi-prognostic variables 
REAL ,DIMENSION(nvec) :: teb_tcanyon  !INOUT air canyon temperature 
REAL ,DIMENSION(nvec) :: teb_qcanyon  !INOUT canyon air humidity ratio

! Input/Output prognostic variables
REAL ,DIMENSION(nvec) :: teb_ti_bld_init                  !IN initial indoor air temperature [K]
REAL ,DIMENSION(nvec) :: teb_ti_bld                       !INOUT indoor air temperature   
REAL ,DIMENSION(nvec) :: teb_qi_bld_init                  !IN initial indoor specific humidity [kg kg-1]
REAL ,DIMENSION(nvec) :: teb_qi_bld                       !INOUT Indoor air specific humidity [kg kg-1]     
REAL ,DIMENSION(nvec, teb_nroof_layer)  :: teb_troof      !INOUT roof layers temperatures
REAL ,DIMENSION(nvec, teb_nroad_layer)  :: teb_troad_now  !INOUT road layers temperatures at previous time-step       
REAL ,DIMENSION(nvec, teb_nroad_layer)  :: teb_troad      !INOUT road layers temperatures     
REAL ,DIMENSION(nvec, teb_nwall_layer)  :: teb_twalla     !INOUT wall layers temperatures (wall 'A') 
REAL ,DIMENSION(nvec, teb_nwall_layer)  :: teb_twallb     !INOUT wall layers temperatures (wall 'B') 
REAL ,DIMENSION(nvec, teb_nfloor_layer) :: teb_tfloor     !INOUT Floor layers temperatures [K] 
REAL ,DIMENSION(nvec, teb_nfloor_layer) :: teb_tmass      !INOUT Internal mass layers temperatures [K]  
REAL ,DIMENSION(nvec) :: teb_ws_roof                      !INOUT roof water content (kg/m2)    
REAL ,DIMENSION(nvec) :: teb_ws_road                      !INOUT road water content (kg/m2)    
REAL ,DIMENSION(nvec, 1) :: teb_wsnow_roof                !INOUT Initial Amount      of roof snow reservoir 
REAL ,DIMENSION(nvec, 1) :: teb_wsnow_road                !INOUT Initial amount      of road snow reservoir
REAL ,DIMENSION(nvec, 1) :: teb_tsnow_roof                !INOUT layer temperature   of roof snow
REAL ,DIMENSION(nvec, 1) :: teb_tsnow_road                !INOUT layer temperature   of road snow  
REAL ,DIMENSION(nvec, 1) :: teb_rsnow_roof                !INOUT density             of roof snow
REAL ,DIMENSION(nvec, 1) :: teb_rsnow_road                !INOUT density             of road snow
REAL ,DIMENSION(nvec) :: teb_tssnow_roof                  !INOUT surface temperature of roof snow
REAL ,DIMENSION(nvec) :: teb_tssnow_road                  !INOUT surface temperature of road snow
REAL ,DIMENSION(nvec) :: teb_asnow_roof                   !INOUT roof snow albedo 
REAL ,DIMENSION(nvec) :: teb_asnow_road                   !INOUT road snow albedo 
REAL ,DIMENSION(nvec) :: teb_esnow_roof                   !INOUT snow roof emissivity
REAL ,DIMENSION(nvec) :: teb_esnow_road                   !INOUT snow road emissivity
REAL ,DIMENSION(nvec) :: teb_twin1                        !INOUT outdoor window temperature [K] 
REAL ,DIMENSION(nvec) :: teb_twin2                        !INOUT Indoor window temperature [K] 
REAL ,DIMENSION(nvec) :: teb_albwin                       !INOUT window albedo
REAL ,DIMENSION(nvec) :: teb_cap_sys_rat                  !INOUT Rated capacity of the cooling system [W m-2(floor)]                      
REAL ,DIMENSION(nvec) :: teb_m_sys_rat                    !INOUT Rated HVAC mass flow rate [kg s-1 m-2(bld)]
LOGICAL ,DIMENSION(nvec) :: teb_shad_day                  !INOUT has shading been necessary this day ? 
LOGICAL ,DIMENSION(nvec) :: teb_natvent_night             !INOUT has natural ventilation been

! Output diagnostic variables
! For town
REAL ,DIMENSION(nvec) :: teb_shfl          !OUT sensible heat flux over town
REAL ,DIMENSION(nvec) :: teb_lhfl          !OUT latent heat flux over town   
REAL ,DIMENSION(nvec) :: teb_qvfl          !OUT evaporation (kg/m2/s)    
REAL ,DIMENSION(nvec) :: teb_gflux         !OUT Flux through the ground for town  
REAL ,DIMENSION(nvec) :: teb_dqs_town      !OUT Storage inside town materials  
REAL ,DIMENSION(nvec) :: teb_tch_town      !OUT Heat exchange coefficient  
REAL ,DIMENSION(nvec) :: teb_tstown_s_now  !OUT town surface temperature from flux calculation at previous time-step 
REAL ,DIMENSION(nvec) :: teb_tstown_s      !OUT town surface temperature from flux calculation
REAL ,DIMENSION(nvec) :: teb_qstown_s      !OUT town surface specific humidity from flux calculation (kg/kg)
REAL ,DIMENSION(nvec) :: teb_wstown_now    !OUT town water content (m H2O) at previous time-step    
REAL ,DIMENSION(nvec) :: teb_wstown        !OUT town water content (m H2O)
REAL ,DIMENSION(nvec) :: teb_runoff_town   !OUT runoff for town
REAL ,DIMENSION(nvec) :: teb_alb_so        !OUT town solar albedo  
REAL ,DIMENSION(nvec) :: teb_alb_th        !OUT town thermal albedo
REAL ,DIMENSION(nvec) :: teb_wind_top      !OUT Wind speed at canyon top (m/s)
REAL ,DIMENSION(nvec) :: teb_ucanyon       !OUT u-wind component of wind inside the canyon    
REAL ,DIMENSION(nvec) :: teb_vcanyon       !OUT v-wind component of wind inside the canyon   
REAL ,DIMENSION(nvec) :: teb_wind_canyon   !OUT Wind speed in canyon   
REAL ,DIMENSION(nvec) :: teb_u_can_ped     !OUT Wind speed at pedestrian height (1.1 m) [m/s]
REAL ,DIMENSION(nvec) :: teb_u_can_10m     !OUT Wind speed at 10 m height [m/s]
REAL ,DIMENSION(nvec) :: teb_rn_town       !OUT Net radiation over town    

! For individual surfaces
REAL ,DIMENSION(nvec) :: teb_tsroof   !OUT roof surface temperature   [K] 
REAL ,DIMENSION(nvec) :: teb_tsroad   !OUT road surface temperature   [K] 
REAL ,DIMENSION(nvec) :: teb_tswalla  !OUT wall 'A' surface temperature [K] 
REAL ,DIMENSION(nvec) :: teb_tswallb  !OUT wall 'B' surface temperature [K]  
REAL ,DIMENSION(nvec) :: teb_shfl_rf  !OUT Sensible heat flux over roof
REAL ,DIMENSION(nvec) :: teb_shfl_rd  !OUT Sensible heat flux over road
REAL ,DIMENSION(nvec) :: teb_shfl_wl  !OUT Sensible heat flux over wall
REAL ,DIMENSION(nvec) :: teb_tch_rd   !OUT road transfer coefficient for heat
REAL ,DIMENSION(nvec) :: teb_tch_rf   !OUT roof transfer coefficient for heat
REAL ,DIMENSION(nvec) :: teb_tch_wl   !OUT wall transfer coefficient for heat
REAL ,DIMENSION(nvec) :: teb_tch_top  !OUT between canyon top and atm. transfer coefficient for hea
REAL ,DIMENSION(nvec) :: teb_ac_rf    !OUT Roof aerodynamical conductance
REAL ,DIMENSION(nvec) :: teb_ac_rd    !OUT Road aerodynamical conductance
REAL ,DIMENSION(nvec) :: teb_ac_wl    !OUT Wall aerodynamical conductance
REAL ,DIMENSION(nvec) :: teb_ac_top   !OUT Canyon-atm. aerodynamical conductance

! Snow variables
REAL ,DIMENSION(nvec) :: teb_tssnow_town_now  !OUT town snow surface temperature (K) at previous time-step
REAL ,DIMENSION(nvec) :: teb_tssnow_town      !OUT town snow surface temperature (K)
REAL ,DIMENSION(nvec) :: teb_wsnow_town_now   !OUT town snow (& liq. water) content (m H2O) at previous time-step
REAL ,DIMENSION(nvec) :: teb_wsnow_town       !OUT town snow (& liq. water) content (m H2O)
REAL ,DIMENSION(nvec) :: teb_rsnow_town_now   !OUT town snow layers density (kg/m3) at previous time-step
REAL ,DIMENSION(nvec) :: teb_rsnow_town       !OUT town snow layers density (kg/m3)
REAL ,DIMENSION(nvec) :: teb_shfl_snow        !OUT sensible heat flux over snow
REAL ,DIMENSION(nvec) :: teb_lhfl_snow        !OUT latent heat flux over snow	
REAL ,DIMENSION(nvec) :: teb_frsnow           !OUT snow fraction over town
REAL ,DIMENSION(nvec) :: teb_snow_melt        !OUT Snow melt for built & impervious part (kg/m2)
REAL ,DIMENSION(nvec) :: teb_hsnow_town_now   !OUT town snow depth at previous time-step
REAL ,DIMENSION(nvec) :: teb_hsnow_town       !OUT town snow depth

! BEM variables
REAL ,DIMENSION(nvec) :: teb_hwaste     !OUT Sensible waste heat from HVAC system [W m-2(tot)] 
REAL ,DIMENSION(nvec) :: teb_hvac_cool  !OUT Energy consumption of the cooling system [W m-2(bld)]  
REAL ,DIMENSION(nvec) :: teb_hvac_heat  !OUT Energy consumption of the heating system [W m-2(bld)]  

!Variables for garden (COSMO)
REAL ,DIMENSION(nvec) :: teb_sobs    !OUT Shortwave radiation absorbed by garden
REAL ,DIMENSION(nvec) :: teb_thbs    !OUT Longwave radiation absorbed by garden
REAL ,DIMENSION(nvec) :: teb_tch_gd  !OUT garden transfer coefficient for heat
REAL ,DIMENSION(nvec) :: teb_tcm_gd  !OUT garden  surf. exchange coefficient

!Other variables
REAL ,DIMENSION(nvec) :: teb_ustar_town   !OUT friction velocity over the town [m/s]
REAL ,DIMENSION(nvec) :: teb_cd_terra     !OUT surface drag coefficient [-]
REAL ,DIMENSION(nvec) :: teb_ch_terra     !OUT surface heat transfer coefficient [-]
REAL ,DIMENSION(nvec) :: ahf_traffic_now  !OUT Anthropogenic heat flux by traffic (current value)
REAL ,DIMENSION(nvec) :: teb_solar_prod   !OUT Averaged Energy production of solar panel on roofs (W/m2 bld  )
	

! Atmospheric Forcing variables                                                       
REAL, DIMENSION(:,:), ALLOCATABLE :: ZTA      ! air temperature forcing (K)             
REAL, DIMENSION(:,:), ALLOCATABLE :: ZQA      ! air humidity forcing (kg/m3)            
REAL, DIMENSION(:,:), ALLOCATABLE :: ZWIND    ! wind speed (m/s)                        
REAL, DIMENSION(:,:), ALLOCATABLE :: ZSCA_SW  ! diffuse solar radiation (on hor surf)   
REAL, DIMENSION(:,:), ALLOCATABLE :: ZDIR_SW  ! direct  solar radiation (on hor surf)   
REAL, DIMENSION(:,:), ALLOCATABLE :: ZLW      ! longwave radiation (on horizontal surf) 
REAL, DIMENSION(:,:), ALLOCATABLE :: ZSNOW    ! snow precipitation  (kg/m2/s)           
REAL, DIMENSION(:,:), ALLOCATABLE :: ZRAIN    ! liquid precipitation  (kg/m2/s)         
REAL, DIMENSION(:,:), ALLOCATABLE :: ZPS      ! pressure at forcing level  (Pa)         
!REAL, DIMENSION(:,:), ALLOCATABLE :: ZCO2   ! CO2 concentration in the air  (kg/m3)   
REAL, DIMENSION(:,:), ALLOCATABLE :: ZDIR  ! wind direction                          

! -----------------------------------------------------------                        
! Output: the single CSV file is opened after the namelists are read (see below)      
! -----------------------------------------------------------                        
! -----------------------------------------------------------                        
! Namelist paths                                                                            
! -----------------------------------------------------------                                      
INTEGER                           :: rc
CHARACTER(LEN=*), PARAMETER       :: namelist_path = 'namelist/namelist.nml'
CHARACTER(LEN=*), PARAMETER       :: namelist_forcing_path = 'namelist/namelist_forcing.nml'
CHARACTER(:), allocatable         :: forcing_path2  ! Forcing filepath with adjusted length
! -----------------------------------------------------------
! Command line of the executable
! -----------------------------------------------------------
INTEGER                           :: ncmdargs
CHARACTER(LEN=256)                :: cmd_arg1, cmd_arg2
INTEGER                           :: iarg
! -----------------------------------------------------------
! Output: one CSV file <output_dir>/TEB_output.csv
! -----------------------------------------------------------
CHARACTER(LEN=256)                :: output_dir
CHARACTER(LEN=256)                :: output_csv
!* unit of the output CSV file: a fixed unit number, as in src_dev (an
!* uninitialised unit number made OPEN fail intermittently on Windows)
INTEGER, PARAMETER                :: fu_out = 13
CHARACTER(LEN=1), PARAMETER       :: out_sep = ';'
INTEGER, PARAMETER                :: nout_max = 200
INTEGER                           :: nout, lout, jout
CHARACTER(LEN=64), DIMENSION(nout_max) :: out_names
CHARACTER(LEN=8192)               :: out_line
CHARACTER(LEN=32)                 :: time_buf
REAL                             :: forc_dir
! -----------------------------------------------------------
! Namelist groups of the run and their paths
! -----------------------------------------------------------
CHARACTER(LEN=256)                :: namelist_path_local
CHARACTER(LEN=256)                :: namelist_forcing_path_local
REAL                              :: forc_step  ! IN forcing time-step (s), /tebforcing/
TYPE(FORCING_NAMELIST) :: forcing_input
TYPE(NML_ASSIGNMENT), ALLOCATABLE :: nml_options(:),nml_parameters(:)
! Common options and explicit overrides of the reference exchange algorithm.
TYPE(TEB_MATERIAL_PROFILES_t) :: material_profiles
REAL :: z0_input(nvec), zd_input(nvec)
LOGICAL :: valid_length, default_ti
INTEGER :: material_unit
REAL :: urb_z0_snow
CHARACTER(LEN=4) :: teb_ctype_wind
CHARACTER(LEN=6) :: teb_ctype_exch_rd, teb_ctype_exch_rf, teb_ctype_exch_canyon
LOGICAL :: teb_lcbs_scheme=.FALSE.
LOGICAL :: teb_lwrite_output=.TRUE.,teb_lwrite_emu=.TRUE.,teb_lwrite_runoff=.TRUE.
LOGICAL :: teb_lwrite_test_dump=.FALSE.


!============================================================
!============================================================
!             PARAMETERS SETUP            
!============================================================
!============================================================
!============================================================
!============================================================
! Basic Settings of Location and Forcing
!============================================================
!============================================================
teb_sec     = 0                      ! Current seconds (UTC)
dt          = 300.                   ! Model timestep
!============================================================
! Settings for Coupled Model (do not change in offline mode) 
!============================================================
sa_uc(:) = 1.                        ! Urban fraction
ivstart  = 1                         ! optional start index                  
ivend    = 1                         ! optional end index                  
iblock   = 1                         ! number of block  

! Input forcing
u(:)        = 5.
v(:)        = -1.
t(:)        = 290.3
qv(:)       = 0.00380
ps(:)       = 98872.90000
rho(:)      = 1.26
prr_con(:)  = 0.
prs_con(:)  = 0.
prr_gsp(:)  = 0.
prs_gsp(:)  = 0.
prg_gsp(:)  = 0.
lwd_s(:)    = 286.14000
swdir_s(:)  = 0.
swdifd_s(:) = 0.

!============================================================
!============================================================
! Urban geometry
!============================================================
!============================================================
urb_fr_bld(:)   = 0.62              ! Horizontal building area density
fr_garden(:)    = 0.2               ! Fraction of GARDEN areas
urb_h2w(:)      = 1.38158           ! Canyon H/W
urb_h_bld(:)    = 20.               ! Canyon height (m)
teb_road_dir(:) = 0.0               ! Road direction (° from North, clockwise)
teb_hroad_dir   = 'UNIF'            ! Road direction
! 'UNIF' : uniform roads
! 'ORIE' : specified road orientation
teb_wall_opt     = 'UNIF'           ! Wall option
! 'UNIF' : uniform walls
! 'TWO ' : 2 opposite  wall
!============================================================
!============================================================
! Roof
!============================================================
!============================================================
urb_hcap_rf(:)   = 1580000.         ! Volumetric heat capacity (J m-3 K-1)
urb_hcon_rf(:)   = 1.15             ! Thermal conductivity (W/m K)
urb_alb_rf_so(:) = 0.40             ! Solar albedo of roofs
urb_alb_rf_th(:) = XUNDEF           ! Thermal albedo of roofs (legacy item; see urb_emis_rf)
urb_emis_rf(:)   = XUNDEF           ! Emissivity of roofs (primary item; alb_th = 1 - emis)
!============================================================
!============================================================
! Road
!============================================================
!============================================================
urb_hcap_rd(:)   = 1740000.         ! Volumetric heat capacity (J m-3 K-1)
urb_hcon_rd(:)   = 0.82             ! Thermal conductivity (W/m K)
urb_alb_rd_so(:) = 0.08             ! Solar albedo of roads
urb_alb_rd_th(:) = XUNDEF           ! Thermal albedo of roads (legacy item; see urb_emis_rd)
urb_emis_rd(:)   = XUNDEF           ! Emissivity of roads (primary item; alb_th = 1 - emis)
!============================================================
!============================================================
! Wall
!============================================================
!============================================================
urb_hcap_wl(:)   = 1580000.         ! Volumetric heat capacity (J m-3 K-1)
urb_hcon_wl(:)   = 1.15             ! Thermal conductivity (W/m K)
urb_alb_wl_so(:) = 0.32             ! Solar albedo of walls
urb_alb_wl_th(:) = XUNDEF           ! Thermal albedo of walls (legacy item; see urb_emis_wl)
urb_emis_wl(:)   = XUNDEF           ! Emissivity of walls (primary item; alb_th = 1 - emis)
!============================================================
!============================================================
!* anthropogenic heat fluxes
!============================================================
!============================================================
ahf_traffic(:)  = 0.0               ! heat fluxes due to traffic
teb_utc_hour    = 3                 ! Time zone for traffic daily cycle calculation                          
ahf_industry(:) = 0.0               ! heat fluxes due to factories
!============================================================
!============================================================
! Parameters for Building Energy Module (BEM)
!============================================================
!============================================================ 
teb_itype_bem        = 'BEM'        ! Building energy Model
! 'DEF'  : no Building Energy Model
! 'BEM'  :    Building Energy Model
teb_lbem_ac          = .TRUE.       ! Flag to use air conditioners
!* Window shading is controlled by teb_lshade through TEB_INTERFACE and
!* CALL_DRIVER. The reference default is .FALSE.; set the namelist key to
!* .TRUE. to activate shading devices.
teb_lshade          = .FALSE.       ! Flag for window shading
teb_itype_natvent   = 'NONE'        ! Natural Ventilation ! 'NONE', 'MANU', 'AUTO', 'MECH'
teb_itype_bem_cool  = 'IDEAL '      ! Cooling system    ! 'DXCOIL','IDEAL '    
teb_itype_bem_heat  = 'IDEAL '      ! Heating system    ! 'FINCAP','IDEAL '
teb_frac_gz    (:)  = 0.1           ! Glazing ratio 
teb_tcool_target(:) = 297.16        ! Cooling setpoint of HVAC system [K]
teb_theat_target(:) = 292.16        ! Heating setpoint of HVAC system [K]
teb_bem_vent   (:)  = 0.0           ! Ventilation flow rate [AC/H]
teb_bem_inf    (:)  = 0.5           ! Infiltration flow rate [AC/H]
teb_bem_cop    (:)  = 2.5               ! Rated COP of the cooling system
teb_zresidential(:) = 1.            ! Fraction of residential use in buildings (-)
teb_dt_res(:)       = 3.            ! Target temperature change when unoccupied (K) (residential buildings)
teb_dt_off(:)       = 3.            ! Target temperature change when unoccupied (K) (office buildings)
teb_cap_sys_rat(:)  = 100.          ! Rated cooling capacity [W m-2(floor)]
teb_m_sys_rat(:)    = 0.0067        ! Rated HVAC air mass flow [kg s-1 m-2(bld)]
teb_cap_sys_heat(:) = 90.           ! Capacity of the heating system [W m-2(bld)]
teb_ti_bld_init(:)  = XUNDEF      ! sentinel: initial temperature not given
teb_qi_bld_init(:)  = XUNDEF      ! sentinel: initial humidity default at first sub-step

!============================================================
!============================================================
! Wind calculation	
!============================================================
!============================================================
teb_itype_wind       = 0            !IN TEB option for camyon wond calculation:
! 0 - default; 1 - Wang scheme 
!============================================================
!============================================================
! Parameters for GREENROOF module 
!============================================================
!============================================================
teb_lgreenroof      = .FALSE.       ! Greenroof activation
teb_lgreenroof_ext  = .FALSE.       ! Greenroof activation (external scheme)
teb_frac_gr     (:) = 0.0           ! Fraction of greenroofs on roofs  
teb_alb_gr      (:) = 0.15          ! Greenroof albedo
teb_emis_gr     (:) = 0.9           ! Greenroof emissivity 
teb_ts_gr       (:) = 275.          ! Greenroof radiative surface temp. (snow free)
teb_shfl_gr     (:) = 0.            ! Sensible heat flux over greenroofs 
teb_lhfl_gr     (:) = 0.            ! Latent heat flux over greenroofs 
teb_qvfl_gr     (:) = 0.            ! Total evaporation over greenroofs (kg/m2/s)
teb_runoff_gr   (:) = 0.                ! Greenroof surface runoff
!============================================================
!============================================================
! Parameters for GARDEN module 
!============================================================
!============================================================	
teb_lgarden         = .TRUE.        ! Garden activation
teb_lgarden_ext     = .FALSE.       ! Garden activation (external scheme)
teb_z0_gd       (:) = 0.8           ! Garden roughness length
teb_alb_gd      (:) = 0.15          ! Garden albedo
teb_emis_gd     (:) = 0.9           ! Garden emissivity 
teb_ts_gd       (:) = 275.          ! Garden radiative surface temp. (snow free)
teb_qs_gd       (:) = 0.00380       ! Garden specific humidity
teb_shfl_gd     (:) = 0.            ! Sensible heat flux over garden 
teb_lhfl_gd     (:) = 0.            ! Latent heat flux over garden 
teb_qvfl_gd     (:) = 0.            ! Total evaporation over garden (kg/m2/s)
teb_runoff_gd   (:) = 0.            ! Garden surface runoff

!============================================================
!============================================================
! Parameters for Solar Panels module 
!============================================================
!============================================================	
teb_lsolar_panel = .FALSE.           ! Garden activation
teb_fr_panel(:)  = 0.                ! Garden roughness length
!============================================================
!============================================================
! Parameters for Road Watering
!============================================================
!============================================================
teb_lroad_irrig         = .FALSE.    ! Road watering activation
teb_rd_irrig_start_m(:) = 6.         ! start month for watering of roads (included)
teb_rd_irrig_end_m(:)   = 8.         ! end   month for watering of roads (included)
teb_rd_irrig_start_h(:) = 6.         ! start hour  for watering of roads (included)
teb_rd_irrig_end_h(:)   = 9.         ! end   hour  for watering of roads (excluded)
teb_rd_irrig_sum(:)     = 1.         ! 24h quantity of water used for road watering (liter/m2)

!===========================================================================
!===========================================================================
!             COMMAND LINE OF THE EXECUTABLE
!===========================================================================
!===========================================================================
ncmdargs = COMMAND_ARGUMENT_COUNT()
namelist_forcing_path_local = TRIM(namelist_forcing_path)
namelist_path_local = TRIM(namelist_path)
output_dir = 'output/'
IF (ncmdargs > 0) THEN
  iarg = 1
  DO WHILE (iarg <= ncmdargs)
    CALL GET_COMMAND_ARGUMENT(iarg, cmd_arg1)
    SELECT CASE (TRIM(cmd_arg1))
    CASE ('-forcing_nml')
      IF (iarg+1 <= ncmdargs) THEN
        CALL GET_COMMAND_ARGUMENT(iarg+1, cmd_arg2)
        namelist_forcing_path_local = TRIM(cmd_arg2)
        iarg = iarg + 1
      ELSE
        WRITE(*,*) 'ERROR: Missing value for -forcing_nml'
        CALL PRINT_USAGE()
        STOP 1
      END IF
    CASE ('-param_nml')
      IF (iarg+1 <= ncmdargs) THEN
        CALL GET_COMMAND_ARGUMENT(iarg+1, cmd_arg2)
        namelist_path_local = TRIM(cmd_arg2)
        iarg = iarg + 1
      ELSE
        WRITE(*,*) 'ERROR: Missing value for -param_nml'
        CALL PRINT_USAGE()
        STOP 1
      END IF
    CASE ('-output')
      IF (iarg+1 <= ncmdargs) THEN
        CALL GET_COMMAND_ARGUMENT(iarg+1, cmd_arg2)
        output_dir = TRIM(cmd_arg2)
        ! Ensure trailing slash
        IF (output_dir(LEN_TRIM(output_dir):LEN_TRIM(output_dir)) /= '/') THEN
          output_dir = TRIM(output_dir) // '/'
        END IF
        iarg = iarg + 1
      ELSE
        WRITE(*,*) 'ERROR: Missing value for -output'
        CALL PRINT_USAGE()
        STOP 1
      END IF
    CASE ('-h', '-help', '--help')
      CALL PRINT_USAGE()
      STOP 0
    CASE DEFAULT
      WRITE(*,*) 'ERROR: Unknown option: ', TRIM(cmd_arg1)
      CALL PRINT_USAGE()
      STOP 1
    END SELECT
    iarg = iarg + 1
  END DO
END IF
WRITE(*,*) '----------------------------------------------------'
WRITE(*,*) 'TEB-MSU Offline Model (control tree)'
WRITE(*,*) '  Forcing namelist: ', TRIM(namelist_forcing_path_local)
WRITE(*,*) '  Parameter namelist: ', TRIM(namelist_path_local)
WRITE(*,*) '  Output directory: ', TRIM(output_dir)
!===========================================================================
!===========================================================================
! READ NAMELIST FORCING PARAMETERS
!===========================================================================
!===========================================================================
CALL read_forcing_namelist(TRIM(namelist_forcing_path_local),.TRUE.,forcing_input)
lon_teb=forcing_input%lon
lat_teb=forcing_input%lat
hlev_teb=forcing_input%height
teb_year=forcing_input%year
teb_month=forcing_input%month
teb_day=forcing_input%day
teb_hour=forcing_input%hour
teb_min=forcing_input%minute
nsteps=forcing_input%nsteps
forc_step=forcing_input%step
forcing_path2=forcing_input%path
WRITE(*,'(A,A)') ' TEB-MSU offline: forcing namelist = ', TRIM(namelist_forcing_path_local)
WRITE(*,'(A,I4,A,I2.2,A,I2.2,A,I2.2,A,I2.2,A)')                                &
  ' TEB-MSU offline: start date ', teb_year, '-', teb_month, '-', teb_day,     &
  ' ', teb_hour, ':', teb_min, ' (teb_year/month/day/hour/min of the namelist)'
WRITE(*,'(A,I10,A,F12.1,A,A)') ' TEB-MSU offline: nsteps = ', nsteps,             &
  '   forc_step = ', forc_step, ' s', ' (forcing window of the run)'
WRITE(*,'(A,A)') ' TEB-MSU offline: forcing_path = ', forcing_path2
!===========================================================================
!===========================================================================
! READ NAMELIST PARAMETERS
!===========================================================================
!===========================================================================
!* Missing options keep the initialized control defaults.
teb_ctype_exch_rd=CTEB_EXCH_DEFAULT
teb_ctype_exch_rf=CTEB_EXCH_DEFAULT
teb_ctype_exch_canyon=CTEB_EXCH_DEFAULT
teb_ctype_wind='DEF'
urb_z0_snow=XZ0SN
CALL CTRL_PREPARE_NAMELISTS(TRIM(namelist_path_local),nml_options,nml_parameters,material_profiles,teb_fai(1,:),XUNDEF)
ASSOCIATE(path=>namelist_path_local,o=>nml_options)
  CALL get_option(o,path,'dt',                  dt(1))
  CALL get_option(o,path,'teb_lwrite_output',   teb_lwrite_output)
  CALL get_option(o,path,'teb_lwrite_emu',      teb_lwrite_emu)
  CALL get_option(o,path,'teb_lwrite_runoff',   teb_lwrite_runoff)
  CALL get_option(o,path,'teb_lwrite_test_dump',teb_lwrite_test_dump)

  CALL get_option(o,path,'teb_ctype_bem',        teb_itype_bem)
  CALL get_option(o,path,'teb_lgarden',          teb_lgarden)
  CALL get_option(o,path,'teb_ctype_garden',     teb_type_garden)
  CALL get_option(o,path,'teb_lgreenroof',       teb_lgreenroof)
  CALL get_option(o,path,'teb_ctype_greenroof',  teb_type_greenroof)
  CALL get_option(o,path,'teb_hroad_dir',        teb_hroad_dir)
  CALL get_option(o,path,'teb_wall_opt',         teb_wall_opt)
  CALL get_option(o,path,'teb_ctype_wind',       teb_ctype_wind)
  CALL get_option(o,path,'teb_lsolar_panel',     teb_lsolar_panel)
  CALL get_option(o,path,'teb_lroad_irrig',      teb_lroad_irrig)
  CALL get_option(o,path,'teb_snow_check',       teb_snow_check)
  CALL get_option(o,path,'teb_lcbs_scheme',      teb_lcbs_scheme)
  CALL get_option(o,path,'teb_ctype_exch_rd',    teb_ctype_exch_rd)
  CALL get_option(o,path,'teb_ctype_exch_rf',    teb_ctype_exch_rf)
  CALL get_option(o,path,'teb_ctype_exch_canyon',teb_ctype_exch_canyon)

  CALL get_option(o,path,'teb_ctype_bem_cool',teb_itype_bem_cool)
  CALL get_option(o,path,'teb_ctype_bem_heat',teb_itype_bem_heat)
  CALL get_option(o,path,'teb_lbem_ac',       teb_lbem_ac)
  CALL get_option(o,path,'teb_ctype_natvent', teb_itype_natvent)
  CALL get_option(o,path,'teb_lshade',        teb_lshade(1))

  CALL get_option(o,path,'teb_ctype_z0_town',urb_z0_town)
  CALL get_option(o,path,'teb_ctype_zd_town',urb_zd_town)
  CALL check_timestep(path,o,dt(1))
END ASSOCIATE
INB_ATM=forcing_cadence(TRIM(namelist_forcing_path_local),forcing_input,dt(1))
CALL NML_PRINT_END_DATE()
CALL READ_Z0H_RULE('teb_ctype_z0_o_z0h_rd',TZ0H_OFFLINE%RD)
CALL READ_Z0H_RULE('teb_ctype_z0_o_z0h_rf',TZ0H_OFFLINE%RF)
CALL READ_Z0H_RULE('teb_ctype_z0_o_z0h_town',TZ0H_OFFLINE%TOWN)
! The common reader accepts only DEF and WANG.
teb_itype_wind=MERGE(1,0,teb_ctype_wind=='WANG')
IF(teb_lcbs_scheme) CALL fail(namelist_path_local,'teb_lcbs_scheme',line_of(nml_options,'teb_lcbs_scheme'), &
  'src_ctrl does not implement CBS; set teb_lcbs_scheme=.FALSE.')
IF(.NOT.teb_lwrite_output) CALL fail(namelist_path_local,'teb_lwrite_output',line_of(nml_options,'teb_lwrite_output'), &
  'src_ctrl requires its merged CSV output')
IF(.NOT.teb_lwrite_emu) CALL fail(namelist_path_local,'teb_lwrite_emu',line_of(nml_options,'teb_lwrite_emu'), &
  'src_ctrl writes external-surface fields in its merged CSV')
IF(.NOT.teb_lwrite_runoff) CALL fail(namelist_path_local,'teb_lwrite_runoff',line_of(nml_options,'teb_lwrite_runoff'), &
  'src_ctrl writes runoff fields in its merged CSV')
IF(teb_lwrite_test_dump) CALL fail(namelist_path_local,'teb_lwrite_test_dump', &
  line_of(nml_options,'teb_lwrite_test_dump'),'src_ctrl does not support block dumps')
ASSOCIATE(path=>namelist_path_local,a=>nml_parameters,o=>nml_options)
  CALL get_parameter(a,path,'urb_h_bld',            urb_h_bld)
  CALL get_parameter(a,path,'urb_fr_bld',           urb_fr_bld)
  CALL get_parameter(a,path,'fr_garden',            fr_garden)
  CALL get_parameter(a,path,'urb_h2w',              urb_h2w)
  CALL get_parameter(a,path,'teb_road_dir',         teb_road_dir)
  CALL get_parameter(a,path,'teb_ti_bld_init',      teb_ti_bld_init)
  CALL get_parameter(a,path,'teb_qi_bld_init',      teb_qi_bld_init)

  CALL get_parameter(a,path,'urb_alb_rf_so',        urb_alb_rf_so)
  CALL get_parameter(a,path,'urb_alb_rf_th',        urb_alb_rf_th)
  CALL get_parameter(a,path,'urb_emis_rf',          urb_emis_rf)
  CALL get_parameter(a,path,'urb_alb_rd_so',        urb_alb_rd_so)
  CALL get_parameter(a,path,'urb_alb_rd_th',        urb_alb_rd_th)
  CALL get_parameter(a,path,'urb_emis_rd',          urb_emis_rd)
  CALL get_parameter(a,path,'urb_alb_wl_so',        urb_alb_wl_so)
  CALL get_parameter(a,path,'urb_alb_wl_th',        urb_alb_wl_th)
  CALL get_parameter(a,path,'urb_emis_wl',          urb_emis_wl)

  CALL get_parameter(a,path,'teb_frac_gz',          teb_frac_gz)
  CALL get_parameter(a,path,'teb_tcool_target',     teb_tcool_target)
  CALL get_parameter(a,path,'teb_theat_target',     teb_theat_target)
  CALL get_parameter(a,path,'teb_zresidential',     teb_zresidential)
  CALL get_parameter(a,path,'teb_dt_res',           teb_dt_res)
  CALL get_parameter(a,path,'teb_dt_off',           teb_dt_off)
  CALL get_parameter(a,path,'teb_bem_inf',          teb_bem_inf)
  CALL get_parameter(a,path,'teb_bem_vent',         teb_bem_vent)
  CALL get_parameter(a,path,'teb_bem_cop',          teb_bem_cop)
  CALL get_parameter(a,path,'teb_cap_sys_rat',      teb_cap_sys_rat)
  CALL get_parameter(a,path,'teb_m_sys_rat',        teb_m_sys_rat)
  CALL get_parameter(a,path,'teb_cap_sys_heat',     teb_cap_sys_heat)
  CALL get_parameter(a,path,'ahf_traffic',          ahf_traffic)
  CALL get_parameter(a,path,'ahf_industry',         ahf_industry)

  CALL get_parameter(a,path,'urb_z0_gdn',           urb_z0_gdn)
  CALL get_parameter(a,path,'urb_z0_o_z0h_gdn',     urb_z0_o_z0h_gdn)
  CALL get_parameter(a,path,'urb_alb_gdn',          urb_alb_gdn)
  CALL get_parameter(a,path,'urb_emis_gdn',         urb_emis_gdn)
  CALL get_parameter(a,path,'teb_frac_gr',          teb_frac_gr)
  CALL get_parameter(a,path,'urb_z0_grf',           urb_z0_grf)
  CALL get_parameter(a,path,'urb_alb_grf',          urb_alb_grf)
  CALL get_parameter(a,path,'urb_emis_grf',         urb_emis_grf)

  CALL get_parameter(a,path,'teb_fr_panel',         teb_fr_panel)
  CALL get_parameter(a,path,'teb_rd_irrig_start_m', teb_rd_irrig_start_m)
  CALL get_parameter(a,path,'teb_rd_irrig_end_m',   teb_rd_irrig_end_m)
  CALL get_parameter(a,path,'teb_rd_irrig_start_h', teb_rd_irrig_start_h)
  CALL get_parameter(a,path,'teb_rd_irrig_end_h',   teb_rd_irrig_end_h)
  CALL get_parameter(a,path,'teb_rd_irrig_sum',     teb_rd_irrig_sum)
  CALL get_parameter(a,path,'teb_utc_hour',         teb_utc_hour)

  CALL get_parameter(a,path,'urb_z0_rd',            urb_z0_rd)
  CALL get_parameter(a,path,'urb_z0_rf',            urb_z0_rf)
  CALL get_parameter(a,path,'urb_z0_snow',          urb_z0_snow)

  CALL check_geometry(path,a,o,urb_h_bld,urb_h2w,urb_fr_bld,fr_garden,teb_frac_gr,teb_fr_panel,teb_frac_gz, &
    teb_lgarden,teb_lgreenroof,teb_lsolar_panel,teb_itype_bem)
  CALL check_values(path,a,'teb_road_dir',teb_road_dir)
  CALL check_roughness(path,a,urb_z0_rd,urb_z0_rf,urb_z0_snow)
  CALL check_values(path,a,'ahf_traffic',ahf_traffic)
  CALL check_values(path,a,'ahf_industry',ahf_industry)
  CALL check_values(path,a,'teb_theat_target',teb_theat_target)
  CALL check_values(path,a,'teb_dt_res',teb_dt_res)
  CALL check_values(path,a,'teb_dt_off',teb_dt_off)
  CALL check_building(path,a,teb_itype_bem,teb_lbem_ac,teb_itype_bem_cool,teb_itype_bem_heat, &
    teb_zresidential,teb_bem_inf,teb_bem_vent,teb_bem_cop,teb_cap_sys_rat,teb_m_sys_rat,teb_cap_sys_heat)
  CALL check_irrigation(path,a,teb_lroad_irrig,teb_rd_irrig_start_m,teb_rd_irrig_end_m, &
    teb_rd_irrig_start_h,teb_rd_irrig_end_h,teb_rd_irrig_sum)
  CALL check_surface(path,a,'rf',urb_alb_rf_so,urb_emis_rf,urb_alb_rf_th,0.03)
  CALL check_surface(path,a,'rd',urb_alb_rd_so,urb_emis_rd,urb_alb_rd_th,0.04)
  CALL check_surface(path,a,'wl',urb_alb_wl_so,urb_emis_wl,urb_alb_wl_th,0.03)
  CALL check_vegetation(path,a,'gdn',[urb_z0_gdn],[urb_alb_gdn],[urb_emis_gdn],[urb_z0_o_z0h_gdn])
  IF(teb_lgarden .AND. (teb_type_garden=='EXT' .OR. teb_type_garden=='EXT_NEU')) &
    CALL check_values(path,a,'urb_z0_gdn',[urb_z0_gdn],'external garden requires z0 < XUNDEF',hi=XUNDEF,open_hi=.TRUE.)
  CALL check_vegetation(path,a,'grf',[urb_z0_grf],[urb_alb_grf],[urb_emis_grf])
  CALL TEB_RESOLVE_TOWN_LENGTH(urb_z0_town,urb_h_bld,z0_input,valid_length)
  IF(.NOT.valid_length) CALL fail(path,'teb_ctype_z0_town',line_of(o,'teb_ctype_z0_town'), &
    'expected a length, fraction of H or H/n in src_ctrl, got '//TRIM(urb_z0_town))
  CALL TEB_RESOLVE_TOWN_LENGTH(urb_zd_town,urb_h_bld,zd_input,valid_length)
  IF(.NOT.valid_length) CALL fail(path,'teb_ctype_zd_town',line_of(o,'teb_ctype_zd_town'), &
    'expected a length, fraction of H or H/n in src_ctrl, got '//TRIM(urb_zd_town))
  CALL check_town_lengths(path,o,1,urb_h_bld(1),z0_input(1),zd_input(1))
  CALL check_initial_state(path,a,teb_ti_bld_init,teb_qi_bld_init,teb_tcool_target,XUNDEF,default_ti)
END ASSOCIATE
XZ0SN=urb_z0_snow
! An explicit garden roughness supplies the same z0 for both calculations.
IF(supplied(nml_parameters,'urb_z0_gdn')) XZ0_GD_FRICTION=urb_z0_gdn
IF(default_ti) THEN
  WRITE(*,'(A,F7.2,A)') ' TEB-MSU offline: teb_ti_bld_init not given; using teb_tcool_target = ', &
    teb_tcool_target(1), ' K'
ELSE
  WRITE(*,'(A)') ' TEB-MSU offline: teb_ti_bld_init given in the namelist'
END IF
teb_ti_bld(:) = teb_ti_bld_init(:)
teb_qi_bld(:) = teb_qi_bld_init(:)
IF (ALL(teb_qi_bld_init /= XUNDEF)) THEN
  WRITE(*,'(A)') ' TEB-MSU offline: teb_qi_bld_init given in the namelist'
ELSE IF (ANY(teb_qi_bld_init == XUNDEF)) THEN
  WRITE(*,'(A)') ' TEB-MSU offline: teb_qi_bld_init not given; 0.5*QSAT(TI_BLD, ps) is used at the first sub-step'
END IF
WRITE(*,'(A,F10.1,A,F12.1,A,I0,A)') ' TEB-MSU offline: dt = ', dt(1), ' s, forc_step = ', &
  forc_step, ' s -> INB_ATM = ', INB_ATM, ' model sub-steps per forcing step'

!===========================================================================
!===========================================================================
! SURFACE PARAMETERS AND URBAN AERODYNAMICS FROM THE SHARED NAMELIST
!===========================================================================
!===========================================================================
!* The control tree has no internal value for these quantities other than the
!* base-model one: it applies the namelist items (urb_z0_gdn / urb_alb_gdn /
!* urb_emis_gdn for the garden, urb_z0_grf / urb_alb_grf / urb_emis_grf for the
!* greenroof), whose defaults are the base-model values of the first commit
!* (0.80/0.15/0.98 and 0.01/0.15/0.98, see MODD_PROXI_SVAT_PAR). An absent item
!* therefore keeps the physics of the first commit.
teb_z0_gd (:) = urb_z0_gdn
teb_alb_gd(:) = urb_alb_gdn
teb_emis_gd(:) = urb_emis_gdn
teb_alb_gr(:) = urb_alb_grf
teb_emis_gr(:) = urb_emis_grf
!* The roughness length of the greenroof is used directly by GREENROOF (friction
!* flux), so it is read there from MODD_PROXI_SVAT_PAR: urb_z0_grf.
WRITE(*,'(A,F8.3,A,F6.3,A,F6.3,A)') ' TEB-MSU offline: garden  z0/alb/emis = ', urb_z0_gdn, &
  ' m / ', urb_alb_gdn, ' / ', urb_emis_gdn
WRITE(*,'(A,F8.3,A,F6.3,A,F6.3,A)') ' TEB-MSU offline: greenroof z0/alb/emis = ', urb_z0_grf, &
  ' m / ', urb_alb_grf, ' / ', urb_emis_grf

!* The control tree has a SINGLE internal parameterization for the garden and for
!* the greenroof ('PROXY_OLD' and 'PROXY_NEW' are the same code here). The two
!* external modes of the dev tree are available as well: 'EXT' and 'EXT_NEU' make
!* TEB_GARDEN read the state and the fluxes of the garden / of the greenroof from
!* the coupling interface instead of computing them internally. The driver then
!* has to prescribe them at every sub-step - this is what the BOWEN emulator of
!* this file does (subroutines PCD_GARDEN / PCD_GREENROOF): it evaluates the same
!* fixed Bowen-ratio proxy as the internal scheme of the control tree and feeds
!* the result back through the EXT interface, so that 'EXT' driven by the
!* emulator reproduces the internal 'PROXY_OLD' garden.
!* ('EXT' and 'EXT_NEU' are equivalent in this tree: the dev tree only
!* distinguishes them by the exchange coefficients it exports for diagnostics.)
IF (teb_type_garden == 'EXT' .OR. teb_type_garden == 'EXT_NEU') THEN
  teb_lgarden_ext = .TRUE.
  WRITE(*,'(A,A,A)') ' TEB-MSU offline: external garden (teb_type_garden = ', &
    TRIM(teb_type_garden), '), prescribed by the Bowen emulator'
  IF (.NOT. teb_lgarden) WRITE(*,*) &
    ' TEB-MSU offline: WARNING - teb_lgarden = .FALSE., the garden is OFF: '// &
    'the external garden will not be used'
END IF
IF (teb_type_greenroof == 'EXT' .OR. teb_type_greenroof == 'EXT_NEU') THEN
  teb_lgreenroof_ext = .TRUE.
  WRITE(*,'(A,A,A)') ' TEB-MSU offline: external greenroof (teb_type_greenroof = ', &
    TRIM(teb_type_greenroof), '), prescribed by the Bowen emulator'
  IF (.NOT. teb_lgreenroof) WRITE(*,*) &
    ' TEB-MSU offline: WARNING - teb_lgreenroof = .FALSE., the greenroof is OFF: '// &
    'the external greenroof will not be used'
END IF
WRITE(*,'(A,A,A,A,A)') ' TEB-MSU offline: teb_type_garden = ', TRIM(teb_type_garden), &
  ', teb_type_greenroof = ', TRIM(teb_type_greenroof), &
  ' (internal proxy or external emulator)'

! -----------------------------------------------------------
! Output: one CSV file (<output_dir>/TEB_output.csv)
! -----------------------------------------------------------
! The column names are stored in a fixed size array: stop explicitly instead of
! overwriting memory when the list of columns grows beyond nout_max
nout = 0
nout = nout + 1; out_names(nout) = 'T_ROOF1'
nout = nout + 1; out_names(nout) = 'T_CANYON'
nout = nout + 1; out_names(nout) = 'T_ROAD1'
nout = nout + 1; out_names(nout) = 'T_WALLA1'
nout = nout + 1; out_names(nout) = 'T_WALLB1'
nout = nout + 1; out_names(nout) = 'TI_BLD'
nout = nout + 1; out_names(nout) = 'Q_CANYON'
nout = nout + 1; out_names(nout) = 'P_CANYON'
nout = nout + 1; out_names(nout) = 'U_CANYON'
nout = nout + 1; out_names(nout) = 'U_CAN_PED'
nout = nout + 1; out_names(nout) = 'U_CAN_10M'
nout = nout + 1; out_names(nout) = 'H_TOWN'
nout = nout + 1; out_names(nout) = 'LE_TOWN'
nout = nout + 1; out_names(nout) = 'RN_TOWN'
nout = nout + 1; out_names(nout) = 'HVAC_COOL'
nout = nout + 1; out_names(nout) = 'HVAC_HEAT'
nout = nout + 1; out_names(nout) = 'WIND_TOP'
nout = nout + 1; out_names(nout) = 'USTAR_TOWN'
nout = nout + 1; out_names(nout) = 'ALB_TOWN'
nout = nout + 1; out_names(nout) = 'SOLAR_PROD'
nout = nout + 1; out_names(nout) = 'AHF_TRAFFIC'
nout = nout + 1; out_names(nout) = 'GFLUX_TOWN'
nout = nout + 1; out_names(nout) = 'H_WASTE'
nout = nout + 1; out_names(nout) = 'SOLAR_ZENITH'
nout = nout + 1; out_names(nout) = 'SOLAR_ELEV'
nout = nout + 1; out_names(nout) = 'SOLAR_AZIM'
! atmospheric forcing used by the model at the current time-step
nout = nout + 1; out_names(nout) = 'Forc_TA'
nout = nout + 1; out_names(nout) = 'Forc_QA'
nout = nout + 1; out_names(nout) = 'Forc_QV'
nout = nout + 1; out_names(nout) = 'Forc_U'
nout = nout + 1; out_names(nout) = 'Forc_V'
nout = nout + 1; out_names(nout) = 'Forc_PS'
nout = nout + 1; out_names(nout) = 'Forc_RHOA'
nout = nout + 1; out_names(nout) = 'Forc_RAIN'
nout = nout + 1; out_names(nout) = 'Forc_SNOW'
nout = nout + 1; out_names(nout) = 'Forc_LW'
nout = nout + 1; out_names(nout) = 'Forc_DIR_SW'
nout = nout + 1; out_names(nout) = 'Forc_SCA_SW'
nout = nout + 1; out_names(nout) = 'Forc_DIR'
IF (nout > nout_max) THEN
  WRITE(*,*) 'ERROR RUN_TEB_OFFLINE: too many output columns: ', nout, &
    ' > nout_max = ', nout_max
  STOP 1
END IF
! Open the output CSV file (the header is written once, the file is replaced)
OPEN(NEWUNIT=material_unit, FILE=TRIM(output_dir)//'materials.csv', STATUS='REPLACE', ACTION='WRITE')
WRITE(material_unit,'(A)') 'block;cell;surface;layer;depth;hcap;hcon'
output_csv = TRIM(output_dir)//'TEB_output.csv'
OPEN(UNIT=fu_out, FILE = output_csv, STATUS = 'REPLACE', ACTION = 'WRITE', IOSTAT=rc)
IF (rc /= 0) THEN
  WRITE(*,*) 'ERROR: Cannot open output CSV file: ', TRIM(output_csv)
  WRITE(*,*) 'IOSTAT = ', rc
  STOP 1
END IF
! Build and write the header line: time;name1;name2;...
! (the line is filled in place: an assignment of a concatenation longer than
!  out_line would be silently truncated, so the position is tracked explicitly)
out_line = 'time'
lout = LEN_TRIM(out_line)
DO jout = 1, nout
  out_line(lout+1:lout+1) = out_sep
  out_line(lout+2:) = TRIM(out_names(jout))
  lout = lout + 1 + LEN_TRIM(out_names(jout))
END DO
WRITE(*,*) '  Output file: ', TRIM(output_csv)
WRITE(*,*) '  Output columns: ', TRIM(out_line)
WRITE(fu_out,'(A)') TRIM(out_line)

!===========================================================================
!===========================================================================
! READ ATMOSPHERIC FORCING FROM FILES
!===========================================================================
!===========================================================================
!* Open atmospheric forcing files
!
CALL OPEN_CLOSE_BIN_ASC_FORC('OPEN ','ASCII ',1,'R', forcing_path2)
!
! allocation of variables
!
CALL OL_ALLOC_ATM(1,1,1)  ! INI, IBANDS, ISCAL
! allocate local atmospheric variables
ALLOCATE(ZTA    (2,1)) 
ALLOCATE(ZQA    (2,1))
ALLOCATE(ZWIND  (2,1))
ALLOCATE(ZDIR_SW(2,1))
ALLOCATE(ZSCA_SW(2,1))
ALLOCATE(ZLW    (2,1))
ALLOCATE(ZSNOW  (2,1))
ALLOCATE(ZRAIN  (2,1))
ALLOCATE(ZPS    (2,1))
!ALLOCATE(ZCO2   (2,1))
ALLOCATE(ZDIR   (2,1))
!* reads atmospheric forcing for first time-step
!
CALL OL_READ_ATM('ASCII ', 'ASCII ', 1, forcing_path2,   &
                 ZTA,ZQA,ZWIND,ZDIR_SW,ZSCA_SW,ZLW,ZSNOW,ZRAIN,ZPS,&
                 ZDIR )

! initialization of physical constants
CALL INI_CSTS
! XPI is initialized here. Explicit profiles were checked during input.
IF (.NOT. supplied(nml_parameters,'teb_fai')) THEN
  teb_fai(1,:) = TEB_DEFAULT_FAI(urb_h2w(1),urb_fr_bld(1),XPI)
  CALL check_values(namelist_path_local,nml_parameters,'teb_fai',teb_fai(:,1), &
                    'expected finite positive FAI from geometry',0.,open_lo=.TRUE.)
END IF

!XCO2(:)  = ZCO2(1,:)
XCO2(:)          = 0.
XRHOA(:)         = ZPS(1,:) / ( ZTA(1,:)*XRD * ( 1.+((XRV/XRD)-1.)*ZQA(1,:) ) + hlev_teb(:)*XG )
teb_hour_seconds = teb_hour * 3600. + teb_min * 60. + teb_sec


! -----------------------------------------------------------
! Temporal loops
! -----------------------------------------------------------
!
!* Number of model sub-steps per forcing step (checked just above: forc_step is a
!* multiple of dt), and the output covers the forcing window [1, nsteps-1]: the
!* forcing file read at step nstep is interpolated over its own window, and the
!* state written at the end of step nstep is stamped start + nstep*forc_step.
DO ntstep = 1, nsteps - 1
  WRITE(*,FMT='(I5,A1,I5)') ntstep,'/',nsteps - 1
  WRITE(*,FMT='(I5,A1,I5)') ntstep,'/',nsteps
  ! read Forcing
  CALL OL_READ_ATM('ASCII ', 'ASCII ', ntstep, forcing_path2,   &
                   ZTA,ZQA,ZWIND,ZDIR_SW,ZSCA_SW,ZLW,ZSNOW,ZRAIN,ZPS,&
                   ZDIR )
    
  DO JSURF_STEP=1,INB_ATM
    !* INB_ATM calls of TEB, but only the first one is the cold start.
    kstep_model = (ntstep - 1)*INB_ATM + (JSURF_STEP - 1)
    ! time interpolation of the forcing
    CALL OL_TIME_INTERP_ATM(JSURF_STEP,INB_ATM,                               &
                            ZTA,ZQA,ZWIND,ZDIR_SW,ZSCA_SW,ZLW,ZSNOW,ZRAIN,ZPS,&
                            ZDIR  )
  
    ! define forcing variables
    t(:) = XTA(:)
    ! specific humidity (conversion from kg/m3 to kg/kg)
    qv(:) = XQA(:) / XRHOA(:)
    u(:) = XU(:)
    v(:) = XV(:)
    ps(:) = XPS(:)
    IF (kstep_model == 0) THEN
      WHERE (teb_qi_bld == XUNDEF)
        teb_qi_bld = 0.5 * QSAT(teb_ti_bld, ps)
      END WHERE
      CALL check_humidity(namelist_path_local,teb_qi_bld)
      WRITE(*,'(A,F12.8,A)') ' TEB-MSU offline: initial indoor specific humidity QI_BLD = ', &
        teb_qi_bld(1), ' kg/kg'
    END IF
    rho(:) = XRHOA(:)
    prr_con(:) = XRAIN(:)
    prs_con(:) = XSNOW(:)
    prr_gsp(:) = 0.
    prs_gsp(:) = 0.
    prg_gsp(:) = 0.
    lwd_s(:) = XLW(:)
    swdir_s(:) = XDIR_SW(:,1)
    swdifd_s(:) = XSCA_SW(:,1)
	   
    ! Update time
    teb_hour_seconds = teb_hour_seconds + dt
    teb_hour = teb_hour_seconds(1) / 3600.
    teb_min = mod(teb_hour_seconds(1), 3600.) / 60.
    teb_sec = mod(teb_hour_seconds(1), 60.)
	   
    CALL ADD_FORECAST_TO_DATE_SURF(teb_year, teb_month, teb_day, teb_hour_seconds)

!*****************************************************************************
!                  Call of physical routines of TEB is here                  !
!*****************************************************************************	   
    CALL teb_interface (kstep_model, nvec, iblock, dt, teb_year, teb_month, teb_day, teb_hour,         &
                        teb_min, teb_sec, teb_hour_seconds, sa_uc, lon_teb, lat_teb, hlev_teb,              &
                        ivstart, ivend, u, v, t, qv, ps, rho, prr_con, prs_con, prr_gsp, prs_gsp, prg_gsp,  &
                        lwd_s, swdir_s, swdifd_s, teb_nroof_layer, teb_nroad_layer, teb_nwall_layer,        &
                        teb_nfloor_layer, urb_fr_bld, fr_garden, urb_h2w, urb_h_bld, urb_hcap_rd,           &
                        urb_hcap_rf, urb_hcap_wl, urb_hcon_rd, urb_hcon_rf, urb_hcon_wl, urb_alb_rd_so,     &
                        urb_alb_rf_so, urb_alb_wl_so, urb_alb_rd_th, urb_alb_rf_th, urb_alb_wl_th,          &
                        ahf_traffic, ahf_industry, teb_ti_bld, teb_troof, teb_troad_now, teb_troad,         &
                        teb_twalla, teb_twallb, teb_tfloor, teb_tmass, teb_qi_bld, teb_tcanyon,             &
                        teb_qcanyon, teb_ucanyon, teb_vcanyon, teb_sobs, teb_thbs, teb_ws_roof,             &
                        teb_ws_road, teb_wsnow_roof, teb_wsnow_road, teb_tsnow_roof, teb_tsnow_road,        &
                        teb_rsnow_roof, teb_rsnow_road, teb_tssnow_roof, teb_tssnow_road, teb_asnow_roof,   &
                        teb_asnow_road, teb_esnow_roof, teb_esnow_road, teb_twin1, teb_twin2, teb_albwin,   &
                        teb_tsroof, teb_tswalla, teb_tswallb, teb_shfl, teb_lhfl, teb_tstown_s_now,         &
                        teb_tstown_s, teb_qstown_s, teb_wstown_now, teb_wstown, teb_runoff_town,            &
                        teb_tssnow_town_now, teb_tssnow_town, teb_wsnow_town_now, teb_wsnow_town,           &
                        teb_rsnow_town_now, teb_rsnow_town, teb_tch_town, teb_qvfl, teb_shfl_snow,          &
                        teb_lhfl_snow, teb_frsnow, teb_snow_melt, teb_hsnow_town_now, teb_hsnow_town,       &
                        teb_alb_so, teb_alb_th, teb_itype_bem, teb_lbem_ac, teb_itype_natvent,              &
                        teb_itype_bem_cool, teb_itype_bem_heat, teb_frac_gz, teb_tcool_target,              &
                        teb_theat_target, teb_bem_vent, teb_bem_inf, teb_bem_cop, teb_cap_sys_rat,          &
                        teb_m_sys_rat, teb_shad_day, teb_natvent_night, teb_hwaste, teb_hvac_cool,          &
                        teb_hvac_heat, teb_lgreenroof,  teb_frac_gr, teb_alb_gr, teb_emis_gr, teb_ts_gr,    &
                        teb_shfl_gr, teb_lhfl_gr, teb_qvfl_gr, teb_runoff_gr, teb_lgarden, teb_z0_gd,       &
                        teb_alb_gd, teb_emis_gd, teb_ts_gd, teb_qs_gd, teb_shfl_gd, teb_lhfl_gd,            &
                        teb_qvfl_gd, teb_tch_gd, teb_tcm_gd, teb_runoff_gd, teb_itype_wind, teb_fai,        &
                        teb_dqs_town, teb_gflux, teb_shfl_rf, teb_shfl_rd, teb_shfl_wl, teb_ac_rf,          &
                        teb_ac_rd, teb_ac_wl, teb_ac_top, teb_tch_rf, teb_tch_rd, teb_tch_wl, teb_tch_top,  &
                        teb_wind_top, teb_ustar_town, teb_cd_terra, teb_ch_terra, ahf_traffic_now,          &
                        teb_rn_town, teb_wind_canyon, teb_u_can_ped, teb_u_can_10m, teb_tsroad, teb_lgarden_ext, teb_lgreenroof_ext,      &
                        teb_hroad_dir, teb_wall_opt, teb_road_dir, teb_zresidential, teb_dt_res, teb_dt_off,&
                        teb_cap_sys_heat, teb_lsolar_panel, teb_fr_panel, teb_lroad_irrig,                  &
                        teb_rd_irrig_start_m, teb_rd_irrig_end_m, teb_rd_irrig_start_h, teb_rd_irrig_end_h, &
                        teb_rd_irrig_sum, teb_solar_prod, teb_utc_hour, teb_lshade, &
                        teb_ctype_exch_road=teb_ctype_exch_rd, teb_ctype_exch_roof=teb_ctype_exch_rf, &
                        teb_ctype_exch_canyon=teb_ctype_exch_canyon, &
                        material_profiles=material_profiles, material_output_unit=material_unit)
    !* state and the fluxes of the garden / of the greenroof, which TEB reads
    !* back at the NEXT sub-step through its EXT interface (one sub-step lag)
    IF (teb_lgarden_ext)     CALL PCD_GARDEN
    IF (teb_lgreenroof_ext)  CALL PCD_GREENROOF
						
  END DO
  !
  ! --- one line of the output file: timestamp, model variables, forcing
  ! note: teb_hour is computed before the date is updated (ADD_FORECAST_TO_DATE_SURF),
  !       so just after the date change it may be 24; the time of the current state is
  !       therefore recomputed from teb_hour_seconds (seconds since midnight of the date)
  WRITE(time_buf,'(I4.4,"-",I2.2,"-",I2.2," ",I2.2,":",I2.2,":",I2.2)')       &
    teb_year, teb_month, teb_day,                                          &
    INT(teb_hour_seconds(1)/3600.),                                        &
    INT(MOD(teb_hour_seconds(1), 3600.)/60.),                              &
    INT(MOD(teb_hour_seconds(1), 60.))
  out_line = TRIM(time_buf)
  CALL CSV_APPEND(out_line, teb_tsroof(1))
  CALL CSV_APPEND(out_line, teb_tcanyon(1))
  CALL CSV_APPEND(out_line, teb_tsroad(1))
  CALL CSV_APPEND(out_line, teb_tswalla(1))
  CALL CSV_APPEND(out_line, teb_tswallb(1))
  CALL CSV_APPEND(out_line, teb_ti_bld(1))
  CALL CSV_APPEND(out_line, teb_qcanyon(1))
  CALL CSV_APPEND(out_line, XPS(1))
  CALL CSV_APPEND(out_line, teb_wind_canyon(1))
  CALL CSV_APPEND(out_line, teb_u_can_ped(1))
  CALL CSV_APPEND(out_line, teb_u_can_10m(1))
  CALL CSV_APPEND(out_line, teb_shfl(1))
  CALL CSV_APPEND(out_line, teb_lhfl(1))
  CALL CSV_APPEND(out_line, teb_rn_town(1))
  CALL CSV_APPEND(out_line, teb_hvac_cool(1))
  CALL CSV_APPEND(out_line, teb_hvac_heat(1))
  CALL CSV_APPEND(out_line, teb_wind_top(1))
  CALL CSV_APPEND(out_line, teb_ustar_town(1))
  CALL CSV_APPEND(out_line, teb_alb_so(1))
  CALL CSV_APPEND(out_line, teb_solar_prod(1))
  CALL CSV_APPEND(out_line, ahf_traffic_now(1))
  CALL CSV_APPEND(out_line, teb_gflux(1))
  CALL CSV_APPEND(out_line, teb_hwaste(1))
  CALL CSV_APPEND(out_line, XZENITH(1) * 180. / XPI)
  CALL CSV_APPEND(out_line, 90. - XZENITH(1) * 180. / XPI)
  CALL CSV_APPEND(out_line, MOD(XAZIM(1) * 180. / XPI + 360., 360.))
  CALL CSV_APPEND(out_line, t(1))
  CALL CSV_APPEND(out_line, qv(1)*rho(1))
  CALL CSV_APPEND(out_line, qv(1))
  CALL CSV_APPEND(out_line, u(1))
  CALL CSV_APPEND(out_line, v(1))
  CALL CSV_APPEND(out_line, ps(1))
  CALL CSV_APPEND(out_line, rho(1))
  CALL CSV_APPEND(out_line, prr_con(1))
  CALL CSV_APPEND(out_line, prs_con(1))
  CALL CSV_APPEND(out_line, lwd_s(1))
  CALL CSV_APPEND(out_line, swdir_s(1))
  CALL CSV_APPEND(out_line, swdifd_s(1))
  ! Diagnose the wind-from azimuth from the interpolated forcing vector.
  IF (u(1) == 0. .AND. v(1) == 0.) THEN
    forc_dir = XUNDEF
  ELSE
    forc_dir = MODULO(180. + ATAN2(u(1),v(1))*180./XPI, 360.)
  END IF
  CALL CSV_APPEND(out_line, forc_dir)
  WRITE(fu_out,'(A)') TRIM(out_line)
END DO

!  DEALLOCATE variables
DEALLOCATE(ZTA) 
DEALLOCATE(ZQA)
DEALLOCATE(ZWIND)
DEALLOCATE(ZDIR_SW)
DEALLOCATE(ZSCA_SW)
DEALLOCATE(ZLW)
DEALLOCATE(ZSNOW)
DEALLOCATE(ZRAIN)
DEALLOCATE(ZPS)
!DEALLOCATE(ZCO2)
DEALLOCATE(ZDIR)

CALL OPEN_CLOSE_BIN_ASC_FORC('CLOSE ','ASCII ',1,'R', forcing_path2)
CLOSE(fu_out)
CLOSE(material_unit)

!
WRITE(*,*) ' '
WRITE(*,*) '    --------------------------'
WRITE(*,*) '    |  DRIVER ENDS CORRECTLY |'
WRITE(*,*) '    --------------------------'
WRITE(*,*) ' '
!
! --------------------------------------------------------------------------------------
!

!===============================================================================
! Internal procedures: I/O machinery (CSV output and namelist diagnostics)
!  ported from the dev tree (src_dev), identical source
!===============================================================================
CONTAINS

SUBROUTINE READ_Z0H_RULE(key,rule)
CHARACTER(LEN=*), INTENT(IN) :: key
TYPE(TEB_Z0H_RULE_t), INTENT(OUT) :: rule
CHARACTER(LEN=16) :: spec
INTEGER :: line
LOGICAL :: valid

spec='200'
CALL get_option(nml_options,namelist_path_local,key,spec,line)
CALL TEB_PARSE_Z0H(spec,rule,valid)
IF (.NOT.valid) CALL fail(namelist_path_local,key,line, &
  'expected a finite ratio >= 1, KANDA07 or BRUT82, got '//TRIM(spec))
END SUBROUTINE READ_Z0H_RULE

!> Adds a time interval (idays days, isec seconds) to a date, using the length of
!! the month (leap years included). The date increment of the model itself is
!! ADD_FORECAST_TO_DATE_SURF: the same rule, so the end date printed by the driver
!! is the date the model reaches at the last output line.
SUBROUTINE NML_STEP_DATE(kyr, kmo, kda, khr, kmi, ksec, idays, isec_in)
INTEGER, INTENT(INOUT) :: kyr, kmo, kda, khr, kmi, ksec
INTEGER, INTENT(IN)    :: idays    ! number of days to add
INTEGER, INTENT(IN)    :: isec_in  ! number of seconds to add
INTEGER :: j, isec
isec = khr*3600 + kmi*60 + ksec + isec_in
DO j = 1, idays + isec/86400
  IF (kda < days_in_month(kyr,kmo)) THEN
    kda = kda + 1
  ELSE IF (kmo < 12) THEN
    kda = 1
    kmo = kmo + 1
  ELSE
    kda = 1
    kmo = 1
    kyr = kyr + 1
  END IF
END DO
isec = MOD(isec, 86400)
khr = isec / 3600
kmi = MOD(isec, 3600) / 60
ksec = MOD(isec, 60)
END SUBROUTINE NML_STEP_DATE

!> Echo of the end date of the run: start date of the namelist + the duration of
!! the run ((nsteps-1)*forc_step). The date/time of the first output line is the
!! start date + one forcing step.
SUBROUTINE NML_PRINT_END_DATE()
INTEGER :: kyr, kmo, kda, khr, kmi, ksec
INTEGER :: idays, isec
INTEGER(KIND=8) :: itotal
itotal = INT(REAL(nsteps - 1, KIND=8)*REAL(forc_step, KIND=8), KIND=8)
idays  = INT(itotal / 86400_8)
isec   = INT(MOD(itotal, 86400_8))
kyr = teb_year; kmo = teb_month; kda = teb_day
khr = teb_hour; kmi = teb_min  ; ksec = teb_sec
CALL NML_STEP_DATE(kyr, kmo, kda, khr, kmi, ksec, idays, isec)
WRITE(*,'(A,I4,A,I2.2,A,I2.2,A,I2.2,A,I2.2,A,I2.2,A)')                        &
  ' TEB-MSU offline: end   date ', kyr, '-', kmo, '-', kda, ' ', khr, ':',  &
  kmi, ':', ksec, ' UTC (= start + (nsteps-1)*forc_step)'
WRITE(*,'(A)') ' TEB-MSU offline: the first output line is stamped start + forc_step'
END SUBROUTINE NML_PRINT_END_DATE

SUBROUTINE PRINT_USAGE()
WRITE(*,*) ''
WRITE(*,*) 'Usage: build/TEB_offline.exe [options]'
WRITE(*,*) ''
WRITE(*,*) 'Options:'
WRITE(*,*) '  -forcing_nml <path>    Path to forcing namelist file'
WRITE(*,*) '                          (default: namelist/namelist_forcing.nml)'
WRITE(*,*) '  -param_nml <path>      Path to parameter namelist file'
WRITE(*,*) '                          (default: namelist/namelist.nml)'
WRITE(*,*) '  -output <dir>          Output directory for model results'
WRITE(*,*) '                          (default: output/)'
WRITE(*,*) '  -h, -help, --help      Show this help message'
WRITE(*,*) ''
WRITE(*,*) 'Examples:'
WRITE(*,*) '  build/TEB_offline.exe'
WRITE(*,*) '  build/TEB_offline.exe -forcing_nml my_forcing.nml -param_nml my_params.nml'
WRITE(*,*) '  build/TEB_offline.exe -forcing_nml my_forcing.nml -output my_results/'
WRITE(*,*) '  build/TEB_offline.exe -help'
WRITE(*,*) ''
END SUBROUTINE PRINT_USAGE

!> BOWEN emulator of an EXTERNAL garden for the control tree: in the 'EXT' mode
!! TEB_GARDEN reads the state and the fluxes of the garden from the coupling
!! interface (teb_ts_gd / teb_qs_gd / teb_shfl_gd / teb_lhfl_gd / teb_qvfl_gd /
!! teb_runoff_gd) instead of computing them with the internal proxy. Those
!! variables are PROGNOSTIC here: they are initialized once before the time loop
!! and updated by this subroutine at every model sub-step, right after TEB, so
!! that CALL_DRIVER (and the whole physics of TEB) only sees the 'EXT' interface
!! and is unaware of the difference with a real external model.
!!
!! The control tree has a single garden parameterization - the historical fixed
!! Bowen-ratio proxy of src_proxi_SVAT/garden.F90:
!!     Rn = (1 - 0.15)*SW_rec,   H = 0.2*Rn,   LE = 0.8*Rn,
!!     E = LE/XLVTT,   PHU = 0.8,   runoff = 0
!! The emulator applies exactly this proxy to the radiation that TEB has just
!! seen, reconstructed from the part it absorbed (the same reconstruction as in
!! the dev tree):
!!     XABS_SW = (1 - albedo)*SW_rec   ->   SW_rec = XABS_SW/(1 - albedo)
!! with XABS_SW = teb_sobs, the shortwave radiation absorbed by the garden that
!! TEB has computed with the prescribed surface temperature.
!!
!! The surface temperature prescribed to the external garden is the one the
!! internal proxy uses: TEB_VEG_PROPERTIES sets it to the air temperature of the
!! reference level, i.e. to the canyon air temperature (teb_tcanyon). The
!! prescribed surface humidity is the saturation humidity at the fixed 80 %
!! relative humidity of the proxy, so that the aggregation coefficient of the
!! EXT interface (PHU_AGG_GARDEN = qv/qsat) reproduces the 0.8 of the internal
!! proxy exactly. State and fluxes are applied with a one sub-step lag, as in
!! the dev tree.
!!
!! THIS IS A TEST / COUPLING TOOL, not a model: 'EXT' driven by this emulator
!! reproduces the internal 'PROXY_OLD' garden of the control tree, which is what
!! makes the EXT interface verifiable. A real external garden model replaces
!! this subroutine.
SUBROUTINE PCD_GARDEN
REAL, DIMENSION(nvec) :: ZSW  ! solar radiation received by the garden (W/m2)
!
!* reference radiative temperature of the garden (see the header)
teb_ts_gd(:) = teb_tcanyon(:)
!* solar radiation received by the garden, from the part TEB absorbed
ZSW(:) = 0.
WHERE (1.-teb_alb_gd(:) > 1.E-6) ZSW(:) = teb_sobs(:) / (1.-teb_alb_gd(:))
!* fixed Bowen-ratio proxy (albedo 0.15, H = 0.2*Rn, LE = 0.8*Rn)
teb_shfl_gd(:)   = 0.2 * (1.-0.15) * ZSW(:)
teb_lhfl_gd(:)   = 0.8 * (1.-0.15) * ZSW(:)
teb_qvfl_gd(:)   = teb_lhfl_gd(:) / XLVTT
teb_runoff_gd(:) = 0.
!* surface humidity at the fixed 80 % relative humidity of the proxy
teb_qs_gd(:) = 0.8 * QSAT(teb_ts_gd(:), ps(:))
END SUBROUTINE PCD_GARDEN

!> Same emulator for the greenroof. A greenroof is a ROOF surface: it exchanges
!! with the air of the forcing level (temperature t, humidity qv) and receives
!! the CITY-LEVEL radiation - it is neither shadowed by the canyon nor irradiated
!! by its re-reflections - i.e. (dir + sca)*(1 - frac_panel), as in the dev tree.
!! The proxy of the control tree is
!!     Rn = (1 - 0.15)*SW_rec,   H = LE = 0.5*Rn,   E = LE/XLVTT,   runoff = 0.
SUBROUTINE PCD_GREENROOF
REAL, DIMENSION(nvec) :: ZSW  ! solar radiation received by the greenroof (W/m2)
!
!* reference radiative temperature of the greenroof (air of the forcing level)
teb_ts_gr(:) = t(:)
!* city-level solar radiation of the roof (see the header)
ZSW(:) = (swdir_s(:) + swdifd_s(:)) * (1.-teb_fr_panel(:))
!* fixed Bowen-ratio proxy of the greenroof (albedo 0.15, H = LE = 0.5*Rn)
teb_shfl_gr(:)   = 0.5 * (1.-0.15) * ZSW(:)
teb_lhfl_gr(:)   = 0.5 * (1.-0.15) * ZSW(:)
teb_qvfl_gr(:)   = teb_lhfl_gr(:) / XLVTT
teb_runoff_gr(:) = 0.
END SUBROUTINE PCD_GREENROOF

SUBROUTINE CSV_APPEND(line, value)
CHARACTER(LEN=*), INTENT(INOUT) :: line
REAL, INTENT(IN) :: value
CHARACTER(LEN=64) :: buf
INTEGER :: l
WRITE(buf,*) value
l = LEN_TRIM(line)
IF (l + 1 + LEN_TRIM(ADJUSTL(buf)) > LEN(line)) THEN
  WRITE(*,*) 'ERROR: output line is too long, increase the size of out_line'
  STOP 1
END IF
line(l+1:l+1) = out_sep
line(l+2:) = TRIM(ADJUSTL(buf))
END SUBROUTINE CSV_APPEND
END PROGRAM run_teb_offline
