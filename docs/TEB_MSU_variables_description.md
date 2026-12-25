# TEB-MSU Model Variables Description

**Contents**

- [1. Namelist variables](#1-namelist-variables)
  - [1.1 tebopts](#11-tebopts)
  - [1.2 tebparams](#12-tebparams)
    - [1.2.1 Basic Building Characteristics](#121-basic-building-characteristics)
    - [1.2.2 Urban Aerodynamics](#122-urban-aerodynamics)
    - [1.2.3 Surface Properties](#123-surface-properties)
    - [1.2.4 Building Energy Model (BEM)](#124-building-energy-model-bem)
    - [1.2.5 Anthropogenic Heat Fluxes](#125-anthropogenic-heat-fluxes)
    - [1.2.6 Wind Inside Urban Canopy](#126-wind-inside-urban-canopy)
    - [1.2.7 Green Infrastructure](#127-green-infrastructure)
    - [1.2.8 Solar Panels](#128-solar-panels)
    - [1.2.9 Street Watering](#129-street-watering)
  - [1.3 tebforcing](#13-tebforcing)
  - [1.4 teboffline](#14-teboffline)
- [2. Parameter notes](#2-parameter-notes)
  - [2.1 Input rules](#21-input-rules)
  - [2.2 Initial conditions and BEM](#22-initial-conditions-and-bem)
  - [2.3 Urban Aerodynamics](#23-urban-aerodynamics)
  - [2.4 CBS and Canopy Wind](#24-cbs-and-canopy-wind)
  - [2.5 Garden and Greenroof Schemes](#25-garden-and-greenroof-schemes)
  - [2.6 Solar Panels and Road Watering](#26-solar-panels-and-road-watering)
  - [2.7 Snowfall Filter](#27-snowfall-filter)
  - [2.8 Emissivity and Longwave Albedo](#28-emissivity-and-longwave-albedo)
  - [2.9 Layer Configuration](#29-layer-configuration)
- [3. Output variables](#3-output-variables)
  - [3.1 Files and Time Sampling](#31-files-and-time-sampling)
  - [3.2 Main Model Diagnostics](#32-main-model-diagnostics)
  - [3.3 Surface Exchange Diagnostics](#33-surface-exchange-diagnostics)
  - [3.4 Garden and Greenroof Outputs](#34-garden-and-greenroof-outputs)
  - [3.5 Mean Radiant Temperature](#35-mean-radiant-temperature) and [canyon UTCI](#351-canyon-utci)
  - [3.6 Solar Position](#36-solar-position)
  - [3.7 Atmospheric Forcing](#37-atmospheric-forcing)
  - [3.8 External Surface Emulators](#38-external-surface-emulators)
  - [3.9 Runoff](#39-runoff)
  - [3.10 Reading CSV Output](#310-reading-csv-output)

## 1. Namelist variables

This reference describes the `src_dev` offline model and notes `src_ctrl`
behavior for shared options. The table defaults apply to `src_dev` when an
entry is omitted. See [§2.2](#22-initial-conditions-and-bem) for initialization
expressions.

The offline parameter file (`-param_nml`) requires `&tebparams` and accepts
the optional groups `&tebopts` and [`&teboffline`](#14-teboffline) in any
order. The forcing file (`-forcing_nml`) uses `&tebforcing`. Options and
atmospheric forcing are common to all cells.

In `src_dev`, [`teb_read_config` and `teb_parse_config`](TEB_MSU_containers.md#3-container-layer-teb_host-module)
apply the same defaults, input forms and checks to `&tebopts` and `&tebparams`
for a library caller. The caller supplies a positive `nvec` even when the
file also contains [`&teboffline`](#14-teboffline). Driver controls and
forcing remain the host's responsibility.

In the `List` column, ✓ marks keys that accept a `key(:)` list of exactly
`nvec` values in input-cell order in `src_dev`. A — marks keys without
cell lists. The [FAI](#24-cbs-and-canopy-wind) and
[material](#29-layer-configuration) keys also accept unindexed profiles.
`src_ctrl` accepts a single cell (`nvec=1`) and only unindexed model inputs.
See the [input and migration rules](#21-input-rules).

### 1.1 tebopts

All keys are unindexed. Only `teb_log_block` and `teb_log_cell` accept
multiple values. Their [CSV selectors](#31-files-and-time-sampling)
are independent of the `key(:)` notation for cell-dependent parameters.
An omitted or empty group keeps the defaults. In `src_dev` the library
reads the four layer counts into `TOPTS` and CSV settings into `LOGOPTS`.
See the [public API](TEB_MSU_containers.md#3-container-layer-teb_host-module)
for reading `&tebopts` in a coupled host.

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `teb_nfloor_layer` | Integer | 5 only | `5` | — | Layers of floor and internal thermal mass in `src_dev`. |
| `teb_nroof_layer` | Integer | >= 1 | `5` | — | Number of roof material layers in `src_dev`; [layer configuration](#29-layer-configuration). |
| `teb_nwall_layer` | Integer | >= 1 | `5` | — | Number of wall material layers in `src_dev`; [layer configuration](#29-layer-configuration). |
| `teb_nroad_layer` | Integer | >= 1 | `5` | — | Number of road material layers in `src_dev`; [layer configuration](#29-layer-configuration). |
| `teb_lbem_ac` | Logical | True / False | `.TRUE.` | — | Enable building air conditioning. |
| `teb_lgarden` | Logical | True / False | `.TRUE.` | — | Enable the garden surface. |
| `teb_lgreenroof` | Logical | True / False | `.FALSE.` | — | Enable the greenroof surface, including its emulator in external modes. |
| `teb_lsolar_panel` | Logical | True / False | `.FALSE.` | — | Enable solar panels. |
| `teb_lroad_irrig` | Logical | True / False | `.FALSE.` | — | Enable road watering; [schedule](#26-solar-panels-and-road-watering). |
| `teb_lshade` | Logical | True / False | `.FALSE.` | — | Equip windows with [automatic shading](#22-initial-conditions-and-bem) in BEM. |
| `teb_lcbs_scheme` | Logical | True / False | `.FALSE.` | — | Enable CBS exchange in `src_dev`. See [scheme notes](#24-cbs-and-canopy-wind). |
| `teb_cbs_hw_thresh` | Real | 1 | `0.5` | — | Canyon H/W at CBS canyon-path weight 0.5 in `src_dev`. See [CBS notes](#24-cbs-and-canopy-wind). |
| `teb_cbs_hw_width` | Real | 1 | `0.25` | — | Width of the CBS transition in H/W in `src_dev`. See [CBS notes](#24-cbs-and-canopy-wind). |
| `teb_snow_check` | Logical | True / False | `.FALSE.` | — | Filter weak snowfall when forming snow cover; [snow filter](#27-snowfall-filter). |
| `teb_ctype_bem` | Character | `'BEM'` / `'DEF'` | `'BEM'` | — | Building energy scheme; [BEM notes](#22-initial-conditions-and-bem). |
| `teb_ctype_natvent` | Character | `'NONE'` / `'MANU'` / `'AUTO'` / `'MECH'` | `'NONE'` | — | Natural ventilation mode. |
| `teb_ctype_bem_cool` | Character | `'IDEAL'` / `'DXCOIL'` | `'IDEAL'` | — | Cooling system type. |
| `teb_ctype_bem_heat` | Character | `'IDEAL'` / `'FINCAP'` | `'IDEAL'` | — | Heating system type. |
| `teb_ctype_exch_rd` | Character | `'MASC95'` / `'DELAGE'` | `'MASC95'` | — | Road/canyon and, in `src_dev`, direct road/atmosphere exchange. |
| `teb_ctype_exch_rf` | Character | `'MASC95'` / `'DELAGE'` | `'MASC95'` | — | Conventional roof/atmosphere exchange through `URBAN_EXCH_COEF`. |
| `teb_ctype_exch_canyon` | Character | `'MASC95'` / `'DELAGE'` | `'MASC95'` | — | Canyon/atmosphere exchange (`PAC_TOP`, `PCH_TOP`). |
| `teb_ctype_z0_town` | Number or string | Metres, height expression or scheme name | `'0.1H'` | — | Neutral town momentum roughness rule for the block in both trees. See [accepted forms](#23-urban-aerodynamics). |
| `teb_ctype_zd_town` | Number or string | Metres, height expression or scheme name | `'H/3'` | — | Neutral town displacement height rule for the block in both trees. See [accepted forms](#23-urban-aerodynamics). |
| `teb_ctype_z0_town_dyncorr` | Character | `'OFF'` / `'ZIL2008'` | `'OFF'` | — | Dynamic correction to town momentum roughness in `src_dev`. See [urban aerodynamics](#23-urban-aerodynamics). |
| `teb_ctype_zd_town_dyncorr` | Character | `'OFF'` / `'ZIL2008'` | `'OFF'` | — | Dynamic correction to town displacement height in `src_dev`. See [urban aerodynamics](#23-urban-aerodynamics). |
| `teb_ctype_z0_o_z0h_rd` | Number or string | Ratio >= 1 or `'KANDA07'` / `'BRUT82'` | `'200'` | — | Road thermal roughness for canyon exchange and direct atmosphere exchange in `src_dev`. |
| `teb_ctype_z0_o_z0h_rf` | Number or string | Ratio >= 1 or `'KANDA07'` / `'BRUT82'` | `'200'` | — | Roof thermal roughness in `URBAN_EXCH_COEF`. |
| `teb_ctype_z0_o_z0h_town` | Number or string | Ratio >= 1 or `'KANDA07'` / `'BRUT82'` | `'200'` | — | Thermal roughness for the bulk town drag coefficients `PCD` and `PCDN`. |
| `teb_ctype_z0_o_z0h_gdn` | Number or string | `1 <= R < XUNDEF`, `'EXT'` or `-1` | `4` or `'EXT'` | — | Garden ratio or [external source](#25-garden-and-greenroof-schemes) in `src_dev` only. |
| `teb_ctype_z0_o_z0h_grf` | Number or string | `1 <= R < XUNDEF`, `'EXT'` or `-1` | `4` or `'EXT'` | — | Greenroof ratio or [external source](#25-garden-and-greenroof-schemes) in `src_dev` only. |
| `teb_ctype_wind` | Character | `'DEF'` / `'WANG'` | `'DEF'` | — | Canopy wind scheme; [wind notes](#24-cbs-and-canopy-wind). |
| `teb_ctype_garden` | Character | `'PROXY_NEW'` / `'PROXY_OLD'` / `'EXT'` / `'EXT_NEU'` | `'PROXY_NEW'` | — | [Garden scheme](#25-garden-and-greenroof-schemes). |
| `teb_ctype_greenroof` | Character | `'PROXY_NEW'` / `'PROXY_OLD'` / `'EXT'` / `'EXT_NEU'` | `'PROXY_NEW'` | — | [Greenroof scheme](#25-garden-and-greenroof-schemes). |
| `teb_hroad_dir` | Character | `'UNIF'` / `'ORIE'` | `'UNIF'` | — | Uniform road orientations or the specified canyon azimuth. |
| `teb_wall_opt` | Character | `'UNIF'` / `'TWO'` | `'UNIF'` | — | One wall energy balance or two opposite walls. |
| `teb_lwrite_output` | Logical | True / False | `.TRUE.` | — | Write the [main CSV](#31-files-and-time-sampling). Required to be true in `src_ctrl`. |
| `teb_log_block` | Integer or list | Positive IDs or `-1` alone | `1` | — | Select blocks for all three [CSV streams](#31-files-and-time-sampling). |
| `teb_log_cell` | Integer or list | Positive IDs or `-1` alone | `1` | — | Select original cell IDs within blocks. |

In `src_ctrl` keep `teb_lcbs_scheme=.FALSE.` and `teb_lwrite_output=.TRUE.`.
Each selector accepts `1` or `-1` for the single control cell.
Only `src_dev` accepts the four layer counts, the two CBS H/W parameters,
the two dynamic corrections and the two vegetation roughness ratio selectors.

In both trees, each `teb_ctype_exch_*` key selects the `SURFACE_*` routines
(`'MASC95'`) or `FLXSURF3BX` (`'DELAGE'`) for its exchange path. See
[§2.3](#23-urban-aerodynamics) for thermal roughness settings and renamed keys.

### 1.2 tebparams

Both offline drivers require this group. An empty `&tebparams /` keeps
the defaults, subject to the selected schemes and layer counts. Omitting
a key preserves its default or allows the model to derive it. For example,
`teb_ti_bld_init` follows the resolved `teb_tcool_target` when omitted.
Only the ten [profile keys](#21-input-rules) accept several values without
indices. In `src_dev`, use `(:)` for a list of values by cell.
The ranges below describe physical values. For selected inputs, a
[library host can supply a spatial map](#21-input-rules) by putting `-1`
in the parameter file. Omitting the key still selects its usual default.

**Mapping to the `src_dev` API.** The shared library reader expands these keys into
two [read-only blocks](TEB_MSU_containers.md#3-container-layer-teb_host-module)
before calling `teb_interface`. Each row below lists inputs and components
in matching order. For surface fields, replace `*` with `rf`, `rd` or `wl`
in the key and `ROOF`, `ROAD` or `WALL` in the component.

| Namelist input | Block | Component |
| --- | --- | --- |
| `urb_h_bld`, `urb_fr_bld`, `urb_h2w`, `teb_road_dir` | `TPARAMS` | `XBLD_HEIGHT`, `XBLD`, `XCAN_HW_RATIO`, `XROAD_DIR` |
| `fr_garden`, `teb_frac_gr`, `teb_fai` | `TPARAMS` | `XGARDEN`, `XGREENROOF`, `XFAI` |
| `urb_alb_*_so`, `urb_emis_*` or `1 - urb_alb_*_th` | `TPARAMS` | `XALB_*`, `XEMIS_*` |
| `urb_hcap_*`, `urb_hcon_*`, `urb_d_*` | `TPARAMS` | `XHC_*`, `XTC_*`, `XD_*` |
| `urb_z0_rd`, `urb_z0_rf`, `urb_z0_snow` | `TPARAMS` | `XZ0_ROAD`, `XZ0_ROOF`, `XZ0_SNOW` |
| `urb_z0_gdn`, `urb_alb_gdn`, `urb_emis_gdn` | `TPARAMS` | `XZ0_GD`, `XALB_GD`, `XEMIS_GD` |
| `urb_z0_grf`, `urb_alb_grf`, `urb_emis_grf` | `TPARAMS` | `XZ0_GR`, `XALB_GR`, `XEMIS_GR` |
| `proxy_phu_gdn`, `proxy_phu_grf` | `TPARAMS` | `XPROXY_PHU_GDN`, `XPROXY_PHU_GRF` (scalars) |
| `teb_fr_panel` | `TPARAMS` | `XFRAC_PANEL` |
| `teb_rd_irrig_start_m`, `teb_rd_irrig_end_m` | `TPARAMS` | `XRD_START_MONTH`, `XRD_END_MONTH` |
| `teb_rd_irrig_start_h`, `teb_rd_irrig_end_h`, `teb_rd_irrig_sum` | `TPARAMS` | `XRD_START_HOUR`, `XRD_END_HOUR`, `XRD_24H_IRRIG` |
| `teb_zresidential`, `teb_dt_res`, `teb_dt_off` | `TPARAMS` | `XRESIDENTIAL`, `XDT_RES`, `XDT_OFF` |
| `ahf_traffic`, `ahf_industry`, `teb_utc_hour` | `TPARAMS` | `XH_TRAFFIC_MEAN`, `XH_INDUSTRY`, `NUTC_HOUR` |
| `teb_frac_gz`, `teb_tcool_target`, `teb_theat_target` | `BPARAMS` | `XGR`, `XTCOOL_TARGET`, `XTHEAT_TARGET` |
| `teb_bem_inf`, `teb_bem_vent` | `BPARAMS` | `XINF`, `XV_VENT` |
| `teb_cap_sys_heat`, `teb_bem_cop` | `BPARAMS` | `XCAP_SYS_HEAT`, `XCOP_RAT` |
| `teb_ti_bld_init`, `teb_qi_bld_init` | `BPARAMS` | `XTI_BLD_INIT`, `XQI_BLD_INIT` |
| `teb_cap_sys_rat`, `teb_m_sys_rat` | `BPARAMS` | `XCAP_SYS_RAT_INIT`, `XM_SYS_RAT_INIT` |

In `src_dev` the [vegetation source rules](#25-garden-and-greenroof-schemes)
use six `TPARAMS` properties and two `TOPTS` ratio selectors. The offline
emulator supplies the host fields separately.
The remaining [TEB](TEB_MSU_containers.md#53-tparams--teb-parameters-teb_params_t-56-param--4-flux)
and [BEM](TEB_MSU_containers.md#56-bparams--bem-parameters-bem_params_t-43-param)
inputs have allocation defaults and no namelist keys. The tables below
give the namelist defaults. The step API accepts values and source requests in cell order.

#### 1.2.1 Basic Building Characteristics

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `urb_h_bld` | Real | m, > 0 | `20` | ✓ | Average building/canyon height. |
| `urb_fr_bld` | Real | (0, 1) | `0.62` | ✓ | Building plan-area fraction. The sum with `fr_garden` must be less than 1. |
| `urb_h2w` | Real | > 0 | `1.38158` | ✓ | Canyon height-to-width ratio. |
| `teb_road_dir` | Real | ° | `0.0` | ✓ | Canyon azimuth clockwise from north in [0, 360]. Used by `'ORIE'` and checked also under `'UNIF'`. |
| `teb_ti_bld_init` | Real | 150–350 K | `teb_tcool_target` | ✓ | Initial indoor temperature; [initialization](#22-initial-conditions-and-bem). |
| `teb_qi_bld_init` | Real | 0–0.2 kg/kg | `0.5*qsat(T_init, ps)` | ✓ | Initial indoor specific humidity; [initialization](#22-initial-conditions-and-bem). |

#### 1.2.2 Urban Aerodynamics

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `urb_z0_rd` | Real | m, finite and positive | `0.05` | ✓ | Nominal momentum roughness of the snow-free road. The model caps it at `0.1 * PZ_LOWCAN` for road/canyon exchange and for direct road/atmosphere exchange in `src_dev`. |
| `urb_z0_rf` | Real | m, finite and positive | `0.15` | ✓ | Momentum roughness of the snow-free conventional roof. |
| `urb_z0_snow` | Real | m, finite and positive | `0.001` | ✓ | Momentum roughness shared by snow on the road and roof within a cell. |

In `src_dev`, each of these `&tebparams` keys accepts one value for the
whole block or exactly `nvec` values with `(:)`. The road height
limit applies separately in each cell. The example varies road and roof
roughness and sets the same snow roughness in all three cells.

```fortran
&teboffline
  nvec = 3,
/
&tebparams
  urb_z0_rd(:) = 0.03, 0.05, 0.08,
  urb_z0_rf(:) = 0.10, 0.15, 0.20,
  urb_z0_snow = 0.001,
/
```

`src_ctrl` accepts only one scalar per key. Hosts calling the
[`src_dev` library](TEB_MSU_containers.md#3-container-layer-teb_host-module)
supply three arrays of length `nvec`.

#### 1.2.3 Surface Properties

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `urb_alb_rf_so` | Real | [0, 1] | `0.40` | ✓ | Roof shortwave albedo. |
| `urb_alb_rf_th` | Real | [0, 1) | `0.03` | ✓ | Roof longwave albedo; [alternative to emissivity](#28-emissivity-and-longwave-albedo). |
| `urb_emis_rf` | Real | (0, 1] | `0.97` | ✓ | Roof emissivity; [input rule](#28-emissivity-and-longwave-albedo). |
| `urb_hcap_rf` | Real | J/(m³ K), > 0 | `1580000` | ✓ | Roof material volumetric heat capacity; [layer assignment](#29-layer-configuration). |
| `urb_hcon_rf` | Real | W/(m K), > 0 | `1.15` | ✓ | Roof material thermal conductivity; [layer assignment](#29-layer-configuration). |
| `urb_d_rf` | Real | m, finite and positive | `0.001, 0.098, 0.132, 0.098, 0.001` | ✓ | Roof layer thickness in both trees. See [layer configuration](#29-layer-configuration). |
| `urb_alb_rd_so` | Real | [0, 1] | `0.08` | ✓ | Road shortwave albedo. |
| `urb_alb_rd_th` | Real | [0, 1) | `0.04` | ✓ | Road longwave albedo; [alternative to emissivity](#28-emissivity-and-longwave-albedo). |
| `urb_emis_rd` | Real | (0, 1] | `0.96` | ✓ | Road emissivity; [input rule](#28-emissivity-and-longwave-albedo). |
| `urb_hcap_rd` | Real | J/(m³ K), > 0 | `1740000` | ✓ | Road material volumetric heat capacity; [layer assignment](#29-layer-configuration). |
| `urb_hcon_rd` | Real | W/(m K), > 0 | `0.82` | ✓ | Road material thermal conductivity; [layer assignment](#29-layer-configuration). |
| `urb_d_rd` | Real | m, finite and positive | `0.001, 0.045296296, 0.092592593, 0.27777778, 0.83333333` | ✓ | Road layer thickness in both trees. See [layer configuration](#29-layer-configuration). |
| `urb_alb_wl_so` | Real | [0, 1] | `0.32` | ✓ | Wall shortwave albedo. |
| `urb_alb_wl_th` | Real | [0, 1) | `0.03` | ✓ | Wall longwave albedo; [alternative to emissivity](#28-emissivity-and-longwave-albedo). |
| `urb_emis_wl` | Real | (0, 1] | `0.97` | ✓ | Wall emissivity; [input rule](#28-emissivity-and-longwave-albedo). |
| `urb_hcap_wl` | Real | J/(m³ K), > 0 | `1580000` | ✓ | Wall material volumetric heat capacity; [layer assignment](#29-layer-configuration). |
| `urb_hcon_wl` | Real | W/(m K), > 0 | `1.15` | ✓ | Wall material thermal conductivity; [layer assignment](#29-layer-configuration). |
| `urb_d_wl` | Real | m, finite and positive | `0.001, 0.098, 0.132, 0.098, 0.001` | ✓ | Wall layer thickness in both trees. See [layer configuration](#29-layer-configuration). |

#### 1.2.4 Building Energy Model (BEM)

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `teb_frac_gz` | Real | [0, 1] | `0.1` | ✓ | Glazing fraction. Set to zero for `teb_ctype_bem='DEF'`. |
| `teb_tcool_target` | Real | K | `297.16` | ✓ | Cooling setpoint. |
| `teb_theat_target` | Real | K | `292.16` | ✓ | Heating setpoint. |
| `teb_zresidential` | Real | [0, 1] | `1` | ✓ | Residential fraction of building use. |
| `teb_dt_res` | Real | K | `3` | ✓ | Unoccupied residential temperature offset. |
| `teb_dt_off` | Real | K | `3` | ✓ | Unoccupied office temperature offset. |
| `teb_bem_inf` | Real | air changes/h, >= 0 in BEM | `0.5` | ✓ | Infiltration rate. |
| `teb_bem_vent` | Real | air changes/h, >= 0 in BEM | `0.0` | ✓ | Ventilation rate. |
| `teb_bem_cop` | Real | > 0 for active cooling | `2.5` | ✓ | Rated COP for BEM with `teb_lbem_ac=.TRUE.`. |
| `teb_cap_sys_rat` | Real | W/m²(floor) | `100` | ✓ | Rated cooling capacity. Must be positive for active `DXCOIL` cooling. See [BEM initialization](#22-initial-conditions-and-bem). |
| `teb_m_sys_rat` | Real | kg/(m²(building) s) | `0.0067` | ✓ | Rated HVAC air mass flow per unit building footprint. Must be positive for [BEM](#22-initial-conditions-and-bem), even with cooling off. |
| `teb_cap_sys_heat` | Real | W/m²(building) | `90` | ✓ | Heating system capacity, >= 0 for BEM with `FINCAP`. |

#### 1.2.5 Anthropogenic Heat Fluxes

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `ahf_traffic` | Real | W/m² | `0.0` | ✓ | Nonnegative annual mean traffic sensible heat release before daily modulation. |
| `ahf_industry` | Real | W/m² | `0.0` | ✓ | Nonnegative industrial sensible heat release. |
| `teb_utc_hour` | Integer | h | `3` | — | Time-zone offset for the traffic daily cycle. One scalar offline, broadcast to `TPARAMS%NUTC_HOUR(:)` in `src_dev`. A direct API caller may supply a different offset for each cell. |

#### 1.2.6 Wind Inside Urban Canopy

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `teb_fai` | Real | Dimensionless, finite and > 0 | [Cell geometry](#24-cbs-and-canopy-wind) | ✓ | Frontal area index. A cell list gives one isotropic value per cell. Use `teb_fai` without indices for eight directions. |

#### 1.2.7 Green Infrastructure

In `src_dev` the second default in each pair applies to an enabled `EXT`
or `EXT_NEU` surface. Only these surfaces accept `-1` for the six
[properties supplied by the host](#25-garden-and-greenroof-schemes).
In `src_ctrl` use the physical ranges and the first default, subject to
the separate garden roughness defaults described in that section.

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `fr_garden` | Real | [0, 1] | `0.2` | ✓ | Garden area fraction. Set to zero when `teb_lgarden` is false. |
| `urb_z0_gdn` | Real | m, > 0 or `-1` | `0.1` / `-1` | ✓ | Garden momentum roughness. |
| `urb_z0_o_z0h_gdn` | Real | Ratio >= 1 | `4.0` | — | Scalar garden ratio in `src_ctrl` only. |
| `urb_alb_gdn` | Real | [0, 1) or `-1` | `0.15` / `-1` | ✓ | Garden albedo. |
| `urb_emis_gdn` | Real | (0, 1] or `-1` | `0.98` / `-1` | ✓ | Garden emissivity. |
| `teb_frac_gr` | Real | [0, 1] | `0.0` | ✓ | Greenroof fraction of roofs. Set to zero when `teb_lgreenroof` is false. |
| `urb_z0_grf` | Real | m, > 0 or `-1` | `0.01` / `-1` | ✓ | Greenroof momentum roughness. |
| `urb_alb_grf` | Real | [0, 1) or `-1` | `0.15` / `-1` | ✓ | Greenroof albedo. |
| `urb_emis_grf` | Real | (0, 1] or `-1` | `0.98` / `-1` | ✓ | Greenroof emissivity. |
| `proxy_phu_gdn` | Real | 0 < PHU <= 1 | `0.7` | — | Garden proxy surface relative humidity in `src_dev`. |
| `proxy_phu_grf` | Real | 0 < PHU <= 1 | `0.7` | — | Greenroof proxy surface relative humidity in `src_dev`. |

#### 1.2.8 Solar Panels

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `teb_fr_panel` | Real | [0, 1] | `0` | ✓ | Set to zero when `teb_lsolar_panel` is false. See [panel notes](#26-solar-panels-and-road-watering). |

#### 1.2.9 Street Watering

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `teb_rd_irrig_start_m` | Real | month | `6` | ✓ | First UTC watering month, included. Use 1–12 when enabled. |
| `teb_rd_irrig_end_m` | Real | month | `8` | ✓ | Last UTC watering month, included. Use 1–12 when enabled. |
| `teb_rd_irrig_start_h` | Real | h | `6` | ✓ | Start in local solar time. Use 0–24 when enabled. |
| `teb_rd_irrig_end_h` | Real | h | `9` | ✓ | End in local solar time. Use 0–24 when enabled. |
| `teb_rd_irrig_sum` | Real | L/m²/day | `1` | ✓ | Daily amount per m² of road, >= 0 when enabled. See [schedule](#26-solar-panels-and-road-watering). |

### 1.3 tebforcing

Both offline drivers read **one value per key for the entire run**.
All cells in every block use the same coordinates, reference height and
forcing series. The [input rules](#21-input-rules) describe the supported
single-element sections and path syntax.

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `forcing_path` | Character | 1–512 characters | Required | — | Quoted directory of the ASCII forcing files, including its trailing separator. |
| `lon_teb` | Real | ° east, [-360, 360] | `1.3` | — | Longitude. |
| `lat_teb` | Real | ° north, [-90, 90] | `43.484` | — | Latitude. |
| `hlev_teb` | Real | m, > 0 | `28` | — | Reference height above roof level shared by temperature, humidity and wind. |
| `teb_year` | Integer | >= 1 | Required | — | UTC start year. CSV timestamps reserve four digits for the year. |
| `teb_month` | Integer | 1–12 | Required | — | UTC start month. |
| `teb_day` | Integer | 1 to last day of month | Required | — | UTC start day. |
| `teb_hour` | Integer | 0–23 | Required | — | UTC start hour. |
| `teb_min` | Integer | 0–59 | Required | — | UTC start minute. |
| `nsteps` | Integer | >= 2 | Required | — | Number of forcing records. See [time sampling](#31-files-and-time-sampling). |
| `forc_step` | Real | s, > 0 | Required | — | Forcing interval in seconds, a positive integer multiple of `dt`. |

In the `src_dev` library, the [forcing block](TEB_MSU_containers.md#510-forc--substep-forcing-teb_forcing_t-24-work)
contains `TFORC%XLON`, `TFORC%XLAT` and `TFORC%XZREF` with one entry per cell.
All cells share the UTC timestamp `TFORC%TTIME`. The host can set it with
`TEB_SET_TIME` from a `DATE_TIME` value or from the seven time components.
The components `teb_sec` and `teb_hour_seconds` have no namelist keys.

In both offline drivers (`src_dev` and `src_ctrl`), `Forc_DIR.txt` gives the
meteorological direction the wind blows **from**, in degrees clockwise from
true north. With wind speed `S` and this angle in radians, each driver
computes eastward `u = -S sin(angle)` and northward `v = -S cos(angle)` at
both forcing records, then interpolates the components. A north wind (0°)
has negative `v` and a west wind (270°) has positive `u`.

For legacy `src_ctrl` forcing files encoded as the direction the wind blows
**toward**, convert the angles once by adding 180° modulo 360°.
Both drivers derive the [CSV direction](#37-atmospheric-forcing) and apply
the [calm threshold](#24-cbs-and-canopy-wind) after interpolation. Opposing
wind vectors can cancel even if both forcing records have large speeds.

### 1.4 teboffline

These optional driver settings belong in the parameter file. Both trees
accept one unindexed scalar per key. Coupled hosts supply their own block
length and timestep and do not need this group.

| Variable | Type | Units / values | Default | List | Description |
| --- | --- | --- | --- | --- | --- |
| `nvec` | Integer | >= 1 | `1` | — | Number of cells in the block. Only `1` is supported in `src_ctrl`. |
| `dt` | Real | s, > 0 | `300` | — | Model timestep. `forc_step/dt` must be an integer. |
| `teb_lwrite_emu` | Logical | True / False | `.TRUE.` | — | Write a separate [emulator CSV](#38-external-surface-emulators) in `src_dev`. |
| `teb_lwrite_runoff` | Logical | True / False | `.TRUE.` | — | Write a separate [runoff CSV](#39-runoff) in `src_dev`. |
| `teb_lwrite_test_dump` | Logical | True / False | `.FALSE.` | — | Write all before/after block records and their schema in `src_dev`. |

In `src_ctrl` keep all five defaults except the timestep. The emulator and
runoff switches are accepted for compatibility only. The control driver
writes `TEB_output.csv` and `materials.csv`.

## 2. Parameter notes

### 2.1 Input rules

A model namelist requires `&tebparams`. Omit `&tebopts`, `&teboffline` or
individual options to use their documented defaults. Enclose scheme names in single or double
quotes, e.g. `teb_ctype_bem='BEM'` or `teb_ctype_bem="BEM"`. Use the
uppercase names shown in the tables. Town length expressions and the
`OFF` / `ZIL2008` selectors retain their case-insensitive spelling rules.
Both offline drivers validate selectors before starting the calculation and
report invalid input with a nonzero exit status.

**Literal syntax.** Both trees apply these rules to `&teboffline`, `&tebopts`,
`&tebparams` and `&tebforcing`. The type column in the tables above
determines the expected spelling. Omit an optional key to use its default.
An explicit assignment must provide a value.

| Type | Accepted spellings | Examples of rejected input |
| --- | --- | --- |
| Logical | `.TRUE.`, `.FALSE.`, `.T.`, `.F.`, `TRUE`, `FALSE`, `T`, `F` in any letter case | `.TRUE`, `F.`, `typo`, `FalseValue`, `1`, `0`, `YES`, `'T'` |
| Integer | Optional sign and one or more decimal digits, e.g. `3`, `+003`, `-1` | `+`, `3.`, `3e0`, `3_8`, `'3'` |
| Real | Signed or unsigned decimal number with optional exponent, e.g. `200`, `200.`, `-.5`, `.25`, `2.E+2`, `1d-3` | `.`, `2+3`, `2-3`, `1Q3`, `1e+`, `1_8`, `'0.5'`, `NaN`, `Inf` |

A real mantissa needs at least one digit. An exponent starts with `E`, `e`,
`D` or `d`, followed by an optional sign and digits. Use `2e-3` for
0.002. Spaces inside a number and arithmetic expressions are invalid.
Write ordinary numeric and logical values without quotes. The
[roughness and displacement selectors](#23-urban-aerodynamics) also accept
quoted numbers and apply the same real syntax to their numeric parts.

Integers must fit the model integer type. All supplied real values must be
finite, including inputs to disabled schemes and values later replaced by
cell overrides. Overflow and rounding a nonzero literal to zero are errors.
Explicit zeros (including `-0.` and `0e-100`) and representable subnormal
values remain subject to the parameter's physical limits.

A bracket includes a range endpoint and a parenthesis excludes it. The
drivers check each original input cell after expanding scalar values.
Diagnostics identify the file, line, group and key. In all four
groups, an unknown key or an invalid value count points to the
assignment. A malformed literal points to its own line, even after a
comment or line break. For lists and profiles, the message includes
the cell, layer or direction where applicable.
Line 0 denotes an input without an explicit assignment, such as a derived
default. Drivers stop at the first error they detect. When a file has
several errors, the order of checks can differ from the order of the
assignments in the file.

The building and garden fractions must leave room for a road in every
cell (`urb_fr_bld + fr_garden < 1`). When disabling a surface or glazing,
explicitly set the corresponding fraction to zero if its default is
positive. Both trees require `ahf_traffic >= 0`, `ahf_industry >= 0` and
`0 <= teb_road_dir <= 360`. The azimuth limit applies even under
`teb_hroad_dir='UNIF'`. To migrate a negative azimuth, express it clockwise
from north (for example, use 340° for −20°). Direct calls to `teb_interface`
enforce the same bounds and finiteness for every processed cell.
The temperature offsets `teb_dt_res` and `teb_dt_off` and the integer UTC
offset `teb_utc_hour` still accept negative values.

**Cell lists and profiles.** The following forms apply in `&tebparams`.
There are ten keys with profiles, [`teb_fai`](#24-cbs-and-canopy-wind)
and [`urb_d_*`, `urb_hcap_*`, `urb_hcon_*`](#29-layer-configuration)
for `rf`, `rd` and `wl`.

| Form | Applies to | Meaning |
| --- | --- | --- |
| `key = x` | Both trees, all keys | Common value, repeated over layers or directions where applicable. |
| `key = x1, ..., xN` | Both trees, profile keys | One common profile. Supply eight directions or exactly the number of layers on the surface. |
| `key(:) = x1, ..., xnvec` | `src_dev`, keys marked ✓ | One value per input cell, repeated over the cell's layers or directions where applicable. |
| `key(i,:) = x` or `key(i,:) = x1, ..., xN` | `src_dev`, profile keys | Replace the whole profile for input cell `i` with a uniform value or a complete profile. |

Use at most one base assignment per key (bare or `(:)`) and one override
per cell. Cell indices run from 1 to `nvec` in original input order within
each block. Overrides take precedence regardless of line order. An omitted
base leaves defaults in cells without an override, subject to the
[depth requirement](#29-layer-configuration). For `nvec=1`, a cell list
contains exactly one value. `teb_utc_hour` and the two `proxy_phu_*` keys
remain scalar. The latter are available only in `src_dev`.

All physical profile values must be finite and strictly positive, even when
an override replaces them. In the parameter file, repetition syntax
(`3*10.`), missing elements (`,,`), partial or flattened profiles, duplicate
keys or groups and other indices are rejected. Separate list elements with
commas or whitespace. Comments, line breaks and a trailing comma are allowed.

**Spatial maps in `src_dev`.** An exact numeric `-1` in a key below
requests that value from the host's [`TEB_MAPS_t`](TEB_MSU_containers.md#3-container-layer-teb_host-module).
The configuration readers preserve the request without requiring maps.
The offline driver supplies no maps, so an unresolved request fails at
the first active cell that needs it. In `src_ctrl` these keys retain their
ordinary range checks.

| Input | Keys that accept a map request |
| --- | --- |
| Urban geometry and cover | `urb_h_bld`, `urb_fr_bld`, `urb_h2w`, `fr_garden`, `teb_frac_gr`, `teb_frac_gz`, `teb_fr_panel`, `teb_road_dir`, `teb_fai` |
| Dry roof, road and wall | `urb_alb_*_so`, either `urb_alb_*_th` or `urb_emis_*`, `urb_d_*`, `urb_hcap_*`, `urb_hcon_*` for each of `rf`, `rd`, `wl` |
| Momentum roughness | `urb_z0_rd`, `urb_z0_rf`, `urb_z0_snow` |
| Heat release and residential fraction | `ahf_traffic`, `ahf_industry`, `teb_zresidential` |
| Building systems | `teb_bem_inf` and `teb_bem_vent` for BEM, `teb_bem_cop` for BEM with cooling, `teb_cap_sys_heat` for BEM with `FINCAP` heating |
| Road watering | `teb_rd_irrig_start_m`, `teb_rd_irrig_end_m`, `teb_rd_irrig_start_h`, `teb_rd_irrig_end_h`, `teb_rd_irrig_sum` with `teb_lroad_irrig=.TRUE.` |

For example, the following three-row block uses a height map for cells 1
and 3 and a roof conductivity map for cells 1 and 2. The last cell uses a
uniform conductivity of 1.15 W/(m K). All three cells use mapped building
fractions. With `teb_fai` omitted, the geometric FAI uses those fractions.

```fortran
&tebparams
  urb_h_bld(:)     = -1, 14., -1,
  urb_fr_bld       = -1,
  urb_hcon_rf      = -1,
  urb_hcon_rf(3,:) = 1.15,
/
```

* A request covers one cell value or its entire profile. A profile may
  contain only `-1` markers or only physical values. Use `(:)` to mix
  requests and fixed values across cells. A fixed value, including a
  default, ignores even a registered map. Omitted FAI is derived after
  mapped `urb_fr_bld` or `urb_h2w` is known. Explicit `teb_fai=-1` requires
  a map instead.
* Map values use the units and bounds in [the parameter tables](#12-tebparams).
  A missing map, `-1`, `teb_undef`, a nonfinite value or a failed physical
  check stops `teb_interface` with the key, block and host cell. Fractions
  are checked together after substitution. Disabled building systems and
  watering retain their usual inactive-input rules.
* The [external vegetation inputs](#12-tebparams) keep their separate
  `EXT` semantics. Negative UTC and temperature offsets remain literal.
  Setpoints, cold-start inputs and the two scalar proxy humidities also
  remain outside the map interface.

**Migrating existing `&tebparams` files.** Use the intended meaning of
each assignment to choose the new form.

| Previous input | New input |
| --- | --- |
| Scalar or unindexed layer thickness profile | Keep the assignment unchanged. |
| Bare cell list, including isotropic FAI or one material value per cell | Add `(:)` to the key in `src_dev`. |
| Common layer or directional profile written as `key(:)` | Remove `(:)` in both trees. A single common value also uses the bare key. |
| Cell override `key(:,i)` | Use `key(i,:)` in `src_dev`. |

When `nvec` equals the profile length and exceeds one, old and new lists
can both be valid. For `teb_fai`, `urb_hcap_*` and `urb_hcon_*` the driver
warns once per affected key and states how it read the list. The selector
always determines the meaning. For example, at `nvec=8`, eight bare FAI
values are directions and eight `teb_fai(:)` values are cells. Verify the
resolved data in `parameters.csv` and `materials.csv`. Finish existing
runs with their original executable and files before migrating. Changing
the parameter file changes the restart checksum.

When editing test fixtures in Python, use
[`apply_model_overrides`](../python_tests/teb_namelist.py) with one
assignment per line. A change from `key` to `key(:)` replaces the base
and preserves `key(i,:)` overrides. The `f90nml` helper `read_model_namelist`
rejects indexed `&tebparams` because a native array round trip loses the
distinction between a cell list and a common profile.

In `&tebforcing` both trees require `forcing_path`, all five UTC start fields
(`teb_year`, `teb_month`, `teb_day`, `teb_hour`, `teb_min`), the number of records
`nsteps` and their spacing `forc_step` in seconds. Write integer items
without a decimal point (`teb_hour=0`). End the group with `/` or
use the supported Fortran delimiters `&end` and `$end`. Both drivers accept
positive years. Years above 9999 appear as `****` in CSV timestamps. Supply at
least two forcing records and use a positive `dt` with integer `forc_step/dt`.
The cadence, total number of model steps and duration in whole days
(including any carry from the start time) must fit the driver's integer
range. Each key and the forcing group may occur once.

Write `forcing_path='input/'` or `forcing_path="input/"`. The drivers append
file names directly and resolve relative paths from the run directory.
Double the enclosing quote to include it in the path. Commas, spaces and
`!` inside quotes belong to the path. The limit of 512 characters applies
after decoding quotes and trimming trailing blanks. Use the bare key even
when migrating a substring such as `forcing_path(1:1)`. Unquoted text,
repeat counts and multiple strings are invalid.

Each numeric assignment supplies one literal. The optional prefix `1*`
must touch the number, as in `teb_min=1*0` and `hlev_teb(1)=1*28.`.
Only `lon_teb`, `lat_teb` and `hlev_teb` accept an index or section selecting
element 1. Examples include `(1)`, `(:)`, `(1:)`, `(:1)`, `(1:1)` and
`(1:1:1)`. A stride must be nonzero. The bare and indexed forms identify
the same key. Both `lat_teb=55.7` and `lat_teb(:)=55.7` set one shared
latitude. Lists such as `lat_teb(:)=55.7,56.0` are rejected even for
`nvec=2`. Empty values and repeat counts above one are errors.

Comments and line breaks may separate `=` from the value. One trailing
comma is allowed. Malformed numbers, range violations and incompatible
forcing intervals point to the source line of the value.

**Reproducing earlier defaults.** For a run that relied on an omitted
setting, add the corresponding assignment below. Keep any explicitly
configured values. In particular, the CAPITOUL example already specifies
`nsteps=18000`, `forc_step=1800` and `teb_fai=0.5`.

| Earlier driver | Group | Assignment to reproduce its former default |
| --- | --- | --- |
| `src_ctrl` | `&tebparams` | `teb_fai=0.5` |
| `src_ctrl` | `&tebforcing` | `nsteps=17999` |
| `src_dev` | `&tebopts` | `teb_lshade=.TRUE.` |
| `src_dev` | `&tebforcing` | `forc_step=1800.` |

For a diagnostic block checkpoint created when omitted `teb_lshade` meant
`.TRUE.`, finish the run with the original executable and parameter file.
The checksum covers the file text. Leaving the key absent applies the new
default on restart, while adding the key changes the checksum.

**Moving driver settings.** Move `nvec`, `dt`, `teb_lwrite_emu`,
`teb_lwrite_runoff` and `teb_lwrite_test_dump` from `&tebopts` to
[`&teboffline`](#14-teboffline) without renaming them. Both drivers reject
the old placement. Keep `teb_lwrite_output` in `&tebopts`. To retain the
former output for all urban cells in every block, add `teb_log_block=-1`
and `teb_log_cell=-1` there. The new default writes only block 1, cell 1.
The single-cell CAPITOUL case needs no selectors.

In a diagnostic run, `&teboffline` sets the effective `dt` and the dump
switch, and `&tebopts` sets the main CSV switch. A positive `&block_test`
block length must match `&teboffline`.
The separate `&block_test` value of `nsteps` counts model steps. With file
forcing, zero selects the entire interval covered by `&tebforcing`.

#### Migrating `&tebparam` files

Both offline drivers stop with a migration hint if the parameter file contains
`&tebparam`. Move `dt` and `nvec` to `&teboffline` and scheme switches to
`&tebopts`. Place geometry, material properties, initial states and
`teb_fai` in `&tebparams`. Use `nvec=1` for a single cell. The
[shared CAPITOUL file](../tests/CAPITOUL/namelist/namelist.nml) shows the
layout for both trees.

| Historical key or setting | Replacement in `&tebopts` |
| --- | --- |
| `teb_itype_bem` | `teb_ctype_bem` |
| `teb_itype_natvent` | `teb_ctype_natvent` |
| `teb_itype_bem_cool` | `teb_ctype_bem_cool` |
| `teb_itype_bem_heat` | `teb_ctype_bem_heat` |
| `teb_itype_wind=0` or `teb_itype_wind=1` | `teb_ctype_wind='DEF'` or `teb_ctype_wind='WANG'`, respectively |
| `teb_type_garden` | `teb_ctype_garden` |
| `teb_type_greenroof` | `teb_ctype_greenroof` |
| `teb_tau_hw_thresh` and `teb_tau_hw_width` | `teb_cbs_hw_thresh` and `teb_cbs_hw_width` in `src_dev` |

See [urban aerodynamics](#23-urban-aerodynamics) for renamed roughness,
displacement and exchange keys. In `src_dev` runs with `&block_test`, set
`teb_lwrite_output` to the desired former `model_log` setting and enable
`teb_lwrite_test_dump` in `&teboffline` to retain the former diagnostic dump.

The checkpoint checksum covers the entire parameter file. Moving keys
between groups or changing the CSV selection changes that checksum.
Finish a run using the original executable and parameter file if its
input requires migration.

### 2.2 Initial conditions and BEM

Initial conditions are applied once per cell at the first model step.
If `teb_ti_bld_init` is omitted, it takes the cell's `teb_tcool_target`.
If `teb_qi_bld_init` is omitted, it is set to `0.5*qsat(T_init, ps)` using
the initial indoor temperature and first forcing pressure. Initial indoor
temperature also anchors the building's cold-start material temperatures.
The same fallback applies to an initial value equal to the model's
`XUNDEF` marker. The resolved temperature must be in [150, 350] K and
specific humidity in [0, 0.2] kg/kg. Cooling and heating targets accept
any finite value except when the cooling target supplies the initial
temperature.

`teb_ctype_bem='BEM'` enables the building energy model. With `'DEF'`,
set `teb_frac_gz=0`. The shading, air-conditioning and ventilation switches
apply to BEM. `IDEAL` selects ideal cooling or heating. `DXCOIL` selects a
direct-expansion cooling coil, and `FINCAP` selects finite-capacity heating.
With `teb_ctype_bem='DEF'`, the `src_ctrl` CSV reports zeros for `HVAC_COOL`,
`HVAC_HEAT` and `H_WASTE`.

Window shading is off by default in both trees. With `teb_lshade=.TRUE.`,
BEM can deploy the shades when the indoor temperature is at least 297.16 K
or equals the cooling setpoint. The sum of direct and diffuse shortwave
irradiance on the wall must also exceed 150 W/m². Once deployed, the shades
remain in use for the rest of the solar day. The `'DEF'` scheme ignores this
switch.

BEM requires nonnegative infiltration and ventilation rates. With BEM
and `teb_lbem_ac=.TRUE.`, the rated COP must be positive for both cooling
schemes. For `DXCOIL`, `teb_cap_sys_rat` must also be positive.
BEM with `FINCAP` requires nonnegative `teb_cap_sys_heat`, independently of
the cooling switch. Outside these modes only finiteness is checked for
these quantities.

Both offline drivers default `teb_cap_sys_rat` to 100 W/m² of floor area.
At cold start, the input capacity is multiplied by the number of floors
to obtain the rated capacity per unit building footprint. For example,
a 20 m building has seven floors in this calculation, so the default
becomes 700 W/m² of footprint. In `src_dev`, the number of floors comes
from the [building geometry calculation](TEB_MSU_containers.md#56-bparams--bem-parameters-bem_params_t-43-param).
The height ratio is rounded to the nearest integer, with half floors rounded
up. `IDEAL` cooling ignores this capacity limit.

Both offline drivers use `teb_m_sys_rat` from `&tebparams` at cold start.
The default is `0.0067` kg/(m² s) of building footprint, independent of
the number of floors. In `src_dev`, a scalar applies to every cell and
`teb_m_sys_rat(:)` supplies one value per cell.

In `src_dev`, the four [cold-start inputs](TEB_MSU_containers.md#56-bparams--bem-parameters-bem_params_t-43-param)
remain in `BPARAMS` as the indoor and HVAC state evolves. On restart,
`parameters.csv` still reports the original temperature, humidity input,
capacity per unit floor area and rated flow by cell ID. If initial humidity
was omitted, the metadata retains `XUNDEF`. The first forcing pressure
determines the actual humidity at cold start. Continuations use the saved
state, including the capacity already scaled by the number of floors.

With `teb_ctype_bem='BEM'`, the rated flow must be finite and positive.
Air mixing and heating divide by the flow even with `teb_lbem_ac=.FALSE.`.
With `'DEF'`, any finite value is accepted and the flow is unused.
The rated flow is carried in the model state. `DXCOIL` can limit the
working flow for a step without changing the rated value.

Earlier versions replaced user-supplied values at cold start. To reproduce
those runs, omit `teb_m_sys_rat` or set it to `0.0067`.

### 2.3 Urban Aerodynamics

`teb_ctype_z0_town` and `teb_ctype_zd_town` in `&tebopts` set the neutral
town momentum roughness and displacement height rules. Each accepts one
value of up to 16 characters for the block. The defaults in both trees are
`'0.1H'` for roughness and `'H/3'` for displacement height. The forms below
are case-insensitive and use the building height `H=urb_h_bld` of each cell.

| Form | Example | Meaning |
| --- | --- | --- |
| Metres | `'0.5'` or `'0.5m'` | A fixed length in metres. |
| Fraction of height | `'0.1H'` | 0.1 times the building height. |
| Height divided by a number | `'H/3'` | One third of the building height. |
| Staggered-array scheme | `'MAC1998'` | Macdonald et al. roughness/displacement parameterization in `src_dev`. |
| Square-array scheme | `'MAC1998SQ'` | Square-array coefficients of the same parameterization in `src_dev`. |

Both trees accept bare numbers with optional suffixes, including `0.5`,
`+0.5m`, `+0.1H` and `.5H`. For example, `teb_ctype_zd_town=.5H` and
`teb_ctype_zd_town='0.5H'` both select half the building height.
Quote expressions containing `/` or spaces, e.g. `'H/ 3'` or
`'0.1 h'`. The `H/` prefix must stay together. The numeric part uses
the [real literal syntax](#21-input-rules), so `'2e-1H'` is valid and
`'2-1H'` is invalid.

The divisor in `H/n` must be nonzero. For every cell the resolved neutral
values must satisfy `0 < z0 <= 0.5*H`, `0 <= zd < H` and
`H - zd - z0 > SPACING(H)`. The last condition keeps the roof-level wind
logarithm positive beyond round-off.

Displacement height is measured from road level. The town drag
coefficient determines `USTAR_TOWN`. The [Wang profile](schemes/TEB_MSU_wind.md#2-canopy-profile-and-wall-exchange)
is independent of the previous friction velocity at zero pressure gradient.

In `src_dev`, each entry independently accepts a fixed length, a height
expression or a Macdonald scheme. Existing namelists can still use
`'MACDONALD1998'`, `'MACDONALD98'` or `'MACDONALD'` for `'MAC1998'`, and
`'MACDONALD1998SQ'` or `'MACDONALD98SQ'` for `'MAC1998SQ'`. The reader
resolves these names at startup. The offline `parameters.csv` retains
the original spelling. The named schemes are unavailable in `src_ctrl`.

In `src_dev`, `teb_ctype_z0_town_dyncorr` and `teb_ctype_zd_town_dyncorr`
in `&tebopts` independently select dynamic corrections for town roughness and
displacement height. Both default to `'OFF'`. With `'ZIL2008'`, the enabled
corrections use the stability diagnosed on the previous completed TEB substep.
See [the dynamic town aerodynamics scheme](schemes/TEB_MSU_dynamic_town_aerodynamics.md)
for the formulas, numerical bounds and use in wind and exchange calculations.

The road, roof and town selectors in `&tebopts` accept a fixed ratio
`R=z0/z0h` or a named rule, `'KANDA07'` or `'BRUT82'`. Each applies to
the entire block. A fixed ratio must be finite and at least 1.
All three shared thermal roughness selectors in both trees and the two
additional selectors in `src_dev` accept a number or a quoted number.
For example, `200`, `200.0`, `+2D+2`, `.2e3` and `'200'` all give `z0h=z0/200`.
Use one value of up to 16 characters per selector. A numeric ratio must
follow the [real literal syntax](#21-input-rules) even inside quotes.
See [vegetation rules](#25-garden-and-greenroof-schemes) for the two
additional `src_dev` options.

The road uses `z0=min(urb_z0_rd, 0.1*PZ_LOWCAN)`. The two road paths
use their own reference heights and winds for wind-dependent rules.
The conventional roof uses `urb_z0_rf`. The bulk town rule uses the
effective town momentum roughness for the current step.

Road and roof exchange each use the selected thermal roughness with either
exchange algorithm. The bulk town coefficients `PCD` and `PCDN` use the
town thermal roughness with `'MASC95'`. Canyon/atmosphere exchange uses the
resolved town momentum roughness and `z0h=z0` with either exchange algorithm.
Snow uses `z0h=0.0001` m for any `urb_z0_snow`.

The example uses the default town momentum roughness and displacement
height with different thermal roughness rules for the road, roof and town.
It works in both trees.

```fortran
&tebopts
  teb_ctype_z0_town = '0.1H',
  teb_ctype_zd_town = 'H/3',
  teb_ctype_exch_rd = 'DELAGE',
  teb_ctype_exch_rf = 'MASC95',
  teb_ctype_z0_o_z0h_rd = '100',
  teb_ctype_z0_o_z0h_rf = 'KANDA07',
  teb_ctype_z0_o_z0h_town = 'BRUT82',
/
&tebparams
  urb_z0_rd = 0.05,
  urb_z0_rf = 0.15,
  urb_z0_snow = 0.001,
/
```

The reader stops with a replacement hint when it encounters any of these
deprecated keys, including when the replacement is present.

| Deprecated key | Replacement in `&tebopts` |
| --- | --- |
| `urb_z0_town` | `teb_ctype_z0_town` |
| `urb_zd_town` | `teb_ctype_zd_town` |
| `teb_ctype_exch_road` | `teb_ctype_exch_rd` |
| `teb_ctype_exch_roof` | `teb_ctype_exch_rf` |

### 2.4 CBS and Canopy Wind

In `src_dev`, set `teb_lcbs_scheme`, `teb_cbs_hw_thresh` and
`teb_cbs_hw_width` in `&tebopts`. The threshold and width are finite
scalars shared by the block. Both allow zero and negative values. The API and the metadata in `parameters.csv`
use the `teb_tau_hw_*` names. See the [CBS scheme description](schemes/TEB_MSU_CBS_scheme_T_CAN_reformulation.md).

In both trees, `DEF` applies [canyon attenuation](schemes/TEB_MSU_wind.md#2-canopy-profile-and-wall-exchange)
to `WIND_TOP` to obtain `U_CANYON`. The same speed is reported as
`U_CAN_PED` and `U_CAN_10M`. `WANG` selects the Wang (2012) profile.
The expanded `teb_ctype_wind` selector in `src_dev` appears in
`parameters.csv`. The Wang profile evaluates `U_CANYON` at half building height and `U_CAN_PED` /
`U_CAN_10M` at 1.1 m / 10 m above the road. These height-specific outputs are
undefined at or above roof level.

**Calm wind.** Both trees select `CALM` when the magnitude of the forcing
vector is strictly below 0.1 m/s. The scalar speed used for the profile
and exchange is then 0.1 m/s. The host receives zero `teb_ucanyon` and
`teb_vcanyon`, while `teb_wind_canyon` (`U_CANYON`) retains the scalar
profile speed. At exactly 0.1 m/s the wind has a direction. This fixed
threshold is independent of the [exchange speed](schemes/TEB_MSU_wind.md#3-town-surface-specific-humidity)
used to recover the API output `teb_qstown_s` (town surface specific
humidity, kg/kg). This output is absent from the main CSV.

**Frontal area index (FAI).** A scalar `teb_fai` applies to all eight
directions. Eight bare values give a common directional profile in both
trees. In `src_dev`, `teb_fai(:)` gives one isotropic value per cell and
`teb_fai(i,:)` sets the profile of cell `i`. See the
[profile and migration rules](#21-input-rules). Both drivers require
positive FAI for every wind scheme, including `DEF`.

In `CALM`, `WANG` uses the arithmetic mean of this cell's eight indices.
Otherwise it uses the wind direction modulo 180°. The eight sectors are centred
at 0°, 22.5°, 45°, 67.5°, 90°, 112.5°, 135° and 157.5°, respectively.
In `src_dev`, the Macdonald town roughness schemes use the mean over the
eight directions for the current cell.

```fortran
&teboffline
  nvec = 3,
/
&tebopts
  teb_ctype_wind = 'WANG',
/
&tebparams
  teb_fai(:) = 0.2, 0.3, 0.4,
  teb_fai(3,:) = 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8,
/
```

Cells 1 and 2 use `0.2` and `0.3` in every direction. Cell 3 uses the
specified eight directions in place of `0.4`.

With no input for a cell, both offline drivers use
`2 * urb_h2w * (1 - urb_fr_bld) / pi` in all eight directions. This is the
wall area per unit horizontal area of the urban tile divided by π, assuming
uniform canyon orientations. Explicit values take precedence. In `src_dev`,
`parameters.csv` records the resolved indices as `teb_fai_1` through `teb_fai_8`.

### 2.5 Garden and Greenroof Schemes

Both trees use `teb_lgarden` and `teb_lgreenroof` to switch the surfaces
on or off. The area fractions are `fr_garden` and `teb_frac_gr`, respectively.
A valid scheme name may remain in the namelist when a surface is off.

| Surface switch | Area fraction | Behaviour |
| --- | --- | --- |
| `.FALSE.` | Zero | Skip the surface calculation and its offline emulator, even for `'EXT'` and `'EXT_NEU'`. |
| `.FALSE.` | Positive | Reject the input. |
| `.TRUE.` | Zero | Compute local surface diagnostics and run the emulator in external modes. The area-weighted contribution is zero. |
| `.TRUE.` | Positive | Compute the surface and include its weighted fluxes in the budgets. |

In `src_dev` the switch and scheme apply to the whole block. A block can
contain cells with both zero and positive fractions. The table below
describes the schemes in `src_dev`.

| Value | Garden | Greenroof |
| --- | --- | --- |
| `'PROXY_NEW'` | Diagnostic surface energy balance for surface temperature. | Diagnostic surface energy balance at roof level. |
| `'PROXY_OLD'` | Shortwave-driven fixed Bowen ratio 0.25. | Shortwave-driven fixed Bowen ratio 1.0. |
| `'EXT'` | Prescribed external state/fluxes; stability-dependent exchange diagnostics. | Prescribed external state/fluxes; stability-dependent roof exchange diagnostics. |
| `'EXT_NEU'` | Prescribed external state/fluxes; neutral exchange diagnostics. | Prescribed external state/fluxes; neutral roof exchange diagnostics. |

The offline driver emulates the external surfaces. Their updated state is
used by TEB on the next model substep; `EXT_NEU` exposes the neutral
coefficients used by these emulators. The garden exchanges with canyon air
and, with CBS, with the atmosphere; the greenroof exchanges at roof level.

**Selecting a source in `src_dev`**

The garden and greenroof make independent choices. A surface is external
when its switch is true and its scheme is `'EXT'` or `'EXT_NEU'`.
For that surface each omitted `urb_z0_*`, `urb_alb_*` or `urb_emis_*`
key defaults to `-1`. An internal or disabled surface uses the physical
defaults in [§1.2.7](#127-green-infrastructure) and rejects `-1`.

- In `&tebparams`, `-1` selects the corresponding host field on every call.
  A physical value takes precedence over the host field. Each of the six
  keys accepts a scalar or `(:)` with exactly `nvec` entries in original
  cell order. The two sources may be mixed within a list.
- In `&tebopts`, `teb_ctype_z0_o_z0h_gdn` and `teb_ctype_z0_o_z0h_grf`
  each set one rule for the block. An external surface defaults to `'EXT'`.
  The numeric forms `-1`, `-1.0` and `'-1'` select the same source.
  A [coupled host](TEB_MSU_containers.md#3-container-layer-teb_host-module)
  supplies a ratio per cell on every call. Internal and disabled surfaces
  default to `4` and reject a host request. A number or quoted number
  sets one fixed ratio for any surface scheme.

The selected values must be finite, with `0 < z0 < XUNDEF` in metres,
albedo in `[0,1)`, emissivity in `(0,1]` and the dimensionless ratio
`1 <= R < XUNDEF`. An invalid selected value stops the run. An unused
host value is ignored. TEB computes `z0h=z0/R` using the two independent
choices. The fixed Bowen balance in `PROXY_OLD` ignores the ratio.

The offline emulator supplies `0.10` m for garden roughness, `0.01` m for
greenroof roughness, `0.15` for albedo, `0.98` for emissivity and `4` for
the ratio wherever host data are requested. It also uses any explicit
physical overrides. Each surface has one emulator ratio for the block.

In this example, garden roughness comes from the host in cells 1 and 3
and is fixed at 0.18 m in cell 2. All cells use a garden albedo of 0.20.
Garden emissivity and the greenroof properties use the host defaults.
The greenroof uses a fixed ratio of 6.

```fortran
&teboffline
  nvec = 3,
/
&tebopts
  teb_lgarden = .TRUE.,
  teb_ctype_garden = 'EXT',
  teb_ctype_z0_o_z0h_gdn = 'EXT',
  teb_lgreenroof = .TRUE.,
  teb_ctype_greenroof = 'EXT_NEU',
  teb_ctype_z0_o_z0h_grf = 6.0,
/
&tebparams
  fr_garden = 0.2,
  teb_frac_gr = 0.25,
  urb_z0_gdn(:) = -1., 0.18, -1.,
  urb_alb_gdn = 0.20,
/
```

**Migrating older `src_dev` files**

Replace `'EXTERNAL'` with `'EXT'` and remove `urb_z0_o_z0h_gdn` and
`urb_z0_o_z0h_grf` from `&tebparams`. Move a constant ratio to the
corresponding `teb_ctype_z0_o_z0h_*` option in `&tebopts`. Cell-dependent
ratios require the coupled API. The offline emulator no longer accepts
ratio lists. Changing the parameter file changes its
[restart checksum](#21-input-rules). Finish an existing run that uses
removed inputs with its original executable and file.

In `src_ctrl`, `PROXY_NEW` and `PROXY_OLD` share the fixed-Bowen-ratio
formulation. `EXT` and `EXT_NEU` select the same external mode with the offline
Bowen emulators. For the external garden, set a scalar `urb_z0_o_z0h_gdn`
in `&tebparams`. It defaults to `4.0`, must be finite and at least 1, and
applies to both canyon and forcing-level exchange.

In the `src_ctrl` API, a disabled garden returns zero `teb_tcm_gd` and
`teb_tch_gd` even if the host sets `teb_lgarden_ext`. The forcing-level
coefficients `teb_cd_terra` and `teb_ch_terra` are `XUNDEF` unless the
garden is enabled and external. When a surface is disabled, `CALL_DRIVER`
leaves its host runoff accumulation (`teb_runoff_gd` or `teb_runoff_gr`)
unchanged even if the host supplies the corresponding external flag.
An enabled external surface retains the control driver's in-place
conversion from kg/m² per step to kg/(m² s).

Omitting `urb_z0_gdn` in `src_ctrl` uses `0.80` m for external-garden exchange
and `0.10` m for garden friction. An explicit `urb_z0_gdn` in `&tebparams`
supplies both lengths. An active external garden also requires a roughness
below `XUNDEF`. The historical `&tebparam` driver used `0.10` m for
friction even when the user supplied an exchange length. During migration,
an explicit `0.10` m preserves both CAPITOUL values, and omission reproduces
the `0.80` m exchange and `0.10` m friction pair. To reproduce an old
configuration with another exchange length and fixed `0.10` m friction,
use its historical executable and parameter file.

In `src_dev` each `proxy_phu_*` key supplies one scalar relative humidity
to the internal proxy and its offline external-surface emulator. A coupled
host continues to pass the [external surface fields](TEB_MSU_containers.md#511-ext--external-surfaces-teb_ext_surf_t-20-work)
on each call.

See the [garden and greenroof scheme description](schemes/TEB_MSU_garden_diagnostic_scheme.md)
for exchange paths and surface budgets.

### 2.6 Solar Panels and Road Watering

Solar panels are enabled by `teb_lsolar_panel` with roof coverage
`teb_fr_panel`. `SOLAR_PROD` is reported when this switch is enabled.
For `src_dev` restarts with thermal panels, see the
[daily accumulator limitation](TEB_MSU_containers.md#58-tpn--solar-panels-teb_panel_t-4-param--1-state).

Road watering requires `teb_lroad_irrig=.TRUE.`. Both trees use the UTC
month at the end of each model step to select the season. Both limiting
months are included and a season can cross New Year. Hours refer to local
apparent solar time. When watering is enabled, months must be in [1, 12],
hours in [0, 24] and `teb_rd_irrig_sum` must be nonnegative. Month and hour
inputs remain real. With watering disabled, only finiteness is checked.

In ordinary `src_dev` a complete solar window receives `teb_rd_irrig_sum`
litres per square metre of road (equivalently mm). The window includes its
start and excludes its end. It may cross midnight or be shorter than a step.
Each step receives the fraction of the window that it covers. Equal hours
and `24 → 0` give a single daily pulse on the step ending at or first
crossing that time. `0 → 24` covers the whole solar day. A run or season
that covers only part of a window receives only that part.

`src_ctrl` and `src_dev` built with `-DTEB_UPSTREAM_CONS_BUGS` apply the
original whole-step test. The delivered amount can exceed the specified
daily amount. See [D11](TEB_MSU_source_defects.md#d11-road-watering-across-solar-time-steps).

### 2.7 Snowfall Filter

Both trees read `teb_snow_check` from `&tebopts`.
When the switch is true, a bare road or roof can gain snow cover only at
snowfall rates of at least `XTEB_SNOW_RATE_MIN=1.e-8 kg/(m² s)`. An existing
snow cover receives the full snowfall rate.

### 2.8 Emissivity and Longwave Albedo

For each built surface, choose either `urb_emis_*` or `urb_alb_*_th`.
Supplying both is an error. The driver computes the other quantity from
`albedo=1-emissivity`. If both are omitted, the table defaults apply.
Emissivity must be in `(0,1]` and longwave albedo in `[0,1)`. The
shortwave albedo of each built surface may include both endpoints of
`[0,1]`.

### 2.9 Layer Configuration

In `src_dev`, `teb_nroof_layer`, `teb_nwall_layer` and `teb_nroad_layer` in
`&tebopts` select a positive layer count per surface, common to all cells.
All three default to five. `teb_nfloor_layer` sets the common floor and
internal mass dimension in `src_dev`. Its only supported value is `5`.
In `src_ctrl` all four counts are fixed at five and the keys are unavailable.
In `src_dev`, both `materials.csv` and the calculation use the floor profiles
in [`BPARAMS`](TEB_MSU_containers.md#56-bparams--bem-parameters-bem_params_t-43-param).

In both trees `urb_d_*` (layer thickness in m), `urb_hcap_*` (volumetric
heat capacity in J/(m³ K)) and `urb_hcon_*` (conductivity in W/(m K)) follow
the same [profile rules](#21-input-rules). Enter layers from the outside
surface towards the building interior or deep ground. A scalar thickness
sets the thickness of **each layer**. It is never divided by the layer count.
The reserved value `XUNDEF` is invalid for thickness.

For five layers, omitted thicknesses use the table profiles. For any other
count in `src_dev`, supply thickness for every cell on that surface using
a base assignment or a complete set of overrides. Heat capacity and
conductivity default to the tabulated scalar in every layer for all counts.
Thicknesses are applied before temperatures are initialized.

**Migrating earlier `src_ctrl` cases.** Scalar inputs and omitted keys
previously left layers 4–5 of the roof and wall and layers 3–5 of the
road fixed. To reproduce those cases, supply all five values for each
property without indices. Keep the earlier scalar in the outer layers and
copy the remaining values from the earlier `materials.csv`. The
[upstream comparison](../python_tests/upstream_cons_test/README.md)
imports the complete CAPITOUL profiles from TEB 4.0.0.

To reproduce the earlier `src_ctrl` CAPITOUL case, replace the six scalar
assignments in `&tebparams` with the following profiles. The heat capacities
of layer 4 differ slightly between the roof and wall.

```fortran
  urb_hcap_rf = 1580000., 1580000., 1580000., 1127845.62, 52030.,
  urb_hcon_rf = 1.15, 1.15, 1.15, 0.095454545, 0.03,
  urb_hcap_rd = 1740000., 1740000., 1989600., 1640000., 1400000.,
  urb_hcon_rd = 0.82, 0.82, 1.976584, 0.5915493, 0.4,
  urb_hcap_wl = 1580000., 1580000., 1580000., 1127845.6, 52030.,
  urb_hcon_wl = 1.15, 1.15, 1.15, 0.095454545, 0.03,
```

**Block example for `src_dev`.** Here each cell has its own roof heat
capacity, uniform across three layers. Cell 2 overrides the shared roof
thickness and conductivity profiles. Keep the same material configuration on restart.

```fortran
&teboffline
  nvec = 4,
/
&tebopts
  teb_nroof_layer = 3,
  teb_nwall_layer = 4,
  teb_nroad_layer = 6,
/
&tebparams
  urb_d_rf = 0.01, 0.18, 0.01,
  urb_d_rf(2,:) = 0.01, 0.24, 0.01,
  urb_d_wl = 0.01, 0.09, 0.09, 0.01,
  urb_d_rd = 0.01, 0.04, 0.10, 0.20, 0.30, 0.60,
  urb_hcap_rf(:) = 1580000., 1500000., 1400000., 1450000.,
  urb_hcon_rf = 1.15, 0.10, 0.03,
  urb_hcon_rf(2,:) = 1.15, 0.20, 0.03,
/
```

## 3. Output variables

### 3.1 Files and Time Sampling

Both main CSVs contain TEB diagnostics, solar position and atmospheric
forcing. Garden and green roof diagnostics computed by TEB belong to the
main file. The `EMU_*` and `RUNOFF_*` fields have separate files in `src_dev`.
CSV fields are separated by semicolons.

| File | Tree | Contents |
| --- | --- | --- |
| `TEB_output.csv` | `src_ctrl` | One cell, fixed set of 41 columns including `time`. |
| `TEB_output_b<B>_c<C>.csv` | `src_dev` | 144 columns including `time`, plus two HVAC columns with BEM and one production column with solar panels. |
| `TEB_emu_b<B>_c<C>.csv` | `src_dev` | External-surface emulator diagnostics. |
| `TEB_runoff_b<B>_c<C>.csv` | `src_dev` | Interval-mean road and roof runoff. |
| `cells.csv` | `src_dev` | Cell IDs, storage positions and activity. |
| `parameters.csv` | `src_dev` | Expanded per-cell configuration, including [original BEM inputs](#22-initial-conditions-and-bem) after restart. |
| `materials.csv` | Both | Layer depths and thermal properties by block, original cell ID, surface and layer. |
| `fields.csv` / `records.bin` | `src_dev` | Optional schema and full-precision API before/after dump. |

In `src_dev`, `B` is the block number and `C` the cell ID in input order.
IDs remain stable through a diagnostic permutation. Inactive cells produce
no computed output. For one block with one cell the auxiliary files are
`TEB_emu.csv` and `TEB_runoff.csv`. The main file retains the block/cell suffix.

**CSV selection.** Use the same `&tebopts` selectors in offline and
coupled configurations. Each omitted axis defaults to `1`. A scalar
applies to the whole opposite list. Two lists must have equal lengths
and are paired by position. Use `-1` alone for all members of one axis.
Do not mix it with other values. Zero, values below `-1`, indexed forms,
strings and duplicate pairs are errors.

| `teb_log_block` | `teb_log_cell` | Selection |
| --- | --- | --- |
| omitted | omitted | Block 1, cell 1 |
| `2` | `1, 3` | Cells 1 and 3 of block 2 |
| `1, 3` | `2` | Cell 2 of blocks 1 and 3 |
| `1, 3` | `2, 4` | Block 1 cell 2 and block 3 cell 4 |
| omitted | `-1` | All active cells of block 1 |
| `-1` | omitted | Cell 1 of each block where active |
| `1, 3` | `-1` | All active cells of blocks 1 and 3 |
| `-1` | `2, 4` | Cells 2 and 4 wherever active across all blocks |
| `-1` | `-1` | All active cells of every block |

The ordinary offline driver has one block. The diagnostic driver can
supply multiple blocks. A cell must be inside the calculation window
and have `sa_uc>0`. Wildcards skip inactive cells. An unknown block or
cell ID or an explicitly selected inactive pair stops the run. An inactive
implicit default produces a warning and no per-cell files.

In `src_dev` the selection applies to all three CSV streams. Each stream
has its own switch. For example, to write only runoff for two cells
in the first block, use the following settings in the parameter file.

```fortran
&teboffline
  nvec = 4,
  teb_lwrite_emu = .FALSE.,
/
&tebopts
  teb_lwrite_output = .FALSE.,
  teb_log_cell = 2, 4,
/
&tebparams
/
```

The full metadata, binary test records, checkpoint state and runoff
accumulation cover the same cells regardless of the selection.

Both main files list shared fields in the same relative order. The final
17 columns are the three [solar angles](#36-solar-position) followed by
the fourteen [forcing fields](#37-atmospheric-forcing) in table order.
When migrating a reader of the 40-column control file, select fields by
name. `SOLAR_PROD` now follows `HVAC_HEAT`, `H_WASTE` precedes `GFLUX_TOWN`
and the new `Forc_WIND` and existing `Forc_DIR` follow `Forc_V`.

Both trees write `materials.csv` in roof (`rf`), road (`rd`), wall (`wl`)
and floor (`fl`) order for each cell. The columns are `block`, `cell`,
`surface`, `layer` (one-based), `depth` (m), `hcap` (J/m³/K) and `hcon` (W/m/K).
The six scalar material entries in `parameters.csv` and the API dump show
the outermost layer. Both outputs include each layer thickness by cell.
Use `materials.csv` for the complete profiles of all three properties.

In `src_dev`, `parameters.csv` and the API dump record the nominal
`urb_z0_rd`, `urb_z0_rf` and `urb_z0_snow` values in metres for each cell.
The road value is recorded before the [height limit](#23-urban-aerodynamics)
is applied. The same metadata file lists all five `teb_ctype_z0_o_z0h_*`
selectors. The six garden and greenroof property rows preserve configured
values, including `-1`. The API dump contains physical emulator fields.
The historical `urb_z0_o_z0h_gdn` and `urb_z0_o_z0h_grf` rows in both
outputs report the physical emulator ratios. These names are output-only
in `src_dev`. On restart the driver uses the same parameter file and
restores the property source choices by saved cell ID.

Both trees write the main CSV header once, immediately before the first
sample in each file. A file opened without reaching that sample stays
empty, including when `src_ctrl` stops while reading the initial forcing.
Each later sample must have the same number of numeric fields. A mismatch
stops the run before the inconsistent row is written.

Samples follow at `forc_step` intervals. The `time` column gives the
interval end `t0 + k*forc_step` in UTC (`YYYY-MM-DD hh:mm:ss`). A complete
file-forcing run writes `nsteps-1` data rows starting at `t0 + forc_step`.
Main diagnostics are sampled after the model call, emulator diagnostics
after the external-surface update, and runoff is averaged over substeps.

In `src_dev` the first substep ends at `t0 + dt` and uses atmospheric
fields interpolated at `t0`. The block clock keeps fractional seconds.
Traffic and all three CSV streams drop the fractional part when computing
whole seconds. When the offline calendar advances the date within one
microsecond before midnight, the new day starts at exactly zero seconds.

In `src_dev` a restart writes a separate segment and preserves timestamps, cell IDs and
partly accumulated runoff. Join segments with one CSV header.
Undefined values are marked `XUNDEF`; coefficients of disabled paths can be zero.

### 3.2 Main Model Diagnostics

| Column | Units | Meaning |
| --- | --- | --- |
| `time` | UTC timestamp | Model-state time at the end of the forcing interval. |
| `T_CANYON`, `Q_CANYON`, `P_CANYON` | K; kg/kg; Pa | Canyon air temperature, specific humidity and surface pressure. |
| `U_CANYON`, `U_CAN_PED`, `U_CAN_10M` | m/s | [Canopy wind outputs](#24-cbs-and-canopy-wind); with `DEF` all three equal `U_CANYON`. |
| `T_ROOF1`, `T_ROAD1`, `T_WALLA1`, `T_WALLB1` | K | Surface temperatures of roof, road and both walls. |
| `TI_BLD` | K | Indoor air temperature. |
| `H_TOWN`, `LE_TOWN`, `RN_TOWN` | W/m² | Town sensible/latent heat flux and net radiation. |
| `WIND_TOP` | m/s | [Roof-level wind speed](schemes/TEB_MSU_wind.md#2-canopy-profile-and-wall-exchange) before canyon attenuation, reported for both `DEF` and `WANG` in both trees. |
| `USTAR_TOWN` | m/s | Town friction velocity. |
| `ALB_TOWN`, `EMIS_TOWN` | 1 | Effective town shortwave albedo and emissivity. |
| `Z0_TOWN` | m | Town momentum roughness supplied to the wind and exchange calculations for the reported substep. |
| `Z0_TOWN_NEUTRAL` | m | Neutral town momentum roughness resolved from `teb_ctype_z0_town` (`src_dev`). |
| `Z0_TOWN_S` | 1 | Shared stability argument `H/L` for the enabled town corrections, with the Obukhov length defined by Eq. (4) of Zilitinkevich et al. (2008) (`src_dev`). |
| `Z0_TOWN_NEUTRAL_FALLBACK` | 0 or 1 | `1` when enabled town corrections use neutral values because the previous stability estimate is invalid (`src_dev`). |
| `ZD_TOWN` | m | Town displacement height supplied to the wind and bulk drag calculations for the reported substep (`src_dev`). |
| `ZD_TOWN_NEUTRAL` | m | Neutral town displacement height resolved from `teb_ctype_zd_town` (`src_dev`). |
| `HVAC_COOL`, `HVAC_HEAT` | W/m²(building) | BEM cooling/heating energy consumption. Always present in `src_ctrl`, present with `BEM` in `src_dev`. |
| `SOLAR_PROD` | W/m²(building) | Solar-panel energy production. Always present in `src_ctrl`, present with panels enabled in `src_dev`. |
| `AHF_TRAFFIC` | W/m² | Traffic sensible heat flux after its daily modulation. |
| `H_WASTE`, `LE_WASTE` | W/m² | Building sensible and latent waste heat. |
| `GFLUX_TOWN` | W/m² | Town ground/conduction heat-flux diagnostic. |
| `T_CAN0`, `T_CAN1` | K | CBS canyon and free-layer air temperatures. |
| `PHI_CAN1` | 1 | MOST profile factor used to diagnose the free-layer temperature. |
| `H_ROAD`, `LE_ROAD` | W/m²(road) | Road sensible and latent heat fluxes. |
| `H_ROAD_CAN`, `H_ROAD_ATM`, `LE_ROAD_CAN`, `LE_ROAD_ATM` | W/m²(road) | CBS road branch heat fluxes. |
| `WS_ROAD`, `WS_ROOF` | kg/m² | Road and roof liquid-water reservoirs. |
| `WSNOW_RD`, `WSNOW_RF` | kg/m² | Water-equivalent snow mass in the top road/roof snow layer. |
| `TSNOW_RD` | K | Top road-snow layer temperature. |
| `PDN_RD`, `PDN_RF` | 0–1 | Road and roof snow-covered fractions. |
| `LE_ROAD_WAT`, `LE_ROOF_WAT` | W/m² | Latent heat fluxes from liquid-water reservoirs. |
| `LE_ROAD_SNOW`, `LE_ROOF_SNOW` | W/m² | Latent heat fluxes over snow. |

### 3.3 Surface Exchange Diagnostics

`CAN` denotes the canyon exchange path and `ATM` the direct atmospheric
path. `PCD` is the momentum coefficient, `PCDN` its neutral value, `PCH`
the heat/moisture coefficient, `PAC` the scalar conductance, `PRI` the
Richardson number and `ZZ0H` thermal roughness.

| Column | Units | Meaning |
| --- | --- | --- |
| `PCD_ROAD_CAN`, `PCDN_ROAD_CAN`, `PCH_ROAD_CAN`, `PRI_ROAD_CAN` | 1 | Road/canyon coefficients and stability. |
| `PAC_ROAD_CAN`, `PAC_ROAD_ATM` | m/s | Road scalar conductances. |
| `PCD_ROAD_ATM`, `PCDN_ROAD_ATM`, `PCH_ROAD_ATM`, `PRI_ROAD_ATM` | 1 | Road/atmosphere coefficients and stability. |
| `ZZ0H_ROAD_CAN`, `ZZ0H_ROAD_ATM` | m | Road thermal roughnesses. |
| `PAC_ROAD_WAT`, `PAC_ROAD_ATM_WAT` | m/s | Road liquid-water exchange conductances. |
| `PCD_GARDEN_CAN`, `PCDN_GARDEN_CAN`, `PCH_GARDEN_CAN`, `PRI_GARDEN_CAN` | 1 | Garden/canyon coefficients and stability. |
| `PAC_GARDEN`, `PAC_GARDEN_ATM` | m/s | Garden scalar conductances; `PAC_GARDEN` is used by the canyon budget. |
| `PCD_GARDEN_ATM`, `PCDN_GARDEN_ATM`, `PCH_GARDEN_ATM`, `PRI_GARDEN_ATM` | 1 | Garden/atmosphere coefficients and stability. |
| `ZZ0H_GARDEN_CAN`, `ZZ0H_GARDEN_ATM` | m | Thermal roughnesses reported by the external garden exchange. |
| `PCD_GREENROOF_ATM`, `PCDN_GREENROOF_ATM`, `PCH_GREENROOF_ATM`, `PRI_GREENROOF_ATM` | 1 | External greenroof/atmosphere coefficients and stability. |
| `PAC_GREENROOF_ATM` | m/s | External greenroof atmospheric conductance. |
| `ZZ0H_GREENROOF_ATM` | m | Greenroof thermal roughness. |

Neutral external modes leave Richardson-number diagnostics undefined.
With `teb_lgarden=.FALSE.`, `PAC_GARDEN`, `PCD_GARDEN_CAN` and
`PCH_GARDEN_CAN` are zero. The remaining garden exchange diagnostics
in this table are `XUNDEF` (`1.e20`). With `teb_lgreenroof=.FALSE.`,
all six `*_GREENROOF_ATM` fields are `XUNDEF`. In `'EXT'`,
`PRI_GREENROOF_ATM` uses surface specific humidity (`teb_qs_gr`, kg/kg).
Runoff (`teb_runoff_gr`, kg/m² per step) contributes only to the water
budget. See the [greenroof exchange scheme](schemes/TEB_MSU_garden_diagnostic_scheme.md#91-greenroof-extext_neu-modes-and-the-pcd_greenroof-emulator).

### 3.4 Garden and Greenroof Outputs

Surface fluxes are per unit garden or greenroof area. Garden CBS branch
fluxes use the same garden-area normalization. A disabled garden has zero
net radiation, sensible and latent heat fluxes, branch fluxes and evaporation.
`TS_GARDEN`, `QSAT_GARDEN` and `PHU_GARDEN` are then `XUNDEF`.
A disabled greenroof has zero `RN_GREENROOF`, `H_GREENROOF`,
`LE_GREENROOF`, `EVAP_GREENROOF` and `PAC_GREENROOF`. Its
`TS_GREENROOF`, `QSAT_GREENROOF` and `PHU_GREENROOF` are `XUNDEF`.

| Column | Units | Meaning |
| --- | --- | --- |
| `TS_GARDEN`, `TS_GREENROOF` | K | Radiative surface temperature. |
| `RN_GARDEN`, `RN_GREENROOF` | W/m²(surface) | Surface net radiation. |
| `H_GARDEN`, `H_GREENROOF` | W/m²(surface) | Surface sensible heat flux. |
| `LE_GARDEN`, `LE_GREENROOF` | W/m²(surface) | Surface latent heat flux. |
| `EVAP_GARDEN`, `EVAP_GREENROOF` | kg/(m²(surface) s) | Surface evaporation. |
| `QSAT_GARDEN`, `QSAT_GREENROOF` | kg/kg | Saturation specific humidity at surface temperature. |
| `PHU_GARDEN`, `PHU_GREENROOF` | 1 | Surface humidity multiplier; external surfaces use their humidity/saturation ratio. |
| `H_GARDEN_CAN`, `H_GARDEN_ATM`, `LE_GARDEN_CAN`, `LE_GARDEN_ATM` | W/m²(garden) | Canyon and atmosphere branch heat fluxes. |
| `PAC_GREENROOF` | m/s | Internal greenroof scalar conductance; zero for fixed-Bowen/external modes. |

### 3.5 Mean Radiant Temperature

MRT describes a standing pedestrian at 1.1 m above the canyon floor or on an open roof.
The sun and shade classes share the same diffuse and longwave environment.
An absent class or roof location is written as `XUNDEF` (`1.E+20`). [MRT scheme](schemes/TEB_MSU_MRT_pedestrian_scheme.md)

| Column | Units | Meaning |
| --- | --- | --- |
| `MRT_ROAD` | K | MRT from absorbed radiation averaged across the street width, including the garden. |
| `MRT_ROAD_SUN` | K | MRT in the sunlit class at body height, with the full available direct beam. |
| `MRT_ROAD_SHADE` | K | MRT in the shaded class at body height, with zero direct beam. |
| `SUN_FRAC_PED` | 0–1 | Geometric sunlit fraction of the width at 1.1 m, zero at and below the solar horizon. |
| `SW_DIR_ROAD`, `SW_SKY_ROAD`, `SW_WALL_ROAD`, `SW_TOT_ROAD` | W/m² | Direct, sky-diffuse, wall-reflected and total shortwave incident on the snow-free road. |
| `SUN_FRAC_ROAD` | 0–1 | Ground-level fraction inferred from the direct irradiance ratio, zero when the above-roof direct flux is zero. |
| `MRT_F_SKY`, `MRT_F_WALL`, `MRT_F_ROAD` | 1 | Width-mean spherical view factors for the sky, both facades and the entire canyon floor. They sum to one. |
| `MRT_SW_DIR`, `MRT_SW_SKY`, `MRT_SW_WALL`, `MRT_SW_ROAD` | W/m² | Shortwave absorbed by the pedestrian. |
| `MRT_LW_SKY`, `MRT_LW_WALL`, `MRT_LW_ROAD` | W/m² | Longwave absorbed by the pedestrian. |
| `MRT_ROOF` | K | MRT on an open roof with conventional, snow-covered and green surfaces. Undefined if there is no building or panels cover the entire roof. |
| `SW_DIR_ROOF`, `SW_SKY_ROOF`, `SW_TOT_ROOF` | W/m² | Direct, sky-diffuse and total shortwave reaching the roof substrate per unit total roof area, including attenuation by panel cover. |

#### 3.5.1 Canyon UTCI

In `src_dev`, the Universal Thermal Climate Index (UTCI) uses the last substep's
canyon air temperature, specific humidity, surface pressure and pedestrian wind.
All three exposures share these inputs. An unavailable MRT or a radiant
temperature difference outside the fitted range gives `XUNDEF` for that exposure.
Invalid common air or wind inputs give `XUNDEF` for all three indices. [UTCI scheme and limits](schemes/TEB_MSU_MRT_pedestrian_scheme.md#8-canyon-utci-thermal-comfort-index)

| Column | Units | Meaning |
| --- | --- | --- |
| `UTCI_ROAD` | °C | UTCI evaluated at the MRT derived from the width-mean absorbed flux (`MRT_ROAD`). |
| `UTCI_ROAD_SUN` | °C | UTCI at the conditional sunlit MRT (`MRT_ROAD_SUN`). |
| `UTCI_ROAD_SHADE` | °C | UTCI at the conditional shaded MRT (`MRT_ROAD_SHADE`). |
| `UTCI_WIND_10M` | m/s | Equivalent UTCI wind at 10 m derived from `U_CAN_PED` at 1.1 m. Calm and light winds give 0.5 m/s. Unavailable or negative pedestrian wind, or an equivalent speed above 17 m/s, gives `XUNDEF`. |

### 3.6 Solar Position

Solar geometry used at the last model substep of the output interval.

| Column | Units | Meaning |
| --- | --- | --- |
| `SOLAR_ZENITH` | ° | Zenith angle from the vertical. |
| `SOLAR_ELEV` | ° | Elevation above the horizon. |
| `SOLAR_AZIM` | ° | Azimuth clockwise from north. |

### 3.7 Atmospheric Forcing

The offline drivers report forcing used by the last model substep, at
`time-dt`. All offline cells receive the same atmospheric series.

Both trees and the `src_dev` library compute speed and direction from the
reported components `Forc_U=u` and `Forc_V=v`. At speeds of at least 0.1 m/s, `Forc_DIR`
is `modulo(180 + atan2(u,v) * 180/pi, 360)` with `atan2` in radians.
The offline drivers [interpolate the components](#13-tebforcing)
before computing these two fields. See the
[library migration note](TEB_MSU_containers.md#3-container-layer-teb_host-module)
for the change to `TEB_LOG_INIT`.

In [calm air](#24-cbs-and-canopy-wind) the forcing columns preserve the
original components and speed, including a nonzero speed below 0.1 m/s.

In `src_dev`, `Forc_RHOA` and the [optional API output `teb_rhoa`](TEB_MSU_containers.md#510-forc--substep-forcing-teb_forcing_t-24-work)
give the density used by physics at the forcing height. The API output is
available even when CSV is disabled. A host can supply level density
(`TFORC%XRHOA`) and pressure (`TFORC%XPA`) independently for each cell.
The offline host sets both to `teb_undef`, so the library derives them
from surface pressure, air temperature, specific humidity and height.

The offline file `Forc_QA.txt` contains specific humidity in kg/kg.
`src_dev` passes the interpolated value directly to TEB as `TFORC%XQA`.
`src_ctrl` converts it to vapor density and back, which can change the
last bits of `Forc_QV`. The CSV column `Forc_QA` reports vapor density
in kg/m³ in both trees.

Both offline drivers report total rain and snow rates. A `src_dev` host
sums the convective and grid-scale components before calling `teb_interface`,
including graupel in the solid rate. The CSV records the supplied totals
`TFORC%XRAIN` and `TFORC%XSNOW`.

| Column | Units | Meaning |
| --- | --- | --- |
| `Forc_TA` | K | Air temperature. |
| `Forc_QA` | kg/m³ | Air water-vapor density, `Forc_QV*Forc_RHOA`. |
| `Forc_QV` | kg/kg | Air specific humidity passed to TEB. |
| `Forc_U`, `Forc_V` | m/s | Eastward and northward components of the forcing wind. |
| `Forc_WIND` | m/s | Wind speed `sqrt(Forc_U² + Forc_V²)` before the minimum speed is applied. |
| `Forc_DIR` | ° | Direction from which the wind blows, clockwise from true north in [0°, 360°). `XUNDEF` (`1.E+20`) if `Forc_WIND < 0.1` m/s. |
| `Forc_PS` | Pa | Surface pressure supplied by the host. |
| `Forc_RHOA` | kg/m³ | Air density at the forcing level. |
| `Forc_RAIN`, `Forc_SNOW` | kg/(m² s) | Total liquid and solid precipitation rates. |
| `Forc_LW` | W/m² | Downward longwave radiation. |
| `Forc_DIR_SW`, `Forc_SCA_SW` | W/m² | Direct and diffuse downward shortwave radiation. |

### 3.8 External Surface Emulators

In `src_dev`, `teb_lwrite_emu=.TRUE.` creates the emulator CSV for each
selected active cell. The first sample writes the header and data for enabled
external surfaces, including those with zero area. Disabling a surface
omits only its columns. The `EMU_GR_*` columns belong to the greenroof.
The remaining columns belong to the garden. With both emulators
inactive the file stays empty.
The updated emulator state supplies the next TEB substep.

| Column | Units | Meaning |
| --- | --- | --- |
| `EMU_TAU` | 1 | Garden canyon-path exchange weight. |
| `EMU_CD_EFF`, `EMU_CH_EFF` | 1 | Effective garden momentum and heat/moisture coefficients. |
| `EMU_CH_NAIVE` | 1 | Garden heat coefficient averaged without the covariance correction. |
| `EMU_V`, `EMU_T`, `EMU_Q` | m/s; K; kg/kg | Wind, air temperature and specific humidity supplied to the garden emulator. |
| `EMU_CA_CAN`, `EMU_CA_EFF` | m/s | Canyon and effective garden scalar conductances. |
| `EMU_TS`, `EMU_H`, `EMU_LE`, `EMU_EVAP` | K; W/m²; W/m²; kg/(m² s) | Updated garden state and surface fluxes. |
| `EMU_GR_CD`, `EMU_GR_CH`, `EMU_GR_CA` | 1; 1; m/s | Greenroof momentum/thermal coefficients and scalar conductance. |
| `EMU_GR_V`, `EMU_GR_T`, `EMU_GR_Q` | m/s; K; kg/kg | Atmospheric wind, temperature and humidity supplied to the greenroof emulator. |
| `EMU_GR_PSW`, `EMU_GR_PLW` | W/m² | Shortwave and longwave radiation received by the greenroof emulator. |
| `EMU_GR_TS`, `EMU_GR_RN`, `EMU_GR_H`, `EMU_GR_LE`, `EMU_GR_EVAP` | K; W/m²; W/m²; W/m²; kg/(m² s) | Updated greenroof state, net radiation and surface fluxes. |

### 3.9 Runoff

In `src_dev`, `teb_lwrite_runoff=.TRUE.` writes these rates to the runoff
CSV for each selected active cell. Each average includes all substeps of the interval.

| Column | Units | Meaning |
| --- | --- | --- |
| `RUNOFF_ROAD` | kg/(m²(road) s) | Mean road runoff rate over the forcing interval. |
| `RUNOFF_ROOF` | kg/(m²(roof) s) | Mean roof runoff rate over the forcing interval. |

### 3.10 Reading CSV Output

Read a selected cell with [`python/output_utils.py`](../python/output_utils.py):

```python
import output_utils

df = output_utils.read_output('output/TEB_output_b1_c1.csv', fmt='csv')
model_only = output_utils.read_output(
    'output/TEB_output_b1_c1.csv', fmt='csv', include_forcing=False)
```
