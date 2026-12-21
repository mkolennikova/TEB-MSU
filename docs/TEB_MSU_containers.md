# TEB-MSU containers: structure, ownership and paths from teb_interface to teb_garden

This document describes the **implemented** organization of all TEB-MSU model containers: eleven objects for parameters, options, state, diagnostics, substep forcing and external garden/roof surfaces; their ownership and lifecycle, field composition, and path through `run_teb_offline → TEB_OFFLINE_DRIVER → teb_interface → CALL_DRIVER → TEB_GARDEN`. The `TEB_GARDEN_STRUCT` wrapper is removed: `CALL_DRIVER` calls `TEB_GARDEN` physics directly.

> This document describes the `src_dev` API and its momentum and thermal roughness inputs.

Related documents:

* `schemes/TEB_MSU_CBS_scheme_T_CAN_reformulation.md` — road CBS (diagnostics `H_ROAD`, `LE_ROAD`, `T_CAN0`, `T_CAN1`, `PCD_ROAD_*`, `PAC_ROAD_*` are `DMT` fields);
* `schemes/TEB_MSU_garden_diagnostic_scheme.md` — diagnostic garden and external roof model;
* `TEB_MSU_source_defects.md` — original TEB defects;
* `TEB_MSU_change_history.md` — development history, including containers, interface deduplication and moving forcing into `FORC`;
* COSMO coupling is described in `docs/TEB_MSU_COSMO_coupling.md` on the working branch of [COSMO-TEB](https://github.com/mkolennikova/COSMO-TEB).

---

## 1. Purpose

**Problem.** TEB-MSU physics handles five kinds of quantities:

* **Static data** include shared options, column inputs and the parameters derived from them. The host loads each active column before calling physics.
* **State** (prognostic temperatures, humidity, snow): carried between substeps and forcing steps.
* **Diagnostics** (fluxes, absorption, town aggregates): computed by physics for the host/output; two `DMT` fields also feed the next substep (§3).
* **Substep forcing** (host meteorological inputs and derivatives): updated every substep and read-only to physics.
* **External surfaces** (host-computed external garden/greenroof state and fluxes): updated every substep and read-only to physics.

Previously all five kinds used flat arguments: physics signatures grew to hundreds of dummies, with no compiler checking mismatched order, type or rank. Quantities are now grouped into **eleven containers**, created once per run and passed through the call chain as one argument each.

**Solution.**

* State, parameters, options, diagnostics, substep forcing and external surfaces use eleven aggregates: `TOPTS, TPARAMS, TSTATE, BOPTS, BPARAMS, BSTATE, TPN, TIR, DMT, FORC, EXT`.
* Time, cell indices, coordinates and two garden conductances (`teb_tch_gd`/`teb_tcm_gd`, returned by TEB to the host) remain flat arguments: the callee needs them directly and they change each step/cell.
* Procedures have module interfaces checked by the compiler at every call.

---

## 2. Eleven containers

| Name | Type | File | Fields | Role |
| --- | --- | --- | --- | --- |
| `DMT` | `DIAG_MISC_TEB_t` | `src_struct/modd_diag_misc_tebn.F90` | 247 | Effective wind speed, fluxes, absorption, town aggregates, snow, garden/roof, road/roof MRT, canyon UTCI and two interstep inputs (§3) |
| `TOPTS` | `TEB_OPTIONS_t` | `src_struct/modd_teb_optionn.F90` | 29 param + 3 reserved | TEB schemes and flags, read-only in physics |
| `TPARAMS` | `TEB_PARAMS_t` | `src_struct/modd_teb_paramsn.F90` | 42 param + 4 flux | Geometry, materials, anthropogenic fluxes and the traffic UTC offset |
| `TSTATE` | `TEB_t` | `src_struct/modd_tebn.F90` | 10 state + 1 reserved | TEB prognostic state: roof, road, walls, canyon, snow |
| `BOPTS` | `BEM_OPTIONS_t` | `src_struct/modd_bem_optionn.F90` | 6 param | BEM options for HVAC, ventilation and window shading, read-only in physics |
| `BPARAMS` | `BEM_PARAMS_t` | `src_struct/modd_bem_paramsn.F90` | 39 param | BEM static parameters: floors, HVAC, windows |
| `BSTATE` | `BEM_t` | `src_struct/modd_bemn.F90` | 8 state + 8 work + 2 reserved | BEM state: floor/mass temperatures, windows, HVAC accumulators |
| `TPN` | `TEB_PANEL_t` | `src_struct/modd_teb_paneln.F90` | 4 param + 1 state | Solar panels: fraction, albedo, efficiency, temperature |
| `TIR` | `TEB_IRRIG_t` | `src_struct/modd_teb_irrign.F90` | 5 param + 13 reserved | Road watering schedule and amount |
| `FORC` | `TEB_FORCING_t` | `src_struct/modd_teb_forcingn.F90` | 22 work | UTC timestamp, 14 atmospheric inputs and 7 derived quantities |
| `EXT` | `TEB_EXT_SURF_t` | `src_struct/modd_teb_ext_surfn.F90` | 20 work | Host-computed external garden/greenroof state and fluxes: momentum roughness, external ratios, albedo, emissivity, temperature, humidity, fluxes, evaporation, runoff |

The eleven containers hold **464 fields**. The 247 fields in `DMT` are checked by `python_tests/check_diag_container.py`. The other 217 fields are classified by `python_tests/container_fields_inventory.py` as `param`, `flux`, `state`, `work` or `reserved`.

The two full parameter types use Fortran `EXTENDS`. Each parent declares
the inputs for one column, including those with internal defaults.
Its extension adds only quantities calculated from the column inputs.
Each inherited field is counted once in the full container.

| Physics argument | Full type | Input parent | Input fields | Derived fields | Total |
| --- | --- | --- | ---: | ---: | ---: |
| `TPARAMS` | `TEB_PARAMS_t` | `TEB_PARAMS_INP_t` | 35 | 11 | 46 |
| `BPARAMS` | `BEM_PARAMS_t` | `BEM_PARAMS_INP_t` | 21 | 18 | 39 |

For example, `TPARAMS%XBLD` and `TPARAMS%TEB_PARAMS_INP_t%XBLD` refer to
the same building fraction. Physics reads it alongside `TPARAMS%XROAD`,
which is calculated for that column. The public `teb_interface` still
accepts individual parameter arguments and optional material profiles.
The input types introduce no additional arguments or namelist keys.
Rebuild the library and any Fortran code that uses the changed types
together because the field layout of the full objects has changed.

---

## 3. Container layer: TEB_HOST module

For roof, road and walls, `TEB_HOST` allocates arrays using the positive layer counts supplied to `teb_interface`. Work containers are recreated when sizes change between calls; prognostic state remains host-owned and is loaded before each column calculation. Building floor and internal mass retain five layers.

The optional `material_profiles` argument to `teb_interface` has type `TEB_MATERIAL_PROFILES_t` from `MODD_TEB_PARAMS_n`. It supplies six heat capacity and conductivity arrays (`HCAP_*`, `HCON_*`) of shape `(nvec, layer_count)`. They replace the uniform material values for each active column before physics. The offline driver also allocates `D_RF`, `D_RD` and `D_WL` with the same shape for each surface's thicknesses in metres. It resolves [namelist profiles](TEB_MSU_variables_description.md#29-layer-configuration) in input-cell order and copies each complete row with the cell state.

The three `D_*` fields follow the original six fields in both trees. Existing positional constructors keep the order `HCAP_RF`, `HCON_RF`, `HCAP_RD`, `HCON_RD`, `HCAP_WL`, `HCON_WL`. Recompile callers with the updated type definition. The reference driver uses fixed five-element arrays initialized with the standard thicknesses.

In `src_dev`, external hosts may leave any `D_*` component unallocated. For that surface, a one-dimensional `urb_d_rf`, `urb_d_rd` or `urb_d_wl` argument supplies shared thicknesses. Supplying both forms for one surface is an error. With neither input, the five-layer defaults apply. `PREPARE_DEPTHS` checks the dimensions and calls `TEB_CHECK_LAYER_DEPTHS` for shared inputs. Active rows must be finite, positive and different from `XUNDEF`. `TEB_FILL_PARAMS` places the selected profiles in `TPARAMS%XD_ROOF`, `XD_ROAD` and `XD_WALL` before cold-start temperatures are computed.

**Momentum roughness inputs.** Each call to `teb_interface` requires three `REAL, DIMENSION(nvec), INTENT(IN)` arrays in metres. The arguments follow `urb_alb_wl_th` in the positional interface. Each value must be finite and positive in every active urban column, including `urb_z0_snow` on snow-free steps. To reproduce the offline defaults, fill `urb_z0_rd` with `0.05`, `urb_z0_rf` with `0.15` and `urb_z0_snow` with `0.001`. Recompile the host against the updated `sfc_teb` module.

The offline driver fills each array from a [scalar or cell list](TEB_MSU_variables_description.md#122-urban-aerodynamics) in input-cell order. The lengths follow their cells when columns are permuted. `TEB_FILL_PARAMS` copies the active column into `TPARAMS` together with albedo and emissivity on every call.

**Shared configuration.** In `src_dev`, the caller owns one `TOPTS` and
`BOPTS` for a set of blocks. Initialize them once at startup through the
public `sfc_teb` module.

```fortran
USE sfc_teb, ONLY: TEB_OPTIONS_t, BEM_OPTIONS_t, teb_read_options, teb_interface
TYPE(TEB_OPTIONS_t) :: topts
TYPE(BEM_OPTIONS_t) :: bopts

CALL teb_read_options('parameters.nml', topts, bopts)
! Pass topts and bopts as the first two arguments of each teb_interface call.
```

`teb_parse_options(text, topts, bopts)` reads the same group from a character
string. Its optional `source` argument labels input diagnostics. Both routines
start with `TEB_OPTIONS_INIT` and `BEM_OPTIONS_INIT`. An empty or omitted
`&tebopts` group keeps those defaults.

Both trees use `TEB_NAMELIST_IO` in `src_common`. The scanner records the
key and value lines and rejects duplicate assignments. `check_items`
checks group membership, availability in the selected tree and scalar
value counts. The generic `get_option` reads each
supplied scalar directly from the scanned assignments and leaves an
initialized destination unchanged when the key is absent. It checks the
destination length before assigning strings and preserves the spelling
of numeric roughness and displacement rules. `TEB_NAMELIST_LITERALS`
handles the [literal syntax](TEB_MSU_variables_description.md#21-input-rules),
including the numeric parts of these rules.

The `src_ctrl` driver reads its own variables and applies the single-cell
restrictions and control schemes. In `src_dev`, `TEB_OPTIONS_FROM_ITEMS`
fills the two option containers and resolves rules that depend on surface
switches and model names. Invalid physics options terminate with a
diagnostic identifying the input.

The `src_dev` offline host reads and validates `dt`, `nvec`, the three layer counts
and the four `teb_lwrite_*` switches from the same assignments before
allocating arrays for `&tebparams`. The two public readers leave the values
of these nine driver options to the host. Both readers apply the same
syntax and range checks to the physics options before the first call
to `teb_interface`.

`teb_interface` takes both option containers with `INTENT(IN)`. Coupled
callers using scalar option arguments must adopt this signature and recompile.
Hosts that set the former `CTYPE_Z0_TOWN` or `CTYPE_ZD_TOWN` fields directly
must use the [parsed town rules](#52-topts--teb-options-teb_options_t-29-param--3-reserved)
or initialize the options with one of the public readers.

**Offline physical parameters.** Both drivers initialize their own
`&tebparams` defaults. In `TEB_NAMELIST_IO`, `get_parameter` shares the
integer and real scalar procedures with `get_option`. For a real array
it fills every cell from a single value or checks the length of a
`(:)` list against the destination size. The reader converts each input
number once. Missing keys leave initialized fields unchanged. The drivers
retain the assignments for diagnostics and for defaults that depend on
which keys were supplied.

Physical parameter input remains separate from the public option readers.
Both drivers use `read_profile_values` for material layers and FAI. In
`src_dev`, the driver applies base assignments before individual cell
overrides and computes the checkpoint signature from the original text.
See the [input forms](TEB_MSU_variables_description.md#21-input-rules).

**Offline forcing.** Both drivers call `read_forcing_namelist` in
`TEB_NAMELIST_IO`. The shared scanner and scalar readers fill one
`FORCING_NAMELIST` from [`&tebforcing`](TEB_MSU_variables_description.md#13-tebforcing).
The reader records the interval's source line for `forcing_cadence`,
which also needs `dt` from the model options. In `src_dev` the offline
driver copies one longitude, latitude and height to all columns of all
blocks. Hosts calling `teb_interface` directly may supply distinct
`lon_teb`, `lat_teb` and `hlev_teb` arrays of length `nvec`.

**Thermal roughness inputs.** The library resolves the five
[namelist selectors](TEB_MSU_variables_description.md#23-urban-aerodynamics)
into the rules in `TOPTS` before the first step.

| Namelist key | `TOPTS` field | Offline default ratio | Optional host data for `'EXTERNAL'` |
| --- | --- | --- | --- |
| `teb_ctype_z0_o_z0h_rd` | `TZ0H_ROAD` | 200 | — |
| `teb_ctype_z0_o_z0h_rf` | `TZ0H_ROOF` | 200 | — |
| `teb_ctype_z0_o_z0h_town` | `TZ0H_TOWN` | 200 | — |
| `teb_ctype_z0_o_z0h_gdn` | `TZ0H_GARDEN` | 4 | `teb_z0_o_z0h_gd(:)` |
| `teb_ctype_z0_o_z0h_grf` | `TZ0H_GREENROOF` | 4 | `teb_z0_o_z0h_gr(:)` |

A host can select `'EXTERNAL'` independently for each enabled `EXT` or
`EXT_NEU` vegetation surface. This requires the corresponding
`REAL, OPTIONAL, INTENT(IN)` array of length `nvec` on every call.
Its entries are dimensionless `z0/z0h` ratios and may vary between cells and
substeps. Each active urban value must be finite and satisfy
`1 <= R < teb_undef`. TEB computes the length in metres from the current
`teb_z0_gd` or `teb_z0_gr` and this ratio. For a fixed rule, the ratio
comes from `TOPTS`.

Work containers are thread-local module variables of `TEB_HOST` in
`src_api/teb_host.F90`.

```fortran
TYPE(TEB_PARAMS_t),   SAVE :: TPARAMS   ! parameters of TEB
TYPE(TEB_t),          SAVE :: TSTATE    ! state of TEB
TYPE(BEM_PARAMS_t),   SAVE :: BPARAMS   ! parameters of BEM
TYPE(BEM_t),          SAVE :: BSTATE    ! state of BEM
TYPE(TEB_PANEL_t),    SAVE :: TPN       ! solar panels
TYPE(TEB_IRRIG_t),    SAVE :: TIR       ! irrigation
TYPE(DIAG_MISC_TEB_t),SAVE :: DMT       ! diagnostics
TYPE(TEB_FORCING_t),  SAVE :: FORC      ! atmospheric forcing of the sub-step
TYPE(TEB_EXT_SURF_t), SAVE :: EXT       ! external garden / greenroof surface (host -> TEB)
```

Layer procedures:

| Procedure | Action |
| --- | --- |
| `TEB_HOST_ENSURE(KNVEC, KROOF, KROAD, KWALL, KFLOOR)` | Allocate the per-thread workspace on demand. Recreate it when layer counts change. |
| `TEB_FILL_PARAMS(KSTART, KEND, …)` | Restore the TEB and BEM defaults, copy column inputs including FAI, traffic and materials, and load `TPN` and `TIR`. |
| `TEB_COMPUTE_DERIVED(TOPTS, TPARAMS, BPARAMS)` | Derive outdoor geometry and neutral town lengths, check the lengths and call `BEM_MORPHO` for building geometry and indoor view factors. |
| `TEB_FILL_FORCING(KSTART, KEND, …)` | Load the UTC timestamp and atmospheric inputs and compute derived quantities in `FORC`. |
| `TEB_FILL_EXT(KSTART, KEND, PDT, …)` | Load garden and greenroof state, fluxes and external ratios into `EXT`. Convert runoff to a rate (`/PDT`). |
| `TEB_BIND_STATE(KSTART, KEND, …)` | Copy host state into the `TSTATE`/`BSTATE` window |
| `TEB_INIT_STATE(KSTART, KEND)` | Cold-start state at the first model step (`ntstep == 0`), called by `teb_interface` before `CALL_DRIVER` |
| `TEB_UNBIND_STATE(KSTART, KEND, …)` | Copy updated state back to the host |
| `TEB_HOST_FINAL` | Release the workspace at run end. |

**Allocation.** `TEB_HOST_ENSURE` calls `ALLOC_TEB_STRUCT` for `TSTATE`, `BSTATE`, `TPN` and `TIR`. Dedicated procedures allocate `TPARAMS`, `BPARAMS`, `DMT`, `FORC` and `EXT`. The layer counts from the public API determine the workspace array shapes. The floor requires five layers.

`ALLOC_TEB_PARAMS` and `ALLOC_BEM_PARAMS` first call `ALLOC_TEB_PARAMS_INP`
and `ALLOC_BEM_PARAMS_INP` on their respective parent components, then
allocate the additional arrays. The matching `DEALLOC_*` procedures release
the extension arrays first and the inherited arrays last. A standalone
input object uses only its own `ALLOC_*_PARAMS_INP` and
`DEALLOC_*_PARAMS_INP` pair. Each allocator creates one column.

The parameter arrays are Fortran pointers. Whole-object assignment copies
pointer associations and can make two objects share the same storage.
Release each allocation through its owner exactly once. The `*_INIT`
procedures reset pointers for fresh or released objects. Allocating a
standalone input object leaves the host-supplied fields to the caller.
`ALLOC_TEB_PARAMS_INP` also sets the DOE-2 and latent flux defaults.
`ALLOC_BEM_PARAMS_INP` assumes five floor layers if the count is omitted.
Call `BEM_PARAMS_SET_DEFAULTS` on the allocated input to load the five-layer
profile and other building defaults.

**Population.** `teb_interface` checks the resolved options and the active
column mask. Each active column goes through the following steps.

1. `TEB_FILL_PARAMS` calls `TEB_PARAMS_SET_DEFAULTS` and
   `BEM_PARAMS_SET_DEFAULTS` on the two parent components. These procedures
   assign only inputs without public arguments. This resets them even when
   the same workspace is reused for a different cell.
2. `TEB_FILL_PARAMS` copies the host values and resolved layer depths.
   If `material_profiles` is present, `teb_interface` replaces the uniform
   heat capacities and conductivities with the selected cell profiles.
3. `TEB_COMPUTE_DERIVED` fills the extensions in place for both `DEF` and
   `BEM`. `WINDOW_DATA` then writes the window properties to `BSTATE`
   before the host state is bound.

`CALL_DRIVER` and downstream physics take `TOPTS`, `BOPTS`, `TPARAMS` and
`BPARAMS` with `INTENT(IN)`. For pointer components this protects the
association, while the code must also leave the target arrays unchanged.

**State.** `TEB_BIND_STATE` and `TEB_UNBIND_STATE` copy values into and out of the one-column workspace. They transfer 30 host-state fields (20 in `TSTATE`, 10 in `BSTATE`, including snow components). The host owns the state of all columns, including the shading and ventilation history. `XALB_WIN` is exported as a derived diagnostic.

**Interstep coefficients.** The step API takes two required `REAL, DIMENSION(nvec), INTENT(INOUT)` arrays:

| Argument | Work field | Initial value at `ntstep == 0` | Use in the next substep |
| --- | --- | --- | --- |
| `teb_ustar_town` | `DMT%XUSTAR_TOWN` | `0.2 m/s` | Passed to Wang before the new `u*` calculation. At zero pressure gradient the profile is independent of this value. |
| `teb_cd_greenroof_atm` | `DMT%XPCD_GREENROOF_ATM` | `XUNDEF` | External-roof friction; neutral formula on the first substep |

At `ntstep > 0`, both values are copied from host arrays to `DMT` before `CALL_DRIVER` and returned afterwards. Cold start sets the table values independently of input arrays. The offline driver retains them across all model substeps. On restart, the host restores both arrays with the rest of the state and passes a nonzero step number; restart format is outside this API. External roofs do not require a separate copy of all `DMT`.

If either `TOPTS%CTYPE_Z0_TOWN_DYNCORR` or `TOPTS%CTYPE_ZD_TOWN_DYNCORR` is `'ZIL2008'`, the host supplies shared `teb_inv_l_town_prev`, length `nvec`, with attributes `REAL, OPTIONAL, INTENT(INOUT)`. It stores inverse Obukhov length in the paper's convention (`1/L = −F_b/u_*³`, m⁻¹) for each column. At `ntstep == 0`, calculation uses neutral `1/L=0`. At `ntstep > 0`, the API loads active-column history before `WIND_TOP` and returns the new value from `CALL_DRIVER` after physics. With both options `'OFF'`, the array can be omitted. The offline host includes it in checkpoints.

**Optional outputs.** After required arguments, the API has 44 `OPTIONAL, INTENT(OUT)` arrays: current `DMT` results and a road snapshot after loading/cold start, before physics (`teb_troad_before`). Omitting them does not change the model step. Export retains TEB units and area normalization; DEF HVAC powers are zero without reading undefined diagnostics. The public module also exports `teb_real_kind = KIND(0.0)` and `teb_undef` (exact `XUNDEF` value with the same REAL kind). Inputs, state and results have explicit INTENT attributes.

**Trace-snow filter.** The `teb_snow_check` namelist key sets
`TOPTS%LSNOW_CHECK`, with a default of `.FALSE.`. The offline metadata reports
the effective value for each column.

`teb_finalize()` closes logs, resets their settings and releases work
containers through `TEB_HOST_FINAL`. It is safe before the first step and on
repeated calls. To continue, supply the saved host state, the option containers
and the nonzero `ntstep`. The workspace is allocated on demand.

**Columns.** The public API accepts a block with `nvec>=1` and window `ivstart:ivend`; only points with `sa_uc(i)>0` are processed. Physics containers have size 1. For each urban column, `teb_interface` loads parameters, forcing, external surfaces and state into work position 1, calls `CALL_DRIVER(icell=1)` and returns results to host position `i`. INOUT values outside the urban window mask are preserved; OUT values are defined only for processed points. An empty window is `ivend=ivstart-1` with `1<=ivstart<=nvec+1`; it does not call physics. Both offline executables use the shared driver with `nvec>=1`, set by `tebopts`.

Before filling containers, the API checks window bounds, five floor layers and consistency of roof/road/wall layer counts with depth profiles. `TEB_HOST_ENSURE` receives work size 1 and validates sizes when reusing memory. The existing COSMO `nproma` call requires migration to the container signature.

**Offline configuration and output.** The `src_dev` modules
`src_offline/teb_offline_host.F90`, `teb_offline_namelists.F90`,
`teb_offline_driver.F90`, `teb_offline_surfaces.F90` and `teb_offline_output.F90`
serve both main programs. The driver reads the model parameter file once at
startup and reuses the two option containers for every block and substep.
The external surface emulator and metadata read the same options. State
and runoff accumulators belong to each host column. Diagnostic permutations
pass the logger a mapping from current positions to persistent cell IDs.
Without that mapping the logger uses ordinary API indexing.

**CSV ownership.** Both trees use [`TEB_CSV`](../src_common/teb_csv.F90)
for the main time series and material profiles. The caller selects the
columns, opens the files and determines the sampling times. The module
has no saved state. A local `CSV_ROW_t` holds one sample and can be reused
across files. Each open main file has its own numeric column count.

1. `CSV_BEGIN` starts the row with the UTC timestamp. A zero count means
   the file is new and the header must start with `time`.
2. `CSV_ADD(row, name, value)` appends a value and increments the row
   count. It appends the label only for the first sample. A single call
   fixes the relative position of the name and its value, including
   columns enabled by BEM and solar panels.
3. `CSV_ADD_SOLAR` and `CSV_ADD_FORCING` append the same 17 fields in both
   trees. The caller selects the current cell and supplies scalar inputs,
   including the model constants `XPI` and `XUNDEF`.
4. `CSV_WRITE` writes the first header and records the numeric column count,
   excluding `time`. It checks each subsequent row against that count
   before writing. The count check cannot detect reordered fields.

In `src_ctrl` the driver keeps a single count for `TEB_output.csv`. It
passes an open material file to `CALL_DRIVER` to record the applied
profiles at step zero. In `src_dev`, `TEB_LOG` in `libteb.a` stores the
counts in `NTEB_LOG_COLS` alongside the file units. The same file slot
follows a block and stable cell ID through host storage permutations.
Changing the selection or starting a new output segment creates fresh
files with zero counts. `TEB_OFFLINE_OUTPUT` owns the separate emulator
and runoff files and the host metadata. See the
[output reference](TEB_MSU_variables_description.md#31-files-and-time-sampling).

**Wind direction in the library.** Use
`CALL TEB_LOG_INIT(CPATH_PREFIX, KCADENCE, KRC)`. Remove the former optional
fourth argument `LWIND_FROM` from existing calls and rebuild the caller.
All hosts now report the [meteorological wind direction](TEB_MSU_variables_description.md#37-atmospheric-forcing).
At speeds of at least 0.1 m/s, callers that previously omitted the argument
or passed `.FALSE.` will see a 180° change in `Forc_DIR`. Below 0.1 m/s
the direction is `XUNDEF`. The CSV preserves the incoming wind vector.

**Cold start.** `TEB_INIT_STATE(KSTART, KEND)` fills window state on the first model step. It is called inside the `teb_interface` urban loop under `ntstep == 0`, before that column's `CALL_DRIVER`. Offline passes `(nstep-1)*INB_ATM + (JSURF_STEP-1)`; a coupled host supplies its own zero-based step number. On restart with `nstart > 0`, initialization is not called. `teb_interface` calls `INI_CSTS` before parameter/forcing preparation at every step, including a first call with urban points and nonzero step number. After that column's `CALL_DRIVER` at `ntstep == 0`, it synchronizes `DMT%XTSTOWN_S_NOW` with post-`TEB_GARDEN` `DMT%XTSTOWN_S`. Initial roof/wall profiles, internal-window temperature and `XT_FLOOR`/`XT_MASS` are anchored to `XTI_BLD` (initial `teb_ti_bld_init`, falling back to `XTCOOL_TARGET`); `XUNDEF` is resolved for `XTI_BLD`/`XQI_BLD` before state is filled. `src_ctrl` implements the same order in `CALL_DRIVER` under `IF (ntstep == 0)`.

**Rated HVAC air flow.** In both trees, the host supplies `teb_m_sys_rat` as an INOUT field in kg/(m² s) of building footprint. For each processed BEM column the API requires a finite positive value on every call, including step zero and runs with cooling disabled. The host must initialize it before the first call. The [offline default](TEB_MSU_variables_description.md#22-initial-conditions-and-bem) is `0.0067`. In `src_dev`, `TEB_BIND_STATE` loads `BSTATE%XM_SYS_RAT`, `TEB_INIT_STATE` preserves it and `TEB_UNBIND_STATE` returns it. On restart, pass the saved field with nonzero `ntstep`.

---

## 4. Containers through the call chain

The common API/physics chain is built as static library `libteb.a`. The offline host in `src_dev/src_offline/` links against it; its `MODD_FORC_ATM` arrays and reading/interpolation procedures are outside the library. Common `.mod` files and objects are separate from offline `.mod` files and objects. Source/include manifests are in `src_dev/make/teb_sources.mk`; module dependencies in `src_dev/make/teb_dependencies.mk`. External `BUILD_ROOT` sets build paths; commands and compiler requirements are in README.

```
run_teb_offline
  → library options reader     &tebopts → TOPTS/BOPTS at startup
  → teb_interface (src_api/sfc_teb.F90)   read-only TOPTS/BOPTS
      → block/layer validation; ivstart:ivend mask, sa_uc>0
      → TEB_LOG_AT_CADENCE(ntstep)   one decision for all blocks of the step
      → INI_CSTS             physical constants
      → TEB_HOST_ENSURE(1,…) allocate workspace on demand
      → loop over urban columns i:
          → TEB_FILL_PARAMS      defaults and inputs of column i, including depths
          → COPY_MATERIAL_PROFILE  optional heat capacity and conductivity profiles
          → TEB_COMPUTE_DERIVED  outdoor geometry, neutral lengths, BEM_MORPHO
          → WINDOW_DATA          BSTATE ← window properties
          → TEB_FILL_FORCING     FORC ← UTC timestamp and forcing of column i
          → TEB_FILL_EXT         EXT ← external surfaces of column i
          → TEB_BIND_STATE       TSTATE/BSTATE ← state of column i
          → TEB_INIT_STATE       cold start, only at ntstep == 0
            or load              previous u*, roof CD and 1/L for ZIL2008, ntstep > 0
          → road snapshot        OPTIONAL teb_troad_before, after cold start
          → CALL_DRIVER (24 arguments), icell=1   src_driver/call_driver.F90
              → TEB_GARDEN (27 arguments)          src_teb/teb_garden.F90
                  reads TOPTS, BOPTS, TPARAMS, BPARAMS, FORC and EXT
                  passes state and diagnostics to the physics
          → export u*/CD/1/L    values for the next host substep
          → TEB_UNBIND_STATE     state of column i ← TSTATE/BSTATE
          → OPTIONAL OUT         current results into host position i
          → TEB_LOG_EMIT         KHOST_CELL=i, data from work position 1
  → teb_finalize             close logs and TEB_HOST_FINAL (run end)
```

The step receives `TOPTS` and `BOPTS` from the caller. `TEB_HOST` provides the workspace containers passed to `CALL_DRIVER` and `TEB_GARDEN`.

Paths by quantity kind:

| Kind | Path | Writer | Reader |
| --- | --- | --- | --- |
| Options `TOPTS/BOPTS` | `&tebopts` → library reader → `teb_interface` → `CALL_DRIVER` → `TEB_GARDEN` | Library reader, once at host initialization | Physics, logging and offline surface emulator |
| Parameters `TPARAMS/BPARAMS` | Defaults and column arguments → `TEB_FILL_PARAMS` → optional profiles → `TEB_COMPUTE_DERIVED` → `CALL_DRIVER` | Input setters, host and `BEM_MORPHO` for each active column | `WINDOW_DATA` and physics |
| Panel and irrigation inputs `TPN/TIR` | `TEB_FILL_PARAMS` → `CALL_DRIVER` → `TEB_GARDEN` | Host for each active column | Physics |
| State `TSTATE/BSTATE` | Host → `TEB_BIND_STATE` → `CALL_DRIVER` → `TEB_GARDEN` → `TEB_UNBIND_STATE` → host | Host and physics | Physics and `TEB_LOG_EMIT` |
| Diagnostics `DMT` | `TEB_HOST_ENSURE` allocation → `CALL_DRIVER` → `TEB_GARDEN` | Physics: `TEB_GARDEN` and its subroutines | `TEB_LOG_EMIT` (CSV), `CALL_DRIVER` (aggregates) |
| Forcing `FORC` | `ALLOC_TEB_FORCING` ⇒ `TEB_FILL_FORCING` each column/substep → `CALL_DRIVER` → `TEB_GARDEN` | `TEB_HOST` layer | Physics: `TEB_GARDEN` and its subroutines; `TEB_LOG_EMIT` (`P_CANYON`, `SOLAR_*` columns) |
| External surfaces `EXT` | `ALLOC_TEB_EXT_SURF` ⇒ `TEB_FILL_EXT` each column/substep → `CALL_DRIVER` → `TEB_GARDEN` | `TEB_HOST` layer | Physics: `TEB_GARDEN` and its subroutines; `CALL_DRIVER` (albedo aggregates/z0 validation) |

`TEB_GARDEN` receives all eleven containers. `TOPTS`, `BOPTS`, `TPARAMS`, `BPARAMS`, `FORC` and `EXT` are `INTENT(IN)`. The other five are `INTENT(INOUT)`.


---

## 5. Containers in detail

### 5.1 `DMT` — diagnostics (`DIAG_MISC_TEB_t`, 247 fields)

**Physics** fills this container; **host and output** read it. Two interstep fields are restored from host arguments before physics (§3). Fields are `REAL, POINTER, DIMENSION(:)` with length set at allocation (`KNVEC`, 1 in the offline driver). Contents include SURFEX fields (`XH_WALL_A`, `XRN_ROOF`, `XGFLUX_*`, `XHVAC_*`), TEB-MSU fields (road CBS, garden/roof, snow branch), and the CBS branch-diagnostic record used twice (below).

* Allocation: `DIAG_MISC_TEB_ALLOC(DMT, KNVEC)` in `TEB_HOST_ENSURE`.
* `NULLIFY`/`ALLOCATE`/`DEALLOCATE` are three mirrored lists (247/247/247), checked by `check_diag_container.py`.
* Every field has a **producer**: direct assignment or `INTENT(OUT/INOUT)` dummy (legacy `!OUT` marker), checked by `check_diag_producers.py`. The only exception is `XIRRIG_GARDEN` (`reserved`: garden irrigation is not implemented; `GARDEN_CBS` returns `PIRRIG_GARDEN = 0.`).
* `XUNDEF` initialization of 15 output fields read before being written moved from the wrapper to `TEB_GARDEN`.
* `CALL_DRIVER` computes town aggregates (`H_TOWN`, `LE_TOWN`, `RUNOFF_*`, `HSNOW_TOWN`, etc.) from physical quantities.
* `CALL_DRIVER` writes neutral/effective town roughness and displacement, the shared stability argument, limiter flags and neutral-fallback flags to `DMT`.
* `CALL_DRIVER` sets `XWIND_FORC` (m/s) from the forcing vector before evaluating the canopy profile. `TEB_GARDEN` uses this effective speed for atmospheric exchange. It is recomputed for each column and substep and requires no checkpoint field.
* The scalar `XWIND_CANYON` remains available during [calm conditions](schemes/TEB_MSU_wind.md#1-wind-used-by-the-physics), when `XUCANYON` and `XVCANYON` are zero. The API returns these as `teb_wind_canyon`, `teb_ucanyon` and `teb_vcanyon` in m/s.
* `XQSTOWN_S` (`teb_qstown_s`, kg/kg) is recovered from `XLE_TOWN` and `XTCH_TOWN` with the [same wind normalization as in TEB](schemes/TEB_MSU_wind.md#3-town-surface-specific-humidity). The calculation uses `FORC%XUREF`, the wind reference height.
* `URBAN_SOLAR_ABS` writes road/roof irradiation (`XSW_*_ROAD`, `XSW_*_ROOF`) and road sunlit surface fraction (`XSUN_FRAC_ROAD`). `TEB_GARDEN` supplies geometric body-height fraction `XSUN_FRAC_PED` and four outgoing fluxes from canyon floor/accessible roof (`XMRT_K_FLOOR`, `XMRT_L_FLOOR`, `XMRT_K_OPEN`, `XMRT_L_OPEN`). `URBAN_MRT` and `URBAN_MRT_ROOF` compute `XMRT`, `XMRT_SUN`, `XMRT_SHADE`, `XMRT_ROOF` and `XMRT_F_*`, `XMRT_SW_*`, `XMRT_LW_*` components. [MRT scheme](schemes/TEB_MSU_MRT_pedestrian_scheme.md)
* `CALL_DRIVER` passes three ground-level MRTs, air temperature, humidity, pressure and pedestrian-height wind to `CANYON_UTCI`. Four results are stored in `XUTCI_ROAD`, `XUTCI_ROAD_SUN`, `XUTCI_ROAD_SHADE`, `XUTCI_WIND_10M`.

**CBS branches (`TEB_CBS_BRANCH_t`).** Road, garden and road snow exchange with two air reservoirs: canyon (`CAN`) and forcing level (`ATM`). Both branches carry the same quantities, declared as **one record** used twice in `DMT`: `DMT%CAN%…` and `DMT%ATM%…`, as with `TSTATE%TSNOW_ROOF%T`.

| Component | Meaning | CSV columns (`CAN` / `ATM`) |
| --- | --- | --- |
| `PCD_ROAD`, `PCDN_ROAD`, `PRI_ROAD`, `ZZ0H_ROAD` | Road exchange coefficients | `PCD_ROAD_CAN`/`_ATM`, `PCDN_…`, `PRI_…`, `ZZ0H_…` |
| `PAC_ROAD`, `PAC_ROAD_WAT`, `PCH_ROAD` | Road conductances: dry, water, heat | `PAC_ROAD_CAN`/`PAC_ROAD_ATM`, `PAC_ROAD_WAT`/`PAC_ROAD_ATM_WAT`, `PCH_ROAD_CAN`/`PCH_ROAD_ATM` |
| `PH_ROAD`, `PLE_ROAD` | Road fluxes into the branch | `H_ROAD_CAN`/`_ATM`, `LE_ROAD_CAN`/`_ATM` |
| `PCD_GARDEN`, `PCH_GARDEN`, `PCDN_GARDEN`, `PRI_GARDEN`, `ZZ0H_GARDEN`, `PAC_GARDEN` | Garden coefficients and conductances | `PCD_GARDEN_CAN`/`_ATM`, `PCH_…`, `PCDN_…`, `PRI_…`, `ZZ0H_…`, `PAC_GARDEN`/`PAC_GARDEN_ATM` |
| `H_GARDEN`, `LE_GARDEN` | Garden fluxes into the branch | `H_GARDEN_CAN`/`_ATM`, `LE_GARDEN_CAN`/`_ATM` |
| `PHSN_RD`, `PLESN_RD` | Road snow → branch | Not written |

The record owns its lifecycle: `INIT_CBS_BRANCH` (`NULLIFY`), `ALLOC_CBS_BRANCH` and `DEALLOC_CBS_BRANCH` in `MODD_DIAG_MISC_TEB_n` operate on one instance and are called for `CAN` and `ATM` by `DIAG_MISC_TEB_INIT` / `DIAG_MISC_TEB_ALLOC` / `DIAG_MISC_TEB_DEALLOC`.

Two qualifications:

* `PHSN_RD`/`PLESN_RD` are **persistent**: canyon nodes read them at substep start and `URBAN_SNOW_EVOL` writes at its end, so these are **previous-substep** values.
* In `PROXY_*`, the garden model returns one conductance, stored in `CAN%PAC_GARDEN` (column `PAC_GARDEN`); `ATM%PAC_GARDEN` remains `XUNDEF`. `EXT`/`EXT_NEU` fill both branches through `URBAN_DRAG`.

Six `_ATM` fields remain flat: `PAC_GREENROOF_ATM`, `PCD_GREENROOF_ATM`, `PCDN_GREENROOF_ATM`, `PCH_GREENROOF_ATM`, `PRI_GREENROOF_ATM`, `ZZ0H_GREENROOF_ATM`. Greenroofs have no branches and exchange only with forcing level.

### 5.2 `TOPTS` — TEB options (`TEB_OPTIONS_t`, 29 param + 3 reserved)

The block options include surface switches `LGARDEN` and `LGREENROOF`, model names `CTYPE_GARDEN` and `CTYPE_GREENROOF`, `LGREENROOF_EXT`, `CBEM`, `CTYPE_WIND`, `LSOLAR_PANEL`, `LCBS_SCHEME`, `XTAU_HW_THRESH` and `XTAU_HW_WIDTH`, the three `CEXCH_*` methods and both town stability corrections.

`LCCH_DOE2` is an internal logical option for exterior convection between the roof and the atmosphere and between walls and canyon air. It defaults to `.FALSE.`, which selects the configured roof exchange and the standard wall formula. `.TRUE.` selects DOE-2 for both. The flag is independent of the building energy model selected by `CBEM`. `TEB_OPTIONS_INIT` also initializes `LCANOPY` to `.FALSE.`.

`TOPTS%TZ0_TOWN` and `TOPTS%TZD_TOWN` each hold a `TEB_TOWN_LENGTH_RULE_t`,
exported by `sfc_teb`. The reader converts the
[namelist expressions and aliases](TEB_MSU_variables_description.md#23-urban-aerodynamics)
to a canonical `CFORM` and a numeric `XVALUE`. The interface validates
these fields even when a host constructs the rules directly.

| `CFORM` | `XVALUE` | Application to a column with building height H |
| --- | --- | --- |
| `METRES` | Length in m | Use the specified length. |
| `MULTIPLY_H` | Dimensionless factor | Multiply the factor by H. |
| `DIVIDE_H` | Nonzero dimensionless divisor | Divide H by the divisor. |
| `MAC1998` | Unused | Apply the staggered-array Macdonald scheme. |
| `MAC1998SQ` | Unused | Apply the square-array Macdonald scheme. |

`TEB_COMPUTE_DERIVED` applies the two rules to each column without parsing text.
It stores the neutral lengths in `TPARAMS`. The Macdonald roughness formula
uses its own displacement estimate independently of `TZD_TOWN`. The
`CTYPE_Z0_TOWN_DYNCORR` and `CTYPE_ZD_TOWN_DYNCORR` switches select subsequent
stability corrections independently.

`LROAD_IRRIG` enables prescribed road watering. `LSNOW_CHECK` enables the
trace-snow filter on bare surfaces.

The option reader parses the five thermal roughness selectors into `TEB_Z0H_RULE_t` values at startup. Each rule has a `CFORM` tag. Only `RATIO` uses the numeric `XRATIO` payload. `KANDA07` and `BRUT82` use local flow conditions. `EXTERNAL` obtains a ratio from `EXT`. Thermal lengths are computed within the applicable exchange paths. The exchange algorithm is selected independently.

For an offline continuation, supply the checkpoint through `restart_file`
in `&block_test`. The driver validates the parameter file checksum and builds
the two option containers from that file. Checkpoint formats 4–8 retain their
original layout. The writer preserves the two 16-character town expressions.
Changing an alias in the parameter file changes its checksum, so use the
same file contents for a continuation. The reader consumes the saved scalar
option slots and restores vegetation ratios from the namelist by saved
column ID. Format 5 and later
preserve per-cell `1/L`. Format 4 requires both town stability options to be `'OFF'`.

### 5.3 `TPARAMS` — TEB parameters (`TEB_PARAMS_t`, 42 param + 4 flux)

`TEB_PARAMS_INP_t` holds 31 parameters and four anthropogenic flux inputs.
Its parameters cover building and vegetation fractions, canyon geometry,
FAI, surface albedos and emissivities, nominal roughness lengths, layer
profiles, building use and the traffic UTC offset. `XDT_RES` and `XDT_OFF`
are scalars for the active column. The host supplies `XH_TRAFFIC_MEAN` and
`XH_INDUSTRY`. `TEB_PARAMS_SET_DEFAULTS` sets the traffic and industrial
latent heat fluxes (`XLE_TRAFFIC` and `XLE_INDUSTRY`) to 0 W/m² and the
dimensionless DOE-2 convection multipliers (`XROUGH_DOE_ROOF` and
`XROUGH_DOE_WALL`) to 1.52. The current API and namelists have no inputs
for these four fields.

`TEB_PARAMS_t` adds nine geometric quantities (`XROAD`, `XWALL_O_HOR`,
`XROAD_O_GRND`, `XGARDEN_O_GRND`, `XWALL_O_GRND`, `XWALL_O_BLD` and the
three `XSVF_*` fields) and two neutral town lengths.
`CALL_DRIVER` copies `TPARAMS%XZ0_TOWN_NEUTRAL` and
`TPARAMS%XZD_TOWN_NEUTRAL` into the corresponding `DMT` fields. It starts
the effective `DMT%XZ0_TOWN` and `DMT%XZD_TOWN` at these values and applies
any selected stability corrections. The roof wind calculation and
`URBAN_DRAG` use the same effective lengths.

The offline drivers use `TEB_DEFAULT_FAI` from `src_common/teb_geometry.F90`
for [missing frontal area indices](TEB_MSU_variables_description.md#24-cbs-and-canopy-wind).
A coupled host still supplies all eight directions per cell in `teb_fai`.
`TEB_FILL_PARAMS` copies these values into `TPARAMS%XFAI`.

`TEB_FILL_PARAMS` copies the integer `teb_utc_hour` from `teb_interface` into `TPARAMS%NUTC_HOUR(K)` for each active column. The API and `&tebparams` accept one offset per block. The offline default is +3 hours. `H_TRAFFIC_NOW` uses this offset with `TPARAMS%XH_TRAFFIC_MEAN` to evaluate the local traffic cycle. The forcing and model clock stay in UTC.

`XZ0_ROAD`, `XZ0_ROOF` and `XZ0_SNOW` hold the nominal momentum roughness lengths from `urb_z0_rd`, `urb_z0_rf` and `urb_z0_snow`. `URBAN_DRAG` computes the [local road roughness](TEB_MSU_variables_description.md#23-urban-aerodynamics) as `ZZ0_ROAD = MIN(TPARAMS%XZ0_ROAD, 0.1*PZ_LOWCAN)`. Both road exchange paths use this value. The input remains unchanged. `URBAN_SNOW_EVOL` uses the same `XZ0_SNOW` for snow on the road and roof.

Offline checkpoint format 8 stores the full thickness arrays in block order. Formats 4–7 contain a shared thickness vector for each surface, expanded over all cells on read. Finish runs with the original executable when an old namelist needs [migration](TEB_MSU_variables_description.md#21-input-rules).

Formats 7 and 8 store all three roughness arrays in block order. Formats 4–6 restore them from the matching parameter file using the saved column IDs. Formats 6–8 store the complete heat capacity and conductivity profiles. Formats 4 and 5 restore the saved material scalars uniformly across layers.

### 5.4 `TSTATE` — TEB state (`TEB_t`, 10 state + 1 reserved)

Surface prognostics: `XT_ROOF/ROAD/WALL_A/WALL_B`, `XT_CANYON`, `XQ_CANYON`, `XWS_ROOF/ROAD`, snow (`TSNOW_ROOF/ROAD` with `WSNOW`, `T`, `RHO`, `ALB`, `EMIS`, `TS`, `SCHEME`). `TEB_GARDEN` sets `TSNOW_*%SCHEME` from `HSNOW_ROOF/HSNOW_ROAD` (previously the wrapper did this).

### 5.5 `BOPTS` — BEM options (`BEM_OPTIONS_t`, 6 param)

`CCOOL_COIL` and `CHEAT_COIL` select the coil types. `LBEM_AC` enables air
conditioning. `CNATVENT` selects `NONE`, `AUTO`, `MECH` or `MANU`.
`BEM_OPTIONS_INIT` sets `LSHADE` and the internal autosizing flag `LAUTOSIZE`
to `.FALSE.`. A host can enable
[automatic window shading](TEB_MSU_variables_description.md#22-initial-conditions-and-bem)
with `teb_lshade=.TRUE.` or by setting `BOPTS%LSHADE` directly.

### 5.6 `BPARAMS` — BEM parameters (`BEM_PARAMS_t`, 39 param)

`BEM_PARAMS_INP_t` holds 21 inputs. The host supplies seven of them. These
are the heating and cooling setpoints (`XTHEAT_TARGET`, `XTCOOL_TARGET`),
glazing fraction (`XGR`), infiltration and ventilation rates (`XINF`,
`XV_VENT`), heating capacity (`XCAP_SYS_HEAT`) and rated cooling coefficient
of performance (`XCOP_RAT`).

`BEM_PARAMS_SET_DEFAULTS` supplies the other 14 inputs directly. These
values are common to the current configurations and have no namelist keys
or public API arguments.

| Input | Default | Meaning |
| --- | ---: | --- |
| `XFLOOR_HEIGHT` | 3.0 m | Nominal storey height |
| `XD_FLOOR` | 0.001, 0.0064074074, 0.014814815, 0.044444444, 0.13333333 m | Thicknesses of the five floor and internal mass layers in index order |
| `XHC_FLOOR` | 2 016 000 J/(m³ K) | Volumetric heat capacity of each layer |
| `XTC_FLOOR` | 1.95 W/(m K) | Thermal conductivity of each layer |
| `XQIN` | 5.8 W/m² | Internal gains per unit floor area before occupancy adjustments |
| `XQIN_FRAD` | 0.2 | Radiant fraction of the sensible internal gains |
| `XQIN_FLAT` | 0.2 | Latent fraction of the total internal gains |
| `XU_WIN` | 2.716 W/(m² K) | Window U-factor |
| `XSHGC` | 0.763 | Solar heat gain coefficient without shading |
| `XSHGC_SH` | 0.025 | Solar heat gain coefficient with shading |
| `XF_WATER_COND` | 0 | Evaporative fraction of condenser heat |
| `XF_WASTE_CAN` | 1 | Fraction of atmospheric waste heat released into the canyon |
| `XEFF_HEAT` | 0.9 | Heating efficiency |
| `XHR_TARGET` | 0.5 | Indoor relative humidity target |

The offline driver writes `materials.csv` before the first physics call.
`WRITE_METADATA` allocates a local `BEM_PARAMS_INP_t`, applies the same
defaults once, writes the floor profile for each cell and releases the
object. It needs no initialized physics workspace.

`BEM_PARAMS_t` adds 18 fields. `BEM_MORPHO` computes `XN_FLOOR`,
`XGLAZ_O_BLD`, `XMASS_O_BLD`, `XFLOOR_HW_RATIO` and 14 indoor view factors.
It also sets the opaque wall area per unit footprint in
`TPARAMS%XWALL_O_BLD`. For a building of height `H` in metres, the local
storey height is `MIN(H, MAX(2.5, XFLOOR_HEIGHT))`. The nominal input
remains unchanged. At cold start `TEB_INIT_STATE` uses the same
`XN_FLOOR` to [scale the cooling capacity](TEB_MSU_variables_description.md#22-initial-conditions-and-bem)
for both `DEF` and `BEM`. The waste heat partition is independent of
building fraction, including fractions above 0.9999.

`WINDOW_DATA` reads `XU_WIN` and `XSHGC` directly from `BPARAMS`. It
initializes `XALB_WIN`, `XABS_WIN`, `XTRAN_WIN` and `XUGG_WIN` in `BSTATE`.
Window albedo can change during the solar calculation when shades are used.

### 5.7 `BSTATE` — BEM state (`BEM_t`, 8 state + 8 work + 2 reserved)

The column state includes `XT_FLOOR`, `XT_MASS`, `XTI_BLD`, `XQI_BLD`, `XT_WIN1/2` and the history flags `LSHAD_DAY` and `LNATVENT_NIGHT`. The workspace also carries the two HVAC ratings `XCAP_SYS_RAT` and `XM_SYS_RAT`, window optics, accumulator `XAUX_MAX` and dew point `XT_ADP`. `XSHADE` and `XNATVENT` are reserved SURFEX I/O mirrors.

### 5.8 `TPN` — solar panels (`TEB_PANEL_t`, 4 param + 1 state)

`TEB_FILL_PARAMS` sets `XEMIS_PANEL`, `XALB_PANEL`, `XEFF_PANEL`, `XFRAC_PANEL` (moved from `CALL_DRIVER`, P-C4); physics (`SOLAR_PANEL`) sets state (production, temperature).

### 5.9 `TIR` — road irrigation (`TEB_IRRIG_t`, 5 param + 13 reserved)

`TEB_FILL_PARAMS` loads `XRD_START/END_MONTH`, `XRD_START/END_HOUR` and `XRD_24H_IRRIG` for each active column. The block-wide switch is `TOPTS%LROAD_IRRIG`.


---

### 5.10 `FORC` — substep forcing (`TEB_FORCING_t`, 22 work)

`TEB_FILL_FORCING` fills this container for each active column. The physics and output routines read it.

| Group | Fields | Source |
| --- | --- | --- |
| Time | `TTIME` | UTC date and seconds since midnight from `teb_interface` |
| Raw | `XU`, `XV`, `XTA`, `XQA`, `XPS`, `XZS`, `XRAIN`, `XSNOW`, `XLW`, `XDIR_SW`, `XSCA_SW`, `XZREF`, `XUREF`, `XCO2` | `teb_interface` arguments, `KSTART:KEND` window |
| Derived | `XPA`, `XEXNS`, `XEXNA`, `XRHOA`, `XTSUN`, `XZENITH`, `XAZIM` | `TEB_FILL_FORCING` |

`XU` and `XV` are the eastward and northward wind components in m/s.
`CALL_DRIVER` computes the speed and direction from this pair. It keeps the
direction local and stores the effective speed in `DMT%XWIND_FORC`.
Hosts continue to pass only the two components through `teb_interface`.

Code that accessed the former `FORC%XVMOD` field directly can recover the
input speed from `XU` and `XV`. The effective speed is available only after
`CALL_DRIVER` has calculated it for the current column. In both trees,
direct callers of `WIND_CALCULATION_WANG` now pass a single scalar `PDIR`
in place of `PU, PV`. Use the meteorological direction in degrees or
`XUNDEF` for [calm air](schemes/TEB_MSU_wind.md#1-wind-used-by-the-physics).

The building occupancy calendar uses `TTIME%TDATE` and local solar time `XTSUN`.
In `src_dev`, `TEB_GARDEN` passes `FORC%TTIME` to `TEB` as a single
`DATE_TIME` argument. `TEB_IRRIG` uses that end-of-step timestamp, `XTSUN`
and the separate integration step `dt` to determine the
[road watering interval](TEB_MSU_variables_description.md#26-solar-panels-and-road-watering).
No previous solar time is stored. The host interface is unchanged.

* `XDIR_SW`/`XSCA_SW` are **after** horizon correction (`ZCOEF`) and circumsolar partitioning (`CIRCUMSOLAR_RAD`): physics inputs, not raw host `swdir_s`/`swdifd_s`.
* `XQA` is **specific** humidity in kg/kg (host `qv`, physics `PQA`), distinct from offline-reader `MODD_FORC_ATM%XQA` in kg/m³.
* Offline does not set `XZS` (`XUNDEF`): fallback pressure `101325·(1−0.0065·XZS/288.15)^5.31` retains historical behavior.
* The host does not set `XCO2`; it remains zero.
* Formulas, operation order and `XUNDEF` substitutions are copied verbatim from the previous `CALL_DRIVER` block, including computing forcing density/pressure before substituting fallback pressure.

**Offline heights `XZREF`/`XUREF`.** `OL_TIME_INTERP_ATM` computes atmospheric density using `MODD_FORC_ATM`'s `XZREF`; offline converts absolute humidity with it (`qv = XQA/XRHOA`, `rho = XRHOA`). The shared offline host therefore sets both heights from `hlev_teb` immediately after `OL_ALLOC_ATM`, before the first interpolation. Shared `CALL_DRIVER` does not use `MODD_FORC_ATM` or `MODI_OL_*`; physics receives heights through `FORC`. For CSV, original cell index is passed separately as `KHOST_CELL`, with data read from work position 1. Output cadence uses the zero-based model-step number shared by all blocks; empty filter lists create no CSV.


---

### 5.11 `EXT` — external surfaces (`TEB_EXT_SURF_t`, 20 work)

`TEB_FILL_EXT` loads the host surface inputs for each active column. It stores `XUNDEF` in each external ratio field whose selector is fixed. `TEB_GARDEN` resolves each ratio once and supplies it to the proxy balance or the external exchange diagnostics, including both garden paths under CBS.

| Group | Fields | Source |
| --- | --- | --- |
| Greenroof | `XZ0_GR`, `XALB_GR`, `XEMIS_GR`, `XTSRAD_GR`, `XQV_GR`, `XH_GR`, `XLE_GR`, `XEVAP_GR`, `XRUNOFF_GR` | `teb_z0_gr` … `teb_runoff_gr` |
| Garden | `XZ0_GD`, `XALB_GD`, `XEMIS_GD`, `XTSRAD_GD`, `XQV_GD`, `XH_GD`, `XLE_GD`, `XEVAP_GD`, `XRUNOFF_GD` | `teb_z0_gd` … `teb_runoff_gd` |
| External ratios | `XZ0_O_Z0H_GD`, `XZ0_O_Z0H_GR` | `teb_z0_o_z0h_gd`, `teb_z0_o_z0h_gr` |

* Direction is **host → TEB**: an external garden/roof model computes these quantities (`PCD_GARDEN`/`PCD_GREENROOF` offline emulators), and TEB inserts them into the town budget. Garden `CH`/`CD` travel the other way (TEB → host) and remain flat `ZCH_GD`/`ZCD_GD` dummies (`PCH_GD`/`PCD_GD` in `TEB_GARDEN`).
* `XTSRAD_*` is surface radiative temperature (host `teb_ts_*`), `XQV_*` surface specific humidity (host `teb_qs_*`).
* The host supplies both runoff values (`XRUNOFF_GR`/`XRUNOFF_GD`) accumulated over the step in kg/m². `TEB_FILL_EXT` divides by `PDT`, the same `/dt` previously applied in `CALL_DRIVER`, so the container holds rates in kg/m²/s.


---

## 6. Call-chain signatures

| Procedure | File | Arguments |
| --- | --- | --- |
| `teb_interface` | `src_api/sfc_teb.F90` | **191** (140 required + 44 OPTIONAL OUT + 6 OPTIONAL IN + 1 OPTIONAL INOUT). The two ratio arrays are conditional on `EXTERNAL`. `teb_inv_l_town_prev` is conditional on `ZIL2008`. |
| `CALL_DRIVER` | `src_driver/call_driver.F90` | **24** = 10 transient + 2 host-export + 1 host-state + 11 containers |
| `TEB_GARDEN` | `src_teb/teb_garden.F90` | **27** = 2 indices + 11 containers + 5 flags/strings + 4 coupling coefficients + 1 `KSW` + 2 (`PH_TRAFFIC`, `PTSTEP`) + 2 conductances (`PCH_GD`, `PCD_GD`) |

`CALL_DRIVER` belongs to `MODI_CALL_DRIVER`, with signatures checked by the compiler on every call. Its eleven container arguments are `DMT, TOPTS, TPARAMS, BOPTS, BPARAMS, TSTATE, BSTATE, TPN, TIR, FORC, EXT`. The ten transient arguments carry the step number, integration step, the integer hour, minute and second for traffic, the cell and block indices, the coordinates and the urban fraction. The two host exports are garden conductances `ZCH_GD` (OUT) and `ZCD_GD` (INOUT). `PINV_L_TOWN_PREV` passes the active column's `1/L` history.

Five `TEB_GARDEN` flags/strings (`OGREENROOF_EXT`, `HIMPLICIT_WIND`, `PBEM_AC`, `HSNOW_ROOF`, `HSNOW_ROAD`) are call options/parameters not moved into containers; `CALL_DRIVER` passes them as actual arguments. `KSW` (spectral-band count) remains an argument, bounding the loop over the single `PDIR_SW`/`PSCA_SW` band.

---

## 7. Rules and checks

| Bench | Check |
| --- | --- |
| `python_tests/check_diag_container.py` | Four matching lists (`DMT`, `NULLIFY`, `ALLOCATE`, `DEALLOCATE`) of 247 fields, including `TEB_CBS_BRANCH_t` components for both instances (`CAN`, `ATM`) |
| `python_tests/check_diag_producers.py` | Producer for each flat/two-level `DMT` field (`CAN%…`/`ATM%…`): direct assignment or `INTENT(OUT/INOUT)` dummy (legacy `!OUT`); `= XUNDEF` is not a producer; `XIRRIG_GARDEN` is `reserved` |
| `python_tests/container_fields_inventory.py` | Classifies 217 fields across ten containers. Checks the parameter type hierarchy and the fields declared in each parent and extension. The CSV columns `type` and `declared_in` identify the full container type and the declaring type. `--strict` rejects unused fields outside the reserved category. `--enforce-param` checks assignments by declaring type, including defaults and the outputs of `URB_AERO_PARAMS` and `COPY_MATERIAL_PROFILE`. It also requires a writer for each `TPARAMS` and `BPARAMS` field. |
| `python_tests/call_signature_inventory.py` | `CALL_DRIVER` signature classes `transient`/`container`/`host-export`/`host-state`/`deferred`/`violation` (`--strict --expect 24`) |
| `python_tests/container_ab_compare.py` | Two binaries on `tests/CAPITOUL`: bitwise field-by-field CSV comparison, header, row count and SHA-256 |
| `python_tests/container_ab_matrix.py` | Same across configurations; `--set`: `base` — 13 namelist configurations (BEM, garden/roof modes, panels, CBS); `ext` — 13 container-coverage configurations (3/50 m forcing heights, roof `EXT_NEU`, both external surfaces, CBS at `urb_h_bld` 10/40 and `urb_h2w` 0.1/0.3/0.5/0.75, external garden + CBS); `opt` — 3; `all` — 29. Physics compared by column name, `RUNOFF_*` and `EMU_*` against separate candidate files; summaries `summary_matrix.csv` / `summary_matrix_<set>.csv` |
| `python_tests/bem_option_sensitivity.py` | BEM option sensitivity and A/B. Each option uses two namelists (off/on) and four runs (ref/new × off/on). Checks bitwise candidate/reference equality for the same namelist and a material off/on response in observed columns (`max_rel > 1e-6`, excluding 1 ulp artifacts). Covers shading (`teb_lshade`), air conditioning (`teb_lbem_ac`) and ventilation (`teb_ctype_natvent` set to `AUTO` or `MECH`). Writes `bem_sensitivity/summary_bem_sensitivity.csv`. |

```powershell
python python_tests/check_diag_container.py
python python_tests/check_diag_producers.py
python -B python_tests/container_fields_inventory.py --strict --enforce-param `
    --out-root W:/Work_TEB/TEB-Ru/container-inventory
python -B python_tests/call_signature_inventory.py --strict --expect 24 `
    --out-root W:/Work_TEB/TEB-Ru/container-inventory
python python_tests/container_ab_compare.py --ref-exe build/TEB_offline_dev_ref.exe `
    --new-exe build/TEB_offline_dev.exe
python python_tests/container_ab_matrix.py                  # --set base (default)
python python_tests/container_ab_matrix.py --set ext        # container coverage
python python_tests/container_ab_matrix.py --set all        # base + ext + opt
python python_tests/bem_option_sensitivity.py      # BEM options: A/B + sensitivity
```

All three A/B benches use the shared CAPITOUL `&tebopts` and `&tebparams`
file by default. When a historical reference binary requires a different
format, pass the parameter file from its own revision with
`--ref-param-nml PATH`. The matrix and BEM benches use that file as the
reference template for their scenario overrides. The candidate defaults
to the current CAPITOUL template.

**Why `ext` is needed.** The base matrix varies only the namelist on one geometry and forcing: `hlev_teb = 28`, `urb_h_bld = 20`, `urb_h2w = 1.38158`. The latter gives `τ = 0.5·(1 + tanh((H/W − 0.5)/0.25)) = 0.999`: both `baseline` and `cbs_on` are at the canyon end of relaxation, leaving the transition and `τ ≈ 0` untested. `ext` adds:

* Forcing heights 3 and 50 m: `ZREF·G` in `XRHOA`/`XPA`/`XEXNA`, the `DMT%XWIND_TOP` profile, neutral emulator coefficients and the `XZREF`/`XUREF` bridge, including both external surfaces.
* Greenroof `EXT_NEU` and `combined_ext`: both external surfaces in one step, together with panels and CBS (base `combined` uses internal proxies).
* `urb_h2w` = 0.1 / 0.3 / 0.5 / 0.75 (`τ` = 0.04 / 0.17 / 0.50 / 0.88) and `urb_h_bld` = 10 / 40 m. The rules `teb_ctype_z0_town='0.1H'` and `teb_ctype_zd_town='H/3'` scale with height to keep aerodynamics consistent.

**BEM options.** `bem_option_sensitivity.py` checks A/B identity for each
off/on pair and a material response (`max_rel > 1e-6`). It sets
`teb_lshade=.FALSE.` explicitly for the air-conditioning and ventilation
cases so that both binaries use the same shading setting across revisions.

The reference case `tests/CAPITOUL` supplies 18 000 forcing records and
produces 17 999 output rows. For bitwise regression checks across revisions,
set any [changed defaults](TEB_MSU_variables_description.md#21-input-rules)
explicitly so the two binaries use the same physical settings.

---

## 8. Changes over the last three days

Before these changes, the chain ended in `TEB_GARDEN_STRUCT`, which assembled flat arguments into containers and copied fields back to output dummies after `TEB_GARDEN`. Three days of deduplication removed the wrapper entirely:

| Step | Result |
| --- | --- |
| P-C4 / Step 1 | Panel/irrigation inputs moved to `TEB_FILL_PARAMS` |
| P-C2b / P-C3 / Step 2a-2b | State accessed through `TSTATE`/`BSTATE` (`TEB_BIND_STATE`/`TEB_UNBIND_STATE`) |
| Step 2c | Garden/roof diagnostics, exchange and town aggregates moved to `DMT` |
| Step E | ~33 wrapper-internal arguments became locals |
| Step E2 | Wrapper copy-out arguments (29 flux + 47 absorption/BEM-HVAC + 15 state/parameter) moved to `DMT`/`BSTATE`/`BPARAMS` |
| Step F | Snow branch (`PHSN_RD_*`, `PLESN_RD_*`) moved to `DMT`; `HSNOW_*` to `T%TSNOW_*%SCHEME`; `XUNDEF` initialization to `TEB_GARDEN` |
| Step G | `CALL_DRIVER` calls `TEB_GARDEN` directly; `TEB_GARDEN_STRUCT` and `modi_teb_garden_struct.f90` removed; `Makefile` cleaned |

Final counts: `TEB_GARDEN_STRUCT` had 411 → 326 → 304 → 83 → 68 arguments and was then removed; `TEB_GARDEN` has **29** (formerly 46/65); `CALL_DRIVER` **27** dummy arguments (formerly 44/57; 11 containers); `teb_interface` had **154** at the deduplication stage (current signature in §6). `DMT` grew to **208** fields, then **205** after removal of unproduced `XSOBS`/`XTHBS`/`XALB_TH` (see [N3 fix](https://github.com/mkolennikova/TEB-MSU/commit/d0c92f2f253e0d901f4473eb55f42f0df954f25e)), and **207** after CBS branches were consolidated into `TEB_CBS_BRANCH_t`. All deduplication is bitwise identical to reference: full A/B (18 000 steps) `IDENTICAL`, CSV SHA-256 `30499e1f…`.

| Step | Result |
| --- | --- |
| Step H1 | Substep forcing moved to `FORC` (`TEB_FORCING_t`, 22 fields): `TEB_FILL_FORCING` in `TEB_HOST`, `CALL_DRIVER` 57 → 44 (19 flat dummies → `FORC`) |
| Step H2 | `TEB_GARDEN` receives `FORC` (65 → 46); dead `PSW_BANDS` removed |
| Step H3 | `teb_log` reads `FORC%XPS`/`XZENITH`/`XAZIM`; `MODD_FORC_ATM` stays host-only (`XZREF`/`XUREF` bridge) |
| Step H4 | External garden/roof inputs moved to `EXT` (`TEB_EXT_SURF_t`, 18 fields): `TEB_FILL_EXT` in `TEB_HOST`, `CALL_DRIVER` 44 → 27, `TEB_GARDEN` 46 → 29; `CH`/`CD` remain flat (TEB → host) |
