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
* The public step takes time, location and atmospheric inputs in the read-only block `TFORC`. Within the library, `FORC` carries the block timestamp and the active cell's coordinates and forcing height. Step number, step duration, indices, urban fraction and the two garden conductances remain separate arguments of `CALL_DRIVER`.
* Procedures have module interfaces checked by the compiler at every call.

---

## 2. Eleven containers

| Name | Type | File | Fields | Role |
| --- | --- | --- | --- | --- |
| `DMT` | `DIAG_MISC_TEB_t` | `src_struct/modd_diag_misc_tebn.F90` | 247 | Effective wind speed, fluxes, absorption, town aggregates, snow, garden/roof, road/roof MRT, canyon UTCI and two interstep inputs (§3) |
| `TOPTS` | `TEB_OPTIONS_t` | `src_struct/modd_teb_optionn.F90` | 32 param + 3 reserved | Layer counts, TEB schemes and flags, read-only in physics |
| `TPARAMS` | `TEB_PARAMS_t` | `src_struct/modd_teb_paramsn.F90` | 56 param + 4 flux | Geometry, surface properties, materials, panel cover, watering, anthropogenic fluxes and the traffic UTC offset |
| `TSTATE` | `TEB_t` | `src_struct/modd_tebn.F90` | 10 state + 1 reserved | TEB prognostic state: roof, road, walls, canyon, snow |
| `BOPTS` | `BEM_OPTIONS_t` | `src_struct/modd_bem_optionn.F90` | 6 param | BEM options for HVAC, ventilation and window shading, read-only in physics |
| `BPARAMS` | `BEM_PARAMS_t` | `src_struct/modd_bem_paramsn.F90` | 43 param | Building geometry, HVAC, windows and cold-start inputs |
| `BSTATE` | `BEM_t` | `src_struct/modd_bemn.F90` | 8 state + 8 work + 2 reserved | BEM state: floor/mass temperatures, windows, HVAC accumulators |
| `TPN` | `TEB_PANEL_t` | `src_struct/modd_teb_paneln.F90` | 4 param + 1 state | Panel properties and daily thermal production |
| `TIR` | `TEB_IRRIG_t` | `src_struct/modd_teb_irrign.F90` | 5 param + 13 reserved | Road watering schedule and amount |
| `FORC` | `TEB_FORCING_t` | `src_struct/modd_teb_forcingn.F90` | 24 work | UTC timestamp, forcing and coordinates inherited from the host input type, plus eight workspace fields |
| `EXT` | `TEB_EXT_SURF_t` | `src_struct/modd_teb_ext_surfn.F90` | 20 work | Host-computed external garden/greenroof state and fluxes: momentum roughness, external ratios, albedo, emissivity, temperature, humidity, fluxes, evaporation, runoff |

The eleven containers used by physics hold **487 fields**. The host keeps
`LOGOPTS` (`TEB_LOG_OPTIONS_t`) separately for [CSV initialization](#3-container-layer-teb_host-module).
Its three components are outside the physics inventory. The 247 fields in `DMT` are checked by `python_tests/check_diag_container.py`. The other 240 fields are classified by `python_tests/container_fields_inventory.py` as `param`, `flux`, `state`, `work` or `reserved`.

The offline host stores three input types at block size. The physics workspace
uses Fortran `EXTENDS` to add the quantities derived for one active cell.
An inherited component counts once in the full type.

| Physics argument | Full type | Input parent | Inherited fields | Additional fields | Total |
| --- | --- | --- | ---: | ---: | ---: |
| `TPARAMS` | `TEB_PARAMS_t` | `TEB_PARAMS_INP_t` | 49 | 11 | 60 |
| `BPARAMS` | `BEM_PARAMS_t` | `BEM_PARAMS_INP_t` | 25 | 18 | 43 |
| `FORC` | `TEB_FORCING_t` | `TEB_FORCING_INP_t` | 16 | 8 | 24 |

Inside physics, `TPARAMS%XBLD` and `TPARAMS%TEB_PARAMS_INP_t%XBLD` refer to
the same building fraction. The extension adds `TPARAMS%XROAD`, calculated
for the same cell. Inside `sfc_teb` the full workspace objects have local
names `TCOL` and `BCOL` to distinguish them from the host's input arguments.

---

## 3. Container layer: TEB_HOST module

`TEB_HOST` sizes work arrays from the four material dimensions in `TOPTS`.
It recreates work containers when dimensions change between calls. The
host retains prognostic state and loads it before each column calculation.
The floor and internal mass share a fixed count of five.

**Public input blocks.** The first five arguments of `teb_interface` are
`topts, bopts, tparams, bparams, tforc`, all required with `INTENT(IN)`.
The host fills the [forcing block](#510-forc--substep-forcing-teb_forcing_t-24-work)
on each substep. It always has `nvec` rows, even with a shared parameter
template. Share the options across blocks. Supply both parameter objects
with the same number of rows `nparams`. Use `nparams=nvec` for a full
block in forcing and state order, or `nparams=1` for a template shared by
all cells. Optional `tmaps` always follows the full host grid.
The configuration readers below allocate and fill the parameter objects. For
manual setup, given `nvec` and initialized `topts`, allocate the inputs
before time integration.

```fortran
USE sfc_teb, ONLY: TEB_PARAMS_INP_t, BEM_PARAMS_INP_t, &
                   ALLOC_TEB_PARAMS_INP, ALLOC_BEM_PARAMS_INP
TYPE(TEB_PARAMS_INP_t) :: tparams
TYPE(BEM_PARAMS_INP_t) :: bparams

CALL ALLOC_TEB_PARAMS_INP(tparams, nvec, topts%NROOF_LAYER, &
                          topts%NROAD_LAYER, topts%NWALL_LAYER)
CALL ALLOC_BEM_PARAMS_INP(bparams, nvec, topts%NFLOOR_LAYER)
! Example assignments for a uniform roof. Fill the other host inputs too.
tparams%XZ0_ROOF(:)   = 0.15
tparams%XHC_ROOF(:,:) = 1580000.
tparams%XTC_ROOF(:,:) = 1.15
```

`KNVEC` in the allocators sets `nparams`. For a template replace `nvec`
by `1` in both allocation calls. The step still takes the full host
length `nvec`. Use positive counts and one-based arrays. All real inputs
use `teb_real_kind`. The optional last argument of `ALLOC_BEM_PARAMS_INP`
is `KFLOOR_LAYER`, which defaults to five and must equal five.

| Component | Shape | Contents |
| --- | --- | --- |
| `TPARAMS%XFAI` | `(nparams,8)` | Eight frontal area indices per cell, in [direction order](TEB_MSU_variables_description.md#24-cbs-and-canopy-wind) |
| `XHC_*`, `XTC_*`, `XD_*` | `(nparams,nlayer)` | Heat capacity, conductivity and thickness for `ROOF`, `ROAD` and `WALL` in `TPARAMS` and `FLOOR` in `BPARAMS` |
| `TPARAMS%XPROXY_PHU_GDN`, `TPARAMS%XPROXY_PHU_GRF` | scalar | Garden and green roof relative humidity shared by the block |
| All other parameter fields | `(nparams)` | One value per input row, including the integer `TPARAMS%NUTC_HOUR` |

**Migrating a coupled caller.** Replace the individual parameter arguments
with these two input objects and rebuild the caller and library together.
There is no adapter for the previous signature. The
[field mapping](TEB_MSU_variables_description.md#12-tebparams) gives
the names and units. In particular, supply emissivity in `XEMIS_*`,
using `1 - longwave albedo` when starting from `urb_alb_*_th`.
Supply complete material arrays in place of `material_profiles`
(`TEB_MATERIAL_PROFILES_t`), flat property arguments and optional `urb_d_*`
vectors. A common roof profile can be assigned with
`tparams%XD_ROOF(:,:) = SPREAD(depths, 1, nparams)`. For a mapped
profile, fill the entire input row with `-1`. All profile arrays keep
their full second dimension.

Remove `teb_nroof_layer`, `teb_nroad_layer`, `teb_nwall_layer` and
`teb_nfloor_layer` from `teb_interface` calls. Set the corresponding
`TOPTS%N*_LAYER` fields before allocating inputs and state. Remove
`KTEB_LOG_BLOCK` and `KTEB_LOG_POINT` and initialize CSV output once.
Move `teb_fr_panel` and the five `teb_rd_irrig_*` arguments to `TPARAMS`.
The [mapping table](TEB_MSU_variables_description.md#12-tebparams) lists
the six destinations. Keep the time, meteorology, external vegetation,
state and diagnostic arguments. In particular, the host supplies the
four [indoor and HVAC state arrays](#56-bparams--bem-parameters-bem_params_t-43-param)
with `INTENT(INOUT)`. The `src_ctrl` step interface is unchanged.

**Shared configuration.** In `src_dev`, use the public `sfc_teb` module at
startup to read both model groups. The caller owns the returned options
and parameter blocks. For example, a three-cell host can read a file with
scalar defaults, common profiles and overrides for individual cells.

```fortran
USE sfc_teb, ONLY: TEB_OPTIONS_t, BEM_OPTIONS_t, TEB_LOG_OPTIONS_t, &
                   TEB_PARAMS_INP_t, BEM_PARAMS_INP_t, teb_read_config
IMPLICIT NONE
INTEGER, PARAMETER :: nvec = 3
TYPE(TEB_OPTIONS_t) :: topts
TYPE(BEM_OPTIONS_t) :: bopts
TYPE(TEB_PARAMS_INP_t) :: tparams
TYPE(BEM_PARAMS_INP_t) :: bparams
TYPE(TEB_LOG_OPTIONS_t) :: logopts

CALL teb_read_config('parameters.nml', nvec, topts, bopts, tparams, bparams, logopts)
! The host also supplies TFORC at each step.
```

For in-memory text, call
`teb_parse_config(text, nvec, topts, bopts, tparams, bparams, source, logopts)`.
The optional `source` labels diagnostics and defaults to `<TEB config text>`.
Use `logopts=logopts` to request CSV options without a label. An invalid
configuration stops the run. For assignment errors the diagnostic names
the file or label, input line, group and key, with the cell or profile
index where applicable.

* Supply optional `&tebopts` and required `&tebparams` in either order.
  An empty `&tebparams /` requests all applicable defaults. Nonstandard
  material layer counts still require explicit thicknesses.
* The positive `nvec` argument sets the input grid. The library leaves
  `&teboffline` controls to the driver. A read with `nvec=1` produces
  a template that can be reused across blocks of different lengths.
* Both routines initialize physical constants before checking geometry
  and replace previous allocations, even if the block or layer counts
  change. They leave state initialization, external surface data and
  opening output files to the host.

For options alone, `teb_read_options(path, topts, bopts, logopts)` and
`teb_parse_options(text, topts, bopts, source, logopts)` still work without
`&tebparams`. All four readers validate the CSV selectors even when the
optional `logopts` output is omitted. An empty or omitted `&tebopts` group
keeps the defaults from `TEB_OPTIONS_INIT` and `BEM_OPTIONS_INIT`.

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
fills the physics and CSV options and resolves rules that depend on surface
switches and model names. Invalid physics options terminate with a
diagnostic identifying the input.

Both offline drivers use `read_offline_options` for the five
[`&teboffline` keys](TEB_MSU_variables_description.md#14-teboffline).
The public option readers process `&tebopts` independently of driver
settings. In `src_dev`, `BLOCK_CONFIG` supplies the offline block length
and timestep. The host reads the layer counts from `TOPTS` when allocating
arrays for `&tebparams`.

`teb_interface` takes both option containers with `INTENT(IN)`. Coupled
callers using scalar option arguments must adopt this signature and recompile.
Hosts that set the former `CTYPE_Z0_TOWN` or `CTYPE_ZD_TOWN` fields directly
must use the [parsed town rules](#52-topts--teb-options-teb_options_t-32-param--3-reserved)
or initialize the options with one of the public readers.

**Host maps.** In `src_dev`, `USE sfc_teb, ONLY: TEB_MAPS_t` imports the
[host map container](../src_dev/src_api/teb_maps.F90). The final optional
argument `tmaps` of `teb_interface` supplies local spatial fields for the
[requested keys](TEB_MSU_variables_description.md#21-input-rules).
The reader needs only the configuration. For example, an `&tebparams`
group with `urb_h_bld=-1, teb_fai=-1` can be read once for a common
template. A host with `height(nvec)` and `fai(nvec,8)` can then prepare
one block as follows.

```fortran
USE sfc_teb, ONLY: TEB_MAPS_t
! In the host declaration section
TYPE(TEB_MAPS_t) :: maps
INTEGER :: ih, ifai

! Register once with the layer counts used to read the inputs.
CALL maps%INIT(topts)
CALL maps%REGISTER('urb_h_bld', 1, ih)
CALL maps%REGISTER('teb_fai', 8, ifai)
CALL maps%ALLOCATE_DATA(nvec)
maps%XDATA(:,ih)          = height
maps%XDATA(:,ifai:ifai+7) = fai
! Include tmaps=maps in each teb_interface call for this block.
! Release when the host no longer needs these maps.
CALL maps%FINALIZE()
```

* `INIT` clears previous storage and records the material dimensions.
  `REGISTER` takes a case-insensitive key without subscripts, a column
  count and the returned one-based first column. Columns are contiguous
  in registration order. Use one column per cell value. A profile accepts
  one column for an isotropic or uniform value, or its complete width.
  Unknown, excluded, duplicate and conflicting registrations fail at setup.
  Register only one longwave representation per surface.
* `NSTART(:)` and `NCOUNT(:)` hold the first column and width in field
  order, both zero for an absent map. Treat these tables and `NCOLS` as
  read-only. `ALLOCATE_DATA(nvec)` closes registration and fills
  `XDATA(nvec,NCOLS)` with `teb_undef`. Repeating it resizes and clears
  the data while preserving the layout. Use `INIT` to change the layout
  or material dimensions. `FINALIZE` releases the host's map storage.
* Fill rows in the current order of host state and forcing, including
  positions outside the urban mask. Only requested active values are read.
  A host can reuse the layout and replace local data between blocks.
  In an MPI host, recreate the same registration order on each rank and
  fill local rows there. The library performs no communication and keeps
  no references to the host arrays. Restore the inputs and maps in the
  host when resuming. The offline driver omits `tmaps` and its checkpoint
  format is unchanged.

**Physical parameter input.** The `src_dev` library and offline host share
[`TEB_PARAMS_IO`](../src_dev/src_api/teb_params_io.F90). `TEB_SCAN_PARAMS`
checks the required group before allocation. `TEB_PARAMS_FROM_ITEMS` fills
freshly allocated blocks and uses both groups' source locations for
cross-checks. The host can therefore allocate input and state together
without a second parameter block. The control driver retains its own
single-cell setup.

In `src_dev`, `TEB_INPUT_FIELDS` binds each of the 59 active `&tebparams`
keys to its destination once. Its generic `FIELD` calls visit every key in
the same order when reading independent values, applying profiles,
inspecting the layout and resolving requests. The first pass includes the three temporary thermal
albedos. The second pass uses the geometric FAI where the file leaves a
cell unspecified. A key keeps its index when the input order, block size,
active schemes or layer counts change. Indices are local to a library
version. The 74 input components also include values with no namelist key,
and two alternative longwave inputs can refer to one surface property.

For inspection, `USE TEB_PARAMS_IO, ONLY: TEB_INPUT_INFO` and call
`TEB_INPUT_INFO(topts, keys, forms, widths)` with initialized layer counts.
The routine allocates three one-dimensional results in traversal order.
`keys` and `forms` have character lengths 32 and 12. The forms `scalar`,
`integer` and `cell` identify a shared real, a shared integer and a real
per cell. Their integer `widths` are one. The forms `layer` and `direction`
use the corresponding material layer count and eight FAI sectors.
The optional fifth result `links` is an allocatable integer vector.
Zero excludes a key from registration. Other entries identify the same
key or its conflicting longwave alternative. Inspection uses temporary
one-cell inputs and leaves the host blocks and physics workspace untouched.
Registration resolves names during setup. The time step uses the field
indices without looking up names or allocating a block of parameters.

The shared `get_parameter` in `TEB_NAMELIST_IO` expands real scalars or
checks each `(:)` list against the input size. In `src_dev`, independent
defaults and assignments precede checks on geometry, building inputs and
watering. The reader resolves thermal albedo and emissivity, preserves
[external vegetation requests](#53-tparams--teb-parameters-teb_params_t-56-param--4-flux)
and fills omitted indoor temperatures from local cooling targets.
It derives the default FAI from each cell's geometry, applies common
profiles before cell overrides and checks neutral town lengths with the
resulting FAI. With mapped geometry, the reader leaves an omitted FAI
at `teb_undef` until the geometry is available. A requested thermal albedo
is stored internally as `1 - (-1)` in `XEMIS_*`, distinct from `-1` for
requested emissivity. The reader and the step use the same conversions.
Map columns always contain physical values in the registered key's units.
Both trees use `read_profile_values` for the
[profile forms](TEB_MSU_variables_description.md#21-input-rules).

**Offline forcing.** Both drivers call `read_forcing_namelist` in
`TEB_NAMELIST_IO`. The shared scanner and scalar readers fill one
`FORCING_NAMELIST` from [`&tebforcing`](TEB_MSU_variables_description.md#13-tebforcing).
The reader records the interval's source line for `forcing_cadence`,
which also needs `dt` from the model options. In `src_dev` the offline
driver copies one longitude, latitude and height to all columns of all
blocks. Hosts calling `teb_interface` directly may supply distinct
`TFORC%XLON`, `TFORC%XLAT` and `TFORC%XZREF` arrays of length `nvec`.

**Thermal roughness inputs.** The library resolves the five
[namelist selectors](TEB_MSU_variables_description.md#23-urban-aerodynamics)
into the rules in `TOPTS` before the first step.

| Namelist key | `TOPTS` field | Default rule | Optional host data for `'EXT'` |
| --- | --- | --- | --- |
| `teb_ctype_z0_o_z0h_rd` | `TZ0H_ROAD` | 200 | — |
| `teb_ctype_z0_o_z0h_rf` | `TZ0H_ROOF` | 200 | — |
| `teb_ctype_z0_o_z0h_town` | `TZ0H_TOWN` | 200 | — |
| `teb_ctype_z0_o_z0h_gdn` | `TZ0H_GARDEN` | `'EXT'` for external surfaces, otherwise 4 | `teb_z0_o_z0h_gd(:)` |
| `teb_ctype_z0_o_z0h_grf` | `TZ0H_GREENROOF` | `'EXT'` for external surfaces, otherwise 4 | `teb_z0_o_z0h_gr(:)` |

For an enabled `EXT` or `EXT_NEU` surface the option reader selects
`'EXT'` by default, including in offline runs. This rule requires the
corresponding `REAL, OPTIONAL, INTENT(IN)` array of length `nvec` on
every call. Each active urban value must be finite and satisfy
`1 <= R < teb_undef`. These dimensionless ratios may vary between cells
and substeps. With a fixed rule, `R` comes from `TOPTS` and the array
can be omitted. The selected [momentum roughness](#53-tparams--teb-parameters-teb_params_t-56-param--4-flux)
and `R` determine `z0h=z0/R` independently of the sources used for other
surface properties.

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
| `TEB_PARAMS_COPY_COLUMN`, `BEM_PARAMS_COPY_COLUMN` | Copy one complete input row from a host block to the parent component of the corresponding workspace object. |
| `TEB_FILL_PANEL_IRRIG(TCOL)` | Copy the panel fraction and five watering inputs from the active column to `TPN` and `TIR`. |
| `TEB_COMPUTE_DERIVED(TOPTS, TPARAMS, BPARAMS, KHOST)` | Derive outdoor geometry and neutral town lengths, check the lengths at `KHOST=[iblock,i]` and call `BEM_MORPHO` for building geometry and indoor view factors. |
| `TEB_FILL_FORCING(TFORC, i)` | Copy the host timestamp and row `i` into the working column, resolve level density and pressure, and prepare solar geometry and radiation. |
| `TEB_FILL_EXT(KSTART, KEND, PDT, …)` | Load garden and greenroof state, fluxes and external ratios into `EXT`. Convert runoff to a rate (`/PDT`). |
| `TEB_BIND_STATE(KSTART, KEND, …)` | Copy host state into the `TSTATE`/`BSTATE` window |
| `TEB_INIT_STATE(KSTART, KEND)` | Cold-start state at the first model step (`ntstep == 0`), called by `teb_interface` before `CALL_DRIVER` |
| `TEB_UNBIND_STATE(KSTART, KEND, …)` | Copy updated state back to the host |
| `TEB_HOST_FINAL` | Release the workspace at run end. |

**Allocation.** `TEB_HOST_ENSURE` calls `ALLOC_TEB_STRUCT` for `TSTATE`, `BSTATE`, `TPN` and `TIR`. Dedicated procedures allocate `TPARAMS`, `BPARAMS`, `DMT`, `FORC` and `EXT`. The layer counts in `TOPTS` determine the workspace array shapes. The floor requires five layers.

**Ownership and defaults.** The two input types contain 72 `ALLOCATABLE`
arrays and two scalar humidities. Ordinary assignment creates an independent
copy. Each public allocator takes the destination with `INTENT(OUT)`,
releases its previous contents and sets the following initial values.

* `ALLOC_TEB_PARAMS_INP` initializes the two temperature offsets to zero
  and the [five-layer depth profiles](TEB_MSU_variables_description.md#29-layer-configuration)
  where applicable. Other depths start at `teb_undef` and must be filled.
  It also supplies defaults for vegetation, panel cover and road watering.
  `TEB_PARAMS_SET_DEFAULTS` sets the four latent flux and convection inputs
  in [§5.3](#53-tparams--teb-parameters-teb_params_t-56-param--4-flux).
* `ALLOC_BEM_PARAMS_INP` initializes the four cold-start inputs and
  calls `BEM_PARAMS_SET_DEFAULTS` for the 14 building
  inputs listed in [§5.6](#56-bparams--bem-parameters-bem_params_t-43-param).

For manual allocation the caller must fill all remaining inputs for
active cells. The configuration readers also apply namelist defaults.
For example, both `XDT_RES` and `XDT_OFF` default to 3 K in the namelist.
To match its roughness defaults set `XZ0_ROAD`, `XZ0_ROOF` and `XZ0_SNOW` to
0.05, 0.15 and 0.001 m, respectively. The two public `*_PARAMS_SET_DEFAULTS`
procedures reset only their listed subsets across the allocated block.
Host overrides persist until the host changes or reallocates the inputs.

Release host storage with `DEALLOC_TEB_PARAMS_INP` and
`DEALLOC_BEM_PARAMS_INP` or by normal Fortran deallocation on scope exit.
The full types belong to `TEB_HOST`. Their allocators request one input row
and allocate the additional pointer fields separately. Whole-object
assignment of a full type would share those pointer targets. Only the
workspace owner releases them, before releasing the parent components.

**Population.** `CHECK_INPUT_SHAPES` checks allocation, lower bounds and
extents for every array, even for an empty window or a fully masked block.
When `tmaps` is present, `CHECK` validates its layout and data dimensions
once per block. For each active urban cell `i`, `teb_interface` then
performs four steps.

1. Select input row `isrc=1` for a shared template and `isrc=i` otherwise.
   `TEB_PARAMS_COPY_COLUMN(TCOL%TEB_PARAMS_INP_t, 1, tparams, isrc)` and the
   corresponding BEM call copy all 74 input fields by value, including
   complete profiles. These public helpers take distinct, already allocated
   objects with matching layer counts and valid destination and source
   indices. They leave other rows untouched and perform no allocation.
   The TEB copy also replaces the two scalar humidities of the destination
   block. Use a common humidity pair for all cells of a given block.
2. `TEB_APPLY_INPUT_MAPS` resolves requested inputs in `TCOL` and `BCOL`
   using row `i` of the local data. With `tmaps` omitted, it still reports
   an active request. It checks completed geometry, BEM and road watering
   values and derives any deferred FAI. Host input objects remain unchanged.
3. `TEB_FILL_EXT` copies the host surface data into `EXT`.
   `RESOLVE_VEG_PROPERTIES` replaces each vegetation `-1` in the working column
   with the selected host value and validates the six properties.
   Both trees check the [azimuth and sensible heat limits](TEB_MSU_variables_description.md#21-input-rules)
   before calling the driver. API errors identify the key, block and cell.
   `CHECK_COLUMN_INPUTS` requires finite, positive, defined roughness lengths,
   FAI, material properties and depths, including the floor. The two
   scalar humidities must be finite and in `(0, 1]`. The
   [building checks](#56-bparams--bem-parameters-bem_params_t-43-param)
   apply to the same cell. `TEB_FILL_PANEL_IRRIG` fills `TPN` and `TIR`.
4. `TEB_COMPUTE_DERIVED` fills the extensions for both `DEF` and `BEM`.
   `WINDOW_DATA` writes window properties to `BSTATE` before state binding.
   `CALL_DRIVER` and downstream physics receive the shared options and
   the completed one-cell parameter objects with `INTENT(IN)`.

**State.** `TEB_BIND_STATE` and `TEB_UNBIND_STATE` copy values into and out of the one-column workspace. They transfer 30 host-state fields (20 in `TSTATE`, 10 in `BSTATE`, including snow components). The host owns the state of all columns, including the shading and ventilation history. `XALB_WIN` is exported as a derived diagnostic.

**Interstep coefficients.** The step API takes two required `REAL, DIMENSION(nvec), INTENT(INOUT)` arrays:

| Argument | Work field | Initial value at `ntstep == 0` | Use in the next substep |
| --- | --- | --- | --- |
| `teb_ustar_town` | `DMT%XUSTAR_TOWN` | `0.2 m/s` | Passed to Wang before the new `u*` calculation. At zero pressure gradient the profile is independent of this value. |
| `teb_cd_greenroof_atm` | `DMT%XPCD_GREENROOF_ATM` | `XUNDEF` | External-roof friction; neutral formula on the first substep |

At `ntstep > 0`, both values are copied from host arrays to `DMT` before `CALL_DRIVER` and returned afterwards. Cold start sets the table values independently of input arrays. The offline driver retains them across all model substeps. On restart, the host restores both arrays with the rest of the state and passes a nonzero step number; restart format is outside this API. External roofs do not require a separate copy of all `DMT`.

If either `TOPTS%CTYPE_Z0_TOWN_DYNCORR` or `TOPTS%CTYPE_ZD_TOWN_DYNCORR` is `'ZIL2008'`, the host supplies shared `teb_inv_l_town_prev`, length `nvec`, with attributes `REAL, OPTIONAL, INTENT(INOUT)`. It stores inverse Obukhov length in the paper's convention (`1/L = −F_b/u_*³`, m⁻¹) for each column. At `ntstep == 0`, calculation uses neutral `1/L=0`. At `ntstep > 0`, the API loads active-column history before `WIND_TOP` and returns the new value from `CALL_DRIVER` after physics. With both options `'OFF'`, the array can be omitted. The offline host includes it in checkpoints.

**Optional outputs.** The API has 45 `OPTIONAL, INTENT(OUT)` arrays.
They include current `DMT` results, the pre-physics road snapshot
(`teb_troad_before`) and the [air density used by TEB](#510-forc--substep-forcing-teb_forcing_t-24-work)
(`teb_rhoa`). Omitting them does not change the model step. Export retains TEB units and area normalization; DEF HVAC powers are zero without reading undefined diagnostics. The public module also exports `teb_real_kind = KIND(0.0)` and `teb_undef` (exact `XUNDEF` value with the same REAL kind). Inputs, state and results have explicit INTENT attributes.

**Trace-snow filter.** The `teb_snow_check` namelist key sets
`TOPTS%LSNOW_CHECK`, with a default of `.FALSE.`. The offline metadata reports
the effective value for each column.

`teb_finalize()` closes logs, resets their settings and releases work
containers through `TEB_HOST_FINAL`. It is safe before the first step and on
repeated calls. To continue, supply the saved host state, both options, both
parameter blocks and the nonzero `ntstep`. The workspace is allocated on demand.

**Columns.** The public API accepts a block with `nvec>=1` and window `ivstart:ivend`; only points with `sa_uc(i)>0` are processed. Physics containers have size 1. For each urban column, `teb_interface` loads parameters, forcing, external surfaces and state into work position 1, calls `CALL_DRIVER(icell=1)` and returns results to host position `i`. INOUT values outside the urban window mask are preserved; OUT values are defined only for processed points. An empty window is `ivend=ivstart-1` with `1<=ivstart<=nvec+1`; it does not call physics. Both offline executables use the shared driver with `nvec>=1`, set by `&teboffline`.

`TEB_HOST_ENSURE` receives work size 1 and validates sizes when reusing
memory. The existing COSMO `nproma` call requires migration to the container
signature. A coupled host must distribute the actual field values to its
processes and allocate the blocks locally. The Fortran descriptors are
process-local.

**Offline configuration and output.** The `src_dev` modules
`src_offline/teb_offline_host.F90`, `teb_offline_namelists.F90`,
`teb_offline_driver.F90`, `teb_offline_surfaces.F90` and `teb_offline_output.F90`
serve both main programs. The driver reads the model parameter file once at
startup and reuses `TOPTS` and `BOPTS` for every block and substep.
`READ_OFFLINE_PARAMETERS` supplies the library with the original assignments
and the input components of a base `TEB_BLOCK`. The offline routine keeps
the CRC of the complete original text and initializes physical emulator
properties independently of any `-1` requests in the input block.
Each block owns independent `TPARAMS` and `BPARAMS` inputs. Serial sampling
and permutations use the same column copies as the library. The external
surface emulator and metadata read the same options and cell inputs. State
and runoff accumulators belong to each host column. Diagnostic permutations
pass the logger a mapping from current positions to persistent cell IDs.
Without that mapping the logger uses ordinary API indexing.

**Offline checkpoints.** The writer uses version 10. The reader accepts
versions 4–10 and restores input rows in saved block order. Version 10
stores `XRAIN` and `XSNOW` as totals followed by the two level inputs
`XRHOA` and `XPA`. The separate density output retains its own slot.
In versions 4–9 the first two rates already hold the totals. The reader
discards three unused grid-scale fields and marks both level inputs
as missing. It also skips the obsolete external greenroof flag in
versions 4–8. The test dump has `xrain`, `xsnow`, `xrhoa` and `xpa` inputs
and the `teb_rhoa` output. Use the matching `fields.csv` to decode
`records.bin`. The packet stores
the original longwave albedos for the roof, road and wall. The four
dimension slots are checked against the allocated arrays. The old
`model_log` slot carries `LOGOPTS%LWRITE_OUTPUT` at its original offset.
The driver resolves the selectors again after restoring the cell IDs.
The six vegetation slots retain physical emulator values, including
any test perturbations. The reader restores each `-1` request from the
checked parameter file using the saved cell ID and keeps serialized
physical overrides. Panel fraction and five watering inputs keep their
original slots. The four BEM state arrays keep their current
values. The host reconstructs the separate cold-start inputs from the
checked namelist in saved cell order and retains the block humidities.
See [§5.8](#58-tpn--solar-panels-teb_panel_t-4-param--1-state) for the
limitation on daily thermal production.

Initial input and restart both use `TEB_SET_EMISSIVITY` to compute
`1 - albedo` from these values. Explicit emissivity therefore follows
the same rounding path through `1 - (1 - emissivity)` in both cases.
The file retains one scalar traffic
UTC offset per block. The reader broadcasts it to `NUTC_HOUR(:)`. Inputs
without offline keys retain their allocation defaults. The offline file
does not serialize arbitrary coupled overrides or derived work arrays.
See [§5.2](#52-topts--teb-options-teb_options_t-32-param--3-reserved) for
the parameter file checksum and [§5.3](#53-tparams--teb-parameters-teb_params_t-56-param--4-flux)
for the earlier material layouts.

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

**Host CSV initialization.** `TEB_LOG_OPTIONS_t` is exported by `sfc_teb`.
`LWRITE_OUTPUT` defaults to `.TRUE.`. The reader returns `NLOG_BLOCK(:)`
and `NLOG_CELL(:)` in input order. A single omitted axis defaults to
`[1]`. If both are omitted, two empty vectors tell `TEB_LOG_SELECT` to
try block 1, cell 1 and warn if inactive. Explicitly requesting the same
inactive pair is an error even without source line numbers. The step
interface receives no selectors. Resolve
[selectors](TEB_MSU_variables_description.md#31-files-and-time-sampling)
once on the host with the active mask and original cell IDs, indexed
by storage slot and block.

```fortran
CALL TEB_LOG_SELECT(logopts, ids, active, blocks, cells)
n = MERGE(SIZE(cells), 0, logopts%LWRITE_OUTPUT)
CALL TEB_LOG_INIT(prefix, cadence, rc, blocks(:n), cells(:n))
IF (rc /= 0) ERROR STOP 'Cannot initialize main CSV output'
```

The returned integer vectors `blocks` and `cells` are allocatable. The
offline host uses the complete selection for emulator and runoff files.
Zero-length vectors passed to `TEB_LOG_INIT` disable only the main output.
Use a positive cadence in model calls. Each initialization closes
previous files and opens the selected files with replacement. An open
failure releases the new units and returns a nonzero status. When storage
order changes, call `TEB_LOG_SET_POINT_IDS(block, ids(:,block))` before
stepping that block. The host controls the mapping between local blocks,
MPI owners and file paths. The library performs no MPI communication.

**Wind direction in the library.** Remove the former `LWIND_FROM`
argument. The last two arguments of `TEB_LOG_INIT` are resolved ID arrays.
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
  → library options reader    &tebopts → TOPTS/BOPTS and LOGOPTS
  → shared driver reader      &teboffline → BLOCK_CONFIG
  → library parameter reader  &tebparams → TPARAMS/BPARAMS in the base block
  → offline host              emulator initialization and block copies
  → host CSV initialization   LOGOPTS → TEB_LOG_SELECT → TEB_LOG_INIT
  → first forcing at step 0   BPARAMS cold-start inputs → host indoor state
  → teb_interface (src_api/sfc_teb.F90)   five required input containers, optional host maps
      → block/layer validation; ivstart:ivend mask, sa_uc>0
      → TEB_LOG_AT_CADENCE(ntstep)   one decision for all blocks of the step
      → TEB_CHECK_TIME       validate TFORC%TTIME if the block has active cells
      → INI_CSTS             physical constants
      → TEB_HOST_ENSURE(1,…) allocate workspace on demand
      → loop over urban columns i:
          → TEB_PARAMS_COPY_COLUMN, BEM_PARAMS_COPY_COLUMN   isrc → 1
          → TEB_APPLY_INPUT_MAPS     resolve requests using host row i
          → TEB_FILL_EXT         EXT ← external surfaces of column i
          → RESOLVE_VEG_PROPERTIES   resolve six properties in TCOL
          → CHECK_COLUMN_INPUTS  active values and complete profiles
          → TEB_FILL_PANEL_IRRIG TCOL → TPN and TIR
          → TEB_COMPUTE_DERIVED  outdoor geometry, neutral lengths, BEM_MORPHO
          → WINDOW_DATA          BSTATE ← window properties
          → TEB_FILL_FORCING     FORC ← TFORC timestamp and row i, then derived fields
          → TEB_BIND_STATE       TSTATE/BSTATE ← state of column i
          → TEB_INIT_STATE       cold start, only at ntstep == 0
            or load              previous u*, roof CD and 1/L for ZIL2008, ntstep > 0
          → road snapshot        OPTIONAL teb_troad_before, after cold start
          → CALL_DRIVER (19 arguments), icell=1   src_driver/call_driver.F90
              → TEB_GARDEN (26 arguments)          src_teb/teb_garden.F90
                  reads TOPTS, BOPTS, TPARAMS, BPARAMS, FORC and EXT
                  passes state and diagnostics to the physics
          → export u*/CD/1/L    values for the next host substep
          → TEB_UNBIND_STATE     state of column i ← TSTATE/BSTATE
          → OPTIONAL OUT         current results into host position i, including teb_rhoa
          → TEB_LOG_EMIT         TFORC row i, FORC and diagnostics at work position 1
  → teb_finalize             close logs and TEB_HOST_FINAL (run end)
```

The step receives `TOPTS`, `BOPTS` and both input blocks from the caller. `TEB_HOST` provides the workspace containers passed to `CALL_DRIVER` and `TEB_GARDEN`.

Paths by quantity kind:

| Kind | Path | Writer | Reader |
| --- | --- | --- | --- |
| Options `TOPTS/BOPTS` | `&tebopts` → library reader → `teb_interface` → `CALL_DRIVER` → `TEB_GARDEN` | Library reader, once at host initialization | Physics, logging and offline surface emulator |
| Parameters `TPARAMS/BPARAMS` | Host inputs → `*_PARAMS_COPY_COLUMN` → `TEB_APPLY_INPUT_MAPS` → `TEB_COMPUTE_DERIVED` → `CALL_DRIVER` | Host for inputs, TEB and `BEM_MORPHO` for derived fields | `WINDOW_DATA` and physics |
| Panel and irrigation inputs `TPN/TIR` | `TPARAMS` → `TEB_FILL_PANEL_IRRIG` → `CALL_DRIVER` → `TEB_GARDEN` | Host for each active column | Physics |
| State `TSTATE/BSTATE` | Host → `TEB_BIND_STATE` → `CALL_DRIVER` → `TEB_GARDEN` → `TEB_UNBIND_STATE` → host | Host and physics | Physics and `TEB_LOG_EMIT` |
| Diagnostics `DMT` | `TEB_HOST_ENSURE` allocation → `CALL_DRIVER` → `TEB_GARDEN` | Physics: `TEB_GARDEN` and its subroutines | `TEB_LOG_EMIT` (CSV), `CALL_DRIVER` (aggregates) |
| Forcing `FORC` | `ALLOC_TEB_FORCING` ⇒ `TEB_FILL_FORCING` each column/substep → `CALL_DRIVER` → `TEB_GARDEN` | `TEB_HOST` layer | Physics: `TEB_GARDEN` and its subroutines; `TEB_LOG_EMIT` (`P_CANYON`, `SOLAR_*`, `Forc_RHOA`, `Forc_QA`) and optional `teb_rhoa` |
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

### 5.2 `TOPTS` — TEB options (`TEB_OPTIONS_t`, 32 param + 3 reserved)

`NROOF_LAYER`, `NROAD_LAYER`, `NWALL_LAYER` and `NFLOOR_LAYER` are
input dimensions shared by every block. `TEB_OPTIONS_INIT` sets all four
to five. Only the exterior counts can vary. They must be positive.
Physics obtains actual loop bounds from array sizes.

The block options include surface switches `LGARDEN` and `LGREENROOF`, model names `CTYPE_GARDEN` and `CTYPE_GREENROOF`, `CBEM`, `CTYPE_WIND`, `LSOLAR_PANEL`, `LCBS_SCHEME`, `XTAU_HW_THRESH` and `XTAU_HW_WIDTH`, the three `CEXCH_*` methods and both town stability corrections.

`TEB_EXTERNAL_SURFACE` combines the surface switch with its scheme name.
An enabled surface uses the host model for `'EXT'` and `'EXT_NEU'`. The
offline driver applies the same rule to emulator initialization, updates
and output. The area fraction weights the contributions to the budget.
An enabled surface with zero area still supplies local diagnostics.
Hosts that previously set `TOPTS%LGREENROOF_EXT` should set `LGREENROOF`
and `CTYPE_GREENROOF` and rebuild against the updated options type.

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

The option reader parses the five thermal roughness selectors into `TEB_Z0H_RULE_t` values at startup. Each rule has a `CFORM` tag. Only `RATIO` uses the numeric `XRATIO` payload. `KANDA07` and `BRUT82` use local flow conditions. The `EXT` rule obtains a ratio from the external surface container. Thermal lengths are computed within the applicable exchange paths. The exchange algorithm is selected independently.

For an offline continuation, supply the checkpoint through `restart_file`
in `&block_test`. The driver validates the parameter file checksum and builds
the model and CSV options from that file. The writer preserves the two
16-character town expressions.
Changing an alias in the parameter file changes its checksum, so use the
same file contents for a continuation. The reader consumes the saved scalar
option slots and rebuilds the two uniform emulator ratios from the
current options. Format 5 and later preserve per-cell `1/L`. Format 4 requires both town stability options to be `'OFF'`.

### 5.3 `TPARAMS` — TEB parameters (`TEB_PARAMS_t`, 56 param + 4 flux)

`TEB_PARAMS_INP_t` holds 45 parameters and four anthropogenic flux inputs.
Its parameters cover building and vegetation fractions, canyon geometry,
FAI, surface albedos and emissivities, nominal roughness lengths, layer
profiles, building use and the traffic UTC offset. `XDT_RES` and `XDT_OFF`
are vectors with one temperature offset per cell. The host supplies `XH_TRAFFIC_MEAN` and
`XH_INDUSTRY`. `TEB_PARAMS_SET_DEFAULTS` sets the traffic and industrial
latent heat fluxes (`XLE_TRAFFIC` and `XLE_INDUSTRY`) to 0 W/m² and the
dimensionless DOE-2 convection multipliers (`XROUGH_DOE_ROOF` and
`XROUGH_DOE_WALL`) to 1.52. A coupled host can override these four fields per cell.
They have no namelist keys.

For the garden and green roof, the allocator sets `XZ0_GD` to 0.10 m,
`XZ0_GR` to 0.01 m, both albedos to 0.15 and both emissivities to 0.98.
These physical defaults apply to a bare allocation. A caller building
`TPARAMS` directly sets `-1` explicitly for each property and cell that
should follow the external surface. For example, `tparams%XZ0_GD(:)=-1.`
requests host garden roughness throughout the block. The offline reader
applies the [scheme-dependent defaults](TEB_MSU_variables_description.md#25-garden-and-greenroof-schemes)
before reading property overrides. The two scalar proxy humidities default
to 0.7 and are shared with the offline emulators.

A coupled caller continues to supply `teb_z0_*`, `teb_alb_*` and
`teb_emis_*`. The offline host owns separate physical arrays for these
arguments. A `-1` in `TPARAMS` selects the corresponding [`EXT`](#511-ext--external-surfaces-teb_ext_surf_t-20-work)
field only for an enabled `EXT` or `EXT_NEU` surface. The selected value
must be valid. A physical override ignores the host property even if that
field is undefined. The original `TPARAMS` and `EXT` retain their inputs.
The physics uses the working column for radiation, drag and the proxy
balance. External surface temperatures, humidity, fluxes and runoff
remain host data in `EXT`.

Panel cover and road watering default to the
[offline values](TEB_MSU_variables_description.md#26-solar-panels-and-road-watering).
The allocator initializes these fields before the host applies overrides.

`TEB_PARAMS_t` adds nine geometric quantities (`XROAD`, `XWALL_O_HOR`,
`XROAD_O_GRND`, `XGARDEN_O_GRND`, `XWALL_O_GRND`, `XWALL_O_BLD` and the
three `XSVF_*` fields) and two neutral town lengths.
`CALL_DRIVER` copies `TPARAMS%XZ0_TOWN_NEUTRAL` and
`TPARAMS%XZD_TOWN_NEUTRAL` into the corresponding `DMT` fields. It starts
the effective `DMT%XZ0_TOWN` and `DMT%XZD_TOWN` at these values and applies
any selected stability corrections. The roof wind calculation and
`URBAN_DRAG` use the same effective lengths.

The `src_dev` configuration readers and `src_ctrl` driver use
`TEB_DEFAULT_FAI` from `src_common/teb_geometry.F90`
for [missing frontal area indices](TEB_MSU_variables_description.md#24-cbs-and-canopy-wind).
After any requested substitution or deferred geometry calculation, all
eight directions must be positive in the working column.

`TPARAMS%NUTC_HOUR(i)` is the integer traffic time offset for cell `i`.
The configuration reader broadcasts the scalar `teb_utc_hour` in `&tebparams`
(default +3 hours). A coupled host can set distinct offsets by cell.
`H_TRAFFIC_NOW` uses this offset with `TPARAMS%XH_TRAFFIC_MEAN` to evaluate
the local traffic cycle. The forcing and model clock stay in UTC.

`XZ0_ROAD`, `XZ0_ROOF` and `XZ0_SNOW` hold the nominal momentum roughness lengths from `urb_z0_rd`, `urb_z0_rf` and `urb_z0_snow`. `URBAN_DRAG` computes the [local road roughness](TEB_MSU_variables_description.md#23-urban-aerodynamics) as `ZZ0_ROAD = MIN(TPARAMS%XZ0_ROAD, 0.1*PZ_LOWCAN)`. Both road exchange paths use this value. The input remains unchanged. `URBAN_SNOW_EVOL` uses the same `XZ0_SNOW` for snow on the road and roof.

Offline checkpoint formats 8–10 store the full thickness arrays in block order. Formats 4–7 contain a shared thickness vector for each surface, expanded over all cells on read. Finish runs with the original executable when an old namelist needs [migration](TEB_MSU_variables_description.md#21-input-rules).

Formats 7–10 store all three roughness arrays in block order. Formats 4–6 restore them from the matching parameter file using the saved column IDs. Formats 6–8 store the complete heat capacity and conductivity profiles. Formats 4 and 5 restore the saved material scalars uniformly across layers.

### 5.4 `TSTATE` — TEB state (`TEB_t`, 10 state + 1 reserved)

Surface prognostics: `XT_ROOF/ROAD/WALL_A/WALL_B`, `XT_CANYON`, `XQ_CANYON`, `XWS_ROOF/ROAD`, snow (`TSNOW_ROOF/ROAD` with `WSNOW`, `T`, `RHO`, `ALB`, `EMIS`, `TS`, `SCHEME`). `TEB_GARDEN` sets `TSNOW_*%SCHEME` from `HSNOW_ROOF/HSNOW_ROAD` (previously the wrapper did this).

### 5.5 `BOPTS` — BEM options (`BEM_OPTIONS_t`, 6 param)

`CCOOL_COIL` and `CHEAT_COIL` select the coil types. `LBEM_AC` enables air
conditioning. `CNATVENT` selects `NONE`, `AUTO`, `MECH` or `MANU`.
`BEM_OPTIONS_INIT` sets `LSHADE` and the internal autosizing flag `LAUTOSIZE`
to `.FALSE.`. A host can enable
[automatic window shading](TEB_MSU_variables_description.md#22-initial-conditions-and-bem)
with `teb_lshade=.TRUE.` or by setting `BOPTS%LSHADE` directly.

### 5.6 `BPARAMS` — BEM parameters (`BEM_PARAMS_t`, 43 param)

`BEM_PARAMS_INP_t` holds 25 inputs. The configuration reader or a host
using manual allocation supplies seven of them. These
are the heating and cooling setpoints (`XTHEAT_TARGET`, `XTCOOL_TARGET`),
glazing fraction (`XGR`), infiltration and ventilation rates (`XINF`,
`XV_VENT`), heating capacity (`XCAP_SYS_HEAT`) and rated cooling coefficient
of performance (`XCOP_RAT`).

Four inputs describe the initial state. At step zero the offline driver
copies them to the corresponding host arrays before calling `teb_interface`.

| Input in `BPARAMS` | Allocation default | Host state (`INTENT(INOUT)`) |
| --- | --- | --- |
| `XTI_BLD_INIT` | `teb_undef` requests the local cooling setpoint (K) | `teb_ti_bld` |
| `XQI_BLD_INIT` | `teb_undef` requests 50% relative humidity at the first forcing pressure | `teb_qi_bld` |
| `XCAP_SYS_RAT_INIT` | 100 W/m² of floor area | `teb_cap_sys_rat` |
| `XM_SYS_RAT_INIT` | 0.0067 kg/(m² s) of building footprint | `teb_m_sys_rat` |

The configuration reader resolves missing temperature when the setpoint is known.
The driver resolves missing specific humidity in the state array after
loading the first forcing. A coupled host seeds its own state arrays at
cold start. `TEB_INIT_STATE` also accepts `teb_undef` for temperature and
humidity at step zero. The step API always uses the host's state arrays.
For a warm start, supply the saved values with a positive `ntstep`. This
preserves any HVAC sizing updates and avoids scaling capacity twice.

`BEM_PARAMS_SET_DEFAULTS` supplies the other 14 inputs at allocation.
A coupled host can override them per cell through `BPARAMS`. They have
no offline namelist keys.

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

Before the first physics call, `WRITE_METADATA` reads the actual floor
profiles from each block's `BPARAMS` and writes them to `materials.csv`.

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

For every active column the API requires finite `XSHGC` and finite,
positive `XU_WIN` and `XEFF_HEAT` distinct from `teb_undef`. The window
calculation takes the logarithm of `XU_WIN` and the heating calculation
divides by `XEFF_HEAT`. The API rejects `XSHGC = 0.30` when
`3.41 < XU_WIN < 4.54` because zones 21 and 22 of `WINDOW_DATA` both
exclude that boundary. The offline defaults lie outside this gap.

### 5.7 `BSTATE` — BEM state (`BEM_t`, 8 state + 8 work + 2 reserved)

The column state includes `XT_FLOOR`, `XT_MASS`, `XTI_BLD`, `XQI_BLD`, `XT_WIN1/2` and the history flags `LSHAD_DAY` and `LNATVENT_NIGHT`. The workspace also carries the two HVAC ratings `XCAP_SYS_RAT` and `XM_SYS_RAT`, window optics, accumulator `XAUX_MAX` and dew point `XT_ADP`. `XSHADE` and `XNATVENT` are reserved SURFEX I/O mirrors.

### 5.8 `TPN` — solar panels (`TEB_PANEL_t`, 4 param + 1 state)

`TEB_FILL_PANEL_IRRIG` copies `TPARAMS%XFRAC_PANEL` and sets panel emissivity
to 0.9, albedo to 0.1 and efficiency to 0.14. `SOLAR_PANEL` computes
production and temperature.

**Thermal panel limitation.** The daily energy accumulator
`TPN%XTHER_PRODC_DAY` belongs to the one-column workspace. It is shared
across successive cells processed by that workspace and is absent from
offline checkpoints. Restarting during thermal production can change
`SOLAR_PROD` and `H_TOWN` relative to uninterrupted integration. The
photovoltaic calculation is independent of that accumulator.

### 5.9 `TIR` — road irrigation (`TEB_IRRIG_t`, 5 param + 13 reserved)

`TEB_FILL_PANEL_IRRIG` copies `XRD_START_MONTH`, `XRD_END_MONTH`,
`XRD_START_HOUR`, `XRD_END_HOUR` and `XRD_24H_IRRIG` from the active
`TPARAMS` column. The block-wide switch is `TOPTS%LROAD_IRRIG`.


---

### 5.10 `FORC` — substep forcing (`TEB_FORCING_t`, 24 work)

The fifth argument of `teb_interface` is `TYPE(TEB_FORCING_INP_t), INTENT(IN) :: TFORC`.
It replaces 23 individual arguments. The offline adapter passes
`tforc=c%FORC_IN`. The physics workspace holds one `TEB_FORCING_t` column
named `FORC` that extends the input type. `TEB_FILL_FORCING(TFORC,i)` uses
`TEB_FORCING_COPY_COLUMN(FORC%TEB_FORCING_INP_t,1,TFORC,i)`. The host keeps
its original state, including any missing inputs and the two incident beams.

| Owner | Fields | Contents |
| --- | --- | --- |
| Input parent | `TTIME` | One UTC date and time in seconds since midnight per block |
| Input parent | `XLON`, `XLAT`, `XZREF` | Longitude and latitude in degrees and common air and wind reference height in m |
| Input parent | `XU`, `XV`, `XTA`, `XQA`, `XPS` | Wind components, temperature, specific humidity and surface pressure |
| Input parent | `XRAIN`, `XSNOW`, `XLW`, `XDIR_SW`, `XSCA_SW` | Total rain and solid precipitation rates (kg/m²/s) and incident radiation (W/m²) |
| Input parent | `XRHOA`, `XPA` | Density (kg/m³) and pressure (Pa) at `XZREF`. Each may be `teb_undef` |
| Extension | `XUREF`, `XZS`, `XCO2` | Wind reference height, orography and CO₂ concentration |
| Extension | `XEXNS`, `XEXNA`, `XTSUN`, `XZENITH`, `XAZIM` | Surface and level Exner functions, solar time and sun angles |

**Migrating a step call.** Allocate once with `ALLOC_TEB_FORCING_INP`.
Before each step fill the clock and all cells in the active window.
Keep `ntstep`, `nvec`, `iblock`, `dt`, `sa_uc`, `ivstart` and `ivend` as
separate arguments. The following assignments map the former arguments
to the allocated host block. Both precipitation inputs are rates, including
any grid-scale contributions. Graupel belongs to the solid total.

```fortran
CALL TEB_SET_TIME(tforc%TTIME, teb_year, teb_month, teb_day, teb_hour, teb_min, teb_sec, teb_hour_seconds)
tforc%XLON(:)      = lon_teb
tforc%XLAT(:)      = lat_teb
tforc%XZREF(:)     = hlev_teb
tforc%XU(:)        = u
tforc%XV(:)        = v
tforc%XTA(:)       = t
tforc%XQA(:)       = qv
tforc%XPS(:)       = ps
tforc%XRHOA(:)     = teb_undef
tforc%XPA(:)       = teb_undef
tforc%XRAIN(:)     = prr_con + prr_gsp
tforc%XSNOW(:)     = prs_con + prs_gsp + prg_gsp
tforc%XLW(:)       = lwd_s
tforc%XDIR_SW(:,1) = swdir_s
tforc%XSCA_SW(:,1) = swdifd_s
```

**Storage and copying.** `sfc_teb` exports the input type and its storage procedures.
`ALLOC_TEB_FORCING_INP(block,nvec)` replaces any prior allocation. The arrays
are allocatable with one entry per cell, or shape `(nvec,1)` for each
shortwave component. All arrays must be allocated with lower bounds of one,
including both level inputs. The library checks their shapes once per call.
The level density and pressure start at `teb_undef`. When reusing a block,
reset a previously supplied value to `teb_undef` to request calculation
on the next step. The caller fills the remaining inputs. `TEB_FORCING_COPY_COLUMN(dst,k,src,j)`
copies cell `j` into allocated slot `k` and replaces the shared timestamp
of `dst`. The blocks must be independent. Serial execution and permutations
use this operation. `DEALLOC_TEB_FORCING_INP(block)` releases the arrays
and resets the clock. `teb_finalize` releases the separate physics workspace.

**Block time.** The public module `sfc_teb` also exports `DATE_TIME` and
`TEB_SET_TIME`. A host can supply a complete UTC timestamp or the same
seven arguments formerly passed to `teb_interface`. These calls set the same instant.

```fortran
USE sfc_teb, ONLY: TEB_FORCING_INP_t, DATE_TIME, TEB_SET_TIME
TYPE(TEB_FORCING_INP_t) :: forc_in
TYPE(DATE_TIME) :: stamp

stamp%TDATE%YEAR  = 2004
stamp%TDATE%MONTH = 2
stamp%TDATE%DAY   = 29
stamp%TIME        = 3723.25
CALL TEB_SET_TIME(forc_in%TTIME, stamp)
CALL TEB_SET_TIME(forc_in%TTIME, 2004, 2, 29, 1, 2, 3, [3723.25])
```

The setter requires a valid Gregorian date with a positive year.
`TTIME%TIME` and `teb_hour_seconds(1)` are finite seconds since midnight
UTC in `[0, 86400)`. The one-element real array retains the fractional
part. For the seven-argument input, `teb_hour` must be in 0–23 and
`teb_min` and `teb_sec` in 0–59. Their combined seconds must equal
`INT(teb_hour_seconds(1))`. Inconsistent inputs trigger `ERROR STOP` with
the offending field names. The setter applies no time shift.

The offline host advances `FORC_IN%TTIME` once per substep. Only the
diagnostic dump and checkpoint require separate integer clock fields. The checkpoint retains its three integer slots in the
same order. On restart the real seconds field restores the precise time.
`teb_interface` validates the timestamp once before processing the first
active cell. Empty windows and fully masked blocks skip this check.
`TEB_FILL_FORCING` copies the timestamp into `FORC%TTIME` for solar
geometry, physics and CSV output. `CALL_DRIVER` decodes whole UTC hours,
minutes and seconds for `H_TRAFFIC_NOW`, which applies the cell's
`TPARAMS%NUTC_HOUR` offset. The block clock retains fractional seconds.

**Location and height.** The offline [forcing namelist](TEB_MSU_variables_description.md#13-tebforcing)
supplies one location and height for the run. A library caller can pass
distinct `TFORC%XLON(i)`, `TFORC%XLAT(i)` and `TFORC%XZREF(i)` for each cell, even
with a single shared parameter row. The active host index `i` selects
all three fields. Each load sets both `FORC%XZREF(1)` and `FORC%XUREF(1)`
to that cell's height in metres. The physics retains separate air and wind
reference fields.

**Density and pressure.** For active cells, supply positive surface
pressure `XPS` (Pa), temperature `XTA` (K) and height `XZREF` (m).
Specific humidity `XQA` must be in [0, 1] kg/kg. These inputs must be
finite. The two optional level values use the exact sentinel `teb_undef`.
All supplied and calculated densities and pressures must be finite,
positive and below `teb_undef`. A failure identifies the field and host
cell. Neither input is broadcast across cells.

Let `D = XTA * Rd * (1 + (Rv/Rd - 1) * XQA)` and `z = XZREF`, with
`g` the acceleration of gravity. The choice is made for each active row.

| `TFORC%XRHOA` | `TFORC%XPA` | Working density `rho` | Working pressure `pa` |
| --- | --- | --- | --- |
| Missing | Missing | `XPS / (D + z*g)` | `XPS - rho*g*z` |
| Supplied | Missing | Host density | `XPS - rho*g*z` |
| Missing | Supplied | `pa / D` | Host pressure |
| Supplied | Supplied | Host density | Host pressure |

When both values are supplied the host is responsible for their mutual
consistency. The library uses `XPS` and the resolved `pa` for the two
Exner functions. It never infers `XPS` from orography.

**Air density output.** Use the optional keyword `teb_rhoa=` with a
separate `REAL(teb_real_kind)` vector of size `nvec` to receive the
density used at `XZREF` in kg/m³. The model returns `FORC%XRHOA(1)` at
the active host index `i` even when logging is disabled. Only processed
cells have defined output. CSV uses the same workspace value independently
of the optional argument. Keep this output separate from `TFORC%XRHOA`.

The offline adapter requests `teb_rhoa=c%rho`. In serial mode `copy_result`
returns the single-column value to its host slot before either external
surface emulator runs. The test dump marks `teb_rhoa` as `OUT`. It contains
`teb_undef` before the call and for inactive cells after the call.
Each new step resets this diagnostic and the two absent input fields independently.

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
No previous solar time is stored.

**Input and working values.** `TEB_LOG_EMIT` reads the unmodified wind,
precipitation totals and incident radiation at `TFORC` row `KHOST_CELL`.
The persistent cell ID selects the file. The working column supplies
density and solar geometry. Horizon correction and `CIRCUMSOLAR_RAD`
modify only the working beams. A missing shortwave component marked with
`teb_undef` becomes zero in the working column. The offline reader requires
at least one shortwave component.

`MODD_FORC_ATM`, `TFORC` and `FORC` all use `XQA` in kg/kg.
The offline interpolator passes specific humidity directly to the host
and leaves both level inputs missing. The physics sets `XUREF = XZREF`,
`XZS = teb_undef` and `XCO2 = 0`. For the CSV humidity fields and the
control driver's conversion see the [forcing reference](TEB_MSU_variables_description.md#37-atmospheric-forcing).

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
* For an external greenroof, `teb_qs_gr` supplies `EXT%XQV_GR` in kg/kg. In `'EXT'`, `TEB_GARDEN` passes the specific humidity through `TEB` to `URBAN_DRAG` as `PQS_GREENROOF` for the stability calculation. Both external modes also use it to diagnose `PHU_GREENROOF`.
* The host supplies both runoff values (`XRUNOFF_GR`/`XRUNOFF_GD`) accumulated over the step in kg/m². `TEB_FILL_EXT` divides by `PDT`, the same `/dt` previously applied in `CALL_DRIVER`, so the container holds rates in kg/m²/s. Greenroof runoff enters the water budget only.
* For each processed column with `TOPTS%LGARDEN=.FALSE.`, the host still supplies the required surface arguments. TEB skips external garden exchange and returns zero `teb_tcm_gd` and `teb_tch_gd`. The optional `teb_cd_garden_atm` and `teb_ch_garden_atm` return `XUNDEF`. These rules apply even when `CTYPE_GARDEN` selects an external scheme.
* With `TOPTS%LGREENROOF=.FALSE.`, the required host arguments remain in the call. The external roof exchange is skipped and `teb_cd_greenroof_atm` returns `XUNDEF` for each processed column. For an enabled external roof, retain this array between calls and across restarts as described in [§3](#3-container-layer-teb_host-module).


---

## 6. Call-chain signatures

| Procedure | File | Arguments |
| --- | --- | --- |
| `teb_interface` | `src_api/sfc_teb.F90` | **121** (72 required + 45 OPTIONAL OUT + 3 OPTIONAL IN + 1 OPTIONAL INOUT). The final `tmaps` supplies requested spatial inputs. Each ratio array is required for the corresponding `EXT` ratio rule. `teb_inv_l_town_prev` is conditional on `ZIL2008`. |
| `CALL_DRIVER` | `src_driver/call_driver.F90` | **19** = 5 transient + 2 host-export + 1 host-state + 11 containers |
| `TEB_GARDEN` | `src_teb/teb_garden.F90` | **26** = 2 indices + 11 containers + 4 flags/strings + 4 coupling coefficients + 1 `KSW` + 2 (`PH_TRAFFIC`, `PTSTEP`) + 2 conductances (`PCH_GD`, `PCD_GD`) |

`CALL_DRIVER` belongs to `MODI_CALL_DRIVER`, with signatures checked by the compiler on every call. Its eleven container arguments are `DMT, TOPTS, TPARAMS, BOPTS, BPARAMS, TSTATE, BSTATE, TPN, TIR, FORC, EXT`. The five transient arguments are `ntstep`, `icell`, `iblock`, `dt` and `FR_URB`. The two host exports are garden conductances `ZCH_GD` (OUT) and `ZCD_GD` (INOUT). `PINV_L_TOWN_PREV` passes the active column's `1/L` history.

`CALL_DRIVER` passes four options directly to `TEB_GARDEN` (`HIMPLICIT_WIND`, `PBEM_AC`, `HSNOW_ROOF` and `HSNOW_ROAD`). `KSW` bounds the loop over the single `PDIR_SW`/`PSCA_SW` spectral band.

---

## 7. Rules and checks

| Bench | Check |
| --- | --- |
| `python_tests/check_offline_block.py` | A standalone client checks all 74 input fields from the file and text configuration readers, coverage and order of the 59 keys, profile widths, repeated reads and error locations. A second host checks map registration and compares mapped and explicit trajectories. The suite also covers permutations, masks, state, restart, fractional seconds and CSV timestamps across midnight. |
| `python_tests/check_diag_container.py` | Four matching lists (`DMT`, `NULLIFY`, `ALLOCATE`, `DEALLOCATE`) of 247 fields, including `TEB_CBS_BRANCH_t` components for both instances (`CAN`, `ATM`) |
| `python_tests/check_diag_producers.py` | Producer for each flat/two-level `DMT` field (`CAN%…`/`ATM%…`): direct assignment or `INTENT(OUT/INOUT)` dummy (legacy `!OUT`); `= XUNDEF` is not a producer; `XIRRIG_GARDEN` is `reserved` |
| `python_tests/container_fields_inventory.py` | Classifies 240 fields across ten containers. Checks parameter and forcing inheritance, arrays, scalar humidities, the block clock and complete copies of every input row. The CSV columns `type` and `declared_in` identify the full container type and the declaring type. `--strict` rejects unused fields outside the reserved category. `--enforce-param` checks assignments by declaring type, including the outputs of `URB_AERO_PARAMS`. It also requires a writer for each `TPARAMS` and `BPARAMS` field. |
| `python_tests/call_signature_inventory.py` | Checks the five required input containers, the optional `teb_rhoa` result and the omission of the final optional `tmaps` in the offline call. Classifies `CALL_DRIVER` arguments as `transient`/`container`/`host-export`/`host-state`/`deferred`/`violation` (`--strict --expect 19`) |
| `python_tests/container_ab_compare.py` | Two binaries on `tests/CAPITOUL`: bitwise field-by-field CSV comparison, header, row count and SHA-256 |
| `python_tests/container_ab_matrix.py` | Same across configurations; `--set`: `base` — 13 namelist configurations (BEM, garden/roof modes, panels, CBS); `ext` — 13 container-coverage configurations (3/50 m forcing heights, roof `EXT_NEU`, both external surfaces, CBS at `urb_h_bld` 10/40 and `urb_h2w` 0.1/0.3/0.5/0.75, external garden + CBS); `opt` — 3; `all` — 29. Physics compared by column name, `RUNOFF_*` and `EMU_*` against separate candidate files; summaries `summary_matrix.csv` / `summary_matrix_<set>.csv` |
| `python_tests/bem_option_sensitivity.py` | BEM option sensitivity and A/B. Each option uses two namelists (off/on) and four runs (ref/new × off/on). Checks bitwise candidate/reference equality for the same namelist and a material off/on response in observed columns (`max_rel > 1e-6`, excluding 1 ulp artifacts). Covers shading (`teb_lshade`), air conditioning (`teb_lbem_ac`) and ventilation (`teb_ctype_natvent` set to `AUTO` or `MECH`). Writes `bem_sensitivity/summary_bem_sensitivity.csv`. |

```powershell
python python_tests/check_diag_container.py
python python_tests/check_diag_producers.py
python -B python_tests/container_fields_inventory.py --strict --enforce-param `
    --out-root W:/Work_TEB/TEB-Ru/container-inventory
python -B python_tests/call_signature_inventory.py --strict --expect 19 `
    --out-root W:/Work_TEB/TEB-Ru/container-inventory
python python_tests/container_ab_compare.py --ref-exe build/TEB_offline_dev_ref.exe `
    --new-exe build/TEB_offline_dev.exe
python python_tests/container_ab_matrix.py                  # --set base (default)
python python_tests/container_ab_matrix.py --set ext        # container coverage
python python_tests/container_ab_matrix.py --set all        # base + ext + opt
python python_tests/bem_option_sensitivity.py      # BEM options: A/B + sensitivity
```

All three A/B benches use the shared CAPITOUL `&teboffline`, `&tebopts` and `&tebparams`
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
| P-C4 / Step 1 | Panel and irrigation inputs moved to the host layer |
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
