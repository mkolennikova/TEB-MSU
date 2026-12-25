# TEB-MSU: Single-Layer Urban Canopy Model

[![Fortran](https://img.shields.io/badge/Fortran-734f96?logo=fortran&logoColor=white)](https://fortran-lang.org/)
[![Python](https://img.shields.io/badge/Python-3776AB?logo=python&logoColor=white)](https://www.python.org/)
[![License](https://img.shields.io/badge/License-CeCILL--C-blue.svg)](https://cecill.info/licences/Licence_CeCILL-C_V1-en.html)

<p align="left">
  <img src="img/TEB-MSU_logo_v3.png" alt="TEB-MSU logo" width="260">
</p>


TEB-MSU is a single-layer urban canopy model developed at Lomonosov Moscow State University based on the popular French open-source model TEB (Town Energy Balance) [[Masson, 2000]](#references). This model provides simplified but computationally effective parameterization of turbulent and radiant energy exchange within the urban canopy described as an idealized street canyon, considering building energy use, including heating and air conditioning, simulated by building energy model (BEM) [[Bueno et al., 2012]](#references). It also allows representing urban vegetation inside the street canyon [[Lemonsu et al., 2012]](#references) and on buildings' roofs [[De Munck et al., 2013]](#references), as well as solar panels on the roofs.

![TEB-MSU urban canopy and coupling interfaces](illustrations/img/teb-msu-coupling.svg)

[Russian-language version of the diagram](illustrations/img/teb-msu-coupling-ru.svg)

## Key Features

- **Single-layer urban canopy scheme** with idealized street canyon geometry
- **Building Energy Model (BEM)** for simulating heating and air conditioning energy use
- **Urban vegetation** inside street canyons and on green roofs
- **Solar panels** on building roofs
- **Advanced wind profile** parameterization following [[Wang, 2012]](#references) verified with microscale modelling [[Tarasova et al., 2024]](#references)
- **Anthropogenic heat flux** from traffic with diurnal cycle parameterization
- **Flexible coupling interface** for standalone mode with given atmospheric forcing or two-way coupling with atmospheric models (e.g., COSMO) [[Tarasova et al., 2025]](#references)

## Distinctive Features of TEB-MSU

Compared to the original TEB model, TEB-MSU includes:

- **Improvements to physical parameterizations** and their adaptation to Russian cities
- **Elaborate program interfaces** for easier coupling and configuration
- **Multiple modifications to BEM** for better representation of urban energy consumption
- **New wind speed profile parameterization** following the Wang (2012) approach
- **New parameterization of diurnal cycle** of anthropogenic heat flux from traffic
- **New interface for coupling with land surface models** for describing soil and vegetation in street canyons
- **Flexible mode switching** between standalone and coupled operation
- **Python library suite** for preparing atmospheric forcing data, including utilities for processing meteorological observations, reanalysis data, and generating input files for offline simulations

The development line (`src_dev`, see [Two source trees](#two-source-trees-src_dev-and-src_ctrl)) additionally contains:

- **Fixes of defects of the original TEB** found during this work: the weighting of the snow fluxes in the canyon nodes, the latent heat of the phase change (`XLVTT`/`XLSTT`), the melt-water path, and the uninitialised radiation diagnostics of the green surfaces and canyon ground temperature — [`docs/TEB_MSU_source_defects.md`](docs/TEB_MSU_source_defects.md)
- **canyon bypass (CBS) scheme of the surface–canyon exchange**: a weight τ ∈ [0, 1] blends the "through the canyon" and the "directly to the forcing level" paths (τ = 1 reproduces the original TEB, τ → 0 makes the surface flat); the air seen by the surfaces is a τ-relaxation of the classical canyon node (`T_CAN0`) and of the surface layer (`T_CAN1`) — [`docs/schemes/TEB_MSU_CBS_scheme_T_CAN_reformulation.md`](docs/schemes/TEB_MSU_CBS_scheme_T_CAN_reformulation.md)
- **Diagnostic garden and green-roof scheme**: the surface energy balance `Rn = H + LE` with a surface relative humidity, solved by Newton iterations, coupled to the canyon air, with external modes (`EXT`, `EXT_NEU`) — [`docs/schemes/TEB_MSU_garden_diagnostic_scheme.md`](docs/schemes/TEB_MSU_garden_diagnostic_scheme.md)
- **Pedestrian mean radiant temperature and thermal comfort.** TEB-MSU reports MRT from the width-mean absorbed radiation at 1.1 m, conditional MRT in sun and shade, the sunlit fraction at body height and MRT on an open roof. Canyon UTCI combines each of the three street MRTs with canyon air temperature, humidity and pedestrian wind. [MRT and UTCI scheme](docs/schemes/TEB_MSU_MRT_pedestrian_scheme.md)
- **Urban roughness and displacement height from the namelist or from the Macdonald et al. (1998) morphometric scheme** [[Macdonald et al., 1998]](#references) instead of the hard-coded `zd = H/3` correction — [`docs/TEB_MSU_source_defects.md`](docs/TEB_MSU_source_defects.md) (D7)

### Quick Start

#### Option 1: Google Colab (Recommended)

Open and run the [`TEB_sandbox.ipynb`](https://github.com/mkolennikova/TEB-MSU/blob/main/TEB_sandbox.ipynb) notebook in Google Colab. It will automatically:

1. Clone the repository
2. Set up the environment
3. Compile the model (the source tree `src_dev` or `src_ctrl` is selected in the notebook)
4. Download the ERA5 meteorological forcing for the chosen site and period
5. Run a test simulation
6. Visualize the results

The same notebook is also the local (Windows) pipeline: it detects the repository, the
toolchain and the Python environment instead of installing anything.

#### Option 2: Local Build

The development build requires GNU Make 4.0 or newer, a Fortran compiler,
an archiver and a POSIX shell. Select `FC` and `LD` explicitly. GNU Fortran is
the dev default; the existing Intel `ifort` flag profile is also retained.
All generated files must be outside the checkout (see [AGENTS.md](AGENTS.md)).
Use absolute paths without spaces and a separate build root for each compiler
and flag set.

For Linux or another POSIX environment, select an external work root:

```sh
export TEB_WORK_ROOT="$HOME/Work_TEB"
build_root="$TEB_WORK_ROOT/TEB-Ru/manual/build/gfortran-dev"
make -C src_dev library FC=gfortran LD=gfortran BUILD_ROOT="$build_root"
make -C src_dev offline FC=gfortran LD=gfortran BUILD_ROOT="$build_root"
```

On this Windows workstation, use the matching MSYS2 UCRT64 tools and shell:

```powershell
$env:PATH = 'C:\msys64\ucrt64\bin;C:\msys64\usr\bin;' + $env:PATH
$buildRoot = 'W:/Work_TEB/TEB-Ru/manual/build/gfortran-dev'
make -C src_dev library FC=gfortran LD=gfortran BUILD_ROOT=$buildRoot SHELL=C:/msys64/usr/bin/sh.exe
make -C src_dev offline FC=gfortran LD=gfortran BUILD_ROOT=$buildRoot SHELL=C:/msys64/usr/bin/sh.exe
```

The `library` target creates `lib/libteb.a` and `common/mod/*.mod` below
`BUILD_ROOT`; `offline` links `bin/TEB_offline_dev.exe` with that archive.
The default target `all` is an alias for `offline`. Common, offline and
platform objects have separate directories. `make ... print-config` reports
the exact paths and platform linker flags; `platform` builds the optional
Windows/GNU support object for another consumer.

The source lists are explicit in [teb_sources.mk](src_dev/make/teb_sources.mk),
including four common `.cdk` include files; module dependencies are in
[teb_dependencies.mk](src_dev/make/teb_dependencies.mk). The library can be
built without `src_offline/`. Experimental source snapshots and the unused
`mode_char2real`/`modd_arch` pair are excluded from the archive.
Fortran module files are compiler-specific: a consumer must use a compatible
compiler, numerical kind and ABI. Compile against `common/mod`, then link
consumer objects followed by `libteb.a`. The Windows/GNU runtime workaround
is applied during final linking and is not stored in the physics archive.

The [public `sfc_teb` API](docs/TEB_MSU_containers.md#3-container-layer-teb_host-module)
in `src_dev` reads optional `&tebopts` and required `&tebparams` from a file
with `teb_read_config` or from a string with `teb_parse_config`. Supply the
input cell count explicitly. Both routines allocate and fill the two
parameter blocks and return the common TEB and BEM options. The optional
`TEB_LOG_OPTIONS_t` result holds CSV settings. Hosts that supply their own
parameters can still read just the options with `teb_read_options` or
`teb_parse_options`.

The development reader uses one [ordered list of input fields](docs/TEB_MSU_containers.md#3-container-layer-teb_host-module)
for reading `&tebparams`, inspecting the fields and registering maps. Both trees check the
[physical input limits](docs/TEB_MSU_variables_description.md#21-input-rules)
on canyon azimuth and traffic and industrial heat release in namelists
and direct calls to `teb_interface`.

In `src_dev` the first five arguments of `teb_interface` are `topts`, `bopts`,
`tparams`, `bparams` and `tforc`. The [forcing block](docs/TEB_MSU_containers.md#510-forc--substep-forcing-teb_forcing_t-24-work)
holds one UTC timestamp and `nvec` rows of atmospheric inputs and coordinates.
Replace the former individual time, location and weather arguments with
`tforc` and rebuild the caller. Supply total liquid and solid precipitation
rates. Density and pressure at the forcing level can be supplied independently.

Both parameter blocks can use one common row or one row per host cell.
To supply spatial fields, set [selected parameters](docs/TEB_MSU_variables_description.md#21-input-rules)
to `-1`, register their names in `TEB_MAPS_t` and pass `tmaps=maps` to
`teb_interface`. Only active urban cells request data from
`maps%XDATA(cell,column)`. The offline driver omits `tmaps`.

For manual setup, use `ALLOC_TEB_PARAMS_INP` and `ALLOC_BEM_PARAMS_INP`
and fill the [input fields](docs/TEB_MSU_variables_description.md#12-tebparams)
before stepping. The library copies each active cell into its own workspace.
Coupled callers must migrate the individual arguments and material profiles
to the two input blocks and recompile. Set the four material layer counts
in `topts` before allocation. Remove the four layer counts and the two CSV
lists from step calls. Set panel cover and the five road watering inputs
in `tparams` and remove their individual arguments. Use the four
[cold-start values](docs/TEB_MSU_containers.md#56-bparams--bem-parameters-bem_params_t-43-param)
in `bparams` to seed host state once. Keep passing the evolving state arrays
and external vegetation fields. Use
[CSV initialization](docs/TEB_MSU_containers.md#3-container-layer-teb_host-module)
once per run.

In `src_dev` a `-1` in a garden or greenroof roughness, albedo or emissivity
field selects the host value for that cell. Physical values override the
host field. For each enabled external surface the namelist defaults to
host properties and an `'EXT'` rule for `z0/z0h`. Supply its ratio array on
every call or set a fixed ratio in `&tebopts`. See the
[vegetation input and migration rules](docs/TEB_MSU_variables_description.md#25-garden-and-greenroof-schemes).

Call `teb_finalize()` at host shutdown to close diagnostic files and release the
workspace. It is safe before initialization and on repeated calls, and leaves
host-owned state and physical settings intact. A subsequent warm call must
provide the saved state and a nonzero `ntstep`.

A build profile records compilation and linking settings and rejects reuse
with different settings. Choose a new `BUILD_ROOT`, or explicitly clean that
profile. `clean` removes only named artifacts of that profile; it does not
delete directories recursively. The legacy `convert_makefile.sh` refuses
to overwrite this split build.

Run from an external case directory. For example, starting at the repository
root in a POSIX shell and using a fresh task directory:

```sh
case_root="$TEB_WORK_ROOT/TEB-Ru/manual/runs/CAPITOUL"
mkdir -p "$case_root/output"
cp -R tests/CAPITOUL/input tests/CAPITOUL/namelist "$case_root/"
cd "$case_root"
"$build_root/bin/TEB_offline_dev.exe" -param_nml "$case_root/namelist/namelist.nml" -forcing_nml "$case_root/namelist/namelist_forcing.nml" -output "$case_root/output"
```

The notebook build cell uses an external profile too. Saved notebook output
may show older paths; new executions use the explicit executable location.

### Shared scalar/block offline driver (`src_dev`)

Both `TEB_offline_dev.exe` and `TEB_offline_block_dev.exe` call the same
offline driver. `nvec=1` selects an ordinary column; larger values select a
block. `offline-block` builds the additional thin main program, linked with the
same offline objects and `libteb.a`. The physics library remains independent of
the offline configuration, forcing and output modules.

Both entry points accept the same command, run from an external case directory:

```powershell
W:/Work_TEB/TEB-Ru/my-build/bin/TEB_offline_dev.exe -param_nml parameters.nml -forcing_nml forcing.nml -output .
```

The offline parameter file accepts three groups in any order.

| Group | Required | Contents |
| --- | --- | --- |
| [`&teboffline`](docs/TEB_MSU_variables_description.md#14-teboffline) | No | Block length, timestep, emulator and runoff switches, diagnostic dump |
| [`&tebopts`](docs/TEB_MSU_variables_description.md#11-tebopts) | No | Shared schemes, material layer counts in `src_dev`, main CSV switch and cell selection |
| [`&tebparams`](docs/TEB_MSU_variables_description.md#12-tebparams) | Yes | Physical parameters and initial values |

Both drivers use the same readers for [model inputs](docs/TEB_MSU_variables_description.md#21-input-rules).
Quote scheme names. Only the two CSV selectors accept lists in `&tebopts`.
In `src_dev`, the CBS switch, H/W threshold and transition width belong in `&tebopts`.
In `&tebparams`, an unindexed scalar applies to the entire block. Both
trees accept full profiles without indices for `teb_fai` (eight directions)
and `urb_d_*`, `urb_hcap_*` and `urb_hcon_*` (one value per layer).
In `src_dev`, use `key(:)` for exactly `nvec` values in input-cell order
where the variable reference marks the key with ✓. A profile supplied
as `key(i,:)` overrides the base for cell `i` regardless of file order.
All cells share one `&tebforcing` series.

**Migrating existing files.** Move `nvec`, `dt`, `teb_lwrite_emu`,
`teb_lwrite_runoff` and `teb_lwrite_test_dump` to `&teboffline`. The old
placement in `&tebopts` is rejected. Keep `teb_lwrite_output` in `&tebopts`.
The default selection is block 1, cell 1. To retain all active cells of
all blocks, use the two `-1` selectors shown below.

Change old cell lists to `key(:)`, remove
`(:)` from old common profiles and change `(:,i)` to `(i,:)`. Review
lists where the number of cells equals the number of layers or directions.
See the [input and migration rules](docs/TEB_MSU_variables_description.md#21-input-rules)
and [layer examples](docs/TEB_MSU_variables_description.md#29-layer-configuration).

```fortran
&teboffline
 nvec=3,
 dt=300.,
/
&tebopts
 teb_log_block=-1,
 teb_log_cell=-1,
 teb_ctype_wind='WANG',
 teb_ctype_bem='BEM',
 teb_lcbs_scheme=.TRUE.,
/
&tebparams
 urb_h_bld(:)=12.,20.,28.,
 urb_h2w=1.5,
 ahf_traffic(:)=0.,20.,40.,
 teb_fai(:)=.2,.3,.4,
 urb_d_rf=.001,.098,.132,.098,.001,
 urb_d_rf(2,:)=.002,.10,.16,.10,.002,
 teb_fai(2,:)=.1,.2,.3,.4,.5,.6,.7,.8,
/
```

Both trees use `teb_ctype_*` selector keys and accept `'DEF'` or `'WANG'` for
`teb_ctype_wind`. The shared [CAPITOUL parameter file](tests/CAPITOUL/namelist/namelist.nml)
uses this format with `nvec=1`, the number of cells supported by `src_ctrl`.
Both offline drivers reject `&tebparam` with a migration hint. See the
[parameter migration instructions](docs/TEB_MSU_variables_description.md#21-input-rules).

In `src_dev` the main, emulator and runoff CSV streams can be enabled
independently. They share the selected block and cell IDs. `cells.csv` and `parameters.csv` identify
the columns and their expanded configuration. See the
[file names and sampling rules](docs/TEB_MSU_variables_description.md#31-files-and-time-sampling).

The optional `-config <block_test.nml>` adds diagnostic controls: synthetic
forcing, perturbations, masks, permutations and checkpoint/restart. Physics is
always read from the same `-param_nml` file (or `param_nml` in `block_test`).
Profile labels select test recipes in Python; Fortran does not maintain a
second set of profile parameters. The binary test dump is enabled with
`teb_lwrite_test_dump=.TRUE.` in `&teboffline`.

Run the existing suite with a fresh external path:

```powershell
python -B python_tests/check_offline_block.py --out-root W:/Work_TEB/TEB-Ru/block-check-001
```

The suite checks `nvec=1,2,7,16,31`, explicit parameter lists, the window
shading default, mandatory file-forcing fields, cell lists and profiles
with `nvec=8` for FAI and `nvec=5` for materials,
independent reference processes, masks, permutations, wildcard and paired CSV
selectors, independent switches for all three CSV streams and
restart inside a runoff interval. Wind tests cover cardinal directions,
interpolation across north, calm and moving air in one block, directional
FAI and the recovery of town surface humidity. Road watering tests check
the timing and total depth through the road water balance.
A standalone client links against `libteb.a` to compare the file and text
configuration readers across all 74 input fields and check repeated reads
and error locations. It also checks the names, indices and profile widths
of all 59 development parameter keys against the shared scanner and material
dimensions. A second host compares mapped and explicit trajectories with
the same library and checks missing or invalid maps. Instrumented API
copies check both inter-step memory
loads and their deliberate removal. `--quick` reduces the main size matrix.
`--exe` uses an existing matching build. For executable-only tests,
`--skip-memory-probe` skips all compiled probes. All generated files stay
below `--out-root`. An unexpected process failure or FPE fails the suite.

For a mid-run `permute_step` in the block test, keep the active window
unchanged under reversal, for example by using the full block. A cell
outside the window at step zero has no initialized model state. Moving
it into the window later can cause a floating-point exception.

### Comparing the control and development trees

`python_tests/ctrl_dev_base_test/compare.py` generates one shared
`teboffline/tebopts/tebparams` file per case, with `nvec=1` and CBS explicitly disabled.
It builds dev with `TEB_UPSTREAM_CONS_BUGS` and ordinary ctrl, preserving the
existing numerical comparison and activity criteria. Inputs, separate build
profiles and runs stay outside the checkout. See the
[comparison test instructions](python_tests/ctrl_dev_base_test/README.md).

### Two source trees: `src_dev` and `src_ctrl`

The Fortran sources are split into two independent trees, each with its own `Makefile` and
`gfortran_args` and its own executable:

| Tree | Physics | Builds |
| --- | --- | --- |
| `src_dev/` | development line (branch `MV_devs`) with the modern I/O | `<BUILD_ROOT>/lib/libteb.a` and `<BUILD_ROOT>/bin/TEB_offline_dev.exe` |
| `src_ctrl/` | control line based on the first commit `582c3ab`, with common D7–D9 fixes and single-cell namelist input | executable selected with absolute external `OBJDIR` and `EXEC` |

Both trees share the namelist readers, canyon geometry and CSV formatting in
`src_common/` as well as `tests/`, `python/` and `docs/`. The
[comparison test](python_tests/ctrl_dev_base_test/README.md) matches the
common fields in `TEB_output.csv` (ctrl) and `TEB_output_b1_c1.csv` (dev).

For a controlled comparison of inherited defects D1–D5, D10 and
[D11](docs/TEB_MSU_source_defects.md#d11-road-watering-across-solar-time-steps),
build `src_dev` with `CPPDEFS=-DTEB_UPSTREAM_CONS_BUGS`. This includes the
original road watering schedule used by `src_ctrl`. Ordinary `src_dev`
integrates watering over the solar interval covered by each step.

The control tree uses a consistent displacement height by default. Its
`TEB_UPSTREAM_CONS` switch restores the original D7 wind and aerodynamic
formulas for comparison with official TEB. Use a separate object directory
and executable for each set of preprocessor flags.

```sh
make -C src_dev FC=gfortran LD=gfortran BUILD_ROOT="$TEB_WORK_ROOT/TEB-Ru/manual/build/dev-bugs" CPPDEFS=-DTEB_UPSTREAM_CONS_BUGS
make -C src_ctrl OBJDIR="$TEB_WORK_ROOT/TEB-Ru/manual/build/ctrl-upstream/obj" EXEC="$TEB_WORK_ROOT/TEB-Ru/manual/build/ctrl-upstream/TEB_offline_ctrl.exe" CPPDEFS=-DTEB_UPSTREAM_CONS
```

On Windows, pass `FC=gfortran LD=gfortran` explicitly and use the matching POSIX shell. The scopes of both switches are listed in
[`docs/TEB_MSU_source_defects.md`](docs/TEB_MSU_source_defects.md).

The [ctrl/dev comparison bench](python_tests/ctrl_dev_base_test/README.md)
checks the shared CAPITOUL physics across several configurations, including
the historical garden and greenroof proxies; CBS remains disabled.

## Repository Layout

| Path | Content |
| --- | --- |
| [`AGENTS.md`](AGENTS.md) | Shared instructions for coding agents: source-tree roles, approval for control-physics changes, external build/test workspaces, documentation conventions and commit-history maintenance |
| `src_dev/` | Development sources: public `src_api/`, shared `src_driver/` and physics directories, offline-only `src_offline/`; explicit library/offline manifests in `make/`, external build products |
| `src_ctrl/` | Control Fortran sources (same layout, physics of the first commit); builds `build/TEB_offline_ctrl.exe` |
| `python/` | Python libraries shared by the notebook and the test benches: output handling (`output_utils.py`), forcing preparation (`forcing_ERA5.py`, `forcing_utils.py`) and the notebook helpers (`run_utils.py`, `install_utils.py`) |
| `python_tests/` | Python test benches and comparison/sensitivity experiments verifying the model revisions |
| `tests/` | Test cases; `tests/CAPITOUL/` is the reference case: `namelist/`, `input/` (ASCII forcing) and `output_ref/` |
| `build/` | Build output of `make`: `obj_dev/`, `obj_ctrl/`, `logs/` (the `make` logs) and the executables; created automatically and not tracked |
| `docs/` | [Variables and output](docs/TEB_MSU_variables_description.md), [containers and API](docs/TEB_MSU_containers.md), [inherited source defects](docs/TEB_MSU_source_defects.md), and [change history](docs/TEB_MSU_change_history.md) |
| [docs/schemes/](docs/schemes/README.md) | [Wind and town surface humidity](docs/schemes/TEB_MSU_wind.md), CBS surface exchange, diagnostic garden and greenroof, pedestrian MRT/UTCI, dynamic town aerodynamics and trace snowfall filtering |
| `illustrations/` | Model diagrams in `img/` and drawing scripts in `draw/` |
| `img/` | Images used by `README.md` and `TEB_sandbox.ipynb`: the project logo `TEB-MSU_logo_v3.png` (the editable design sources are kept outside the repository, see `/logo_design/` in `.gitignore`) |
| `TEB_sandbox.ipynb` | Step-by-step pipeline notebook: Google Colab and local (Windows) build and run |

The coupling is documented in `docs/TEB_MSU_COSMO_coupling.md` on the working branch
`codex/teb-ru-coupling` of the [COSMO-TEB repository](https://github.com/mkolennikova/COSMO-TEB).

The executable is started in the directory of the case, because the driver reads `namelist/` and
the forcing directory and writes `output/` relative to the working directory (for the reference
case that is `tests/CAPITOUL/`). The command-line options `-forcing_nml`, `-param_nml` and
`-output` override each of them; `-verbose` additionally asks the model to echo its
configuration once per run (see below).

## Configuration

The model is configured by two Fortran namelist files — `namelist.nml` (model parameters) and
`namelist_forcing.nml` (atmospheric forcing and the period of the run) — which the driver reads at
start-up. They must be composed according to the rules of
[`docs/TEB_MSU_variables_description.md`](docs/TEB_MSU_variables_description.md), which documents
every item, its type, units, accepted values and defaults.

Namelist examples for CAPITOUL test case availible at  
[`tests/CAPITOUL/namelist/`](https://github.com/mkolennikova/TEB-MSU/tree/main/tests/CAPITOUL/namelist).

- **[namelist_forcing.nml](https://github.com/mkolennikova/TEB-MSU/blob/main/tests/CAPITOUL/namelist/namelist_forcing.nml)** – example of the atmospheric forcing parameters (temperature, humidity, wind, radiation, precipitation, etc.) and of the run period
- **[namelist.nml](https://github.com/mkolennikova/TEB-MSU/blob/main/tests/CAPITOUL/namelist/namelist.nml)** – example of the urban geometry, material properties, BEM parameters, vegetation settings and other model options

For another site, copy and adapt these examples (the notebook `TEB_sandbox.ipynb` writes its own
`params_<experiment>.nml` from the CAPITOUL parameters).

<!-- MV202609 strict namelist date/time reading -->
Both drivers stop when a model or forcing namelist fails validation. The
documented defaults apply to optional settings that are omitted.
`src_ctrl` reports item details and the first failing assignment when
reading the forcing namelist.

In [`&tebforcing`](docs/TEB_MSU_variables_description.md#13-tebforcing),
both offline drivers require `forcing_path`, the five UTC start fields
(`teb_year`, `teb_month`, `teb_day`, `teb_hour`, `teb_min`), the record count
`nsteps` and the interval `forc_step` in seconds. Each key takes one value
for the entire run, including all cells and blocks in `src_dev`. Quote the
forcing directory and include its trailing separator, e.g. `forcing_path='input/'`.
Write the UTC fields, `nsteps` and `teb_utc_hour` as integers without decimal
points. A complete run spans `nsteps - 1` forcing intervals.

Both trees derive omitted `teb_fai` from the canyon geometry and default
`teb_lshade` to `.FALSE.`. The [input and migration rules](docs/TEB_MSU_variables_description.md#21-input-rules)
describe how to reproduce earlier runs that relied on implicit settings.

### Model Output

Use `-output <dir>` to select the output directory. In both trees the main
time series contains model diagnostics, solar position and atmospheric
forcing. The `src_dev` driver writes emulator and runoff data separately.

| File | Written by | Contents |
| --- | --- | --- |
| `TEB_output.csv` | `src_ctrl` driver | Main time series for one cell, with 41 columns including `time`. |
| `TEB_output_b<block>_c<cell>.csv` | `src_dev` library (`TEB_LOG`) | Main time series for each selected cell. Options determine the columns. |
| `TEB_emu.csv` | `src_dev` driver | External garden and green roof emulator diagnostics (`EMU_*`). |
| `TEB_runoff.csv` | `src_dev` driver | Mean road and roof runoff rates over each forcing interval. |
| `materials.csv` | Both trees | Applied layer depths, heat capacities and conductivities. |

Time series use a semicolon separator and start with `time`, the end of
the forcing interval in UTC (e.g. `2004-02-20 00:30:00`). Both trees write
the main CSV header with the first sample. Shared columns have the same
relative order. Both main files report `Forc_WIND` and the meteorological
wind direction `Forc_DIR` immediately after `Forc_V`. Below 0.1 m/s the CSV
retains the input speed and reports `XUNDEF` for direction. The physics
uses a minimum forcing speed of 0.1 m/s. The emulator and
runoff names above apply to one block with one cell. See the
[output reference](docs/TEB_MSU_variables_description.md#31-files-and-time-sampling)
for block suffixes, optional streams and metadata.

The driver prints the banner, namelist diagnostics, progress and final
status. The first main sample triggers the `Output columns:` line once
per run. Use `-verbose` to include the model configuration dump.

The Python utility [`python/output_utils.py`](python/output_utils.py) reads this file (the
`Forc_*` columns it contains are used as the forcing overlay in the plots) as well as the
legacy per-variable `*.txt` output of older runs:

```python
import output_utils

df = output_utils.read_output('output/TEB_output_b1_c1.csv')  # the output file itself
df = output_utils.read_output('output/')                      # ... or its directory
df = output_utils.read_output('output_old/', fmt='txt',   # legacy <VAR>.txt files
                              namelist_path='namelist_forcing.nml')
```

### Compiler Flags

Compiler settings are defined in [`src_dev/gfortran_args`](https://github.com/mkolennikova/TEB-MSU/blob/main/src_dev/gfortran_args)
(the same file exists in [`src_ctrl/gfortran_args`](https://github.com/mkolennikova/TEB-MSU/blob/main/src_ctrl/gfortran_args)).
Select `FC` and `LD` explicitly. Dev defaults to GNU Fortran; ctrl keeps
its existing compiler detection. Dev retains GNU and Intel `ifort` flag profiles.

Key compilation flags:
- `-ffree-line-length-0` – Allow unlimited line length (avoids line truncation errors)
- `-fdefault-real-8` – Use double precision real numbers
- GNU `-J$(MODDIR)` / `-J$(OFFLINE_MODDIR)` – Keep dev module files separate from objects and from each other

On Windows the build additionally links `libgfortran` statically and applies a small
workaround for a locale defect of the UCRT runtime (`src_dev/src_driver/wrap_setlocale.c`,
also in `src_ctrl`): the formatted output of real numbers of `libgfortran` saves a
`setlocale` pointer that the UCRT invalidates, which causes rare `SIGSEGV` failures of long
runs. The workaround does not change the results (`WRAP_LOCALE=0` disables it explicitly);
details and measurements are in §5.8 of
[`docs/TEB_MSU_change_history.md`](docs/TEB_MSU_change_history.md).

## References

1. [Bueno, B., Pigeon, G., Norford, L.K., Zibouche, K., Marchadier, C., 2012. Development and evaluation of a building energy model integrated in the TEB scheme. Geoscientific Model Development 5, 433–448.](https://doi.org/10.5194/gmd-5-433-2012)

2. [De Munck, C.S., Lemonsu, A., Bouzouidja, R., Masson, V., Claverie, R., 2013. The GREENROOF module (v7.3) for modelling green roof hydrological and energetic performances within TEB. Geoscientific Model Development 6, 1941–1960.](https://doi.org/10.5194/gmd-6-1941-2013)

3. [Lemonsu, A., Masson, V., Shashua-Bar, L., Erell, E., Pearlmutter, D., 2012. Inclusion of vegetation in the Town Energy Balance model for modelling urban green areas. Geoscientific Model Development 5, 1377–1393.](https://doi.org/10.5194/gmd-5-1377-2012)

4. [Macdonald, R.W., Griffiths, R.F., Hall, D.J., 1998. An improved method for the estimation of surface roughness of obstacle arrays. Atmospheric Environment 32, 1857–1864.](https://doi.org/10.1016/S1352-2310(97)00403-2)

5. [Masson, V., 2000. A Physically-Based Scheme For The Urban Energy Budget In Atmospheric Models. Boundary-Layer Meteorology 94, 357–397.](https://doi.org/10.1023/A:1002463829265)

6. [Meyer, D., Schoetter, R., Masson, V., Grimmond, S., 2020. Enhanced software and platform for the Town Energy Balance (TEB) model. Journal of Open Source Software 5, 2008.](https://doi.org/10.21105/joss.02008)

7. [Tarasova, M.A., Debolskiy, A.V., Mortikov, E.V., Varentsov, M.I., Glazunov, A.V., Stepanenko, V.M., 2024. On the Parameterization of the Mean Wind Profile for Urban Canopy Models. Lobachevskii Journal of Mathematics 45, 3198–3210.](https://doi.org/10.1134/S1995080224603801)

8. [Tarasova, M.A., Varentsov, M.I., Debolskiy, A.V., Stepanenko, V.M., 2025. Coupling the Town Energy Balance (TEB) Scheme with the COSMO Atmospheric Model: Evaluation Against a Bulk Parameterization (TERRA_URB) for the Moscow Megacity. GES 18, 118–134.](https://doi.org/10.24057/2071-9388-2025-3975)

9. [Wang, W., 2012. An Analytical Model for Mean Wind Profiles in Sparse Canopies. Boundary-Layer Meteorology 142, 383–399.](https://doi.org/10.1007/s10546-011-9687-0)

## Citation

If you use TEB-MSU in your research, please cite:

> [Tarasova, M.A., Varentsov, M.I., Debolskiy, A.V., Stepanenko, V.M., 2025. Coupling the Town Energy Balance (TEB) Scheme with the COSMO Atmospheric Model: Evaluation Against a Bulk Parameterization (TERRA_URB) for the Moscow Megacity. GES 18, 118–134.](https://doi.org/10.24057/2071-9388-2025-3975)

Also, please cite the original TEB model and the relevant references listed above.

## License

TEB-MSU is distributed under the [CeCILL-C](https://cecill.info/licences/Licence_CeCILL-C_V1-en.html) license, following the original TEB model.

## Acknowledgments

TEB-MSU development is supported by Lomonosov Moscow State University and acknowledges the original TEB model development team at CNRM (Météo-France/CNRS).
