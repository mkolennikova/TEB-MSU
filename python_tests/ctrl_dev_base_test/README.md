# Comparing `src_ctrl` and `src_dev` on CAPITOUL

The bench builds `src_dev` with `-DTEB_UPSTREAM_CONS_BUGS` and ordinary `src_ctrl`
(without `TEB_UPSTREAM_CONS`). Each configuration starts from the shared
`tests/CAPITOUL/namelist/namelist.nml` template. The bench updates
`&teboffline`, `&tebopts` and `&tebparams` and passes the same resulting file
to both trees. `&teboffline` sets `nvec=1` and `dt=300.`.
`&tebopts` explicitly sets `teb_lcbs_scheme=.FALSE.`,
exchange algorithms and road, roof and town thermal roughness rules.
`&tebparams` contains the momentum roughness lengths. The shared fixture
omits the vegetation ratios. Both trees use a physical ratio of 4.
For enabled external surfaces `src_dev` selects `'EXT'` and its offline
emulator supplies that ratio.
The garden ratio bounds tests use `urb_z0_o_z0h_gdn` in `&tebparams` for
`src_ctrl` and `teb_ctype_z0_o_z0h_gdn` in `&tebopts` for `src_dev`.
For every comparison case, the
two `materials.csv` files must match byte for byte before the output
comparisons are accepted. Their shared SHA-256 is recorded in `report.json`.

```powershell
python -B python_tests/ctrl_dev_base_test/compare.py --toolchain-dir C:\msys64\ucrt64\bin
```

By default, each case has a short run (100 rows) and full CAPITOUL run (17999
rows). `--smoke-only` runs only the short cases. A new external directory is
created by default under `TEB_WORK_ROOT/TEB-Ru/ctrl_dev_base_test/<timestamp>`
(Windows: `W:\Work_TEB`). `--out-dir` selects another external directory;
existing runs are preserved and a path inside the checkout is rejected. On
another machine, specify an external path explicitly. Builds are under
`<out-dir>/build/dev_bugs` and `<out-dir>/build/ctrl`; `--build-root` selects
another external build root. To reuse builds, supply
`--skip-build --build-root <existing root>` and a new `--out-dir`.
`report.md` and `report.json` store per-case results, dictionary and executable
hashes, counts of rows with rain and snow, counts of rows with road and roof
snow fractions, first differences and maximum errors. Logs and CSVs remain in
the bench directory. Forcing is copied into its `input/`; programs run from
external case directories with short relative arguments. The SHA of the shared
parameter file is checked after copying to each case. Precision/FPE flags are
preserved and bounds checks are enabled; ignored Make recipe errors also count
as failure.

Before comparing model outputs, the bench checks the same namelist cases in
both drivers. These cover all eight mandatory forcing fields, duplicate
assignments, positive years outside 1900–2200, timestep compatibility
and invalid scheme names. Each forcing key is tested with a two-value
list. The drivers must reject lists, path substrings, unquoted paths and
overlong directory names. A comment after `=` may precede the value on
the next line. Tests verify the source line for invalid forcing values
and check that omitted coordinates and height reproduce their defaults.
The [literal checks](../../docs/TEB_MSU_variables_description.md#21-input-rules)
compare equivalent spellings with the baseline output in each tree. They
cover the eight logical forms, decimal exponents, forcing subscripts and
the single repeat prefix. With the garden and greenroof disabled, selecting
`EXT` or `EXT_NEU` for either surface must preserve the baseline main CSV.
The control driver must leave the corresponding emulator inactive and the
development driver must leave the emulator CSV empty.
Each driver must produce identical output
for an omitted and an empty `&tebopts` group. The five shared
roughness and displacement selectors are tested with bare, single-quoted
and double-quoted values beginning with `+` or `.`. Rejection cases include
unquoted scheme names, option lists, malformed signs and exponents,
truncated logical words, empty forcing values, overflow and underflow to
zero. Multiline tests check the source lines of invalid options, scalar
parameters, layer values and cell-list elements. Both drivers reject
lists for `teb_utc_hour`. For an unindexed list of building heights,
the tests check the single-value requirement in `src_ctrl` and the
`urb_h_bld(:)` hint in `src_dev`.

The tests also cover numeric bounds, non-finite values, derived town
lengths, fractions with their activation switches, material profiles,
BEM and watering schedules. They check both endpoints of the canyon
azimuth range, reject invalid angles under `UNIF` and `ORIE`, and test
traffic and industry separately for negative heat release. Negative UTC
and temperature offsets remain valid. For representative
[map requests](../../docs/TEB_MSU_variables_description.md#21-input-rules),
the same `-1` must fail in the control reader and reach `teb_interface`
in development. The development offline call omits `TMAPS`, so its error
must identify the requested key and the first active block and cell.

A warm indoor start with `DXCOIL` checks that
omitting `teb_cap_sys_rat` produces the same time series as setting it to
100 W/m² of floor area. With `IDEAL`, the same 310 K indoor temperature
is used to check the `teb_m_sys_rat` default of `0.0067` kg/(m² s) of building
footprint and the response to doubling the flow. Cases with cooling off,
`DEF` and an invalid cell in a list check when the flow must be positive
and finite.

The bench compares omitted heat capacities and conductivities with the
CAPITOUL scalars and omitted depths with the explicit five-layer defaults.
It checks that scalars for all nine properties match uniform profiles.
With `WANG`, scalar FAI inputs are compared with an explicit uniform
directional profile. For three canyon geometries, the bench checks that
omitting FAI gives the same output as entering the geometric value explicitly
in each tree. It also checks the `src_dev` cell selectors, invalid cell
values, migration diagnostics and rejection of zero FAI with both `DEF`
and `WANG`. Omitted `teb_lshade` must reproduce `.FALSE.` in each tree.
The full `shade` case tests the response to enabling window shading.
See the [profile rules](../../docs/TEB_MSU_variables_description.md#21-input-rules).

Rejection cases verify a nonzero exit status and the expected diagnostic,
including the cell, direction or layer for indexed values. Results are
recorded under `namelist_inputs` in `report.json`.

`--upstream-nml <CAPITOUL input.nml>` adds the `upstream_materials` case.
Use the CAPITOUL namelist from the TEB revision pinned by
[upstream_cons_test](../upstream_cons_test/README.md). The bench writes
the upstream roof, road and wall profiles as unindexed assignments
and checks all layer depths, heat capacities and conductivities in each
tree's `materials.csv` against the upstream input. The output comparison
uses the same tolerances as the other cases, which apply the shared
CAPITOUL scalar values uniformly through the exterior layers.

Ordinary `src_ctrl` reads one cell and writes the main series to `TEB_output.csv`.
`nvec>1`, CBS and block dumps are explicitly rejected. Use the compatible
output defaults. `&tebopts` enables the main file and selects block 1, cell 1.
`&teboffline` keeps both auxiliary switches true and `teb_lwrite_test_dump`
false. The input checks cover omitted and reordered groups, migration errors,
selector syntax and bounds, and the development-only floor count.

For Moscow January 2024 forcing from `TEB_Work`:

```powershell
python python_tests/ctrl_dev_base_test/compare.py `
  --forcing-nml W:\TEB_work\Moscow_winter\forcing_ERA5\namelist_forcing.nml `
  --replacement-wind W:\TEB_work\Moscow_winter_nosnow\forcing_ERA5\forcing_txt\Forc_WIND.txt `
  --irrigation-months 1 1 `
  --out-dir W:\Work_TEB\TEB-Ru\ctrl_dev_moscow_winter `
  --toolchain-dir C:\msys64\ucrt64\bin
```

The full run here has 744 steps (743 output rows). The original
`Moscow_winter/Forc_WIND.txt` is damaged: it has only 240 rows and incorrect
values from the first row. The wind file from `Moscow_winter_nosnow` has all
744 rows; the other files of these two datasets are byte-identical except for
snow. The bench copies `Moscow_winter/forcing_txt/` into the results directory,
replaces only wind there, and sets the generated dictionary's path to this copy.
`TEB_Work` data are unchanged; sources and hashes are recorded in the report.
`--forcing-dir` selects another source data directory if needed. The January
irrigation schedule in the command above artificially enables this mode to
exercise the branch; other parameters come from the shared CAPITOUL base
configuration. `shade` is not activated in the January forcing: indoor
temperature stays below the shading threshold. `src_ctrl` and `src_dev` are
compared in this case, but the overall activity check returns `fail` and exit
code 1. The report shows comparison and activity-check results separately.

For the extended period from 1 December 2023 to 1 May 2024, use the verified
`D:\TEB_work\Moscow_D5_2023-24` dataset (3649 hourly records):

```powershell
python python_tests/ctrl_dev_base_test/compare.py `
  --forcing-nml D:\TEB_work\Moscow_D5_2023-24\forcing_ERA5\namelist_forcing.nml `
  --irrigation-months 1 4 `
  --out-dir W:\Work_TEB\TEB-Ru\ctrl_dev_moscow_2023_24 `
  --toolchain-dir C:\msys64\ucrt64\bin
```

All 16 tree comparisons passed in this run (8 configurations × short and full
runs; 3648 full-output rows). Irrigation was artificially enabled from January
to April to exercise that branch. `shade` does not affect results during this
period either: maximum base-case `TI_BLD` is approximately 295.57 K, below the
297.16 K shading threshold. Thus the overall bench status is `fail` for activity
while the output comparison is `pass`.

The shared CAPITOUL template supplies `teb_fai=0.5` for all directions.
The `wang_zd` case changes the wind and displacement schemes while retaining
this value. To use eight distinct directions in a standalone run, write
`teb_fai` without indices as described in the [FAI input rules](../../docs/TEB_MSU_variables_description.md#24-cbs-and-canopy-wind).

## Cases

| Case | Changes to the base configuration |
| --- | --- |
| `base` | Garden and greenroof off; `teb_lshade=.FALSE.` |
| `garden` | Garden on, `fr_garden=0.11`, `PROXY_OLD` |
| `greenroof` | Greenroof on, `teb_frac_gr=0.3`, `PROXY_OLD` |
| `garden_greenroof` | Garden and greenroof enabled together |
| `irrigation` | Road irrigation enabled with the base dictionary's summer schedule |
| `wang_zd` | `teb_ctype_wind = 'WANG'`, `teb_ctype_zd_town='0.4H'` |
| `no_bem` | `teb_ctype_bem='DEF'`, `teb_frac_gz=0.0` |
| `shade` | `teb_lshade=.TRUE.` with BEM enabled |
| `upstream_materials` (optional) | Identical roof, road and wall properties from the upstream CAPITOUL input |

`garden`, `greenroof` and their combination use the historical `PROXY_OLD`
scheme shared by both trees. Garden and greenroof are disabled in all other
cases. Glazing fraction must be zero with BEM disabled; otherwise both drivers
stop.

## Criterion

The test checks all 41 control columns in order and the relative order
of shared columns in the development file, accounting for the optional
HVAC and solar production fields. Both files must end with the same three
solar angles and fourteen forcing columns in the
[documented order](../../docs/TEB_MSU_variables_description.md#31-files-and-time-sampling).

Time and 13 of the 14 forcing fields must match exactly as text, including
`Forc_WIND`, `Forc_DIR`, `Forc_RHOA` and `Forc_QA`. For `Forc_QV`, the test
replays the control driver's humidity conversion in every row. With
`q = dev.Forc_QV` and `rho = dev.Forc_RHOA`, the product `q * rho` must
equal the CSV vapor density `Forc_QA` and `(q * rho) / rho` must equal
the control `Forc_QV` exactly. The report counts rows where this step
changes the last bits. No tolerance is used for forcing fields.

The predefined model diagnostics and solar angles are compared with tolerance
`abs(dev-ctrl) <= 1e-10 + 1e-10 * max(abs(dev), abs(ctrl))`.
Nonfinite values, a missing required column, an incorrect row count or mismatched
forcing cause failure. Differences in numeric text within tolerance are shown
in the report and do not by themselves violate the criterion.

All cases compare [roof-level wind speed](../../docs/schemes/TEB_MSU_wind.md#2-canopy-profile-and-wall-exchange)
(`WIND_TOP`), including `DEF` and the `wang_zd` case with `WANG`.

`SOLAR_PROD` is written by `src_ctrl` but absent from `src_dev` when panels are
disabled. In `no_bem`, the test
compares `H_WASTE` and requires `HVAC_COOL`, `HVAC_HEAT` and `H_WASTE` in
`src_ctrl` to be zero. Only `src_ctrl` writes the two `HVAC_*` columns in this
mode.

The full run checks actual activity of added modes: nonzero garden and greenroof
fluxes, and a response relative to base `src_dev` for irrigation, Wang, BEM
disabling and shading. An inactive case is a failure.

The `irrigation` case checks the inherited whole-step schedule in both
executables under the comparison flags. The [block suite](../check_offline_block.py)
checks daily water delivery in ordinary `src_dev` separately.
See [D11](../../docs/TEB_MSU_source_defects.md#d11-road-watering-across-solar-time-steps).

The test compares shared outputs, not all internal states. In particular,
`PIMB_ROAD` from D10 is not included in the shared table and requires a separate
check.
