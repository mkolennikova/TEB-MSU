# Wind at the forcing level and inside the canyon

This description applies to both `src_ctrl` and `src_dev`, including
coupled calls. The [wind selector and FAI](../TEB_MSU_variables_description.md#24-cbs-and-canopy-wind)
control the canopy profile. Both schemes use the same fixed calm threshold.

## 1. Wind used by the physics

At each substep `CALL_DRIVER` receives the eastward and northward components
$u,v$ in m/s. The offline drivers interpolate these components before the call.
Thus two records with opposing winds can give a calm substep.

$$
V = \sqrt{u^2 + v^2}, \qquad V_f = \max(V, 0.1\ \mathrm{m/s}).
$$

The scalar $V_f$ drives the roof-level profile and exchange calculations.
The [forcing columns](../TEB_MSU_variables_description.md#37-atmospheric-forcing)
preserve $u$, $v$ and $V$. The threshold `XVMIN_FORC` is applied to the
magnitude once per column. Individual components retain their signs and
magnitudes. No separate tolerance is used to select `CALM`.

| Condition | Meteorological direction | Wang frontal area index | Canyon vector returned to the host |
| --- | --- | --- | --- |
| $V < 0.1$ m/s (`CALM`) | `XUNDEF` | Arithmetic mean of the eight indices for this cell | $(0,0)$ m/s |
| $V \ge 0.1$ m/s | Clockwise from north, wind blowing from this direction | Sector containing the direction modulo 180° | Canyon speed projected along the forcing vector |

The test uses the computed magnitude before clipping. At exactly 0.1 m/s
the direction is retained. In `CALM`, `ATAN2` is skipped. The scalar
`U_CANYON` remains available for turbulent exchange even when the returned
components `teb_ucanyon` and `teb_vcanyon` are zero. The forcing speed
floor does not impose a lower bound of 0.1 m/s on `U_CANYON`.

## 2. Canopy profile and wall exchange

`DEF` attenuates roof-level wind using the canyon aspect ratio and wake
factor. `WANG` uses the selected FAI to calculate a vertical profile.
The upper edge of each 22.5° sector belongs to that sector. For example,
11.25° selects the first sector and 168.75° selects the eighth.
Directions above 168.75° and below 180° wrap to the first sector.

The imposed horizontal pressure gradient in `WANG` is zero. Its contribution
to the profile is set directly to zero, so the previous friction velocity
can be zero without causing division by zero. The existing 0.01 m/s minimum
for the evaluated Wang speeds and the height limits of the pedestrian and
10 m diagnostics still apply.

Wall heat flux uses the conductance `PAC_WALL`. The dimensionless diagnostic
`PCH_WALL = PAC_WALL / PU_CANYON` is defined only for a positive canyon
speed. Otherwise `URBAN_DRAG` reports `XUNDEF` for this coefficient and
retains the conductance.

## 3. Verification

The [offline block suite](../../python_tests/check_offline_block.py)
checks both schemes with zero wind, speeds on either side of the threshold,
exact equality and cancellation during vector interpolation. It compares
mixed blocks against isolated columns after permutation and checks the mean
FAI against an isotropic profile.
The zero previous friction velocity case exercises the Wang calculation
after the initial substep.
