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

Both trees report the roof-level speed `WIND_TOP` (`teb_wind_top`, m/s)
for `DEF` and `WANG`. The logarithmic profile uses the effective forcing
speed $V_f$, building height $H$, town displacement height $z_d$, momentum
roughness length $z_0$ and forcing height $z_\mathrm{ref}$ above the roof.

$$
U_\mathrm{top} = V_f
\frac{\ln((H-z_d)/z_0)}{\ln((z_\mathrm{ref}+H-z_d)/z_0)}.
$$

In `src_ctrl` with `TEB_UPSTREAM_CONS`, the wind profile uses $2H/3$
for $H-z_d$ in both logarithms.

For `DEF`, let $r=H/W$ denote the canyon aspect ratio (`urb_h2w`).
The wake factor and canyon speed are

$$
f_\mathrm{wake} = \max\left(2/\pi,\min\left(1,1+2(2/\pi-1)(r-0.5)\right)\right),
\qquad
U_\mathrm{canyon} = \left(f_\mathrm{wake}\exp(-r/4)\right) U_\mathrm{top}.
$$

Both trees first evaluate and store $U_\mathrm{top}$, then multiply the
attenuation factor by that stored speed. This order also applies to
`TEB_UPSTREAM_CONS`. Applying the attenuation before the logarithmic
profile can change rounding and affect subsequent heat and water fluxes.

`WANG` uses the selected FAI to calculate a vertical profile.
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

## 3. Town surface specific humidity

`TEB` normalizes the area-weighted town conductance by a speed $V_e$
from `WIND_THRESHOLD`. For the current `LALDTHRES=.FALSE.` setting and
wind reference height $z_u$ in metres, the speeds in m/s satisfy

$$
V_e = \max(V_f, 0.1\min(10,z_u)), \qquad
C_{H,\mathrm{town}} V_e =
f_\mathrm{bld}\,G_\mathrm{roof} + (1-f_\mathrm{bld})\,G_\mathrm{top}.
$$

Here $f_\mathrm{bld}$ is building fraction. $G_\mathrm{roof}$ and
$G_\mathrm{top}$ are the roof and canyon-top conductances in m/s.
`CALL_DRIVER` uses the same function and wind reference height to recover
surface specific humidity (`teb_qstown_s`, kg/kg) from the latent heat flux.

$$
q_s = q_a \frac{\Pi_s}{\Pi_a} +
\frac{LE_\mathrm{town}}{\rho_a L_v C_{H,\mathrm{town}} V_e}.
$$

$q_a$ is forcing specific humidity, $\Pi_s$ and $\Pi_a$ are the surface
and atmospheric Exner functions, $\rho_a$ is the model air density and
$L_v$ is `XLVTT`. The driver stops if the denominator is nonfinite or
nonpositive. At a height of 28 m with $V=0.5$ m/s the direction is
defined, the profile uses 0.5 m/s and the humidity calculation uses 1 m/s.
The exchange threshold has no role in selecting `CALM`.

## 4. Verification

The [control/development comparison](../../python_tests/ctrl_dev_base_test/README.md)
checks `WIND_TOP`, `U_CANYON`, `U_CAN_PED` and `U_CAN_10M` in both trees.
For `DEF`, the three canopy speeds must equal the same attenuated
`WIND_TOP` at each output time. The full `irrigation` case also exercises
the effect of wind on heat exchange over a wet road.

The [offline block suite](../../python_tests/check_offline_block.py)
checks both schemes with zero wind, speeds on either side of the threshold,
exact equality and cancellation during vector interpolation. It compares
mixed blocks against isolated columns after permutation, checks the mean
FAI against an isotropic profile, and reconstructs $q_s$ from the API
fields with relative tolerance `1e-12` and absolute tolerance `1e-15` kg/kg.
The zero previous friction velocity case exercises the Wang calculation
after the initial substep.
