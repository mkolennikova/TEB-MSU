#!/usr/bin/env python3
"""Compare ctrl with dev's inherited-bug build on shared configurations."""

from __future__ import annotations

import argparse
import csv
import hashlib
from itertools import zip_longest
import json
import math
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path
from datetime import datetime

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from teb_namelist import (AERODYNAMIC_DEFAULTS, OFFLINE_NAMES, model_group, apply_model_overrides,
                          apply_namelist_overrides, group_values)  # noqa: E402
from upstream_cons_test import common as upstream  # noqa: E402


REPO = Path(__file__).resolve().parents[2]
CASE = REPO / "tests" / "CAPITOUL"
PARAM_TEMPLATE = CASE / "namelist" / "namelist.nml"
FORCING_TEMPLATE = CASE / "namelist" / "namelist_forcing.nml"
WORK_ROOT = Path(os.environ.get("TEB_WORK_ROOT", r"W:\Work_TEB" if os.name == "nt" else "/tmp/teb-work"))
DEFAULT_OUT = WORK_ROOT / "TEB-Ru" / "ctrl_dev_base_test" / datetime.now().strftime("%Y%m%d_%H%M%S")
ATOL = 1e-10
RTOL = 1e-10

# Check the control header in file order even for fields excluded from
# numerical comparison. The dev writer inserts additional diagnostics.
CTRL_DIAGNOSTICS = (
    "T_ROOF1", "T_CANYON", "T_ROAD1", "T_WALLA1", "T_WALLB1", "TI_BLD",
    "Q_CANYON", "P_CANYON", "U_CANYON", "U_CAN_PED", "U_CAN_10M",
    "H_TOWN", "LE_TOWN", "RN_TOWN", "HVAC_COOL", "HVAC_HEAT",
    "SOLAR_PROD", "WIND_TOP", "USTAR_TOWN", "ALB_TOWN", "AHF_TRAFFIC",
    "H_WASTE", "GFLUX_TOWN",
)
SOLAR_COLUMNS = ("SOLAR_ZENITH", "SOLAR_ELEV", "SOLAR_AZIM")
FORCING_COLUMNS = (
    "Forc_TA", "Forc_QA", "Forc_QV", "Forc_U", "Forc_V", "Forc_WIND", "Forc_DIR",
    "Forc_PS", "Forc_RHOA", "Forc_RAIN", "Forc_SNOW", "Forc_LW", "Forc_DIR_SW", "Forc_SCA_SW",
)
CSV_TAIL = SOLAR_COLUMNS + FORCING_COLUMNS
CTRL_HEADER = ("time",) + CTRL_DIAGNOSTICS + CSV_TAIL
EXCLUDED_CTRL_COLUMNS = {
    "SOLAR_PROD": "dev omits the column when solar panels are off",
}

# Every overlay is applied to the same shared CAPITOUL parameter namelist.
CASE_OVERRIDES = {
    "base": {},
    "garden": {"teb_lgarden": ".TRUE.", "fr_garden": "0.11",
               "teb_ctype_garden": "'PROXY_OLD'"},
    "greenroof": {"teb_lgreenroof": ".TRUE.", "teb_frac_gr": "0.3",
                  "teb_ctype_greenroof": "'PROXY_OLD'"},
    "garden_greenroof": {"teb_lgarden": ".TRUE.", "fr_garden": "0.11",
                         "teb_ctype_garden": "'PROXY_OLD'",
                         "teb_lgreenroof": ".TRUE.", "teb_frac_gr": "0.3",
                         "teb_ctype_greenroof": "'PROXY_OLD'"},
    "irrigation": {"teb_lroad_irrig": ".TRUE."},
    "wang_zd": {"teb_ctype_wind": "'WANG'", "teb_ctype_zd_town": "'0.4H'"},
    "no_bem": {"teb_ctype_bem": "'DEF'", "teb_frac_gz": "0.0"},
    "shade": {"teb_lshade": ".TRUE."},
}

# Direct active diagnostics (dev only), or case-vs-base response fields.
ACTIVITY = {
    "garden": (("H_GARDEN",), ()),
    "greenroof": (("H_GREENROOF",), ()),
    "garden_greenroof": (("H_GARDEN", "H_GREENROOF"), ()),
    "irrigation": ((), ("WS_ROAD",)),
    "wang_zd": ((), ("U_CANYON",)),
    "no_bem": ((), ("TI_BLD",)),
    "shade": ((), ("TI_BLD", "HVAC_COOL", "HVAC_HEAT")),
    "upstream_materials": ((), ("T_ROOF1", "T_ROAD1", "T_WALLA1")),
}


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def read_template(path: Path) -> str:
    # Preserve the input line endings when applying case overrides.
    with path.open("r", encoding="utf-8", newline="") as stream:
        return stream.read()


def write_template(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", encoding="utf-8", newline="") as stream:
        stream.write(content)


def external(path: Path) -> Path:
    path = path.expanduser().resolve()
    if path == REPO or REPO in path.parents:
        raise ValueError(f"Builds and runs must be outside the checkout: {path}")
    return path


def prepare_namelists(out: Path, smoke_steps: int, forcing_source: Path,
                      forcing_dir: Path | None, irrigation_months: tuple[int, int] | None,
                      replacement_wind: Path | None, upstream_nml: Path | None) -> dict:
    param = read_template(PARAM_TEMPLATE)
    groups = {group: group_values(param, group) for group in ("teboffline", "tebopts", "tebparams")}
    expected = {
        "nvec": "1",
        "teb_lgarden": ".false.",
        "fr_garden": "0.0",
        "teb_lgreenroof": ".false.",
        "teb_frac_gr": "0.0",
        "teb_lsolar_panel": ".false.",
        "teb_lroad_irrig": ".false.",
        "teb_ctype_bem": "'bem'",
        "teb_ctype_wind": "'def'",
    }
    for key, value in expected.items():
        values = groups[model_group(key)]
        actual = values.get(key, "").lower()
        if actual != value:
            raise ValueError(f"base namelist has {key}={actual}, expected {value}")
    if "teb_lshade" in groups["tebopts"]:
        raise ValueError("base namelist already sets teb_lshade; review the test configuration")
    common = {"teb_lshade": ".FALSE.", "teb_lcbs_scheme": ".FALSE."}
    case_overrides = {case: dict(overrides) for case, overrides in CASE_OVERRIDES.items()}
    materials = None
    if upstream_nml is not None:
        materials = upstream.upstream_materials(read_template(upstream_nml))
        case_overrides["upstream_materials"] = upstream.material_profile_overrides(materials)
    if irrigation_months is not None:
        start, end = irrigation_months
        case_overrides["irrigation"].update({"teb_rd_irrig_start_m": str(start),
                                             "teb_rd_irrig_end_m": str(end)})
    param_paths = {}
    for case, overrides in case_overrides.items():
        case_param = apply_model_overrides(param, {**common, **overrides}, defaults=AERODYNAMIC_DEFAULTS)
        param_path = out / "config" / case / "namelist.nml"
        write_template(param_path, case_param)
        param_paths[case] = param_path

    forcing = read_template(forcing_source)
    full_steps = int(group_values(forcing, "tebforcing")["nsteps"])
    if not 2 <= smoke_steps <= full_steps:
        raise ValueError(f"smoke-steps must be in 2..{full_steps}")
    source_forcing_dir = (forcing_dir or CASE / "input").resolve()
    if not source_forcing_dir.is_dir():
        raise ValueError(f"forcing directory does not exist: {source_forcing_dir}")
    if replacement_wind is not None and not replacement_wind.is_file():
        raise ValueError(f"replacement wind file does not exist: {replacement_wind}")
    copied_dir = out / "input"
    copied_dir.mkdir(parents=True, exist_ok=False)
    for source_file in source_forcing_dir.glob("Forc_*.txt"):
        shutil.copyfile(source_file, copied_dir / source_file.name)
    if replacement_wind is not None:
        shutil.copyfile(replacement_wind, copied_dir / "Forc_WIND.txt")
    forcing_dir = copied_dir.resolve()
    for name in ("DIR_SW", "DIR", "LW", "PS", "QA", "RAIN", "SCA_SW", "SNOW", "TA", "WIND"):
        file = forcing_dir / f"Forc_{name}.txt"
        if not file.is_file():
            raise ValueError(f"missing forcing file: {file}")
        with file.open("r", encoding="utf-8") as stream:
            rows = sum(1 for _ in stream)
        if rows < full_steps:
            raise ValueError(f"{file} has {rows} rows, expected at least {full_steps}")
    # Each model runs in out/runs/<case>/<stage>/<tree>; short paths also work
    # with the reference driver's retained 100-character CLI buffers.
    forcing = apply_namelist_overrides(forcing, "tebforcing", {"forcing_path": "'../../../../input/'"})
    smoke = apply_namelist_overrides(forcing, "tebforcing", {"nsteps": str(smoke_steps)})
    smoke_path = out / "config" / "namelist_forcing_smoke.nml"
    full_path = out / "config" / "namelist_forcing_full.nml"
    write_template(smoke_path, smoke)
    write_template(full_path, forcing)
    return {"params": param_paths, "smoke": smoke_path, "full": full_path,
            "full_steps": full_steps, "forcing_source": forcing_source,
            "forcing_dir": forcing_dir, "source_forcing_dir": source_forcing_dir,
            "replacement_wind": replacement_wind, "case_overrides": case_overrides,
            "upstream_materials": materials}


def environment(toolchain_dir: Path | None) -> dict[str, str]:
    env = os.environ.copy()
    env["PYTHONDONTWRITEBYTECODE"] = "1"
    if toolchain_dir is not None:
        if not toolchain_dir.is_dir():
            raise ValueError(f"toolchain directory does not exist: {toolchain_dir}")
        env["PATH"] = str(toolchain_dir) + os.pathsep + env.get("PATH", "")
    if os.name == "nt":
        compiler_dir = toolchain_dir or Path("C:/msys64/ucrt64/bin")
        env["PATH"] = str(compiler_dir) + ";C:/msys64/usr/bin;" + env.get("PATH", "")
    return env


def executable(name: str, env: dict[str, str]) -> str:
    result = shutil.which(name, path=env.get("PATH"))
    if result is None:
        raise ValueError(f"{name} not found in PATH; pass --toolchain-dir")
    return result


def run_command(command: list[str], cwd: Path, env: dict[str, str], log: Path) -> None:
    log.parent.mkdir(parents=True, exist_ok=True)
    with log.open("w", encoding="utf-8", errors="replace") as stream:
        stream.write("command: " + " ".join(command) + "\n")
        stream.write(f"cwd: {cwd}\n\n")
        stream.flush()
        result = subprocess.run(command, cwd=cwd, env=env, stdout=stream,
                                stderr=subprocess.STDOUT, check=False)
    text = log.read_text(encoding="utf-8", errors="replace")
    if result.returncode or re.search(r"(?im)^.*(?:fatal error|error:|Error [0-9]+ \(ignored\)).*$", text):
        tail = "\n".join(log.read_text(encoding="utf-8", errors="replace").splitlines()[-18:])
        raise RuntimeError(f"command failed (rc={result.returncode}): {log}\n{tail}")


def binary_paths(build_root: Path) -> dict[str, Path]:
    return {label: build_root / label / "bin" / ("TEB_offline_" + label + ".exe")
            for label in ("dev_bugs", "ctrl")}


def build_binaries(out: Path, build_root: Path, env: dict[str, str], jobs: int) -> dict[str, Path]:
    make = executable("make", env)
    executable("gfortran", env)
    binaries = binary_paths(build_root)
    for tree, label, define in (
        ("src_dev", "dev_bugs", "-DTEB_UPSTREAM_CONS_BUGS"),
        ("src_ctrl", "ctrl", ""),
    ):
        profile = build_root / label
        binary = binaries[label]
        binary.parent.mkdir(parents=True, exist_ok=True)
        obj = profile / ("common/obj" if label == "dev_bugs" else "obj")
        command = [make, "-C", str(REPO / tree), "-j", str(jobs),
                   "FC=gfortran", "LD=gfortran", f"OBJDIR={obj.as_posix()}",
                   f"EXEC={binary.as_posix()}", f"CPPDEFS={define}", "OTHERFLAGS=-fcheck=all"]
        if label == "dev_bugs":
            command.append("BUILD_ROOT=" + profile.as_posix())
        if os.name == "nt":
            command += ["SHELL=C:/msys64/usr/bin/sh.exe", "WRAP_LOCALE=1"]
            if label == "ctrl":
                command.append("OS=POSIX")
        print(f"build {label} ...", flush=True)
        run_command(command, out, env, out / "logs" / ("build_" + label + ".log"))
        if not binary.is_file():
            raise RuntimeError(f"build did not create {binary}")
    return binaries


def get_binaries(build_root: Path) -> dict[str, Path]:
    binaries = binary_paths(build_root)
    for binary in binaries.values():
        if not binary.is_file():
            raise ValueError(f"missing {binary}; rerun without --skip-build")
    profile = build_root / "dev_bugs" / "build-profile.txt"
    if not profile.is_file() or "CPPDEFS=-DTEB_UPSTREAM_CONS_BUGS" not in profile.read_text(encoding="utf-8"):
        raise ValueError("dev build profile does not confirm TEB_UPSTREAM_CONS_BUGS")
    return binaries


def run_model(binary: Path, label: str, case: str, stage: str, forcing: Path,
              param: Path, out: Path, env: dict[str, str]) -> Path:
    output_dir = out / "runs" / case / stage / label
    output_dir.mkdir(parents=True, exist_ok=False)
    output = output_dir / ("TEB_output_b1_c1.csv" if label == "dev_bugs" else "TEB_output.csv")
    shutil.copyfile(forcing, output_dir / "forcing.nml")
    shutil.copyfile(param, output_dir / "parameters.nml")
    if sha256(param) != sha256(output_dir / "parameters.nml"):
        raise RuntimeError("Staged parameter namelist differs from the shared file")
    log = out / "logs" / f"run_{case}_{stage}_{label}.log"
    command = [str(binary), "-forcing_nml", "forcing.nml",
               "-param_nml", "parameters.nml", "-output", "."]
    print(f"run {case}/{stage} {label} ...", flush=True)
    run_command(command, output_dir, env, log)
    if "ENDS CORRECTLY" not in log.read_text(encoding="utf-8", errors="replace"):
        raise RuntimeError(f"Missing model completion marker: {log}")
    if not output.is_file():
        raise RuntimeError(f"model did not write {output}")
    return output


def check_namelist_inputs(binaries: dict[str, Path], paths: dict, out: Path, env: dict[str, str]) -> dict:
    """Run the same input-contract cases through both offline entry points."""
    params = read_template(paths["params"]["base"])
    forcing = apply_namelist_overrides(read_template(paths["smoke"]), "tebforcing", {
        "teb_year": "2004", "teb_month": "2", "teb_day": "29", "teb_hour": "0",
        "teb_min": "0", "nsteps": "2", "forc_step": "1800", "hlev_teb": "28.",
        "lon_teb": "1.3", "lat_teb": "43.484",
    })
    cases = {"leap_day_without_final_newline": (params, forcing.rstrip("\r\n"), None)}
    for key in ("forcing_path", "teb_year", "teb_month", "teb_day", "teb_hour", "teb_min", "nsteps", "forc_step"):
        missing = upstream.remove_namelist_items(forcing, "tebforcing", [key])
        cases["missing_" + key] = (params, missing, f"{key}: required in &tebforcing")
    for tag, overrides, error in (
        ("longitude_max", {"lon_teb": "360."}, None),
        ("bad_longitude", {"lon_teb": "-360.1"}, "&tebforcing lon_teb:"),
        ("bad_latitude", {"lat_teb": "90.1"}, "&tebforcing lat_teb:"),
        ("bad_record_count", {"nsteps": "1"}, "&tebforcing nsteps:"),
        ("excessive_cadence", {"forc_step": "1.e30"}, "forcing cadence exceeds integer range"),
        ("excessive_steps", {"nsteps": "500000000"}, "total model step count"),
        ("nonfinite_step", {"forc_step": "Inf"}, "&tebforcing forc_step:"),
        ("year_zero", {"teb_year": "0"}, "teb_year: expected a positive year"),
        ("early_year", {"teb_year": "1899", "teb_day": "28"}, None),
        ("late_year", {"teb_year": "2201", "teb_day": "28"}, None),
        ("empty_path", {"forcing_path": "'   '"}, "forcing_path: expected a nonempty path"),
        ("long_path", {"forcing_path": "'" + "x" * 512 + "/'"}, "forcing_path: path is too long"),
        ("bare_path", {"forcing_path": "123"}, "forcing_path: expected one quoted path"),
        ("repeat_path", {"forcing_path": "1*'input/'"}, "forcing_path: expected one quoted path"),
        ("repeat_space", {"nsteps": "1* 2"}, "immediately after 1*"),
        ("bad_calendar_date", {"teb_year": "1900"}, "invalid day of forcing month"),
        ("bad_time", {"teb_min": "60"}, "teb_min: expected 0..59"),
        ("fractional_hour", {"teb_hour": "0.5"}, "teb_hour:"),
        ("nonfinite_height", {"hlev_teb": "NaN"}, "hlev_teb: expected a finite positive value"),
        ("nondivisible_forcing", {"forc_step": "1850"}, "forcing step must be divisible by dt"),
    ):
        cases[tag] = (params, apply_namelist_overrides(forcing, "tebforcing", overrides), error)
    newline = "\r\n" if "\r\n" in forcing else "\n"
    # Every offline forcing key is shared, even when written as a section.
    fields = group_values(forcing, "tebforcing")
    for key, value in fields.items():
        double = apply_namelist_overrides(forcing, "tebforcing", {key: f"{value}, {value}"})
        cases["forcing_list_" + key] = (params, double, f"{key}: received 2 values, expected exactly 1")
    for index, (key, selector, message) in enumerate((
        ("forcing_path", "(1:1)", "Use forcing_path='input/'"),
        ("forcing_path", "(:)", "Use forcing_path='input/'"),
        ("teb_year", "(1)", "scalar only"),
        ("lon_teb", "(2)", "expected index 1"),
        ("lat_teb", "(1:2)", "expected index 1"),
        ("hlev_teb", "(1:1:0)", "stride must be nonzero"),
    )):
        base = upstream.remove_namelist_items(forcing, "tebforcing", [key])
        indexed = apply_namelist_overrides(base, "tebforcing", {key + selector: fields[key]})
        cases[f"forcing_index_{key}_{index}"] = (params, indexed, (f"&tebforcing {key}:", message))
    duplicate = apply_namelist_overrides(forcing, "tebforcing", {"lat_teb(:)": "43.484"})
    cases["forcing_duplicate_section"] = (params, duplicate, "lat_teb: duplicate parameter")
    for key, token, message in (
        ("teb_hour", "1.5", "expected an integer"),
        ("lat_teb", "91.", "expected -90..90"),
        ("teb_min", "60", "expected 0..59"),
        ("forc_step", "1801.", "must be divisible by dt"),
        ("forcing_path", "''", "expected a nonempty path"),
    ):
        base = upstream.remove_namelist_items(forcing, "tebforcing", [key])
        text = f"&tebforcing\n {key} = ! continued\n {token},\n" + base.split("&tebforcing", 1)[1]
        cases["forcing_line_" + key] = (params, text, (f"forcing.nml:3: &tebforcing {key}:", message))
    duplicate = forcing.replace("&tebforcing" + newline, "&tebforcing" + newline + " nsteps=3," + newline, 1)
    cases["duplicate_forcing_key"] = (params, duplicate, "nsteps: duplicate parameter")
    cases["duplicate_forcing_group"] = (params, forcing + forcing, "duplicate namelist group")
    native = upstream.remove_namelist_items(forcing, "tebforcing", ["hlev_teb"])
    native = apply_namelist_overrides(native, "tebforcing", {"hlev_teb(1)": "1*28."})
    cases["existing_native_forcing_form"] = (params, native, None)
    cases["forcing_ampersand_end"] = (params, forcing.rsplit("/", 1)[0] + "&end" + newline, None)
    dollar = re.sub(r"(?im)^([ \t]*)&tebforcing\b", r"\1$tebforcing", forcing, count=1)
    cases["forcing_dollar_end"] = (params, dollar.rsplit("/", 1)[0] + "$end" + newline, None)
    # Include daylight when testing the shading default.
    shade_forcing = apply_namelist_overrides(forcing, "tebforcing", {"nsteps": str(min(49, paths["full_steps"]))})
    cases["shade_omitted"] = (upstream.remove_namelist_items(params, "tebopts", ["teb_lshade"]), shade_forcing, None)
    cases["shade_off"] = (params, shade_forcing, None)
    for key, value, error in (
        ("teb_hroad_dir", "'BAD'", "expected UNIF or ORIE"),
        ("teb_wall_opt", "'BAD'", "expected UNIF or TWO"),
        ("teb_ctype_z0_town", "'BAD'", "teb_ctype_z0_town: expected a length"),
        ("teb_ctype_exch_rd", "'masc95'", "expected MASC95 or DELAGE"),
        ("urb_h_bld", "20.", "belongs in &tebparams"),
        ("unknown_option", "1", "unknown parameter in &tebopts"),
    ):
        changed = apply_namelist_overrides(params, "tebopts", {key: value})
        cases["reject_" + key] = (changed, forcing, error)

    for key, value in (
        ("urb_h_bld", "0."), ("urb_h2w", "-2."), ("urb_fr_bld", "1."),
        ("fr_garden", "-0.1"), ("teb_frac_gr", "1.1"), ("teb_fr_panel", "-2."),
        ("teb_frac_gz", "1.1"), ("teb_zresidential", "-0.1"), ("teb_road_dir", "NaN"),
        ("teb_ti_bld_init", "350.1"), ("teb_qi_bld_init", "-0.01"),
        ("teb_tcool_target", "149."), ("teb_theat_target", "Inf"),
        ("teb_dt_res", "NaN"), ("teb_dt_off", "Inf"),
        ("urb_alb_rd_so", "1.1"), ("urb_alb_wl_th", "1."),
        ("urb_emis_gdn", "0."), ("urb_alb_grf", "1."),
        ("urb_z0_rd", "0."), ("urb_z0_rf", "NaN"), ("urb_z0_snow", "-2."),
        ("urb_z0_gdn", "-1."), ("urb_z0_grf", "0."),
        ("teb_bem_inf", "-2."), ("teb_bem_vent", "-2."), ("teb_bem_cop", "0."),
        ("teb_cap_sys_heat", "NaN"), ("teb_m_sys_rat", "Inf"),
        ("teb_rd_irrig_sum", "NaN"), ("ahf_traffic", "Inf"), ("ahf_industry", "NaN"),
        *((f"urb_{kind}_{surface}", "0.") for kind in ("hcap", "hcon") for surface in ("rf", "rd", "wl")),
    ):
        changed = apply_namelist_overrides(params, "tebparams", {key: value})
        messages = (f"&tebparams {key}:", "value=")
        if key not in {"urb_z0_rd", "urb_z0_rf", "urb_z0_snow"}:
            messages += ("cell=1",)
        cases["range_" + key] = (changed, forcing, messages)

    for name, changes, error in (
        ("timestep", {"dt": "NaN"}, "&teboffline dt:"),
        ("ratio", {"teb_ctype_z0_o_z0h_rf": "'0.5'"}, "&tebopts teb_ctype_z0_o_z0h_rf:"),
        ("zero_divisor", {"teb_ctype_zd_town": "'H/0'"}, "&tebopts teb_ctype_zd_town:"),
        ("displacement", {"teb_ctype_zd_town": "'1H'"}, "expected 0 <= zd < H"),
        ("roughness", {"teb_ctype_z0_town": "'0.51H'"}, "expected 0 < z0 <= 0.5*H"),
        ("log_limit", {"teb_ctype_zd_town": "'0.9H'"}, "H - zd - z0"),
        ("garden_off", {"fr_garden": ".1"}, "teb_lgarden"),
        ("no_road", {"teb_lgarden": "T", "fr_garden": ".38"}, "urb_fr_bld + fr_garden"),
        ("greenroof_off", {"teb_frac_gr": ".1"}, "teb_lgreenroof"),
        ("panels_off", {"teb_fr_panel": ".1"}, "teb_lsolar_panel"),
        ("glazing_def", {"teb_ctype_bem": "'DEF'"}, "teb_ctype_bem"),
        ("fai_zero_def", {"teb_ctype_wind": "'DEF'", "teb_fai": "0."}, "teb_fai: expected finite positive FAI"),
        ("cooling", {"teb_ctype_bem_cool": "'DXCOIL'", "teb_cap_sys_rat": "0."}, "teb_cap_sys_rat:"),
        ("flow_zero", {"teb_m_sys_rat": "0."}, "teb_m_sys_rat: expected > 0 for BEM"),
        ("flow_no_ac", {"teb_lbem_ac": "F", "teb_m_sys_rat": "-.01"}, "teb_m_sys_rat: expected > 0 for BEM"),
        ("flow_def", {"teb_ctype_bem": "'DEF'", "teb_frac_gz": "0.", "teb_m_sys_rat": "0."}, None),
        ("flow_def_nan", {"teb_ctype_bem": "'DEF'", "teb_frac_gz": "0.", "teb_m_sys_rat": "NaN"}, "teb_m_sys_rat:"),
        ("heating", {"teb_ctype_bem_heat": "'FINCAP'", "teb_cap_sys_heat": "-2."}, "teb_cap_sys_heat:"),
        ("month", {"teb_lroad_irrig": "T", "teb_rd_irrig_end_m": "13."}, "teb_rd_irrig_end_m:"),
        ("hour", {"teb_lroad_irrig": "T", "teb_rd_irrig_start_h": "-2."}, "teb_rd_irrig_start_h:"),
        ("amount", {"teb_lroad_irrig": "T", "teb_rd_irrig_sum": "-2."}, "teb_rd_irrig_sum:"),
        ("inactive", {"teb_lbem_ac": "F", "teb_bem_cop": "0.", "teb_cap_sys_rat": "0.",
                      "teb_cap_sys_heat": "-1.", "teb_rd_irrig_end_m": "13."}, None),
        ("signed", {"teb_dt_res": "-1.", "teb_dt_off": "-1.", "teb_utc_hour": "-1"}, None),
        ("road_north", {"teb_hroad_dir": "'ORIE'", "teb_road_dir": "360."}, None),
        ("road_negative", {"teb_hroad_dir": "'UNIF'", "teb_road_dir": "-20."},
         ("&tebparams teb_road_dir:", "0..360", "cell=1")),
        ("road_above_turn", {"teb_hroad_dir": "'ORIE'", "teb_road_dir": "360.01"},
         ("&tebparams teb_road_dir:", "0..360", "cell=1")),
        ("heat_zero", {"ahf_traffic": "0.", "ahf_industry": "0.", "teb_road_dir": "0."}, None),
        ("heat_positive", {"ahf_traffic": "15.", "ahf_industry": "3.5"}, None),
        ("traffic_negative", {"ahf_traffic": "-2."}, ("&tebparams ahf_traffic:", ">= 0", "cell=1")),
        ("industry_negative", {"ahf_industry": "-.01"}, ("&tebparams ahf_industry:", ">= 0", "cell=1")),
        ("wrap", {"teb_lroad_irrig": "T", "teb_rd_irrig_start_m": "12.", "teb_rd_irrig_end_m": "1.",
                  "teb_rd_irrig_start_h": "23.5", "teb_rd_irrig_end_h": "0.5"}, None),
        ("bounds", {"urb_alb_rf_so": "1.", "urb_alb_rd_so": "0.", "urb_alb_wl_th": "0.",
                    "teb_ctype_z0_o_z0h_rf": "'1'"}, None),
    ):
        cases[name] = (apply_model_overrides(params, changes), forcing, error)
    # Both executables reject unresolved requests. Only the dev configuration
    # reader can defer them until the first active cell.
    for key in ("urb_h_bld", "urb_h2w", "urb_fr_bld", "teb_fai", "teb_road_dir", "urb_z0_snow",
                "teb_bem_inf", "teb_fr_panel", "ahf_traffic", "ahf_industry", "urb_hcap_rd", "urb_d_wl"):
        cases["map_" + key] = (apply_model_overrides(params, {key: "-1."}), forcing, {
            "ctrl": f"&tebparams {key}:",
            "dev_bugs": (f"TEB_INTERFACE: {key}:", "TMAPS was not supplied", "block=1, cell=1")})
    # Both surfaces are disabled with zero area in the base case.
    dormant = {}
    for surface in ("garden", "greenroof"):
        for scheme in ("PROXY_OLD", "EXT", "EXT_NEU"):
            name = f"disabled_{surface}_{scheme}"
            dormant[name] = surface
            inactive = apply_model_overrides(params, {f"teb_ctype_{surface}": repr(scheme)})
            cases[name] = (inactive, forcing, None)
    # The control garden ratio is a parameter, the development rule an option.
    for name, value, expected in (
        ("garden_ratio_min", "1.", None),
        ("garden_ratio_invalid", ".99", {"ctrl": ("&tebparams urb_z0_o_z0h_gdn:", "cell=1", "value="),
                                         "dev_bugs": "&tebopts teb_ctype_z0_o_z0h_gdn:"}),
    ):
        keys = {"ctrl": "urb_z0_o_z0h_gdn", "dev_bugs": "teb_ctype_z0_o_z0h_gdn"}
        variants = {label: apply_model_overrides(params, {key: value}) for label, key in keys.items()}
        cases[name] = (variants, forcing, expected)
    wang = apply_model_overrides(params, {"teb_ctype_wind": "'WANG'"})
    no_fai = upstream.remove_namelist_items(wang, "tebparams", ["teb_fai"])
    fai_defaults = []
    for i, (hw, fraction) in enumerate(((1.38158, .62), (.8, .25), (2., .45))):
        geometry = apply_model_overrides(no_fai, {"urb_h2w": repr(hw), "urb_fr_bld": repr(fraction)})
        fai = 2. * hw * (1. - fraction) / math.pi
        left, right = f"omitted_{i}", f"geometry_{i}"
        cases["fai_" + left] = (geometry, forcing, None)
        cases["fai_" + right] = (apply_model_overrides(geometry, {"teb_fai": repr(fai)}), forcing, None)
        fai_defaults.append((left, right))
    directions = ".1,.2,.3,.4,.5,.6,.7,.8"
    for name, selector, values, error in (
        ("scalar", "", ".23", None),
        ("repeated", "", ",".join([".23"] * 8), None),
        ("cell_list", "(:)", ".23", {"ctrl": "only unindexed", "dev_bugs": None}),
        ("legacy_directions", "(:)", directions, {"ctrl": "only unindexed", "dev_bugs": "Expected exactly 1"}),
        ("common_directions", "", directions, None),
        ("legacy_cell", "(:,1)", ".23", "deprecated selector (:,i)"),
        ("cell", "(1,:)", ".23", {"ctrl": "only unindexed", "dev_bugs": None}),
        ("short", "", ".1,.2", "received 2 values"),
        ("short_profile", "(1,:)", ".1,.2", {"ctrl": "only unindexed", "dev_bugs": "Expected 1 or 8"}),
        ("negative_direction", "", ".2,.3,.2,-.1,.2,.3,.2,.1", ("teb_fai:", "direction=4")),
        ("invalid", "", "NaN", ("teb_fai:", "cell=1")),
        ("negative", "", "-.1", ("teb_fai:", "cell=1")),
        ("zero_wang", "", "0.", ("teb_fai: expected finite positive FAI", "cell=1")),
        ("zero_direction", "", ".1,.2,.3,.4,.5,0.,.7,.8", ("teb_fai:", "direction=6")),
    ):
        changed = apply_model_overrides(no_fai, {"teb_fai" + selector: values})
        cases["fai_" + name] = (changed, forcing, error)

    # The default CAPITOUL scalars and explicit profiles should reach every layer.
    material_keys = [f"urb_{kind}_{surface}" for kind in ("hcap", "hcon") for surface in ("rf", "rd", "wl")]
    no_materials = upstream.remove_namelist_items(params, "tebparams", material_keys)
    cases["materials_omitted"] = (no_materials, forcing, None)
    scalars = {key: str(1500000 + i * 10000 if "hcap" in key else 1. + i / 10)
               for i, key in enumerate(material_keys)}
    scalars.update({"urb_d_rf": ".08", "urb_d_rd": ".09", "urb_d_wl": ".10"})
    cases["materials_scalar"] = (apply_model_overrides(params, scalars), forcing, None)
    uniform = {key: ",".join([value] * 5) for key, value in scalars.items()}
    cases["materials_profile"] = (apply_model_overrides(params, uniform), forcing, None)
    defaults = {"urb_d_rf": ".001,.098,.132,.098,.001", "urb_d_wl": ".001,.098,.132,.098,.001",
                "urb_d_rd": ".001,.045296296,.092592593,.27777778,.83333333"}
    cases["depths_explicit"] = (apply_model_overrides(params, defaults), forcing, None)
    for name, key, values, error in (
        ("short", "urb_d_rf", ".1,.2", "Expected 1 or 5"),
        ("negative", "urb_d_rd", ".1,.2,-.1,.2,.3", ("urb_d_rd:", "layer=3")),
        ("nonfinite", "urb_d_wl", "NaN", "finite and positive"),
        ("old_cell", "urb_d_rf(:,1)", ".1", "deprecated selector (:,i)"),
    ):
        cases["depth_" + name] = (apply_model_overrides(params, {key: values}), forcing, error)

    # A warm indoor start exercises the coil even in the winter CAPITOUL fixture.
    cooling = apply_model_overrides(params, {
        "teb_ctype_bem_cool": "'DXCOIL'", "teb_ctype_natvent": "'NONE'",
        "teb_ti_bld_init": "310.", "teb_cap_sys_rat": "100.",
    })
    cases["capacity_explicit"] = (cooling, forcing, None)
    cases["capacity_default"] = (
        upstream.remove_namelist_items(cooling, "tebparams", ["teb_cap_sys_rat"]), forcing, None,
    )
    airflow = apply_model_overrides(cooling, {"teb_ctype_bem_cool": "'IDEAL'", "teb_m_sys_rat": "0.0067"})
    cases["flow_explicit"] = (airflow, forcing, None)
    cases["flow_default"] = (
        upstream.remove_namelist_items(airflow, "tebparams", ["teb_m_sys_rat"]), forcing, None,
    )
    cases["flow_double"] = (apply_model_overrides(airflow, {"teb_m_sys_rat": "0.0134"}), forcing, None)
    cases["excessive_duration"] = (
        apply_model_overrides(params, {"dt": "1.e30"}),
        apply_namelist_overrides(forcing, "tebforcing", {"forc_step": "1.e30"}),
        "forcing duration exceeds integer day range",
    )
    for name, changes, messages in (
        ("cell_length", {"teb_ctype_z0_town": "'5m'", "urb_h_bld(:)": "20.,5.,20."},
         ("teb_ctype_z0_town:", "cell=2")),
        ("cell_fai", {"teb_fai(:)": ".1,NaN,.3"}, ("teb_fai:", "cell=2")),
        ("cell_property", {"urb_hcap_rd(:)": "1.e6,1.e6,0."}, ("urb_hcap_rd:", "cell=3")),
        ("cell_flow", {"teb_m_sys_rat(:)": ".00335,0.,.0134"}, ("teb_m_sys_rat:", "cell=2")),
        ("cell_disabled", {"teb_rd_irrig_sum(:)": "0.,Inf,1."}, ("teb_rd_irrig_sum:", "cell=2")),
    ):
        changed = apply_model_overrides(params, {"nvec": "3", **changes})
        cases[name] = (changed, forcing, {"ctrl": "only unindexed", "dev_bugs": messages})
    for selector, error in (("", ("urb_hcon_rd:", "layer=3")),
                            ("(1,:)", {"ctrl": "only unindexed",
                                       "dev_bugs": ("urb_hcon_rd:", "layer=3", "cell=1")})):
        profile = upstream.remove_namelist_items(params, "tebparams", ["urb_hcon_rd"])
        profile = apply_model_overrides(profile, {"urb_hcon_rd" + selector: ".1,.2,NaN,.4,.5"})
        cases["profile_" + ("common" if not selector else "cell")] = (profile, forcing, error)

    # Exercise all five shared string rules with tokens that start with + or .
    # and compare each spelling against the same non-default configuration.
    rules = {"teb_ctype_z0_o_z0h_rd": "+2D+2", "teb_ctype_z0_o_z0h_rf": ".3e3",
             "teb_ctype_z0_o_z0h_town": "+.4e3", "teb_ctype_z0_town": "+0.1H",
             "teb_ctype_zd_town": ".5H"}
    for form, quote in (("bare", ""), ("single", "'"), ("double", '"')):
        values = {key: f"{quote}{value}{quote}" for key, value in rules.items()}
        cases["rules_" + form] = (apply_model_overrides(params, values), forcing, None)
    cases["options_omitted"] = ("&tebparams /\n", forcing, None)
    cases["options_empty"] = ("&tebopts /\n&tebparams /\n", forcing, None)

    # Shared driver defaults and the single active control cell.
    cases["offline_last"] = ("&tebparams /\n&tebopts teb_log_block=-1 teb_log_cell=-1 /\n"
                             "&teboffline nvec=1 dt=300. /\n", forcing, None)
    cases["offline_twice"] = (params + "\n&teboffline /\n", forcing, "duplicate namelist group")
    cases["offline_list"] = ("&teboffline dt=30.,60. / &tebparams /", forcing, "expected exactly 1")
    cases["offline_index"] = ("&teboffline dt(1)=30. / &tebparams /", forcing, "indexed assignments")
    cases["log_cell_bounds"] = ("&tebopts teb_log_cell=2 / &tebparams /", forcing,
                                {"ctrl": "supports cell 1", "dev_bugs": "missing or inactive cell"})
    cases["log_block_bounds"] = ("&tebopts teb_log_block=2 / &tebparams /", forcing,
                                 {"ctrl": "supports block 1", "dev_bugs": "unknown block"})
    cases["log_token_line"] = ("&tebopts teb_log_cell=1,\n 2.0 / &tebparams /", forcing,
                               ("parameters.nml:2: &tebopts teb_log_cell:", "expected an integer"))
    cases["floor_option"] = ("&tebopts teb_nfloor_layer=5 / &tebparams /", forcing,
                             {"ctrl": "supported only in src_dev", "dev_bugs": None})
    for key in sorted(OFFLINE_NAMES):
        cases["moved_" + key] = (f"&tebopts\n {key}=1 / &tebparams /", forcing,
                                 ("parameters.nml:2:", key, "belongs in &teboffline"))

    # Value diagnostics must follow the token across comments and newlines.
    for key, token, message in (
        ("nvec", "1.5", "expected an integer"),
        ("dt", "0.", "must be finite and positive"),
        ("teb_lshade", "FalseValue", "logical value"),
        ("teb_ctype_bem", "BEM", "expected a quoted string"),
        ("teb_ctype_wind", "'BAD'", "expected DEF or WANG"),
        ("teb_wall_opt", "'UNIFORM'", "exceeds supported length"),
        ("teb_ctype_z0_o_z0h_rd", "-2D+2", "expected a finite ratio"),
        ("teb_ctype_zd_town", "'H/0'", "expected a length"),
    ):
        group = model_group(key)
        text = f"&{group}\n {key} = ! continued\n {token}\n/\n&tebparams /\n"
        cases["option_line_" + key] = (text, forcing, (f"parameters.nml:3: &{group} {key}:", message))
    cases["option_list"] = ("&tebopts teb_lshade=T,F /\n&tebparams /\n", forcing,
                            "teb_lshade: received 2 values, expected exactly 1")

    # Scalar, single-column and per-cell assignments retain the token location.
    for key, token, message in (
        ("teb_utc_hour", "3.0", "expected an integer"),
        ("urb_z0_gdn", "1D-", "input=1D-, cell=1"),
        ("urb_h_bld", "NaN", "value=NaN, cell=1"),
        ("urb_hcon_rf", ".1 .2\n ! layer three\n .3D-,.4,.5", "input=.3D-, layer=3"),
    ):
        text = f"&tebparams\n {key} = ! continued\n {token}\n/\n"
        line = 3 + token.count("\n")
        cases["parameter_line_" + key] = (text, forcing, (f"parameters.nml:{line}: &tebparams {key}:", message))
    cases["parameter_cell_line"] = (
        "&teboffline nvec=3 /\n&tebparams\n urb_h_bld(:)=12, ! cell one\n 1e+, 15.\n/\n", forcing,
        {"ctrl": "only unindexed", "dev_bugs": ("parameters.nml:4: &tebparams urb_h_bld:", "input=1e+, cell=2")})
    cases["parameter_scalar_list"] = ("&tebparams teb_utc_hour=1,2 /\n", forcing,
                                      "teb_utc_hour: received 2 values, expected one scalar")
    cases["parameter_bare_list"] = ("&tebparams urb_h_bld=12,15 /\n", forcing,
                                    {"ctrl": "expected one scalar", "dev_bugs": "require urb_h_bld(:)"})

    # All accepted spellings below must reproduce the same physical inputs.
    base = upstream.remove_namelist_items(forcing, "tebforcing", ["lon_teb", "lat_teb", "hlev_teb"])
    continued = apply_namelist_overrides(base, "tebforcing", {
        "lon_teb(1:)": "1*1.3", "lat_teb(:1)": "43.484", "hlev_teb(1:1:-1)": "28.",
        "forcing_path": "! directory\n " + fields["forcing_path"].replace("'", '"'),
        "nsteps": "! records\n 1*2", "forc_step": "! seconds\n 1.8d3"})
    cases["forcing_continued"] = (params, continued, None)
    cases["forcing_defaults"] = (params, base, None)
    equivalent_literals = ["forcing_continued", "forcing_defaults"]
    for index, (yes, no) in enumerate(((".True.", ".FALSE."), (".t.", ".F."),
                                        ("TRUE", "FaLsE"), ("T", "f"))):
        values = {"teb_lbem_ac": yes, "teb_lgarden": no, "teb_lwrite_output": yes,
                  "nvec": "+001", "dt": ".3D+3", "teb_utc_hour": "+03", "teb_road_dir": "0e-100",
                  "teb_ctype_z0_town": "0.1H", "teb_ctype_zd_town": "'h/ 3D0'",
                  "teb_ctype_z0_o_z0h_rd": "2.E+2", "teb_ctype_z0_o_z0h_rf": "' 2d2 '",
                  "teb_fai": ".5 5e-1, +.5 .5, ! continued\n .5 .5 .5 .5"}
        spelling = ("(1)", "(:)", "(1:1)", "(1:1:1)")[index]
        native = upstream.remove_namelist_items(forcing, "tebforcing", ["hlev_teb"])
        native = apply_namelist_overrides(native, "tebforcing", {
            "hlev_teb" + spelling: "1*2.8D+1", "teb_min": "1*+00", "forc_step": "1*1800."})
        name = f"valid_literals_{index}"
        cases[name] = (apply_model_overrides(params, values), native, None)
        equivalent_literals.append(name)

    for key, tokens, message in (
        ("teb_snow_check", ("typo", "FalseValue", ".TRUE", "F.", "0", "1", "'T'", "yes", "OFF"), "logical value"),
        ("teb_lwrite_output", ("true1",), "logical value"),
        ("nvec", ("1.", "1E0", "1_8", "'1'", "+"), "expected an integer"),
        ("teb_utc_hour", ("-", "3D0", "3.0", "3;"), "expected an integer"),
        ("teb_utc_hour", ("2147483648",), "integer overflow"),
        ("dt", ("3+2", "3q2", "'300'"), "expected a real number"),
        ("teb_road_dir", ("+", ".", "+.", "1e", "1d-", "1.2.3", "2-3", "2_8", "2;3", "'2'"), "expected a real number"),
        ("teb_road_dir", ("1/2",), "arithmetic expressions"),
        ("teb_road_dir", ("1e9999",), "overflow"),
        ("teb_road_dir", ("1e-9999",), "underflows to zero"),
        ("teb_fai", (".1,.2,3-1,.4,.5,.6,.7,.8",), "direction=3"),
        ("urb_d_rd", (".01 .02 3+1 .04 .05",), "layer=3"),
        ("teb_ctype_z0_o_z0h_rd", ("2+3", "'2+3'", "'2q2'"), "finite ratio"),
        ("teb_ctype_z0_town", ("'2-1H'", "'0.1.2H'"), "expected a length"),
        ("teb_ctype_zd_town", ("'H/1+1'", "'1e-9999'"), "expected a length"),
    ):
        for index, token in enumerate(tokens):
            name = f"invalid_literal_{key}_{message.split()[0]}_{index}"
            cases[name] = (apply_model_overrides(params, {key: token}), forcing, (key + ":", message))
    for key, tokens in (("hlev_teb", ("+", "2.8+1", "2.8Q1", "1*", "2*28.", "28.,", "28., 30.")),
                        ("teb_min", ("1*", "+", "0e0", "1*1.0")),
                        ("lon_teb", ("", "1*", "-", "1e-9999")),
                        ("forc_step", ("", "1*", "1.8+3", "1*1.8+3"))):
        for index, token in enumerate(tokens):
            invalid = apply_namelist_overrides(forcing, "tebforcing", {key: token})
            cases[f"invalid_forcing_{key}_{index}"] = (params, invalid, f"&tebforcing {key}:")

    results = {}
    for name, (parameter_text, forcing_text, error) in cases.items():
        results[name] = {}
        for label, binary in binaries.items():
            directory = out / "runs" / "namelist_inputs" / name / label
            text = parameter_text[label] if isinstance(parameter_text, dict) else parameter_text
            write_template(directory / "parameters.nml", text)
            write_template(directory / "forcing.nml", forcing_text)
            command = [str(binary), "-forcing_nml", "forcing.nml",
                       "-param_nml", "parameters.nml", "-output", "."]
            result = subprocess.run(command, cwd=directory, env=env, stdout=subprocess.PIPE,
                                    stderr=subprocess.STDOUT, timeout=30, check=False)
            log = result.stdout.decode("utf-8", errors="replace")
            write_template(directory / "run.log", log)
            expected = error[label] if isinstance(error, dict) else error
            complete = "ENDS CORRECTLY" in log
            if expected is None:
                passed = result.returncode == 0 and complete
            else:
                messages = (expected,) if isinstance(expected, str) else expected
                passed = result.returncode != 0 and not complete and all(t in log for t in messages)
            if not passed:
                raise RuntimeError(f"Unexpected namelist result for {name}/{label}: {directory / 'run.log'}")
            results[name][label] = {"exit_code": result.returncode, "completed": complete}
    for label in binaries:
        filename = "TEB_output_b1_c1.csv" if label == "dev_bugs" else "TEB_output.csv"
        inputs = out / "runs" / "namelist_inputs"
        reference = (inputs / "leap_day_without_final_newline" / label / filename).read_bytes()
        for name, surface in dormant.items():
            directory = inputs / name / label
            if not reference or (directory / filename).read_bytes() != reference:
                raise RuntimeError(f"{name} changed the main CSV in {label}")
            # The control CSV omits exchange coefficients and emulator fields.
            if label == "ctrl":
                log = (directory / "run.log").read_text(encoding="utf-8")
                if f"external {surface} (teb_type_{surface} =" in log:
                    raise RuntimeError(f"{name} selected the control emulator")
            else:
                emu = directory / "TEB_emu.csv"
                if emu.exists() and emu.stat().st_size:
                    raise RuntimeError(f"{name} produced emulator output")
        for name in equivalent_literals:
            if (inputs / name / label / filename).read_bytes() != reference:
                raise RuntimeError(f"Equivalent literals changed the output for {name} in {label}")
        for left, right in (("rules_bare", "rules_single"), ("rules_bare", "rules_double"),
                            ("options_omitted", "options_empty"), ("options_omitted", "offline_last")):
            actual = (inputs / left / label / filename).read_bytes()
            if len(actual.splitlines()) != 2 or actual != (inputs / right / label / filename).read_bytes():
                raise RuntimeError(f"Equivalent options {left} and {right} differ in {label}")
        shade = (inputs / "shade_omitted" / label / filename).read_bytes()
        if not shade or shade != (inputs / "shade_off" / label / filename).read_bytes():
            raise RuntimeError(f"Omitted shading differs from explicit false in {label}")
        equivalent = [("scalar", "repeated"), *fai_defaults]
        if label == "dev_bugs":
            equivalent.extend([("cell_list", "repeated"), ("cell", "repeated")])
        for left, right in equivalent:
            actual = (inputs / ("fai_" + left) / label / filename).read_bytes()
            expected = (inputs / ("fai_" + right) / label / filename).read_bytes()
            if len(actual.splitlines()) != 2 or actual != expected:
                raise RuntimeError(f"FAI inputs {left} and {right} differ in {label}")
        for reference_name, names in (("leap_day_without_final_newline", ("materials_omitted", "depths_explicit")),
                                      ("materials_scalar", ("materials_profile",))):
            reference = (inputs / reference_name / label / "materials.csv").read_bytes()
            for name in names:
                if not reference or reference != (inputs / name / label / "materials.csv").read_bytes():
                    raise RuntimeError(f"Layer properties differ for {reference_name} and {name} in {label}")
        explicit = inputs / "capacity_explicit" / label / filename
        default = inputs / "capacity_default" / label / filename
        reference = explicit.read_bytes()
        if len(reference.splitlines()) != 2 or reference != default.read_bytes():
            raise RuntimeError(f"DXCOIL default differs from teb_cap_sys_rat=100 in {label}")
        rated_flow = (inputs / "flow_explicit" / label / filename).read_bytes()
        if len(rated_flow.splitlines()) != 2 or rated_flow != (inputs / "flow_default" / label / filename).read_bytes():
            raise RuntimeError(f"BEM default differs from teb_m_sys_rat=0.0067 in {label}")
        if rated_flow == (inputs / "flow_double" / label / filename).read_bytes():
            raise RuntimeError(f"Doubling teb_m_sys_rat has no effect on the warm indoor start in {label}")
    print(f"Namelist inputs: {len(cases)} cases passed in both trees", flush=True)
    return results


def checked_header(reader: csv.DictReader, path: Path) -> list[str]:
    header = reader.fieldnames
    if not header or len(header) != len(set(header)):
        raise ValueError(f"missing or duplicate CSV columns: {path}")
    return header


def compare_outputs(dev_csv: Path, ctrl_csv: Path, expected_rows: int,
                    case: str = "base") -> dict:
    excluded = dict(EXCLUDED_CTRL_COLUMNS)
    ctrl_zero = ("HVAC_COOL", "HVAC_HEAT", "H_WASTE") if case == "no_bem" else ()
    if case == "no_bem":
        excluded.update({"HVAC_COOL": "dev omits HVAC without BEM",
                         "HVAC_HEAT": "dev omits HVAC without BEM"})
    model_columns = tuple(key for key in CTRL_DIAGNOSTICS + SOLAR_COLUMNS if key not in excluded)
    stats = {key: {"text_differences": 0, "failures": 0,
                   "max_abs": 0.0, "max_rel": 0.0,
                   "first_difference": None, "first_failure": None}
             for key in model_columns}
    result = {"rows": 0, "expected_rows": expected_rows, "status": "pass",
              "columns": stats, "dev_csv": str(dev_csv), "ctrl_csv": str(ctrl_csv),
              "excluded_ctrl_columns": excluded,
              "rain_rows": 0, "snow_rows": 0, "qv_roundtrip_rows": 0,
              "road_snow_rows": 0, "roof_snow_rows": 0}
    with dev_csv.open("r", encoding="utf-8", newline="") as dstream, \
         ctrl_csv.open("r", encoding="utf-8", newline="") as cstream:
        dev, ctrl = csv.DictReader(dstream, delimiter=";"), csv.DictReader(cstream, delimiter=";")
        dhead, chead = checked_header(dev, dev_csv), checked_header(ctrl, ctrl_csv)
        if tuple(chead) != CTRL_HEADER:
            raise ValueError(f"unexpected ctrl columns or order: {chead}")
        if dhead[0] != "time" or tuple(dhead[-len(CSV_TAIL):]) != CSV_TAIL:
            raise ValueError(f"unexpected dev time, solar or forcing column order: {dhead}")
        expected = tuple(key for key in CTRL_HEADER if key not in excluded)
        shared = tuple(key for key in dhead if key in CTRL_HEADER)
        if shared != expected:
            raise ValueError(f"unexpected shared columns or order in dev: {shared}, expected {expected}")
        for key in ("PDN_RD", "PDN_RF"):
            if key not in dhead:
                raise ValueError(f"coverage diagnostic {key} is missing from dev")
        for row_number, pair in enumerate(zip_longest(dev, ctrl), start=1):
            drow, crow = pair
            if drow is None or crow is None:
                raise ValueError(f"different output lengths, first missing row {row_number}")
            if None in drow or None in crow or any(value is None for value in drow.values()) \
                    or any(value is None for value in crow.values()):
                raise ValueError(f"malformed CSV row {row_number}")
            result["rows"] = row_number
            if drow["time"] != crow["time"]:
                raise ValueError(f"time differs at row {row_number}: {drow['time']} / {crow['time']}")
            for key in FORCING_COLUMNS:
                # Only ctrl converts specific humidity to kg/m3 and back. Both
                # CSVs must still report exactly the same density and vapour mass.
                if key == "Forc_QV":
                    qv, rho = float(drow[key]), float(drow["Forc_RHOA"])
                    if not math.isfinite(rho) or rho <= 0. or qv * rho != float(drow["Forc_QA"]):
                        raise ValueError(f"inconsistent forcing humidity or density at row {row_number}")
                    if float(crow[key]) != (qv * rho) / rho:
                        raise ValueError(f"unexpected humidity conversion at row {row_number}: {drow[key]} / {crow[key]}")
                    result["qv_roundtrip_rows"] += qv != float(crow[key])
                elif drow[key] != crow[key]:
                    raise ValueError(f"forcing {key} differs at row {row_number}: {drow[key]} / {crow[key]}")
                if not math.isfinite(float(drow[key])):
                    raise ValueError(f"nonfinite forcing {key} at row {row_number}")
            result["rain_rows"] += float(drow["Forc_RAIN"]) > 0.0
            result["snow_rows"] += float(drow["Forc_SNOW"]) > 0.0
            for key, count_key in (("PDN_RD", "road_snow_rows"),
                                   ("PDN_RF", "roof_snow_rows")):
                snow_fraction = float(drow[key])
                if not math.isfinite(snow_fraction):
                    raise ValueError(f"nonfinite {key} at row {row_number}")
                result[count_key] += snow_fraction > 0.0
            for key in ctrl_zero:
                if float(crow[key]) != 0.0:
                    raise ValueError(f"expected zero CTRL {key} with DEF at row {row_number}: {crow[key]}")
            for key in model_columns:
                a, b = float(drow[key]), float(crow[key])
                if not math.isfinite(a) or not math.isfinite(b):
                    raise ValueError(f"nonfinite {key} at row {row_number}: {a} / {b}")
                item = stats[key]
                if drow[key] != crow[key]:
                    item["text_differences"] += 1
                    if item["first_difference"] is None:
                        item["first_difference"] = {"row": row_number,
                                                    "time": drow["time"],
                                                    "dev": a, "ctrl": b}
                delta = abs(a - b)
                scale = max(abs(a), abs(b))
                item["max_abs"] = max(item["max_abs"], delta)
                item["max_rel"] = max(item["max_rel"], delta / scale if scale else 0.0)
                if delta > ATOL + RTOL * scale:
                    item["failures"] += 1
                    if item["first_failure"] is None:
                        item["first_failure"] = {"row": row_number, "time": drow["time"],
                                                 "dev": a, "ctrl": b, "abs": delta}
    if result["rows"] != expected_rows:
        raise ValueError(f"expected {expected_rows} rows, got {result['rows']}")
    if any(item["failures"] for item in stats.values()):
        result["status"] = "fail"
    return result


def check_activity(case: str, case_csv: Path, base_csv: Path) -> dict:
    direct, response = ACTIVITY[case]
    counts = {key: 0 for key in direct + response}
    with case_csv.open("r", encoding="utf-8", newline="") as case_stream, \
         base_csv.open("r", encoding="utf-8", newline="") as base_stream:
        case_rows = csv.DictReader(case_stream, delimiter=";")
        base_rows = csv.DictReader(base_stream, delimiter=";")
        for key in counts:
            if key not in case_rows.fieldnames or key not in base_rows.fieldnames:
                raise ValueError(f"missing activity field {key} for {case}")
        for row_number, (row, base) in enumerate(zip_longest(case_rows, base_rows), start=1):
            if row is None or base is None or row["time"] != base["time"]:
                raise ValueError(f"activity alignment failed for {case} at row {row_number}")
            for key in direct:
                value = float(row[key])
                if not math.isfinite(value):
                    raise ValueError(f"nonfinite activity {key} for {case} at row {row_number}")
                counts[key] += abs(value) > 1e-8
            for key in response:
                value, reference = float(row[key]), float(base[key])
                if not math.isfinite(value) or not math.isfinite(reference):
                    raise ValueError(f"nonfinite response {key} for {case} at row {row_number}")
                counts[key] += abs(value - reference) > 1e-8
    active = all(counts[key] > 0 for key in direct) and (not response or any(
        counts[key] > 0 for key in response))
    return {"active": active, "direct_nonzero_or_response_rows": counts}


def report_markdown(report: dict) -> str:
    lines = ["# Ctrl/dev forcing comparison", "", f"Status: **{report['status']}**",
             f"Comparison: **{report['comparison_status']}**; "
             f"case activity: **{report['activity_status']}**.",
             "", "## Configuration", "",
             "- One shared CAPITOUL namelist per case with teboffline/tebopts/tebparams and nvec=1.",
             "- Every paired run checks that the two resolved materials.csv files match exactly.",
             "- CBS is off. The namelists explicitly set the shared exchange and roughness defaults.",
             f"- Forcing namelist: `{report['forcing_source']}`; full run: {report['full_steps']} steps.",
             f"- Forcing directory: `{report['forcing_dir'] or 'from source namelist'}`.",
             f"- Source forcing directory: `{report['source_forcing_dir'] or 'from source namelist'}`.",
             f"- Replacement wind file: `{report['replacement_wind'] or 'none'}`.",
             "- src_dev: `-DTEB_UPSTREAM_CONS_BUGS`; src_ctrl: no `TEB_UPSTREAM_CONS`.",
             "- Forcing must match exactly. For specific humidity the exact relation is "
             "`qv_ctrl = (qv_dev * rho) / rho` with the same density in both trees.",
             f"- Numeric threshold: `abs(dev-ctrl) <= {ATOL:g} + {RTOL:g} * max(abs(dev),abs(ctrl))`.",
             "- With DEF, both models are compared for `H_WASTE`. CTRL's three HVAC diagnostics are checked for zeros.",
             "", "## Summary", "",
             "| case | overrides | smoke | full | active | failing columns |",
             "| --- | --- | --- | --- | --- | ---: |"]
    for case, data in report["cases"].items():
        overrides = ", ".join(f"`{key}={value}`" for key, value in
                              report["case_overrides"][case].items()) or "base"
        smoke = data.get("smoke", {}).get("status", "—")
        full = data.get("full", {}).get("status", "—")
        activity = data.get("activity", {}).get("active", "—")
        failures = sum(sum(stat["failures"] > 0 for stat in item["columns"].values())
                       for stage, item in data.items() if stage in ("smoke", "full"))
        lines.append(f"| {case} | {overrides} | {smoke} | {full} | {activity} | {failures} |")
    lines.extend(["", "## Inputs and executables", ""])
    for key, value in report["sha256"].items():
        lines.append(f"- `{key}`: `{value}`")
    for case, data in report["cases"].items():
        lines.extend(["", f"## {case}", ""])
        activity = data.get("activity")
        if activity:
            lines.append(f"Activity: **{'yes' if activity['active'] else 'no'}**; "
                         + ", ".join(f"{key}: {count} rows" for key, count in
                                     activity["direct_nonzero_or_response_rows"].items()))
        for stage in ("smoke", "full"):
            if stage not in data:
                continue
            item = data[stage]
            if "matched_upstream_values" in item:
                counts = ", ".join(f"{tree} = {count}" for tree, count in item["matched_upstream_values"].items())
                lines.extend(["", f"Resolved material values matching upstream in {stage}: {counts}."])
            lines.extend(["", f"### {stage}: {item['status']} ({item['rows']}/{item['expected_rows']} rows)",
                      "", f"Forcing rows with rain: {item['rain_rows']}; with snow: {item['snow_rows']}.",
                      f"Specific humidity changed by the control conversion in {item['qv_roundtrip_rows']} rows.",
                      f"Dev rows with road snow: {item['road_snow_rows']}; with roof snow: {item['roof_snow_rows']}.",
                      "Excluded ctrl columns: " + ", ".join(
                          f"`{key}` ({reason})" for key, reason in item["excluded_ctrl_columns"].items()) + ".",
                      "", "| column | text differences | failures | max abs | max rel | first difference | first failure |",
                      "| --- | ---: | ---: | ---: | ---: | --- | --- |"])
            for key, stat in item["columns"].items():
                initial = stat["first_difference"]
                first = stat["first_failure"]
                earliest = "" if initial is None else f"{initial['row']} ({initial['time']})"
                location = "" if first is None else f"{first['row']} ({first['time']})"
                lines.append(f"| {key} | {stat['text_differences']} | {stat['failures']} | "
                             f"{stat['max_abs']:.6g} | {stat['max_rel']:.6g} | {earliest} | {location} |")
    return "\n".join(lines) + "\n"


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out-dir", type=Path, default=DEFAULT_OUT)
    parser.add_argument("--toolchain-dir", type=Path)
    parser.add_argument("--build-root", type=Path, help="External build profiles; default: <out-dir>/build")
    parser.add_argument("--forcing-nml", type=Path, default=FORCING_TEMPLATE,
                        help="source forcing namelist (default: CAPITOUL)")
    parser.add_argument("--forcing-dir", type=Path,
                        help="forcing data directory; inferred from a custom namelist's forcing_txt/")
    parser.add_argument("--upstream-nml", type=Path,
                        help="upstream CAPITOUL input.nml for the shared-profile case")
    parser.add_argument("--replacement-wind", type=Path,
                        help="replace Forc_WIND.txt in a generated copy of the forcing directory")
    parser.add_argument("--irrigation-months", nargs=2, type=int, metavar=("START", "END"),
                        help="override the road irrigation schedule in the irrigation case")
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--smoke-steps", type=int, default=101,
                        help="forcing nsteps; output has nsteps-1 rows")
    parser.add_argument("--smoke-only", action="store_true")
    parser.add_argument("--skip-build", action="store_true")
    args = parser.parse_args()
    if args.smoke_steps < 2 or args.jobs < 1:
        parser.error("smoke-steps must be at least 2 and jobs must be positive")
    if args.irrigation_months and any(not 1 <= month <= 12 for month in args.irrigation_months):
        parser.error("irrigation months must be in 1..12")
    try:
        out = external(args.out_dir)
        build_root = external(args.build_root or out / "build")
    except ValueError as error:
        parser.error(str(error))
    if any((out / name).exists() for name in ("runs", "config", "report.json", "error.txt")):
        parser.error("Choose a fresh external --out-dir; previous results are preserved")
    out.mkdir(parents=True, exist_ok=True)
    try:
        env = environment(args.toolchain_dir.resolve() if args.toolchain_dir else None)
        forcing_source = args.forcing_nml.resolve()
        forcing_dir = args.forcing_dir.resolve() if args.forcing_dir else None
        if forcing_dir is None and forcing_source != FORCING_TEMPLATE:
            forcing_dir = forcing_source.parent / "forcing_txt"
        replacement_wind = args.replacement_wind.resolve() if args.replacement_wind else None
        paths = prepare_namelists(out, args.smoke_steps, forcing_source, forcing_dir,
                                  tuple(args.irrigation_months) if args.irrigation_months else None,
                                  replacement_wind, args.upstream_nml)
        binaries = get_binaries(build_root) if args.skip_build else build_binaries(out, build_root, env, args.jobs)
        report = {"status": "pass", "comparison_status": "pass", "activity_status": "pass",
                  "namelist_inputs": check_namelist_inputs(binaries, paths, out, env),
                  "cases": {case: {} for case in paths["params"]},
                  "forcing_source": str(paths["forcing_source"]),
                  "upstream_namelist": str(args.upstream_nml.resolve()) if args.upstream_nml else None,
                  "forcing_dir": str(paths["forcing_dir"]) if paths["forcing_dir"] else None,
                  "source_forcing_dir": str(paths["source_forcing_dir"])
                  if paths["source_forcing_dir"] else None,
                  "replacement_wind": str(replacement_wind) if replacement_wind else None,
                  "full_steps": paths["full_steps"], "case_overrides": paths["case_overrides"],
                  "namelist_format": "teboffline/tebopts/tebparams", "nvec": 1, "build_root": str(build_root),
                  "sha256": {
            "source_forcing_namelist": sha256(forcing_source),
            "smoke_forcing_namelist": sha256(paths["smoke"]),
            "full_forcing_namelist": sha256(paths["full"]),
            "dev_bugs_exe": sha256(binaries["dev_bugs"]),
            "ctrl_exe": sha256(binaries["ctrl"]),
        }}
        for case, param in paths["params"].items():
            report["sha256"][case + "_param_namelist"] = sha256(param)
        if args.upstream_nml:
            report["sha256"]["upstream_material_namelist"] = sha256(args.upstream_nml)
        if paths["forcing_dir"] is not None:
            if replacement_wind is not None:
                report["sha256"]["source_Forc_WIND.txt"] = sha256(
                    paths["source_forcing_dir"] / "Forc_WIND.txt")
                report["sha256"]["replacement_Forc_WIND.txt"] = sha256(replacement_wind)
            for forcing_file in sorted(paths["forcing_dir"].glob("Forc_*.txt")):
                report["sha256"][forcing_file.name] = sha256(forcing_file)
        stages = (("smoke", args.smoke_steps),) if args.smoke_only else (
            ("smoke", args.smoke_steps), ("full", paths["full_steps"]))
        for stage, steps in stages:
            base_dev_csv = None
            for case, param in paths["params"].items():
                outputs = {}
                for label in ("dev_bugs", "ctrl"):
                    outputs[label] = run_model(binaries[label], label, case, stage,
                                               paths[stage], param, out, env)
                ctrl_materials = outputs["ctrl"].with_name("materials.csv")
                dev_materials = outputs["dev_bugs"].with_name("materials.csv")
                if not ctrl_materials.stat().st_size or ctrl_materials.read_bytes() != dev_materials.read_bytes():
                    raise ValueError(f"{case}/{stage}: resolved layer depths or properties differ between trees")
                item = compare_outputs(outputs["dev_bugs"], outputs["ctrl"], steps - 1, case)
                item["materials_sha256"] = sha256(ctrl_materials)
                if case == "upstream_materials":
                    item["matched_upstream_values"] = {
                        label: upstream.check_materials(csv_path.with_name("materials.csv"),
                                                        paths["upstream_materials"])
                        for label, csv_path in outputs.items()
                    }
                report["cases"][case][stage] = item
                if case == "base":
                    base_dev_csv = outputs["dev_bugs"]
                elif stage == "full":
                    activity = check_activity(case, outputs["dev_bugs"], base_dev_csv)
                    report["cases"][case]["activity"] = activity
                    if not activity["active"]:
                        report["status"] = "fail"
                        report["activity_status"] = "fail"
                nfail = sum(v["failures"] > 0 for v in item["columns"].values())
                print(f"{case}/{stage}: {item['status']}, {item['rows']} rows, "
                      f"{nfail} failing columns", flush=True)
                if item["status"] != "pass":
                    report["status"] = "fail"
                    report["comparison_status"] = "fail"
        (out / "report.json").write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
        (out / "report.md").write_text(report_markdown(report), encoding="utf-8")
        print(f"report: {out / 'report.md'}", flush=True)
        return 0 if report["status"] == "pass" else 1
    except (ValueError, RuntimeError, OSError) as error:
        (out / "error.txt").write_text(str(error) + "\n", encoding="utf-8")
        print(f"ERROR: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
