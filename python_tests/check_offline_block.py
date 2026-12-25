#!/usr/bin/env python3
"""Exercise the runtime-sized src_dev offline host against separate processes.

All generated files belong to --out-root (outside the checkout). Uses the Python
standard library and GNU Fortran/Make. --exe skips the regular build. The
configuration and memory checks need its matching objects and compiler. Includes the
full nvec=1,2,7,16,31 matrix, sensitivity, per-cell roughness, FAI and layer
profiles, masks, restart, the block clock, road watering and file forcing.
No reference outputs or model sources are modified.
"""
from __future__ import annotations

import argparse
from array import array
import csv
from dataclasses import dataclass
from datetime import datetime, timedelta
import hashlib
import json
import math
import os
from pathlib import Path
import re
import shutil
import subprocess
import struct
import sys
import time

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent))

from teb_namelist import DEV_AERODYNAMIC_DEFAULTS, model_group  # noqa: E402

ROOT = Path(__file__).resolve().parents[1]
PROFILES = ('DEF', 'BEM', 'WANG', 'CBS', 'BEM_WANG', 'GARDEN_EXT',
            'GARDEN_NEU', 'ROOF_EXT', 'ROOF_NEU', 'COMBINED_EXT', 'SNOW')
SIZES = (1, 2, 7, 16, 31)
# Observable thresholds are in the native API units, chosen before the run.
MODIFICATIONS = (
    ('DEF', 'ahf_traffic', 2., 0., 0, ('ahf_traffic_now', 'teb_shfl'), 1.e-6),
    ('DEF', 'urb_alb_rf_so', 1., .15, 0, ('teb_alb_so', 'teb_tsroof'), 1.e-6),
    ('DEF', 'urb_hcap_rd', 2., 0., 0, ('teb_troad[1]',), 1.e-6),
    ('DEF', 'urb_h2w', 1., .3, 0, ('teb_wind_canyon', 'teb_shfl'), 1.e-6),
    ('CBS', 'urb_h2w', 1., .3, 0, ('teb_wind_canyon', 'teb_shfl'), 1.e-6),
    ('DEF', 'u', 1., 1., 0, ('teb_wind_canyon',), 1.e-8),
    ('WANG', 'u', 1., 1., 0, ('teb_wind_canyon', 'teb_ustar_town'), 1.e-8),
    ('DEF', 't', 1., 2., 0, ('teb_shfl', 'teb_tcanyon'), 1.e-6),
    ('DEF', 'teb_troad_top', 1., 2., 6, ('teb_troad[1]', 'teb_shfl'), 1.e-6),
    ('ROOF_EXT', 'teb_z0_gr', 2., 0., 0, ('teb_cd_greenroof_atm', 'teb_shfl'), 1.e-8),
)


def external(path: Path) -> Path:
    path = path.expanduser().resolve()
    if path == ROOT or path.is_relative_to(ROOT):
        raise ValueError(f'Artifacts must be outside the checkout: {path}')
    return path


def nml_value(value):
    if isinstance(value, bool):
        return '.TRUE.' if value else '.FALSE.'
    if isinstance(value, str):
        return "'" + value.replace('\\', '/').replace("'", "''") + "'"
    return repr(value)


def write_nml(path, group, values):
    text = '&' + group + '\n' + ''.join(
        f' {key}={nml_value(value)},\n' for key, value in values.items()) + '/\n'
    path.write_text(text, encoding='utf-8')


def command(args, cwd, log, env, marker=None):
    with log.open('w', encoding='utf-8') as stream:
        result = subprocess.run([str(x) for x in args], cwd=cwd, env=env,
                                stdout=stream, stderr=subprocess.STDOUT, check=False)
    text = log.read_text(encoding='utf-8', errors='replace')
    if result.returncode or (marker and marker not in text):
        raise RuntimeError(f'Command failed ({result.returncode}), see {log}\n{text[-2200:]}')
    if re.search(r'(?im)^.*(?:Error:|Error \d+ \(ignored\)).*$', text):
        raise RuntimeError(f'Error reported despite successful exit: {log}')


@dataclass
class Record:
    meta: tuple
    data: array


class Dump:
    def __init__(self, directory):
        self.directory = directory
        with (directory / 'fields.csv').open(encoding='utf-8', newline='') as stream:
            self.schema = list(csv.DictReader(stream, delimiter=';'))
        self.names = [s['name'] for s in self.schema]
        for role, expected in (('INOUT', 34), ('OUT', 54)):
            names = {s['name'].split('[')[0] for s in self.schema if s['intent'] == role}
            if len(names) != expected:
                raise AssertionError(f'API contract changed: {role}={len(names)}, expected {expected}')
        if 'rho' in self.names or self.schema[self.field('teb_rhoa')]['intent'] != 'OUT':
            raise AssertionError('Expected the per-cell air density output teb_rhoa')
        self.outputs = [i for i, s in enumerate(self.schema) if s['intent'] in ('INOUT', 'OUT')]
        self.states = [i for i, s in enumerate(self.schema) if s['intent'] == 'INOUT']
        path = directory / 'records.bin'
        self.records = []
        with path.open('rb') as stream:
            header = struct.unpack('<4i', stream.read(16))
            if list(header) != [1413825073, 1, len(self.schema), 8]:
                raise AssertionError(f'Invalid REAL64 dump header: {path}: {header}')
            record_bytes = 24 + 8 * len(self.schema)
            if (path.stat().st_size - 16) % record_bytes:
                raise AssertionError(f'Truncated record: {path}')
            while packet := stream.read(record_bytes):
                data = array('d')
                data.frombytes(packet[24:])
                if sys.byteorder != 'little':
                    data.byteswap()
                self.records.append(Record(struct.unpack('<6i', packet[:24]), data))
        if not self.records or not all(math.isfinite(x) for r in self.records for x in r.data):
            raise AssertionError(f'Empty or nonfinite dump: {path}')
        self.after = [r for r in self.records if r.meta[5] == 1]
        self.before = [r for r in self.records if r.meta[5] == 0]
        if len(self.after) != len(self.before):
            raise AssertionError(f'Before/after record counts differ: {path}')
        self.by_key = {r.meta[:3]: r for r in self.after}
        self.cells = {r.meta[2] for r in self.after}
        if len(self.by_key) != len(self.after):
            raise AssertionError(f'Duplicate cell/time records: {path}')
        marker = (directory / 'completed.txt').read_text(encoding='utf-8').split()
        if len(marker) != 6 or marker[0] != 'BLOCK_COMPLETED':
            raise AssertionError(f'Invalid completion marker: {directory}')
        self.first, self.last, self.nvec, self.nblocks, count = map(int, marker[1:])
        if count != len(self.schema) or len(self.after) != (self.last - self.first + 1) * self.nvec * self.nblocks:
            raise AssertionError(f'Incomplete cell/time coverage: {directory}')
        expected = {(s, b, c) for s in range(self.first, self.last + 1)
                    for b in range(1, self.nblocks + 1) for c in self.cells}
        if len(self.cells) != self.nvec or self.by_key.keys() != expected:
            raise AssertionError(f'Incomplete logical cell IDs: {directory}')
        if any(not 1 <= r.meta[3] <= self.nvec or r.meta[4] not in (0, 1) for r in self.after):
            raise AssertionError(f'Invalid native index or active flag: {directory}')

        self.check_forcing()

    def check_forcing(self):
        """Check the returned density against each cell's original forcing, even without CSV."""
        rho = self.field('teb_rhoa')
        level_rho, level_p = self.field('xrhoa'), self.field('xpa')
        inputs = [self.field(k) for k in ('t', 'qv', 'ps', 'hlev_teb', 'swdir_s', 'swdifd_s',
                                          'xrhoa', 'xpa', 'u', 'v', 'xrain', 'xsnow', 'lwd_s',
                                          'lon_teb', 'lat_teb', 'teb_year', 'teb_month', 'teb_day',
                                          'teb_hour', 'teb_min', 'teb_sec', 'teb_hour_seconds')]
        rd, rv, g = 287.05, 6.0221367e23 * 1.380658e-23 / 18.0153e-3, 9.80665
        for before, after in zip(self.before, self.after):
            if before.meta[:5] != after.meta[:5] or before.data[rho] != 1.e20:
                raise AssertionError(f'Invalid input record or stale density at {before.meta}')
            equal_values(after.data, before.data, inputs, self.names, after.meta, 'Forcing changed')
            if not after.meta[4]:
                if after.data[rho] != 1.e20:
                    raise AssertionError(f'Inactive density in output dump at {after.meta}')
                continue
            t, qv, ps, z = (before.data[i] for i in inputs[:4])
            rt = t * rd * (1. + (rv / rd - 1.) * qv)
            expected, pa = before.data[level_rho], before.data[level_p]
            if expected == 1.e20:
                expected = ps / (rt + z * g) if pa == 1.e20 else pa / rt
            if not math.isclose(after.data[rho], expected, rel_tol=1.e-14):
                raise AssertionError(f'Wrong density at {after.meta}: {after.data[rho]} != {expected}')

    def field(self, name):
        return self.names.index(name)


def equal_values(actual, expected, fields, names, metadata, context):
    for field in fields:
        if actual[field] != expected[field]:
            step, block, cell = metadata[:3]
            raise AssertionError(f'{context}: step={step}, block={block}, cell={cell}, '
                                 f'field={names[field]}, expected={expected[field]:.17g}, '
                                 f'actual={actual[field]:.17g}')


def compare_reference(dump, references):
    count = 0
    for record in dump.after:
        step, block, cell, _, active, _ = record.meta
        if not active:
            continue
        reference = references[cell]
        if reference.schema != dump.schema:
            raise AssertionError('The API dump schemas differ')
        expected = reference.by_key[(step, block, cell if cell in reference.cells else 1)]
        equal_values(record.data, expected.data, dump.outputs, dump.names,
                     record.meta, str(dump.directory))
        count += len(dump.outputs)
    return count


def inactive_preserved(dump):
    count = 0
    for before, after in zip(dump.before, dump.after):
        if before.meta[:5] != after.meta[:5]:
            raise AssertionError('Input/output indexing differs')
        if after.meta[4]:
            continue
        equal_values(after.data, before.data, dump.states, dump.names,
                     after.meta, 'Inactive state changed')
        count += len(dump.states)
    return count


# Explicit fixtures replace the former hard-coded Fortran profile defaults.
# Values were captured from the pre-unification host's input namelists.
BASE_PARAMETERS = {'dt': '3.00000000000000000E+002',
 'urb_h_bld': '1.20000000000000000E+001',
 'urb_fr_bld': '4.00000000000000022E-001',
 'fr_garden': '0.00000000000000000E+000',
 'urb_h2w': '5.99999999999999978E-001',
 'teb_road_dir': '0.00000000000000000E+000',
 'teb_hroad_dir': "'UNIF'",
 'teb_wall_opt': "'UNIF'",
 'urb_alb_rf_so': '4.00000000000000022E-001',
 'urb_alb_rf_th': '2.99999999999999989E-002',
 'urb_hcap_rf': '1.58000000000000000E+006',
 'urb_hcon_rf': '1.14999999999999991E+000',
 'urb_alb_rd_so': '8.00000000000000017E-002',
 'urb_alb_rd_th': '4.00000000000000008E-002',
 'urb_hcap_rd': '1.74000000000000000E+006',
 'urb_hcon_rd': '8.19999999999999951E-001',
 'urb_alb_wl_so': '3.20000000000000007E-001',
 'urb_alb_wl_th': '2.99999999999999989E-002',
 'urb_hcap_wl': '1.58000000000000000E+006',
 'urb_hcon_wl': '1.14999999999999991E+000',
 'teb_ctype_bem': "'DEF'",
 'teb_lbem_ac': 'T',
 'teb_ctype_natvent': "'NONE'",
 'teb_ctype_bem_cool': "'IDEAL'",
 'teb_ctype_bem_heat': "'IDEAL'",
 'teb_frac_gz': '0.00000000000000000E+000',
 'teb_tcool_target': '2.97160000000000025E+002',
 'teb_theat_target': '2.92160000000000025E+002',
 'teb_zresidential': '1.00000000000000000E+000',
 'teb_dt_res': '0.00000000000000000E+000',
 'teb_dt_off': '0.00000000000000000E+000',
 'teb_bem_inf': '5.00000000000000000E-001',
 'teb_bem_vent': '0.00000000000000000E+000',
 'teb_bem_cop': '2.50000000000000000E+000',
 'teb_cap_sys_rat': '1.00000000000000000E+002',
 'teb_m_sys_rat': '6.70000000000000023E-003',
 'teb_cap_sys_heat': '9.00000000000000000E+001',
 'ahf_traffic': '2.00000000000000000E+001',
 'ahf_industry': '5.00000000000000000E+000',
 'teb_ctype_wind': "'DEF'",
 'teb_fai': '0.5',
 'teb_lgarden': 'F',
 'teb_ctype_garden': "'PROXY_NEW'",
 'teb_lgreenroof': 'F',
 'teb_ctype_greenroof': "'PROXY_NEW'",
 'teb_frac_gr': '0.00000000000000000E+000',
 'teb_lsolar_panel': 'F',
 'teb_fr_panel': '0.00000000000000000E+000',
 'teb_lroad_irrig': 'F',
 'teb_rd_irrig_start_m': '0.00000000000000000E+000',
 'teb_rd_irrig_end_m': '0.00000000000000000E+000',
 'teb_rd_irrig_start_h': '0.00000000000000000E+000',
 'teb_rd_irrig_end_h': '0.00000000000000000E+000',
 'teb_rd_irrig_sum': '0.00000000000000000E+000',
 'teb_utc_hour': '0',
 'teb_lshade': 'F',
 **DEV_AERODYNAMIC_DEFAULTS,
 'teb_lcbs_scheme': 'F',
 'teb_cbs_hw_thresh': '5.00000000000000000E-001',
 'teb_cbs_hw_width': '2.50000000000000000E-001',
 'teb_ti_bld_init': '2.97160000000000025E+002',
 'teb_qi_bld_init': '7.00000000000000015E-003'}
PROFILE_OVERRIDES = {'DEF': {},
 'BEM': {'teb_ctype_bem': "'BEM'", 'teb_frac_gz': '2.00000000000000011E-001'},
 'WANG': {'teb_ctype_wind': "'WANG'"},
 'CBS': {'teb_lcbs_scheme': 'T'},
 'BEM_WANG': {'teb_ctype_bem': "'BEM'",
              'teb_frac_gz': '2.00000000000000011E-001',
              'teb_ctype_wind': "'WANG'"},
 'GARDEN_EXT': {'fr_garden': '2.00000000000000011E-001',
                'teb_lgarden': 'T',
                'teb_ctype_garden': "'EXT'",
                'teb_lcbs_scheme': 'T'},
 'GARDEN_NEU': {'fr_garden': '2.00000000000000011E-001',
                'teb_lgarden': 'T',
                'teb_ctype_garden': "'EXT_NEU'",
                'teb_lcbs_scheme': 'T'},
 'ROOF_EXT': {'teb_lgreenroof': 'T',
              'teb_ctype_greenroof': "'EXT'",
              'teb_frac_gr': '3.49999999999999978E-001',
              'teb_lcbs_scheme': 'T'},
 'ROOF_NEU': {'teb_lgreenroof': 'T',
              'teb_ctype_greenroof': "'EXT_NEU'",
              'teb_frac_gr': '3.49999999999999978E-001',
              'teb_lcbs_scheme': 'T'},
 'COMBINED_EXT': {'fr_garden': '2.00000000000000011E-001',
                  'teb_lgarden': 'T',
                  'teb_ctype_garden': "'EXT'",
                  'teb_lgreenroof': 'T',
                  'teb_ctype_greenroof': "'EXT'",
                  'teb_frac_gr': '3.49999999999999978E-001',
                  'teb_lcbs_scheme': 'T'},
 'SNOW': {}}
def write_physics(path, cfg, overrides=None):
    values = dict(BASE_PARAMETERS)
    values.update(PROFILE_OVERRIDES[cfg['profile']])
    values['dt'] = repr(cfg.get('dt', 300.))
    if overrides:
        # Replace fixture defaults with explicit cell lists. Insert overrides
        # in the requested order so both base/override orders can be tested.
        for key in overrides:
            values.pop(key.removesuffix('(:)'), None)
        values.update(overrides)
        values = {name: value for name, value in values.items() if value is not None}
        for surface in ('rf', 'rd', 'wl'):
            if any(k.removesuffix('(:)') == 'urb_emis_' + surface for k in overrides):
                values.pop('urb_alb_' + surface + '_th', None)
    enabled = nml_value(cfg.get('model_log', False))
    groups = {
        'teboffline': dict(nvec=str(cfg['nvec']), teb_lwrite_emu=enabled,
                           teb_lwrite_runoff=enabled, teb_lwrite_test_dump='.TRUE.'),
        'tebopts': dict(teb_lwrite_output=enabled),
        'tebparams': {},
    }
    # The regression matrix compares every active ID, including scalar samples
    # of a larger block. A selector override (even None) requests literal input.
    if not {'teb_log_cell', 'teb_log_block'}.intersection(overrides or {}):
        groups['tebopts'].update(teb_log_block='-1', teb_log_cell='-1')
    for name, value in values.items():
        groups[model_group(name)][name] = value
    text = ''.join(f'&{group}\n' + ''.join(f' {k}={v},\n' for k, v in items.items()) + '/\n'
                   for group, items in groups.items())
    path.write_text(text, encoding='utf-8')


class Suite:
    def __init__(self, work, exe, ordinary, env, quick):
        self.work, self.exe, self.ordinary, self.env = work, exe, ordinary, env
        self.quick = quick
        self.entries, self.cache = [], {}
        self.comparisons = 0
        self.runs = 0

    def run(self, **updates):
        cfg = dict(nvec=1, nblocks=1, nsteps=48, profile='DEF')
        cfg.update(updates)
        key = json.dumps(cfg, sort_keys=True)
        if key in self.cache:
            return self.cache[key]
        digest = hashlib.sha256(key.encode()).hexdigest()[:16]
        directory = self.work / 'runs' / (f'{cfg["profile"]}_{cfg["nvec"]}_' + digest)
        # A completed run is never reused across suite invocations.
        directory.mkdir(parents=True, exist_ok=False)
        write_physics(directory / 'parameters.nml', cfg, cfg.get('parameters'))
        controls = {k: v for k, v in cfg.items() if k != 'parameters'}
        write_nml(directory / 'block_test.nml', 'block_test', dict(controls, param_nml='parameters.nml'))
        command([self.exe, '-config', directory / 'block_test.nml', '-output', directory],
                directory, directory / 'run.log', self.env, 'BLOCK_COMPLETED')
        if not (directory / 'completed.txt').is_file():
            raise AssertionError(f'Missing completion marker: {directory}')
        dump = Dump(directory)
        if dump.nvec != cfg['nvec'] or dump.nblocks != cfg['nblocks']:
            raise AssertionError(f'Runtime dimensions differ from requested dimensions: {directory}')
        self.runs += 1
        self.cache[key] = dump
        return dump

    def record(self, name, **details):
        entry = dict(test=name, result='PASS', **details)
        self.entries.append(entry)
        print(json.dumps(entry), flush=True)
        self.report()

    def report(self, failure=None):
        summary = dict(result='FAIL' if failure else 'PASS', process_runs=self.runs,
                       exact_field_comparisons=self.comparisons, tests=self.entries)
        if failure:
            summary['failure'] = str(failure)
        (self.work / 'checks' / 'summary.json').write_text(
            json.dumps(summary, indent=2) + '\n', encoding='utf-8')

    def refs(self, cfg, cells):
        result = {}
        for cell in cells:
            scalar = dict(cfg)
            scalar.update(nvec=1, source_nvec=cfg['nvec'], sample_column=cell)
            for field in ('reverse', 'permute_step', 'fresh_work', 'test_fault', 'layout',
                          'ivstart', 'ivend', 'mask_stride', 'stop_after', 'checkpoint_file', 'restart_file'):
                scalar.pop(field, None)
            result[cell] = self.run(**scalar)
        return result

    def uniform(self):
        for profile in PROFILES:
            base = self.run(profile=profile)
            if profile == 'SNOW':
                for name in ('teb_wsnow_town', 'teb_snow_melt'):
                    if not any(0. < r.data[base.field(name)] < 1.e10 for r in base.after):
                        raise AssertionError(f'Snow profile did not activate {name}')
            for size in ((1, 2, 7) if self.quick else SIZES):
                block = self.run(nvec=size, profile=profile)
                self.comparisons += compare_reference(block, dict.fromkeys(range(1, size + 1), base))
            self.record('uniform', profile=profile, nvec=[1, 2, 7] if self.quick else list(SIZES))

    def sensitivity(self):
        for profile, parameter, factor, delta, start, observables, threshold in MODIFICATIONS:
            max_response = {name: 0. for name in observables}
            positions = []
            for size in ((2, 7) if self.quick else SIZES[1:]):
                for cell in sorted({1, (size + 1) // 2, size}):
                    cfg = dict(nvec=size, profile=profile, scenario='SINGLE', parameter=parameter,
                               factor=factor, delta=delta, from_step=start, perturb_column=cell)
                    block = self.run(**cfg)
                    changed = self.refs(cfg, [cell])[cell]
                    base = self.run(profile=profile)
                    refs = dict.fromkeys(range(1, size + 1), base)
                    refs[cell] = changed
                    self.comparisons += compare_reference(block, refs)
                    target = [r for r in block.after if r.meta[2] == cell]
                    for name in observables:
                        fi = block.field(name)
                        value = max(abs(r.data[fi] - s.data[fi]) for r, s in zip(target, base.after))
                        if value <= threshold:
                            raise AssertionError(f'No physical response: {profile}/{parameter}, {name}: {value}')
                        max_response[name] = max(max_response[name], value)
                    for row in target:
                        step = row.meta[0]
                        if parameter == 'ahf_traffic':
                            fi = block.field('ahf_traffic_now')
                            if row.data[fi] != 2. * base.by_key[(step, 1, 1)].data[fi]:
                                raise AssertionError('Current traffic was not doubled exactly')
                        if step < start:
                            equal_values(row.data, base.by_key[(step, 1, 1)].data, block.outputs,
                                         block.names, row.meta, 'Changed before warm intervention')
                        if parameter == 'teb_troad_top' and step == start:
                            fi = block.field('teb_troad_before[1]')
                            expected = base.by_key[(step - 1, 1, 1)].data[block.field('teb_troad[1]')] + 2.
                            if row.data[fi] != expected:
                                raise AssertionError('Warm road snapshot did not receive the supplied state')
                    positions.append([size, cell])
            self.record('sensitivity', profile=profile, parameter=parameter, positions=positions,
                        threshold_native_units=threshold, max_response_native_units=max_response)

    def heterogeneous(self):
        for profile, parameter, delta in (('DEF', 'ahf_traffic', 2.), ('COMBINED_EXT', 't', .15)):
            cfg = dict(nvec=7, nblocks=2, profile=profile, scenario='RAMP', parameter=parameter, delta=delta)
            base = self.run(**cfg)
            refs = self.refs(cfg, range(1, 8))
            self.comparisons += compare_reference(base, refs)
            for extras in (dict(reverse=True), dict(permute_step=6), dict(fresh_work=True), dict(layout='SERIAL')):
                result = self.run(**cfg, **extras)
                self.comparisons += compare_reference(result, refs)
            self.record('ramp_permutation_two_blocks_fresh_serial', profile=profile, parameter=parameter,
                        nvec=7, nblocks=2)

    def memory(self):
        # Wang skips the u*-dependent term when the pressure gradient is zero.
        # Roof CD changes the local PUW_GR/PUW_RF momentum flux. Those quantities
        # are absent from the current public outputs; town u* is calculated earlier.
        for profile, parameter, reason in (
            ('WANG', 'teb_ustar_town', 'pres_grad=0 in Wang'),
            ('ROOF_EXT', 'teb_cd_greenroof_atm', 'roof momentum flux is not a public output')):
            cfg = dict(nvec=7, profile=profile, scenario='SINGLE', parameter=parameter,
                       factor=1.5, from_step=6, perturb_column=4)
            dump = self.run(**cfg)
            refs = self.refs(cfg, [4])
            base = self.run(profile=profile)
            self.comparisons += compare_reference(dump, {i: refs[4] if i == 4 else base for i in range(1, 8)})
            before = next(r for r in dump.before if r.meta[:3] == (6, 1, 4))
            index = dump.field(parameter)
            if before.data[index] != 1.5 * base.by_key[(5, 1, 1)].data[index]:
                raise AssertionError('Host did not modify warm coupling memory')
            for row in dump.after:
                equal_values(row.data, base.by_key[(row.meta[0], 1, 1)].data,
                             dump.outputs, dump.names, row.meta, 'Unexpected public response to coupling memory')
            self.record('warm_memory_public_equivalence', profile=profile, parameter=parameter, host_input_factor=1.5,
                        limitation=reason + '; API entry transfer needs instrumented audit')

        zero = self.run(profile='WANG', scenario='SINGLE', parameter='teb_ustar_town',
                        perturb_column=1, factor=0., from_step=6)
        if zero.before[6].data[zero.field('teb_ustar_town')] != 0.:
            raise AssertionError('Expected zero previous u* at the perturbed step')
        self.comparisons += compare_reference(zero, {1: self.run(profile='WANG')})
        self.record('wang_zero_previous_ustar')

    def compiled_checks(self):
        """Use the compiler and platform support of the block executable."""
        profile = self.exe.parent.parent / 'build-profile.txt'
        if not profile.is_file():
            raise RuntimeError('Compiled checks need build-profile.txt. Use --skip-memory-probe for exe-only checks')
        paths = dict(line.split('=', 1) for line in profile.read_text().splitlines() if '=' in line)
        if 'gfortran' not in paths['FC']:
            raise RuntimeError('Compiled checks need gfortran. Use --skip-memory-probe for another compiler')
        platform = Path(paths['PLATFORM_OBJDIR']) / 'wrap_setlocale.o'
        platform_args = [platform, '-static-libgfortran', '-Wl,--wrap=setlocale'] if paths['WRAP_LOCALE'] == '1' else []
        self.config_readers(paths, platform_args)
        self.forcing_probe(paths, platform_args)
        self.map_probe(paths, platform_args)
        self.memory_probe(paths, platform_args)

    def config_readers(self, paths, platform_args):
        """Link only the public library and check both readers before any model call."""
        from container_fields_inventory import BLOCK_SCALARS, type_fields

        out = self.work / 'checks' / 'config_readers'
        out.mkdir()
        checks = []
        for tag, var in [('TEB', 't'), ('BEM', 'b')]:
            module = ROOT / 'src_dev' / 'src_struct' / f'modd_{tag.lower()}_paramsn.F90'
            for _, field, _ in type_fields(module, tag + '_PARAMS_INP_t'):
                compare = f'{var}%{field} /= {var}file%{field}'
                if field not in BLOCK_SCALARS:
                    compare = f'ANY({compare})'
                checks.append(f"IF ({compare}) ERROR STOP '{tag}%{field}'")
        # Deliberately use a different offline length. Only the explicit nvec
        # applies here. Individual overrides may precede the common profile.
        (out / 'model.nml').write_text("""&teboffline nvec=1 /
&tebparams
 urb_d_rf(2,:)=.02,.03, urb_d_rf=.01,.04, urb_d_rd=.08, urb_d_wl=.12,
 urb_h2w(:)=1.,1.5,2., urb_fr_bld=.5, teb_fai(2,:)=.6,
 teb_road_dir(:)=0.,90.,360., ahf_traffic(:)=0.,1.,2., ahf_industry(:)=2.,1.,0.,
 urb_z0_gdn(:)=-1.,.2,-1., teb_tcool_target(:)=293.,294.,295.,
 urb_emis_rd=.1, teb_utc_hour=-1
/
&tebopts
 teb_nroof_layer=2, teb_nroad_layer=3, teb_nwall_layer=4,
 teb_ctype_z0_town='MAC1998', teb_ctype_zd_town='MAC1998',
 teb_ctype_garden='EXT', teb_lshade=T, teb_log_block=1, teb_log_cell=2,3
/
""", encoding='ascii')
        source = """PROGRAM config_readers
USE sfc_teb
USE TEB_PARAMS_IO, ONLY: TEB_INPUT_INFO
IMPLICIT NONE
TYPE(TEB_OPTIONS_t) :: opts
TYPE(BEM_OPTIONS_t) :: bem
TYPE(TEB_LOG_OPTIONS_t) :: logs
TYPE(TEB_PARAMS_INP_t) :: t, tfile
TYPE(BEM_PARAMS_INP_t) :: b, bfile
CHARACTER(LEN=:), ALLOCATABLE :: text
CHARACTER(LEN=32) :: filename
CHARACTER(LEN=32), ALLOCATABLE :: keys(:), previous(:)
CHARACTER(LEN=12), ALLOCATABLE :: forms(:), previous_forms(:)
INTEGER, ALLOCATABLE :: widths(:)
INTEGER :: unit, n, j
filename='model.nml'
IF (COMMAND_ARGUMENT_COUNT()>0) CALL GET_COMMAND_ARGUMENT(1,filename)
INQUIRE(FILE=filename, SIZE=n)
ALLOCATE(CHARACTER(LEN=n) :: text)
OPEN(NEWUNIT=unit, FILE=filename, ACCESS='STREAM', FORM='UNFORMATTED', STATUS='OLD')
READ(unit) text
CLOSE(unit)
IF (COMMAND_ARGUMENT_COUNT()>0) THEN
  CALL teb_parse_config(text,3,opts,bem,t,b,source='host-input')
  ERROR STOP 'invalid input accepted'
END IF
CALL teb_read_config('model.nml',3,opts,bem,tfile,bfile,logs)
IF (ANY(logs%NLOG_CELL/=[2,3]) .OR. .NOT.bem%LSHADE) ERROR STOP 'options'
CALL teb_parse_config(text,3,opts,bem,t,b)
""" + '\n'.join(checks) + """
IF (ANY(SHAPE(t%XD_ROOF)/=[3,2])) ERROR STOP 'roof shape'
IF (ANY(t%XD_ROOF(:,1)/=[.01,.02,.01])) ERROR STOP 'profile precedence'
IF (ANY(t%XFAI(:,1)/=[1./(2.*ASIN(1.)),.6,2./(2.*ASIN(1.))])) ERROR STOP 'geometric FAI'
IF (ANY(t%XZ0_GD/=[-1.,.2,-1.]) .OR. ANY(t%XALB_GD/=-1.)) ERROR STOP 'EXT requests'
IF (ANY(t%XEMIS_ROAD/=1.-(1.-.1))) ERROR STOP 'thermal albedo'
IF (ANY(t%NUTC_HOUR/=-1)) ERROR STOP 'UTC offset'
IF (ANY(b%XTI_BLD_INIT/=[293.,294.,295.])) ERROR STOP 'indoor default'
IF (ANY(t%XROAD_DIR/=[0.,90.,360.])) ERROR STOP 'azimuth'
IF (ANY(t%XH_TRAFFIC_MEAN/=[0.,1.,2.]) .OR. ANY(t%XH_INDUSTRY/=[2.,1.,0.])) ERROR STOP 'heat'
CALL TEB_INPUT_INFO(opts,keys,forms,widths)
DO j=1,SIZE(keys)
  WRITE(*,'(A,I0,2(1X,A),1X,I0)') 'FIELD ',j,TRIM(keys(j)),TRIM(forms(j)),widths(j)
END DO
CALL MOVE_ALLOC(keys,previous)
CALL MOVE_ALLOC(forms,previous_forms)
CALL teb_parse_config('&tebparams /',1,opts,bem,t,b,logopts=logs)
CALL TEB_INPUT_INFO(opts,keys,forms,widths)
IF (SIZE(keys)/=SIZE(previous)) ERROR STOP 'field count'
IF (ANY(keys/=previous) .OR. ANY(forms/=previous_forms)) ERROR STOP 'unstable indices'
IF (ANY(widths/=MERGE(5,MERGE(8,1,forms=='direction'),forms=='layer'))) ERROR STOP 'profile resize'
IF (ANY(SHAPE(t%XD_ROOF)/=[1,5]) .OR. SIZE(b%XGR)/=1) ERROR STOP 'resize'
IF (SIZE(logs%NLOG_CELL)/=0 .OR. bem%LSHADE) ERROR STOP 'stale options'
IF (t%XDT_RES(1)/=3. .OR. b%XQI_BLD_INIT(1)/=teb_undef) ERROR STOP 'defaults'
WRITE(*,*) 'CONFIG_READERS_OK'
END PROGRAM config_readers
"""
        src, exe = out / 'config.F90', out / 'config.exe'
        src.write_text(source, encoding='ascii')
        command([paths['FC'], '-fdefault-real-8', '-fcheck=all', '-ffpe-trap=invalid,zero',
                 '-I' + paths['MODDIR'], src, paths['LIB'], *platform_args, '-o', exe],
                out, out / 'build.log', self.env)
        command([exe], out, out / 'run.log', self.env, 'CONFIG_READERS_OK')
        # The common scanner also knows the two retired dev vegetation ratios.
        common = (ROOT / 'src_common' / 'teb_namelist_io.F90').read_text(encoding='utf-8')

        def scanner_keys(name):
            declaration = re.search(rf'\b{name}\s*\(\*\)\s*=\s*\[([^]]+)\]', common, re.I)
            if not declaration:
                raise AssertionError(f'Missing scanner list {name}')
            return set(re.findall(r"'(\w+)'", declaration[1]))

        expected = scanner_keys('parameters') - {'urb_z0_o_z0h_gdn', 'urb_z0_o_z0h_grf'}
        profiles, scalars = scanner_keys('profile_keys'), scanner_keys('scalar_keys')
        rows = [line.split()[1:] for line in (out / 'run.log').read_text().splitlines() if line.startswith('FIELD ')]
        if len(rows) != len(expected) or {row[1] for row in rows} != expected:
            raise AssertionError('Field traversal must cover each active &tebparams key once')
        for index, (position, key, form, width) in enumerate(rows, 1):
            if key in profiles:
                shape = ('direction', 8) if key == 'teb_fai' else ('layer', {'rf': 2, 'rd': 3, 'wl': 4}[key[-2:]])
            elif key in scalars:
                shape = ('integer' if key == 'teb_utc_hour' else 'scalar', 1)
            else:
                shape = ('cell', 1)
            if int(position) != index or (form, int(width)) != shape:
                raise AssertionError(f'Wrong metadata for {key} at {position}: {form} {width}')
        failures = [
            ('&tebopts /', 'tebparams: missing namelist group'),
            ('&tebparams\n urb_h_bld=-2 /', 'host-input:2: &tebparams urb_h_bld:'),
            ('&tebopts\n teb_lgarden=F /\n&tebparams /', 'host-input:2: &tebopts teb_lgarden:'),
            ('&tebopts\n teb_log_cell=0 /\n&tebparams /', 'host-input:2: &tebopts teb_log_cell:'),
            ('&tebparams\n teb_road_dir(:)=0.,\n 361.,90. /', 'host-input:3: &tebparams teb_road_dir:'),
            ('&tebparams\n ahf_traffic(:)=0.,0.,\n -2. /', 'host-input:3: &tebparams ahf_traffic:'),
            ('&tebparams\n ahf_industry(:)=0.,\n -.1,0. /', 'host-input:3: &tebparams ahf_industry:'),
        ]
        for index, (text, expected) in enumerate(failures):
            case = out / f'invalid_{index}.nml'
            case.write_text(text, encoding='ascii')
            log = out / f'invalid_{index}.log'
            with log.open('wb') as stream:
                result = subprocess.run([exe, case.name], cwd=out, env=self.env, stdout=stream, stderr=subprocess.STDOUT)
            if not result.returncode or expected not in log.read_text(errors='replace'):
                raise AssertionError(f'Expected {expected} in {log}')
        self.runs += 1 + len(failures)
        self.record('config_readers', fields=len(checks), keys=len(rows), rejected=len(failures))

    def compile_adapter(self, paths, platform_args, out, name, source):
        """Relink the actual offline driver with a test-only host adapter."""
        src, obj, exe = (out / (name + ext) for ext in ('.F90', '.o', '.exe'))
        src.write_text(source, encoding='utf-8')
        objects = [p for p in sorted(Path(paths['OFFLINE_OBJDIR']).glob('*.o'))
                   if p.stem not in ('teb_offline_host', 'run_teb_offline')]
        command([paths['FC'], '-O0', '-g', '-fdefault-real-8', '-fcheck=all', '-ffpe-trap=invalid,zero',
                 '-ffree-line-length-none', '-J' + str(out), '-I' + paths['MODDIR'],
                 '-I' + paths['OFFLINE_MODDIR'], '-c', src, '-o', obj], out, out / 'build.log', self.env)
        command([paths['FC'], Path(paths['BLOCK_OBJDIR']) / 'run_teb_offline_block.o', *objects,
                 obj, paths['LIB'], *platform_args, '-o', exe], out, out / 'link.log', self.env)
        return exe

    def forcing_probe(self, paths, platform_args):
        """Exercise the public block API with independent density and pressure per cell."""
        out = self.work / 'checks' / 'forcing_probe'
        out.mkdir()
        host = (ROOT / 'src_dev/src_offline/teb_offline_host.F90').read_text(encoding='utf-8')
        # Prepare the test host before the dump and before a possible serial copy.
        pos = host.index("IF(cfg%scenario=='UNIFORM'", host.index('SUBROUTINE modify('))
        fixture = """
DO j=1,c%nvec
  c%FORC_IN%XZREF(j)=23.+ids(j)
  c%FORC_IN%XLAT(j)=35.+ids(j)
  c%FORC_IN%XLON(j)=-5.+ids(j)
  c%FORC_IN%XQA(j)=.004+.0001*ids(j)
  c%FORC_IN%XRAIN(j)=1.e-5*ids(j)
  c%FORC_IN%XSNOW(j)=1.e-6*ids(j)
  IF(BTEST(ids(j)-1,0)) c%FORC_IN%XRHOA(j)=1.+.01*ids(j)
  IF(BTEST(ids(j)-1,1)) c%FORC_IN%XPA(j)=96000.+100.*ids(j)
  IF(.NOT.active(c,j)) c%FORC_IN%XRHOA(j)=-2.
END DO
"""
        host = host[:pos] + fixture + host[pos:]
        start = host.index('CALL teb_interface(', host.index('SUBROUTINE api_step('))
        end = host.index('END SUBROUTINE', start)
        call = host[start:end]
        setup = """
BLOCK
  USE TEB_HOST, ONLY: FORC
  USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE, IEEE_QUIET_NAN, IEEE_POSITIVE_INF
  CHARACTER(LEN=24) :: fault
  INTEGER :: j
  REAL :: pa, seconds
  seconds=c%FORC_IN%TTIME%TIME
  CALL GET_ENVIRONMENT_VARIABLE('TEB_TEST_FORCING',fault)
  SELECT CASE(fault)
  CASE('missing')
    DEALLOCATE(c%FORC_IN%XU)
  CASE('length')
    DEALLOCATE(c%FORC_IN%XPA)
    ALLOCATE(c%FORC_IN%XPA(1))
  CASE('bands')
    DEALLOCATE(c%FORC_IN%XDIR_SW)
    ALLOCATE(c%FORC_IN%XDIR_SW(c%nvec,2))
  CASE('clock')
    c%FORC_IN%TTIME%TIME=86400.
  CASE('density')
    c%FORC_IN%XRHOA(2)=0.
  CASE('nan')
    c%FORC_IN%XRHOA(2)=IEEE_VALUE(0.,IEEE_QUIET_NAN)
  CASE('pressure')
    c%FORC_IN%XPA(2)=-1.
  CASE('infinite')
    c%FORC_IN%XPA(2)=IEEE_VALUE(0.,IEEE_POSITIVE_INF)
  CASE('derived')
    c%FORC_IN%XRHOA(2)=1000.
  CASE('surface')
    c%FORC_IN%XPS(2)=XUNDEF
  END SELECT
"""
        # In serial mode this also observes the working pressure for every host row.
        check = """
  IF(fault=='clock') c%FORC_IN%TTIME%TIME=seconds
  DO j=c%ivend,c%ivstart,-1
    IF(.NOT.active(c,j)) CYCLE
    pa=c%FORC_IN%XPA(j)
    IF(pa==XUNDEF) pa=c%FORC_IN%XPS(j)-c%rho(j)*9.80665*c%FORC_IN%XZREF(j)
    IF(ABS(FORC%XPA(1)-pa)>1.e-9) ERROR STOP 'Wrong level pressure'
    IF(FORC%XUREF(1)/=c%FORC_IN%XZREF(j).OR.FORC%XZREF(1)/=FORC%XUREF(1)) ERROR STOP 'Wrong height'
    IF(FORC%XLAT(1)/=c%FORC_IN%XLAT(j).OR.FORC%XLON(1)/=c%FORC_IN%XLON(j)) ERROR STOP 'Wrong location'
    IF(FORC%XRAIN(1)/=c%FORC_IN%XRAIN(j).OR.FORC%XSNOW(1)/=c%FORC_IN%XSNOW(j)) ERROR STOP 'Wrong precipitation'
    EXIT
  END DO
END BLOCK
"""
        exe = self.compile_adapter(paths, platform_args, out, 'forcing',
                                   host[:start] + setup + call + check + host[end:])
        suite = Suite(out, exe, self.ordinary, dict(self.env, TEB_TEST_FORCING=''), self.quick)
        cfg = dict(nvec=4, nsteps=5, profile='COMBINED_EXT', permute_step=2)
        block = suite.run(**cfg, model_log=True)
        serial = suite.run(**cfg, layout='SERIAL')
        self.comparisons += compare_reference(block, dict.fromkeys(block.cells, serial))
        for cell in block.cells:
            rows = self.surface_rows(block, cell)
            for step, row in enumerate(rows):
                rec = block.by_key[step, 1, cell]
                for key, field in [('RAIN', 'xrain'), ('SNOW', 'xsnow'), ('RHOA', 'teb_rhoa'),
                                   ('QV', 'qv'), ('DIR_SW', 'swdir_s'), ('SCA_SW', 'swdifd_s')]:
                    if float(row['Forc_' + key]) != rec.data[block.field(field)]:
                        raise AssertionError(f'Wrong {key} at {rec.meta}')
        mixed = suite.run(nvec=7, nsteps=3, ivstart=2, ivend=6, mask_stride=4)
        inactive_preserved(mixed)
        suite.env['TEB_TEST_FORCING'] = 'clock'
        suite.run(nvec=2, nsteps=2, ivstart=2, ivend=1)
        suite.run(nvec=2, nsteps=2, mask_stride=1)
        self.runs += suite.runs
        errors = {'missing': 'missing TFORC%XU', 'length': 'dimensions for TFORC%XPA',
                  'bands': 'dimensions for TFORC%XDIR_SW', 'clock': 'teb_hour_seconds',
                  'density': 'XRHOA', 'nan': 'XRHOA', 'pressure': 'XPA', 'infinite': 'XPA',
                  'surface': 'XPS', 'derived': 'XPA'}
        for fault, expected in errors.items():
            if expected.startswith('X'):
                expected = f'invalid TFORC%{expected} at cell=2'
            case = out / fault
            case.mkdir()
            write_physics(case / 'parameters.nml', cfg)
            write_nml(case / 'block.nml', 'block_test', dict(cfg, param_nml='parameters.nml'))
            with (case / 'run.log').open('wb') as stream:
                result = subprocess.run([exe, '-config', 'block.nml', '-output', './'], cwd=case,
                                        env=dict(self.env, TEB_TEST_FORCING=fault),
                                        stdout=stream, stderr=subprocess.STDOUT)
            self.runs += 1
            if not result.returncode or expected not in (case / 'run.log').read_text(errors='replace'):
                raise AssertionError(f'Expected {expected} in {case}')
        self.record('forcing_block_api', combinations=4, rejected=len(errors))

    def map_probe(self, paths, platform_args):
        """Use a second host, linked to the production library, with the same forcing and state."""
        out = self.work / 'checks' / 'maps'
        out.mkdir()
        # Build a copy of the existing adapter. Only its parameter source changes.
        # The regular host supplies the reference physical values for XDATA.
        fields = {
            'urb_h_bld': 'TPARAMS%XBLD_HEIGHT', 'urb_fr_bld': 'TPARAMS%XBLD',
            'fr_garden': 'TPARAMS%XGARDEN', 'urb_h2w': 'TPARAMS%XCAN_HW_RATIO',
            'teb_road_dir': 'TPARAMS%XROAD_DIR', 'teb_fai': 'TPARAMS%XFAI',
            'ahf_traffic': 'TPARAMS%XH_TRAFFIC_MEAN', 'ahf_industry': 'TPARAMS%XH_INDUSTRY',
            'teb_bem_inf': 'BPARAMS%XINF', 'teb_bem_vent': 'BPARAMS%XV_VENT',
            'teb_bem_cop': 'BPARAMS%XCOP_RAT', 'teb_cap_sys_heat': 'BPARAMS%XCAP_SYS_HEAT',
            'teb_frac_gr': 'TPARAMS%XGREENROOF', 'teb_frac_gz': 'BPARAMS%XGR',
            'teb_zresidential': 'TPARAMS%XRESIDENTIAL', 'teb_fr_panel': 'TPARAMS%XFRAC_PANEL',
            'teb_rd_irrig_sum': 'TPARAMS%XRD_24H_IRRIG', 'urb_z0_snow': 'TPARAMS%XZ0_SNOW',
            'urb_z0_rd': 'TPARAMS%XZ0_ROAD', 'urb_z0_rf': 'TPARAMS%XZ0_ROOF',
        }
        for end in ('start', 'end'):
            for unit, name in [('m', 'MONTH'), ('h', 'HOUR')]:
                fields[f'teb_rd_irrig_{end}_{unit}'] = f'TPARAMS%XRD_{end.upper()}_{name}'
        for suffix, surface in [('rf', 'ROOF'), ('rd', 'ROAD'), ('wl', 'WALL')]:
            fields[f'urb_alb_{suffix}_so'] = 'TPARAMS%XALB_' + surface
            fields[f'urb_alb_{suffix}_th'] = f'urb_alb_{suffix}_th'
            fields[f'urb_emis_{suffix}'] = 'TPARAMS%XEMIS_' + surface
            for name, member in [('hcap', 'XHC'), ('hcon', 'XTC'), ('d', 'XD')]:
                fields[f'urb_{name}_{suffix}'] = f'TPARAMS%{member}_{surface}'
        assignments = []
        for key, field in fields.items():
            profile = key.startswith(('urb_hcap_', 'urb_hcon_', 'urb_d_', 'teb_fai'))
            ref = 'c%' + field + ('(:,1:width)' if profile else '(:)')
            dest = 'maps%XDATA(:,first:first+width-1)' if profile else 'maps%XDATA(:,first)'
            assignments.append(f"  CASE('{key}')\n    {dest}={ref}")
        host = (ROOT / 'src_dev/src_offline/teb_offline_host.F90').read_text(encoding='utf-8')
        pos = host.index('SUBROUTINE api_step(')
        start = host.index('CALL teb_interface(', pos)
        end = host.index('END SUBROUTINE', start)
        call = host[start:end].strip().replace('tparams=c%TPARAMS, bparams=c%BPARAMS,',
                                               'tparams=tp, bparams=bp, tmaps=maps,')
        if 'tmaps=maps' not in call:
            raise AssertionError('Review map probe after changes to api_step')
        setup = """USE sfc_teb, ONLY: TEB_MAPS_t, teb_read_config
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE, IEEE_QUIET_NAN, IEEE_POSITIVE_INF
"""
        before = """TYPE(TEB_MAPS_t) :: maps
TYPE(TEB_PARAMS_INP_t) :: tp
TYPE(BEM_PARAMS_INP_t) :: bp
TYPE(TEB_OPTIONS_t) :: opts
TYPE(BEM_OPTIONS_t) :: bem
INTEGER :: rows, n, j, first, width, unit, bad, other
INTEGER, ALLOCATABLE :: offsets(:)
CHARACTER(LEN=32) :: key, fault
REAL, ALLOCATABLE :: original(:,:), height(:), inf(:), fai(:,:)
OPEN(NEWUNIT=unit,FILE='maps.txt',STATUS='OLD')
READ(unit,*) rows,n,fault
CALL teb_read_config('requests.nml',rows,opts,bem,tp,bp)
WRITE(*,*) 'REQUESTS_READ'
CALL maps%INIT(opts)
ALLOCATE(offsets(n))
DO j=1,n
  READ(unit,*) key,width
  CALL maps%REGISTER(key,width,offsets(j))
END DO
IF(fault=='duplicate') CALL maps%REGISTER('URB_H_BLD',1,other)
IF(fault=='conflict') CALL maps%REGISTER('urb_emis_rd',1,other)
CALL maps%ALLOCATE_DATA(c%nvec+1)
CALL maps%ALLOCATE_DATA(c%nvec)
REWIND(unit)
READ(unit,*) rows,n,fault
DO j=1,n
  READ(unit,*) key,width
  first=offsets(j)
  SELECT CASE(key)
""" + '\n'.join(assignments) + """
  END SELECT
  IF(key=='urb_h_bld' .AND. fault=='fixed') maps%XDATA(2,first)=XUNDEF
  IF(key=='urb_h_bld' .AND. fault=='bad') maps%XDATA(2,first)=-1.
  IF(key=='teb_road_dir' .AND. fault=='angle') maps%XDATA(2,first)=361.
  IF(key=='urb_alb_rd_th' .AND. fault=='thermal') maps%XDATA(2,first)=1.
  IF(key=='urb_emis_rf' .AND. fault=='emis') maps%XDATA(2,first)=0.
  IF(key=='teb_bem_cop' .AND. fault=='cooling') maps%XDATA(2,first)=0.
  IF(key=='teb_rd_irrig_start_m' .AND. fault=='irrig') maps%XDATA(2,first)=0.
  IF(key=='urb_h_bld' .AND. fault=='nan') maps%XDATA(2,first)=IEEE_VALUE(0.,IEEE_QUIET_NAN)
  IF(key=='urb_fr_bld' .AND. fault=='fraction') maps%XDATA(2,first)=.95
  IF(key=='teb_fai' .AND. fault=='direction') maps%XDATA(2,first+6)=0.
  IF(key=='urb_hcap_rf' .AND. fault=='layer') maps%XDATA(2,first+1)=IEEE_VALUE(0.,IEEE_POSITIVE_INF)
END DO
CLOSE(unit)
DO j=1,c%nvec
  IF(.NOT.active(c,j)) maps%XDATA(j,:)=XUNDEF
END DO
IF(fault=='shape') CALL maps%ALLOCATE_DATA(c%nvec+1)
IF(fault=='stale') opts%NROAD_LAYER=opts%NROAD_LAYER+1
IF(fault=='stale') THEN
  CALL maps%INIT(opts)
  CALL maps%ALLOCATE_DATA(c%nvec)
END IF
IF(fault=='mismatch') THEN
  DEALLOCATE(bp%XGR)
  ALLOCATE(bp%XGR(c%nvec))
END IF
IF(fault=='late') CALL maps%REGISTER('urb_h_bld',1,other)
original=maps%XDATA
IF(fault=='unallocated') DEALLOCATE(maps%XDATA)
height=tp%XBLD_HEIGHT
inf=bp%XINF
fai=tp%XFAI
"""
        after = """
IF(ANY(maps%XDATA/=original).OR.ANY(tp%XBLD_HEIGHT/=height).OR.ANY(bp%XINF/=inf).OR.ANY(tp%XFAI/=fai)) &
  ERROR STOP 'Host input changed'
CALL maps%FINALIZE()
CALL maps%FINALIZE()
IF(ALLOCATED(maps%XDATA).OR.ALLOCATED(maps%NSTART).OR.ALLOCATED(maps%NCOUNT).OR.maps%NCOLS/=0) &
  ERROR STOP 'Stale map storage'
WRITE(*,*) 'MAP_PROBE_OK'
"""
        source = host[:pos] + host[pos:start].replace('TYPE(TEB_BLOCK)', setup + 'TYPE(TEB_BLOCK)', 1)
        source += 'BLOCK\n' + before + call + after + 'END BLOCK\n' + host[end:]
        exe = self.compile_adapter(paths, platform_args, out, 'mapped', source)

        # A single template must work with permutation, multiple blocks, EXT,
        # unequal layer counts and an unprocessed row inside the active window.
        common = dict(teb_ctype_bem="'BEM'", teb_ctype_bem_heat="'FINCAP'", teb_ctype_wind="'WANG'",
                      teb_nroof_layer='2', teb_ctype_z0_town="'MAC1998'", teb_frac_gz='.2',
                      teb_dt_res='-1', teb_dt_off='-1', teb_utc_hour='-1', teb_lsolar_panel='T',
                      teb_fr_panel='.15', teb_lroad_irrig='T', teb_rd_irrig_start_m='1', teb_rd_irrig_end_m='12',
                      teb_rd_irrig_start_h='0', teb_rd_irrig_end_h='0', teb_rd_irrig_sum='.7')
        overrides = {'urb_h_bld(:)': '13.,14.,15.,16.,17.', 'urb_h2w(:)': '.3,.6,.9,1.2,1.5',
                     'urb_fr_bld(:)': '.25,.3,.35,.4,.45', 'teb_bem_inf(:)': '.1,.2,.3,.4,.5',
                     'urb_d_rf': '.07,.13', 'urb_hcap_rf': '1300000.,1750000.',
                     'urb_hcon_rf': '.8,1.3', 'urb_hcap_rd(:)': '1e6,2e6,3e6,4e6,5e6',
                     'teb_fai': '.11,.12,.13,.14,.15,.16,.17,.18', 'urb_emis_rf': '.1'}
        fixture = dict(nvec=5, nblocks=2, profile='COMBINED_EXT', nsteps=6, ivstart=2, mask_stride=3)
        widths = {k: 1 for k in fields if k not in ('urb_alb_rf_th', 'urb_emis_rd', 'urb_emis_wl')}
        widths.update(urb_hcon_rf=2, urb_hcap_rf=2, urb_d_rf=2, urb_d_rd=5, urb_d_wl=5, teb_fai=8)
        good = bad = 0

        def check(tag, fault='none', expected=None, rows=1, registered=None, updates=None, **changes):
            nonlocal good, bad
            d = out / tag
            d.mkdir()
            cfg = dict(fixture, **changes)
            inputs = {**common, **overrides}
            requests = {**common, **dict.fromkeys(widths, '-1')}
            cols = dict(widths) if registered is None else registered
            if tag == 'geometric':
                requests['teb_fai'] = inputs['teb_fai'] = None
                cols.pop('teb_fai')
            if tag == 'uniform':
                inputs['teb_fai'] = '.41'
                cols['teb_fai'] = 1
            if updates:
                for key in updates:
                    if key.endswith('(:)'):
                        requests.pop(key[:-3], None)
                requests.update(updates)
            write_physics(d / 'parameters.nml', cfg, inputs)
            write_physics(d / 'requests.nml', cfg, requests)
            write_nml(d / 'block.nml', 'block_test', dict(cfg, param_nml='parameters.nml'))
            order = list(cols.items())
            if tag == 'reverse':
                order.reverse()
            text = f'{rows} {len(order)} {fault}\n' + ''.join(f'{k} {v}\n' for k, v in order)
            (d / 'maps.txt').write_text(text, encoding='ascii')
            with (d / 'run.log').open('wb') as stream:
                result = subprocess.run([exe, '-config', 'block.nml', '-output', './'], cwd=d,
                                        env=self.env, stdout=stream, stderr=subprocess.STDOUT)
            self.runs += 1
            log = (d / 'run.log').read_text(errors='replace')
            if 'REQUESTS_READ' not in log:
                raise AssertionError(f'Map request did not reach the host in {d}: {log[-800:]}')
            if expected:
                if not result.returncode or not all(s in log for s in expected) or (d / 'completed.txt').exists():
                    raise AssertionError(f'Expected {expected} in {d}: {log[-800:]}')
                bad += 1
                return
            if result.returncode or 'MAP_PROBE_OK' not in log or 'BLOCK_COMPLETED' not in log:
                raise AssertionError(f'Map probe failed in {d}: {log[-800:]}')
            ref = self.run(**cfg, parameters=inputs)
            if (d / 'records.bin').read_bytes() != (ref.directory / 'records.bin').read_bytes():
                raise AssertionError(f'Mapped trajectories differ in {d}')
            self.comparisons += len(ref.after) * len(ref.outputs)
            good += 1

        # Reverse the whole block only with a full window so that each
        # newly selected row has a state initialized at step zero.
        check('template', permute_step=3, ivstart=1)
        check('reverse', permute_step=3, ivstart=1)
        check('geometric')
        check('uniform')
        check('mixed', 'fixed', rows=5, updates={'urb_h_bld(:)': '-1,14,-1,-1,-1',
              'urb_hcap_rf(2,:)': '1300000.,1750000.', 'teb_fai(2,:)': overrides['teb_fai']})
        check('missing', registered={k: v for k, v in widths.items() if k != 'urb_h_bld'},
              expected=('urb_h_bld', 'not registered', 'block=1, cell=2'))
        check('masked', registered={}, mask_stride=1)
        check('empty', registered={}, ivend=1)
        for tag, error in [('bad', 'reserved'), ('nan', 'nonfinite'), ('fraction', 'urb_fr_bld + fr_garden'),
                           ('direction', 'component=7'), ('layer', 'component=2'),
                           ('unallocated', 'map storage is not allocated'), ('angle', 'teb_road_dir'),
                           ('thermal', 'urb_alb_rd_th'), ('emis', 'urb_emis_rf'),
                           ('cooling', 'teb_bem_cop'), ('irrig', 'teb_rd_irrig_start_m')]:
            check(tag, tag, (error, 'block=1, cell=2'))
        for tag, error in [('duplicate', 'duplicate'), ('conflict', 'conflicts'), ('shape', 'dimensions'),
                           ('stale', 'layer counts differ'), ('mismatch', 'invalid dimensions'),
                           ('late', 'cannot register')]:
            check(tag, tag, (error,))
        for key, width, error in [('unknown', 1, 'unknown parameter'), ('teb_utc_hour', 1, 'does not support'),
                                  ('urb_z0_gdn', 1, 'does not support'), ('teb_m_sys_rat', 1, 'does not support'),
                                  ('teb_fai', 2, 'invalid map width'), ('urb_d_rf', 5, 'invalid map width')]:
            check('reject_' + key, registered={key: width}, expected=(error, key))
        self.record('mapped_block_inputs', equivalent=good, rejected=bad, registered=len(widths))

    def memory_probe(self, paths, platform_args):
        """Observe the API-to-driver load in external instrumented API copies.

        The production library and its equations remain untouched. Each positive
        probe must preserve every public result. Removing either load must fail.
        """
        out = self.work / 'checks' / 'memory_probe'
        out.mkdir()
        source = (ROOT / 'src_dev' / 'src_api' / 'sfc_teb.F90').read_text(encoding='utf-8')
        source, count = re.subn(r'(?im)^(MODULE sfc_teb\s*)$',
            r'\1\nUSE MODD_SURF_PAR, ONLY: probe_undef=>XUNDEF', source, count=1)
        if count != 1:
            raise AssertionError('Review the memory probe: API module was not found')
        guard = '''IF (ntstep > 0) THEN
 IF (DMT%XUSTAR_TOWN(1) /= teb_ustar_town(i)) ERROR STOP 'MEMORY_PROBE_USTAR'
 IF (DMT%XPCD_GREENROOF_ATM(1) /= teb_cd_greenroof_atm(i)) ERROR STOP 'MEMORY_PROBE_ROOF_CD'
ELSE
 IF (DMT%XUSTAR_TOWN(1) /= 0.2) ERROR STOP 'MEMORY_PROBE_COLD_USTAR'
 IF (DMT%XPCD_GREENROOF_ATM(1) /= probe_undef) ERROR STOP 'MEMORY_PROBE_COLD_ROOF_CD'
END IF
IF(ntstep==6 .AND. i==4) WRITE(*,*) 'MEMORY_PROBE_OK'
'''
        source, count = re.subn(r'(?im)^(\s*CALL CALL_DRIVER\b)', guard + r'\1', source, count=1)
        if count != 1:
            raise AssertionError('Review the memory probe: CALL_DRIVER entry was not found')
        block_main = Path(paths['BLOCK_OBJDIR']) / 'run_teb_offline_block.o'
        offline_dir = Path(paths['OFFLINE_OBJDIR'])
        if not block_main.is_file() or not (offline_dir / 'teb_offline_driver.o').is_file():
            raise RuntimeError('Memory probe requires the matching block and offline helper objects')
        objects = [block_main, *sorted(p for p in offline_dir.glob('*.o') if p.stem != 'run_teb_offline')]
        compiler = paths['FC']
        for tag, field, argument, marker in (
            ('positive', '', '', ''), ('missing_ustar', 'XUSTAR_TOWN', 'teb_ustar_town', 'MEMORY_PROBE_USTAR'),
            ('missing_roof_cd', 'XPCD_GREENROOF_ATM', 'teb_cd_greenroof_atm', 'MEMORY_PROBE_ROOF_CD')):
            text = source
            if field:
                pattern = r'(?m)^\s*DMT%' + field + r'\(1:1\) = ' + argument + r'\(i:i\)\s*$'
                text, count = re.subn(pattern, '', text, count=1)
                if count != 1:
                    raise AssertionError('Review the memory probe: state load was not found')
            src, obj, exe = (out / (tag + suffix) for suffix in ('.F90', '.o', '.exe'))
            src.write_text(text, encoding='utf-8')
            command([compiler, '-O0', '-g', '-fdefault-real-8', '-fcheck=all', '-ffpe-trap=invalid,zero',
                     '-ffree-line-length-none', '-J' + str(out), '-I' + paths['MODDIR'], '-c', src, '-o', obj],
                    out, out / (tag + '_compile.log'), self.env)
            command([compiler, *objects, obj, paths['LIB'], *platform_args, '-o', exe],
                    out, out / (tag + '_link.log'), self.env)
            for physics, parameter in (('WANG', 'teb_ustar_town'), ('ROOF_EXT', 'teb_cd_greenroof_atm')):
                if field and parameter != argument:
                    continue
                cfg = dict(nvec=7, profile=physics, scenario='SINGLE', parameter=parameter,
                           factor=1.5, from_step=6, perturb_column=4)
                directory = out / (tag + '_' + physics)
                directory.mkdir()
                write_physics(directory / 'parameters.nml', cfg)
                write_nml(directory / 'block.nml', 'block_test', dict(cfg, param_nml='parameters.nml'))
                args = [exe, '-config', directory / 'block.nml', '-output', directory]
                log = directory / 'run.log'
                if field:
                    with log.open('w', encoding='utf-8') as stream:
                        result = subprocess.run([str(x) for x in args], cwd=directory, env=self.env,
                                                stdout=stream, stderr=subprocess.STDOUT, check=False)
                    if result.returncode == 0 or marker not in log.read_text(encoding='utf-8', errors='replace'):
                        raise AssertionError('A removed memory load escaped the instrumented check: ' + tag)
                else:
                    command(args, directory, log, self.env, 'BLOCK_COMPLETED')
                    if 'MEMORY_PROBE_OK' not in log.read_text(encoding='utf-8', errors='replace'):
                        raise AssertionError('Instrumented API was not called at the warm intervention')
                    actual, expected = Dump(directory), self.run(**cfg)
                    if len(actual.after) != len(expected.after):
                        raise AssertionError('Incomplete instrumented run')
                    for row in actual.after:
                        reference = expected.by_key[row.meta[:3]]
                        equal_values(row.data, reference.data, actual.outputs, actual.names,
                                     row.meta, 'Instrumentation changed public results')
                        self.comparisons += len(actual.outputs)
                self.runs += 1
        self.record('instrumented_memory_transfer', nvec=7, cold_and_warm=True,
                    negative_controls=['missing_ustar', 'missing_roof_cd'])

    def masks(self):
        base = self.run()
        for name, changes in (
            ('mask', dict(mask_stride=3)), ('no_city', dict(mask_stride=1)),
            ('window_tail', dict(ivstart=2, ivend=6)), ('empty_window', dict(ivstart=4, ivend=3))):
            dump = self.run(nvec=7, **changes)
            self.comparisons += compare_reference(dump, dict.fromkeys(range(1, 8), base))
            self.comparisons += inactive_preserved(dump)
            self.record(name, nvec=7)

    def restart(self):
        cfg = dict(nvec=7, nblocks=2, profile='COMBINED_EXT', scenario='RAMP',
                   parameter='t', delta=.15, permute_step=6,
                   parameters={'urb_z0_rd': '.08', 'urb_z0_rf': '.22', 'urb_z0_snow': '.003'})
        continuous = self.run(**cfg)
        checkpoint = self.work / 'checks' / 'checkpoint.bin'
        first = self.run(**cfg, stop_after=24, checkpoint_file=str(checkpoint))
        with checkpoint.open('rb') as stream:
            header = struct.unpack('<4i', stream.read(16))
        if header != (1413825074, 10, len(continuous.schema), 64) or 'teb_lgreenroof_ext' in continuous.names:
            raise AssertionError(f'Unexpected checkpoint or obsolete greenroof flag: {header}')
        resumed = self.run(**cfg, restart_file=str(checkpoint))
        for part in (first, resumed):
            for record in part.after:
                expected = continuous.by_key[record.meta[:3]]
                equal_values(record.data, expected.data, part.outputs, part.names,
                             record.meta, 'Restart differs from continuous run')
                self.comparisons += len(part.outputs)
        if len(first.after) + len(resumed.after) != len(continuous.after):
            raise AssertionError('Restart has a time gap or overlap')
        self.record('restart_new_process', split_after=24, nvec=7, nblocks=2, profile='COMBINED_EXT')

    def negative(self):
        cfg = dict(nvec=2, scenario='SINGLE', parameter='t', delta=2., perturb_column=2)
        bad = self.run(**cfg, test_fault='BROADCAST_FIRST')
        refs = self.refs(cfg, [1, 2])
        try:
            compare_reference(bad, refs)
        except AssertionError as error:
            if 'cell=2' not in str(error):
                raise
            self.record('negative_broadcast_first_detected', first_mismatch=str(error))
        else:
            raise AssertionError('The sensitivity checker missed the intentional broadcast error')

        # Inject a bad value after parsing to exercise the API with the same
        # host column first masked and then active.
        cfg = dict(nvec=3, nsteps=3, profile='DEF', scenario='SINGLE', parameter='ahf_traffic',
                   factor=0., delta=-2., from_step=1, perturb_column=2)
        self.run(**cfg, mask_stride=2)
        directory = self.work / 'checks' / 'invalid_host_heat'
        directory.mkdir()
        write_physics(directory / 'parameters.nml', cfg)
        write_nml(directory / 'block.nml', 'block_test', dict(cfg, param_nml='parameters.nml'))
        with (directory / 'run.log').open('wb') as stream:
            result = subprocess.run([self.exe, '-config', 'block.nml', '-output', './'], cwd=directory,
                                    env=self.env, stdout=stream, stderr=subprocess.STDOUT)
        log = (directory / 'run.log').read_text(errors='replace')
        if not result.returncode or 'TEB_INTERFACE: ahf_traffic:' not in log or 'block=1, cell=2' not in log:
            raise AssertionError(f'Expected an API error for negative heat in {directory}')
        self.runs += 1
        self.record('negative_host_heat', cell=2, masked_and_active=True)

    def unified_namelists(self):
        cfg = dict(nvec=3, nblocks=2, nsteps=4, profile='BEM')
        omitted = self.run(**cfg, parameters={'teb_lshade': None})
        off = self.run(**cfg, parameters={'teb_lshade': '.FALSE.'})
        on = self.run(**cfg, parameters={'teb_lshade': '.TRUE.'})
        for dump, expected in ((omitted, 0.), (off, 0.), (on, 1.)):
            field = dump.field('teb_lshade')
            if any(row.data[field] != expected for row in dump.records):
                raise AssertionError(f'Incorrect shading option in {dump.directory}')
        if (omitted.directory / 'records.bin').read_bytes() != (off.directory / 'records.bin').read_bytes():
            raise AssertionError('Omitted shading differs from explicit false')
        self.record('window_shading_default', nvec=3, nblocks=2)

        # Check resolved inputs directly, including fields that may be inactive.
        for nvec in (1, 5, 8):
            heights = [12. + i for i in range(nvec)]
            params = {'urb_h_bld(:)': ', ! next cell\n '.join(f'+{h}D0' for h in heights),
                      'urb_z0_gdn': '.45D0', 'teb_utc_hour': '-03',
                      'proxy_phu_gdn': '.65', 'proxy_phu_grf': '.8'}
            dump = self.run(nvec=nvec, nblocks=2, nsteps=2, profile='COMBINED_EXT', parameters=params)
            values = {'urb_h_bld': heights, 'urb_z0_gdn': [.45] * nvec, 'teb_utc_hour': [-3] * nvec,
                      'proxy_phu_gdn': [.65] * nvec, 'proxy_phu_grf': [.8] * nvec}
            with (dump.directory / 'parameters.csv').open(encoding='utf-8', newline='') as stream:
                actual = {(int(row['block']), int(row['cell']), row['parameter']): float(row['value'])
                          for row in csv.DictReader(stream, delimiter=';') if row['parameter'] in values}
            expected = {(b, c, key): v for b in (1, 2) for key, seq in values.items()
                        for c, v in enumerate(seq, 1)}
            if actual != expected:
                raise AssertionError(f'Parameter values differ from namelist input in {dump.directory}')
        self.record('parameter_scalars_and_cell_lists', nvec=[1, 5, 8], nblocks=2)

        # Both the CBS and unsplit proxy calls must receive the configured
        # scalar humidity when copying a cell to the serial workspace.
        for split in ('T', 'F'):
            cfg = dict(nvec=3, nsteps=6, profile='COMBINED_EXT')
            proxy = dict(teb_ctype_garden="'PROXY_NEW'", teb_ctype_greenroof="'PROXY_NEW'",
                         teb_lcbs_scheme=split)
            default = self.run(**cfg, parameters=proxy)
            explicit = self.run(**cfg, parameters=dict(proxy, proxy_phu_gdn='.7', proxy_phu_grf='.7'))
            self.comparisons += compare_reference(explicit, dict.fromkeys(default.cells, default))
            for key in ('proxy_phu_gdn', 'proxy_phu_grf'):
                params = dict(proxy, **{key: '.48'})
                block = self.run(**cfg, parameters=params)
                serial = self.run(**cfg, layout='SERIAL', parameters=params)
                self.comparisons += compare_reference(serial, dict.fromkeys(block.cells, block))
                if not any(a.data[i] != b.data[i] for a, b in zip(block.after, default.after)
                           for i in block.outputs):
                    raise AssertionError(f'No response to {key} with teb_lcbs_scheme={split}')
        self.record('proxy_humidity_by_block', nvec=3, cbs=[True, False])

        # Scalar expansion must agree with explicit lists and independent runs.
        for profile in ('DEF', 'BEM_WANG', 'COMBINED_EXT'):
            scalar = self.run(nvec=7, profile=profile)
            values = dict(BASE_PARAMETERS, **PROFILE_OVERRIDES[profile])
            repeated = {name + '(:)': ', '.join([values[name]] * 7)
                        for name in ('urb_h_bld', 'urb_h2w', 'urb_hcap_rd',
                                     'ahf_traffic', 'teb_tcool_target', 'teb_qi_bld_init',
                                     'teb_fai', 'urb_z0_rd', 'urb_z0_rf', 'urb_z0_snow')}
            explicit = self.run(nvec=7, profile=profile, parameters=repeated)
            self.comparisons += compare_reference(explicit, dict.fromkeys(range(1, 8), scalar))
            self.record('namelist_scalar_equals_repeated_list', profile=profile, nvec=7)
        fai = '0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8'
        values = tuple(map(float, fai.split(',')))
        for by_cell in (True, False):
            params = {'teb_fai(:)' if by_cell else 'teb_fai': fai}
            eight = self.run(nvec=8, nsteps=2, profile='WANG', parameters=params)
            log = (eight.directory / 'run.log').read_text(encoding='utf-8')
            warning = 'teb_fai(:) is a cell list' if by_cell else 'teb_fai is a common profile'
            if log.count(warning) != 1:
                raise AssertionError('Missing or repeated FAI migration warning')
            fields = [eight.field(f'teb_fai[{i}]') for i in range(1, 9)]
            for record in eight.before:
                expected = (values[record.meta[2] - 1],) * 8 if by_cell else values
                if tuple(record.data[i] for i in fields) != expected:
                    raise AssertionError('nvec=8 was confused with the eight FAI directions')
        self.record('fai_cells_and_directions_when_nvec_equals_eight')
        long_list = ', '.join(['1.3815800000000000'] * 257)
        long_case = self.run(nvec=257, nsteps=1, profile='DEF', parameters={'urb_h2w(:)': long_list})
        if any(r.data[long_case.field('urb_h2w')] != 1.38158 for r in long_case.before):
            raise AssertionError('A long namelist record was truncated')
        self.record('long_namelist_record', nvec=257, characters=len(long_list))

        forcing = self.work / 'runs' / 'file_inputs' / 'forcing.nml'
        series = {
            'urb_h_bld': [12. + 2*j for j in range(7)],
            'urb_h2w': [.25 + .25*j for j in range(7)],
            'urb_hcap_rd': [1740000. + 100000*j for j in range(7)],
            'urb_alb_rf_so': [.1 + .04*j for j in range(7)],
            'ahf_traffic': [5.*j for j in range(7)],
            'teb_tcool_target': [294. + j for j in range(7)],
            'teb_cap_sys_rat': [60. + 10.*j for j in range(7)],
            'teb_m_sys_rat': [.004 + .001*j for j in range(7)],
            'teb_fr_panel': [.03*j for j in range(7)],
            'teb_rd_irrig_start_m': [1. + j for j in range(7)],
            'teb_rd_irrig_end_m': [12. - j for j in range(7)],
            'teb_rd_irrig_start_h': [4. + .25*j for j in range(7)],
            'teb_rd_irrig_end_h': [7. + .25*j for j in range(7)],
            'teb_rd_irrig_sum': [.25*j for j in range(7)],
            'urb_z0_rd': [.03 + .01*j for j in range(7)],
            'urb_z0_rf': [.25 - .02*j for j in range(7)],
            'urb_z0_snow': [.001 + .0005*j for j in range(7)],
            'urb_z0_gdn': [.05 + .02*j for j in range(7)],
            'urb_z0_grf': [.01 + .005*j for j in range(7)],
            'urb_alb_gdn': [.1 + .02*j for j in range(7)],
            'urb_emis_gdn': [.98 - .01*j for j in range(7)],
            'urb_alb_grf': [.2 - .01*j for j in range(7)],
            'urb_emis_rf': [.9 + .01*j for j in range(7)],
            'urb_emis_grf': [.9 + .01*j for j in range(7)],
        }
        common = dict(teb_ctype_bem="'BEM'", teb_ctype_wind="'WANG'",
                      teb_ti_bld_init=None, teb_qi_bld_init=None,
                      proxy_phu_gdn='.63', proxy_phu_grf='.81',
                      teb_lsolar_panel='T', teb_lroad_irrig='T',
                      teb_fai=fai)
        # Mix host sources and overrides independently, including after permutation.
        vegetation = [f'urb_{prop}_{s}' for s in ('gdn', 'grf') for prop in ('z0', 'alb', 'emis')]
        for index, key in enumerate(vegetation):
            series[key][index] = -1.
        common.update(teb_ctype_z0_o_z0h_gdn="'EXT'", teb_ctype_z0_o_z0h_grf='-1')
        parameters = dict(common, **{name + '(:)': ', '.join(map(repr, values))
                                    for name, values in series.items()})
        cfg = dict(nvec=7, nblocks=2, nsteps=0, profile='COMBINED_EXT',
                   forcing_source='FILE', forcing_nml=forcing.as_posix(), model_log=True,
                   parameters=parameters)
        block = self.run(**cfg)
        refs = {}
        for cell in range(1, 8):
            point_params = dict(common, **{name: repr(values[cell-1]) for name, values in series.items()})
            refs[cell] = self.run(**dict(cfg, nvec=1, source_nvec=7, sample_column=cell,
                                        parameters=point_params))
        self.comparisons += compare_reference(block, refs)
        for cell, ref in refs.items():
            for b in (1, 2):
                for kind in ('output', 'emu', 'runoff'):
                    name = f'TEB_{kind}_b{b}_c{cell}.csv'
                    if (block.directory/name).read_bytes() != (ref.directory/name).read_bytes():
                        raise AssertionError(f'Per-cell CSV differs from an independent process: {name}')
        for step in range(block.first, block.last + 1):
            records = [r for r in block.before if r.meta[0] == step]
            first = records[0]
            for record in records[1:]:
                for name in ('t', 'qv', 'u', 'v', 'ps', 'xrain', 'xsnow', 'lwd_s', 'swdir_s', 'swdifd_s'):
                    index = block.field(name)
                    if record.data[index] != first.data[index]:
                        raise AssertionError(f'Common forcing differs across cells: {name}')
        for record in block.before:
            for direction in range(1, 9):
                expected = float(common['teb_fai'].split(',')[direction-1])
                if record.data[block.field(f'teb_fai[{direction}]')] != expected:
                    raise AssertionError('FAI profile was not broadcast across the block')
        flow = block.field('teb_m_sys_rat')
        for record in block.after:
            cell = record.meta[2]
            if record.data[flow] != series['teb_m_sys_rat'][cell-1]:
                raise AssertionError(f'Rated HVAC flow changed for cell {cell}')
        self.record('heterogeneous_namelist_and_all_csv', nvec=7, nblocks=2,
                    independent_processes=7, varied_parameters=len(series))

        permuted_cfg = dict(cfg, permute_step=6)
        permuted = self.run(**permuted_cfg)
        self.comparisons += compare_reference(permuted, refs)
        for name in block.directory.glob('TEB_*.csv'):
            if name.read_bytes() != (permuted.directory/name.name).read_bytes():
                raise AssertionError(f'CSV identity changed after a storage permutation: {name.name}')
        self.record('stable_csv_cell_ids_after_permutation', nvec=7, nblocks=2)

        checkpoint = self.work / 'checks' / 'output_checkpoint.bin'
        first = self.run(**dict(permuted_cfg, stop_after=17, checkpoint_file=checkpoint.as_posix()))
        resumed = self.run(**dict(permuted_cfg, restart_file=checkpoint.as_posix()))
        self.comparisons += compare_reference(first, refs) + compare_reference(resumed, refs)
        for name in block.directory.glob('TEB_*.csv'):
            whole = name.read_bytes().splitlines()
            left = (first.directory/name.name).read_bytes().splitlines()
            right = (resumed.directory/name.name).read_bytes().splitlines()
            if not whole:
                if left or right:
                    raise AssertionError('Unexpected emulator output after restart')
                continue
            if left[0] != whole[0] or right[0] != whole[0] or left + right[1:] != whole:
                raise AssertionError(f'CSV restart changed output or an interval accumulator: {name.name}')
        for run in (block, resumed):
            with (run.directory/'parameters.csv').open(newline='') as stream:
                saved = {(int(r['block']), int(r['cell']), r['parameter']): float(r['value'])
                         for r in csv.DictReader(stream, delimiter=';') if r['parameter'] in vegetation}
            expected = {(b, cell, key): series[key][cell-1] for b in (1, 2)
                        for cell in range(1, 8) for key in vegetation}
            if saved != expected:
                raise AssertionError('Vegetation source changed by cell ID')
        self.record('vegetation_sources_survive_restart', nvec=7, nblocks=2, permute_step=6)
        # The four BEM inputs follow the saved IDs. Updated indoor state and
        # capacity per building footprint belong only in the INOUT packet.
        def initial_inputs(run):
            with (run.directory / 'parameters.csv').open(encoding='utf-8', newline='') as stream:
                return {(int(r['block']), int(r['cell']), r['parameter']): float(r['value'])
                        for r in csv.DictReader(stream, delimiter=';')
                        if r['parameter'] in ('teb_ti_bld_init', 'teb_qi_bld_init',
                                              'teb_cap_sys_rat', 'teb_m_sys_rat')}

        inputs = initial_inputs(block)
        if len(inputs) != 2 * 7 * 4 or initial_inputs(resumed) != inputs:
            raise AssertionError('Restart changed original BEM inputs by cell ID')
        for row in block.before:
            step, b, cell = row.meta[:3]
            if step != block.first:
                continue
            for field, key in (('teb_ti_bld', 'teb_tcool_target'), ('teb_cap_sys_rat', 'teb_cap_sys_rat'),
                               ('teb_m_sys_rat', 'teb_m_sys_rat')):
                if row.data[block.field(field)] != series[key][cell - 1]:
                    raise AssertionError(f'Incorrect BEM cold start for {field}, block {b}, cell {cell}')
        self.record('bem_inputs_survive_restart', nvec=7, nblocks=2, permute_step=6)
        self.record('csv_restart_inside_accumulation_interval', split_after=17, cadence=6,
                    nblocks=2, permute_step=6)

        # Both entry points consume exactly the same physical namelist at nvec>1.
        entry_root = self.work / 'runs' / 'unified_entry_points'
        for tag, exe in (('ordinary', self.ordinary), ('block', self.exe)):
            directory = entry_root / tag
            directory.mkdir(parents=True)
            command([exe, '-param_nml', block.directory/'parameters.nml',
                     '-forcing_nml', forcing, '-output', directory],
                    directory, directory/'run.log', self.env, 'ENDS CORRECTLY')
        a, b = entry_root/'ordinary', entry_root/'block'
        for name in a.glob('TEB_*.csv'):
            if name.read_bytes() != (b/name.name).read_bytes():
                raise AssertionError(f'Entry points differ: {name.name}')
        self.runs += 2
        self.record('same_namelist_both_entry_points', nvec=7)

        for wind in ('DEF', 'WANG'):
            for dt in (150., 600.):
                result = self.run(nvec=2, profile='DEF', dt=dt,
                                  parameters={'teb_ctype_wind': nml_value(wind)})
                for record in result.before:
                    if record.data[result.field('dt')] != dt:
                        raise AssertionError('teboffline dt did not reach the API')
                with (result.directory / 'parameters.csv').open(newline='') as metadata:
                    names = [row['value'] for row in csv.DictReader(metadata, delimiter=';')
                             if row['parameter'] == 'teb_ctype_wind']
                if names != [wind] * (result.nvec * result.nblocks):
                    raise AssertionError('Unexpected named wind selector in parameters.csv')
                canyon = result.field('teb_wind_canyon')
                pedestrian = result.field('teb_u_can_ped')
                uniform_profile = all(record.data[canyon] == record.data[pedestrian]
                                      for record in result.after)
                if uniform_profile != (wind == 'DEF'):
                    raise AssertionError(f'Unexpected canyon and pedestrian wind relation for {wind}')
                self.record('named_wind_and_option_dt', selector=wind, dt=dt)

        cbs = self.run(nvec=3, profile='CBS',
                       parameters={'teb_cbs_hw_thresh': '0.8', 'teb_cbs_hw_width': '0.4'})
        for name, expected in (('teb_tau_hw_thresh', 0.8), ('teb_tau_hw_width', 0.4)):
            index = cbs.field(name)
            if any(record.data[index] != expected for record in cbs.before):
                raise AssertionError(f'CBS option did not reach all API columns: {name}')
        self.record('cbs_options', nvec=3, threshold=0.8, width=0.4)

        aero = self.run(nvec=2, nsteps=3, profile='CBS', model_log=True, parameters={
            'urb_z0_rd(:)': '0.12, 0.18',
            'urb_h_bld(:)': '12., 2.',  # The second cell caps road z0 at 0.1 m.
            'urb_z0_rf': '0.25',
            'teb_ctype_exch_rd': "'DELAGE'",
            'teb_ctype_z0_o_z0h_rd': "'80'",
            'teb_ctype_z0_o_z0h_rf': "'KANDA07'",
            'teb_ctype_z0_o_z0h_town': "'BRUT82'",
        })
        for cell in range(1, 3):
            path = aero.directory / f'TEB_output_b1_c{cell}.csv'
            with path.open(encoding='utf-8', newline='') as stream:
                rows = list(csv.DictReader(stream, delimiter=';'))
            if len(rows) != 3:
                raise AssertionError(f'Expected three rows of exchange diagnostics in {path}')
            for row in rows:
                for name in ('ZZ0H_ROAD_CAN', 'ZZ0H_ROAD_ATM'):
                    if float(row[name]) != (0.12 if cell == 1 else 0.1) / 80.:
                        raise AssertionError(f'Unexpected road thermal roughness in {path}: {name}={row[name]}')
        self.record('named_and_numeric_z0h_rules', nvec=2, road_paths=2, road_z0h=[0.12 / 80., 0.1 / 80.])

    @staticmethod
    def surface_rows(run, cell=1):
        with (run.directory / f'TEB_output_b1_c{cell}.csv').open(newline='') as stream:
            rows = list(csv.DictReader(stream, delimiter=';'))
        if len(rows) != run.last - run.first + 1:
            raise AssertionError(f'Missing surface diagnostics for cell {cell}: {run.directory}')
        return rows

    def disabled_surfaces(self):
        """A dormant selector must not affect the API, the other emulator or the main CSV."""
        for surface, other in (('garden', 'ROOF_EXT'), ('greenroof', 'GARDEN_EXT')):
            if surface == 'garden':
                fields = {'teb_tch_gd': 0., 'teb_tcm_gd': 0.,
                          'teb_cd_garden_atm': 1.e20, 'teb_ch_garden_atm': 1.e20}
                zero = ('PAC_GARDEN', 'PCD_GARDEN_CAN', 'PCH_GARDEN_CAN', 'H_GARDEN', 'LE_GARDEN')
                undef = ('PCDN_GARDEN_CAN', 'PRI_GARDEN_CAN', 'ZZ0H_GARDEN_CAN', 'PAC_GARDEN_ATM',
                         'PCD_GARDEN_ATM', 'PCH_GARDEN_ATM', 'PCDN_GARDEN_ATM',
                         'PRI_GARDEN_ATM', 'ZZ0H_GARDEN_ATM')
            else:
                fields = {'teb_cd_greenroof_atm': 1.e20}
                zero = ('PAC_GREENROOF', 'RN_GREENROOF', 'H_GREENROOF', 'LE_GREENROOF', 'EVAP_GREENROOF')
                undef = ('TS_GREENROOF', 'QSAT_GREENROOF', 'PHU_GREENROOF', 'PAC_GREENROOF_ATM',
                         'PCD_GREENROOF_ATM', 'PCH_GREENROOF_ATM', 'PCDN_GREENROOF_ATM',
                         'PRI_GREENROOF_ATM', 'ZZ0H_GREENROOF_ATM')
            for profile in ('DEF', other):
                cfg = dict(nvec=2, nsteps=4, profile=profile, model_log=True)
                reference = self.run(**cfg)
                for mode in ('PROXY_OLD', 'EXT', 'EXT_NEU'):
                    run = self.run(**cfg, parameters={'teb_ctype_' + surface: repr(mode)})
                    self.comparisons += compare_reference(run, dict.fromkeys(run.cells, reference))
                    # Include the inputs prepared by the emulator for the next step.
                    if (run.directory/'records.bin').read_bytes() != (reference.directory/'records.bin').read_bytes():
                        raise AssertionError(f'Disabled {surface} ({mode}) changed {profile} inputs')
                    for name, expected in fields.items():
                        index = run.field(name)
                        if any(r.data[index] != expected for r in run.after):
                            raise AssertionError(f'Disabled {surface} ({mode}) returned unexpected {name}')
                    for cell in run.cells:
                        emu = f'TEB_emu_b1_c{cell}.csv'
                        content = (run.directory / emu).read_bytes()
                        if content != (reference.directory / emu).read_bytes() or bool(content) != (profile == other):
                            raise AssertionError(f'Wrong emulator output for {surface} ({mode}) in {profile}')
                        rows = self.surface_rows(run, cell)
                        if rows != self.surface_rows(reference, cell):
                            raise AssertionError(f'Disabled {surface} ({mode}) changed the main CSV')
                        for row in rows:
                            for name in zero + undef:
                                if float(row[name]) != (0. if name in zero else 1.e20):
                                    raise AssertionError(f'Unexpected {name} for disabled {surface} ({mode})')
            self.record('disabled_' + surface, nvec=2, modes=['PROXY_OLD', 'EXT', 'EXT_NEU'], profiles=['DEF', other])

    def zero_area_surfaces(self):
        """A zero-area cell still supplies surface diagnostics in a mixed block."""
        cfg = dict(nvec=2, nsteps=4, model_log=True)
        off = self.surface_rows(self.run(**cfg))
        for surface, fraction in (('garden', 'fr_garden'), ('greenroof', 'teb_frac_gr')):
            for mode in ('PROXY_NEW', 'PROXY_OLD', 'EXT', 'EXT_NEU'):
                options = {'teb_l' + surface: 'T', 'teb_ctype_' + surface: repr(mode), fraction + '(:)': '0., .25'}
                run = self.run(**cfg, parameters=options)
                serial = self.run(**dict(cfg, model_log=False), parameters=options, layout='SERIAL')
                self.comparisons += compare_reference(run, dict.fromkeys(run.cells, serial))
                rows = self.surface_rows(run)
                if not any(0. < abs(float(r['H_' + surface.upper()])) < 1.e20 for r in rows):
                    raise AssertionError(f'No local flux at zero {fraction} for {mode}')
                for actual, expected in zip(rows, off):
                    for name in expected:
                        if surface.upper() not in name and actual[name] != expected[name]:
                            raise AssertionError(f'Zero {fraction} changed {name} for {mode}')
                if mode in ('EXT', 'EXT_NEU'):
                    with (run.directory / 'TEB_emu_b1_c1.csv').open(newline='') as stream:
                        emu = list(csv.DictReader(stream, delimiter=';'))
                    ts = 'EMU_TS' if surface == 'garden' else 'EMU_GR_TS'
                    if len(emu) != len(rows) or not all(200. < float(r[ts]) < 350. for r in emu):
                        raise AssertionError(f'Invalid emulator temperature at zero {fraction} for {mode}')
            self.record('zero_area_' + surface, nvec=2, fractions=[0., .25])

    def greenroof_inputs(self):
        """Change one external input on one warm step, with identical weather and roof temperature."""
        for profile in ('ROOF_EXT', 'ROOF_NEU'):
            cfg = dict(nvec=2, nsteps=4, profile=profile, model_log=True, dt=300.)
            ref = self.run(**cfg)
            cfg.update(scenario='SINGLE', perturb_column=2, from_step=1)
            humid = self.run(**cfg, parameter='teb_qs_gr', delta=.001)
            wet = self.run(**cfg, parameter='teb_runoff_gr', delta=.3)
            for run in (humid, wet):
                if self.surface_rows(run) != self.surface_rows(ref):
                    raise AssertionError(f'Perturbed external input leaked to the first cell in {profile}')
            base, q, r = (self.surface_rows(run, 2)[1] for run in (ref, humid, wet))
            if not (q['TS_GREENROOF'] == r['TS_GREENROOF'] == base['TS_GREENROOF']
                    and float(q['PHU_GREENROOF']) > float(base['PHU_GREENROOF']) == float(r['PHU_GREENROOF'])):
                raise AssertionError(f'Incorrect temperature or humidity input for {profile}')
            for key in ('PRI', 'PCD', 'PCH', 'PAC', 'PCDN', 'ZZ0H'):
                name = key + '_GREENROOF_ATM'
                sensitive = profile == 'ROOF_EXT' and key not in ('PCDN', 'ZZ0H')
                if sensitive:
                    responds = float(q[name]) < float(base[name]) if key == 'PRI' else float(q[name]) > float(base[name])
                else:
                    responds = q[name] == base[name]
                if r[name] != base[name] or not responds:
                    raise AssertionError(f'Wrong humidity or runoff dependence of {name} for {profile}')
            for name, fraction in (('teb_runoff_roof', .35), ('teb_runoff_town', .35 * .4)):
                field = ref.field(name)
                a, b, c = (run.by_key[1, 1, 2].data[field] for run in (ref, humid, wet))
                if a != b or not math.isclose(c - a, fraction * .3 / cfg['dt'], rel_tol=1.e-12):
                    raise AssertionError(f'Wrong {name} in {profile}')
            self.record('greenroof_inputs', profile=profile, step=1, cell=2)

    def thermal_roughness(self):
        keys = ['teb_ctype_z0_o_z0h_' + s for s in ('rd', 'rf', 'town', 'gdn', 'grf')]
        cfg = dict(nvec=2, nsteps=4, profile='COMBINED_EXT', model_log=True)
        properties = {'urb_z0_gdn': .10, 'urb_z0_grf': .01, 'urb_alb_gdn': .15, 'urb_alb_grf': .15,
                      'urb_emis_gdn': .98, 'urb_emis_grf': .98}
        for profile, garden, roof in (('DEF', False, False), ('COMBINED_EXT', True, True),
                                      ('GARDEN_NEU', True, False), ('ROOF_EXT', False, True)):
            omitted = dict.fromkeys(keys)
            if profile == 'DEF':
                omitted.update(teb_ctype_garden="'EXT'", teb_ctype_greenroof="'EXT_NEU'")
            run = self.run(**dict(cfg, profile=profile), parameters=omitted)
            with (run.directory/'parameters.csv').open(newline='') as stream:
                rows = {(int(r['cell']), r['parameter']): r['value'] for r in csv.DictReader(stream, delimiter=';')}
            for cell in (1, 2):
                if [float(rows[cell, k]) for k in keys[:3]] != [200.] * 3:
                    raise AssertionError('Incorrect dry surface defaults')
                for suffix, option, active in (('gdn', keys[3], garden), ('grf', keys[4], roof)):
                    if rows[cell, option] != ('EXT' if active else '4'):
                        raise AssertionError(f'Wrong {profile} default for {option}')
                    for key, value in properties.items():
                        if key.endswith(suffix) and float(rows[cell, key]) != (-1. if active else value):
                            raise AssertionError(f'Wrong {profile} default for {key}')
        self.record('thermal_roughness_defaults', nvec=2, profiles=4)

        for mode in ('EXT', 'EXT_NEU'):
            surface = dict(teb_ctype_garden=repr(mode), teb_ctype_greenroof=repr(mode))
            fixed = self.run(**cfg, parameters={**surface, **{k: str(v) for k, v in properties.items()}})
            for selector in (None, "'EXT'", '-1', '-1.0', "'-1'"):
                parameters = {**surface, keys[3]: selector, keys[4]: selector}
                if selector is not None:
                    parameters.update(dict.fromkeys(properties, '-1'))
                run = self.run(**cfg, parameters=parameters)
                self.comparisons += compare_reference(run, {1: fixed, 2: fixed})
                if (run.directory/'records.bin').read_bytes() != (fixed.directory/'records.bin').read_bytes():
                    raise AssertionError(f'Nonphysical emulator inputs for {mode} {selector}')
                for name in fixed.directory.glob('TEB_*.csv'):
                    if name.read_bytes() != (run.directory/name.name).read_bytes():
                        raise AssertionError(f'External defaults disagree in {mode}: {name.name}')
            # The same ratio applies to different roughness lengths in each column.
            surface.update({'urb_z0_gdn(:)': '-1., .18', 'urb_z0_grf(:)': '.02, -1.',
                            'urb_alb_gdn(:)': '0., -1.', 'urb_emis_grf(:)': '-1., 1.'})
            values = dict(zip(keys, ('8.0e1', '90', '100.0', '1.0', '5.0')))
            numeric = self.run(**cfg, parameters={**surface, **values})
            quoted = self.run(**cfg, parameters={**surface, **{k: repr(v) for k, v in values.items()}})
            self.comparisons += compare_reference(quoted, {1: numeric, 2: numeric})
            for cell in (1, 2):
                with (numeric.directory/f'TEB_output_b1_c{cell}.csv').open(newline='') as stream:
                    rows = list(csv.DictReader(stream, delimiter=';'))
                if len(rows) != cfg['nsteps']:
                    raise AssertionError('Missing vegetation exchange diagnostics')
                for row in rows:
                    for branch in ('GARDEN_CAN', 'GARDEN_ATM', 'GREENROOF_ATM'):
                        roof = branch == 'GREENROOF_ATM'
                        z0 = ((.02, .01) if roof else (.10, .18))[cell-1]
                        if float(row['ZZ0H_' + branch]) != z0 / (5. if roof else 1.):
                            raise AssertionError(f'Wrong roughness in {mode} {branch} cell {cell}')
                        if mode == 'EXT_NEU' and not roof and row['PCD_' + branch] != row['PCH_' + branch]:
                            raise AssertionError(f'Neutral coefficients differ at unit ratio for {branch}')
            self.record('thermal_ratio_literals_and_external_data', model=mode, nvec=2)

    def surface_roughness(self):
        defaults = {'urb_z0_rd': .05, 'urb_z0_rf': .15, 'urb_z0_snow': .001}

        def check_inputs(dump, columns):
            for name in defaults:
                field = dump.field(name)
                if dump.schema[field]['intent'] != 'IN' or any(
                        r.data[field] != columns[r.meta[2]-1][name] for r in dump.records):
                    raise AssertionError(f'Incorrect nominal roughness in API dump: {name}')
            with (dump.directory / 'parameters.csv').open(encoding='utf-8', newline='') as stream:
                actual = {(int(row['block']), int(row['cell']), row['parameter']): float(row['value'])
                          for row in csv.DictReader(stream, delimiter=';') if row['parameter'] in defaults}
            expected = {(b, cell, key): value for b in range(1, dump.nblocks + 1)
                        for cell, lengths in enumerate(columns, 1) for key, value in lengths.items()}
            if actual != expected:
                raise AssertionError('Incorrect surface roughness in parameters.csv')

        cfg = dict(nvec=3, nblocks=2, profile='SNOW', nsteps=12, permute_step=4)
        implicit = self.run(**cfg, parameters=dict.fromkeys(defaults))
        explicit = self.run(**cfg)
        check_inputs(implicit, [defaults] * cfg['nvec'])
        self.comparisons += compare_reference(implicit, dict.fromkeys(implicit.cells, explicit))
        for key, value, fields in (
                ('urb_z0_rd', .12, ('teb_shfl',)), ('urb_z0_rf', .27, ('teb_shfl_rf',)),
                ('urb_z0_snow', .004, ('teb_tsnow_road', 'teb_tsnow_roof'))):
            changed = self.run(**cfg, parameters={key: repr(value)})
            check_inputs(changed, [{**defaults, key: value}] * cfg['nvec'])
            for name in fields:
                field = changed.field(name)
                if not any(a.data[field] != b.data[field] for a, b in zip(changed.after, explicit.after)):
                    raise AssertionError(f'{name} did not respond to {key}')
        self.record('surface_roughness', defaults=defaults, snow_surfaces=2)

        columns = [
            dict(urb_z0_rd=.03, urb_z0_rf=.20, urb_z0_snow=.003),
            dict(urb_z0_rd=.05, urb_z0_rf=.12, urb_z0_snow=.001),
            dict(urb_z0_rd=.08, urb_z0_rf=.25, urb_z0_snow=.002),
        ]
        params = {key + '(:)': ', '.join(repr(column[key]) for column in columns) for key in defaults}
        refs = {i: self.run(nblocks=cfg['nblocks'], profile=cfg['profile'], nsteps=cfg['nsteps'],
                            parameters={key: repr(value) for key, value in column.items()})
                for i, column in enumerate(columns, 1)}
        for stride in (0, 2):
            mixed = self.run(**cfg, parameters=params, mask_stride=stride)
            check_inputs(mixed, columns)
            self.comparisons += compare_reference(mixed, refs) + inactive_preserved(mixed)
        self.record('surface_roughness_lists', **cfg, mask_strides=[0, 2])

    def layers(self):
        def profiles(nr, nd, nw):
            values = {}
            for suffix, count, option in (('rf', nr, 'roof'), ('rd', nd, 'road'), ('wl', nw, 'wall')):
                values['teb_n' + option + '_layer'] = str(count)
                depths = [.01 * (k + 1) for k in range(count)]
                values['urb_d_' + suffix] = ', '.join(map(repr, depths))
            return values

        defaults = dict(urb_d_rf='.001,.098,.132,.098,.001',
                        urb_d_rd='.001,.045296296,.092592593,.27777778,.83333333',
                        urb_d_wl='.001,.098,.132,.098,.001')
        default = self.run(nvec=7, profile='BEM')
        explicit = self.run(nvec=7, profile='BEM', parameters=defaults)
        self.comparisons += compare_reference(explicit, dict.fromkeys(range(1, 8), default))
        self.record('default_layer_profiles', layers=[5, 5, 5])

        for counts in ((1, 1, 1), (2, 3, 4), (3, 7, 2), (7, 4, 6)):
            params = profiles(*counts)
            scalar = self.run(profile='BEM', parameters=params)
            block = self.run(nvec=7, profile='BEM', parameters=params)
            serial = self.run(nvec=7, profile='BEM', layout='SERIAL', parameters=params)
            self.comparisons += compare_reference(block, dict.fromkeys(range(1, 8), scalar))
            self.comparisons += compare_reference(serial, dict.fromkeys(range(1, 8), scalar))
            expected = 201 + 2*counts[0] + 3*counts[1] + 3*counts[2]
            if len(block.schema) != expected:
                raise AssertionError('The diagnostic schema truncated material layers')
            for suffix, count in zip(('rf', 'rd', 'wl'), counts):
                for k in range(count):
                    field = block.field(f'urb_d_{suffix}[{k+1}]')
                    if any(row.data[field] != .01*(k+1) for row in block.after):
                        raise AssertionError('Shared layer depths differ between cells')
            self.record('variable_layer_counts', layers=counts, nvec=7)

        # Explicit cell lists broadcast within each cell, independently
        # of the layer count and the common vertical depth profile.
        params = profiles(3, 7, 2)
        material = {name: [base + k*step for k in range(7)]
                    for name, base, step in (
                        ('urb_hcap_rf', 1.1e6, 1.e5), ('urb_hcon_rf', .7, .1),
                        ('urb_hcap_rd', 1.2e6, 1.e5), ('urb_hcon_rd', .8, .1),
                        ('urb_hcap_wl', 1.3e6, 1.e5), ('urb_hcon_wl', .9, .1))}
        listed = dict(params, **{name + '(:)': ', '.join(map(repr, values))
                                for name, values in material.items()})
        block = self.run(nvec=7, profile='BEM', parameters=listed)
        refs = {k+1: self.run(profile='BEM', parameters=dict(
                    params, **{name: repr(values[k]) for name, values in material.items()}))
                for k in range(7)}
        self.comparisons += compare_reference(block, refs)
        serial = self.run(nvec=7, profile='BEM', layout='SERIAL', parameters=listed)
        self.comparisons += compare_reference(serial, refs)
        for controls in (dict(mask_stride=3), dict(permute_step=6)):
            result = self.run(nvec=7, profile='BEM', parameters=listed, **controls)
            self.comparisons += compare_reference(result, refs)
            self.comparisons += inactive_preserved(result)
        self.record('layer_material_lists', layers=[3, 7, 2], nvec=7,
                    separate_processes=True, masks=True, permutation=True)

        for profile in ('DEF', 'SNOW'):
            scalar = self.run(profile=profile, parameters=params)
            block = self.run(nvec=7, profile=profile, parameters=params)
            self.comparisons += compare_reference(block, dict.fromkeys(range(1, 8), scalar))
            self.record('layer_physics_mode', profile=profile, layers=[3, 7, 2])

        base = self.run(profile='BEM')
        for suffix, field in (('rf', 'teb_troof[1]'), ('rd', 'teb_troad[1]'), ('wl', 'teb_twalla[1]')):
            changed = dict(defaults)
            changed['urb_d_' + suffix] = '.004,.15,.25,.15,.004'
            result = self.run(profile='BEM', parameters=changed)
            effect = max(abs(a.data[result.field(field)]-b.data[base.field(field)])
                         for a, b in zip(result.after, base.after))
            if effect <= 1.e-6:
                raise AssertionError('Layer depths have no material effect: ' + suffix)
            self.record('layer_depth_sensitivity', surface=suffix, field=field, max_abs=effect)

        cfg = dict(nvec=7, nblocks=2, profile='COMBINED_EXT', parameters=params,
                   permute_step=6, mask_stride=3)
        full = self.run(**cfg)
        checkpoint = self.work / 'checks' / 'layer_checkpoint.bin'
        first = self.run(**cfg, stop_after=24, checkpoint_file=str(checkpoint))
        resumed = self.run(**cfg, restart_file=str(checkpoint))
        for part in (first, resumed):
            self.comparisons += compare_reference(part, dict.fromkeys(range(1, 8), full))
            self.comparisons += inactive_preserved(part)
        self.record('layer_restart', layers=[3, 7, 2], nvec=7, nblocks=2)

    def material_profiles(self):
        sizes = {'rf': 5, 'rd': 5, 'wl': 2}
        common = {
            'urb_d_rf': (.001, .098, .132, .098, .001),
            'urb_hcap_rf': (1580000, 1700000, 1300000, 1127845.62, 52030),
            'urb_hcon_rf': (1.15, 1.15, 1.15, .095454545, .03),
            'urb_hcap_rd': (1740000,),
            'urb_hcap_wl': (1580000, 1127845.6),
            'urb_hcon_wl': (1.15, .095454545),
        }
        # Cells 1 and 2 differ only in the deep roof conductivity.
        by_cell = (.72, .72, .92, 1.02, 1.12)
        depths = (.06, .06, .08, .09, .10)
        wall = {('urb_d_wl', i): (.1, d) for i, d in enumerate((.2, .2, .23, .24, .25), 1)}
        overrides = {
            **wall,  # Nondefault layer count with no base: cover all cells.
            ('urb_d_rf', 4): (.04,),
            ('urb_d_rd', 5): (.001, .045, .09, .27, .83),
            ('urb_hcon_rf', 2): (1.15, 1.15, 1.15, .20, .06),
            ('urb_hcon_rd', 3): (.82, .82, 1.976584, .5915493, .4),
            ('urb_hcap_rd', 4): (2100000,),
        }
        geometry = {'teb_nwall_layer': '2'}

        def values(profile):
            return ', '.join(map(str, profile))

        params = dict(geometry)
        # Individual assignments precede the common ones to exercise precedence.
        params.update({f'{name}({i}, :)': values(profile) for (name, i), profile in overrides.items()})
        params.update({name: values(profile) for name, profile in common.items()})
        params['urb_hcon_rd(:)'] = values(by_cell)
        params['urb_d_rd(:)'] = values(depths)
        cfg = dict(nvec=5, nsteps=10, profile='BEM', parameters=params)
        block = self.run(**cfg)

        expected = {}
        refs = {}
        log = (block.directory / 'run.log').read_text(encoding='utf-8')
        for warning in ('urb_hcap_rf is a common profile', 'urb_hcon_rd(:) is a cell list'):
            if log.count(warning) != 1:
                raise AssertionError(f'Missing or repeated warning for nvec=5: {warning}')
        for i, conductivity in enumerate(by_cell, start=1):
            profiles = dict(common, urb_hcon_rd=(conductivity,), urb_d_rd=(depths[i-1],))
            profiles.update({name: row for (name, cell), row in overrides.items() if cell == i})
            scalar = dict(geometry)
            for name, row in profiles.items():
                scalar[name] = values(row)
                _, prop, surface = name.split('_')
                if len(row) == 1:
                    row *= sizes[surface]
                for layer, value in enumerate(row, start=1):
                    expected[i, surface, layer, 'depth' if prop == 'd' else prop] = value
            refs[i] = self.run(profile='BEM', nsteps=10, parameters=scalar)
        self.comparisons += compare_reference(block, refs)
        roof = block.field('teb_troof[1]')
        if all(refs[1].by_key[(step, 1, 1)].data[roof] == refs[2].by_key[(step, 1, 1)].data[roof]
               for step in range(10)):
            raise AssertionError('Changing only the deep roof layers did not affect the roof temperature')

        def check_metadata(run):
            actual = {}
            with (run.directory / 'materials.csv').open(encoding='utf-8', newline='') as stream:
                for row in csv.DictReader(stream, delimiter=';'):
                    if row['surface'] in sizes:
                        key = int(row['cell']), row['surface'], int(row['layer'])
                        for prop in ('depth', 'hcap', 'hcon'):
                            actual[(*key, prop)] = float(row[prop])
            with (run.directory / 'parameters.csv').open(encoding='utf-8', newline='') as stream:
                table = {(int(row['cell']), row['parameter']): float(row['value'])
                         for row in csv.DictReader(stream, delimiter=';') if row['parameter'].startswith('urb_d_')}
            if table != {(i, f'urb_d_{x}[{k}]'): v for (i, x, k, p), v in expected.items() if p == 'depth'}:
                raise AssertionError(f'Incorrect depth metadata: {run.directory}')
            if actual != expected:
                raise AssertionError(f'Profile metadata differs by original cell ID: {run.directory}')

        check_metadata(block)
        # An override without a base leaves the default thicknesses intact
        # in the other columns, including after reordering.
        partial = self.run(profile='BEM', nsteps=3, nvec=3, permute_step=1, parameters={'urb_d_rd(2,:)': '.07'})
        default = self.run(profile='BEM', nsteps=3)
        changed = self.run(profile='BEM', nsteps=3, parameters={'urb_d_rd': '.07,.07,.07,.07,.07'})
        self.comparisons += compare_reference(partial, {1: default, 2: changed, 3: default})
        # Cell-dependent uniform depths and equivalent layer profiles must
        # agree even for a single nondefault layer.
        point = self.run(profile='DEF', nsteps=2, parameters={'teb_nwall_layer': '1', 'urb_d_wl': '.1'})
        for form, data in (('urb_d_wl', '.1'), ('urb_d_wl(:)', '.1, .1')):
            result = self.run(profile='DEF', nvec=2, nsteps=2, parameters={'teb_nwall_layer': '1', form: data})
            self.comparisons += compare_reference(result, {1: point, 2: point})
        serial = self.run(**cfg, layout='SERIAL')
        self.comparisons += compare_reference(serial, refs)
        cfg.update(mask_stride=3, permute_step=2, scenario='SINGLE', parameter='urb_hcap_rd',
                   perturb_column=4, factor=2., from_step=4)
        full = self.run(**cfg)
        self.comparisons += inactive_preserved(full)
        for row in full.before:
            if row.meta[2] == 4 and row.meta[0] >= 4 and row.data[full.field('urb_hcap_rd')] != 4200000.:
                raise AssertionError('The test perturbation did not reach the resolved road profile')
        checkpoint = self.work / 'checks' / 'material_checkpoint.bin'
        first = self.run(**cfg, stop_after=6, checkpoint_file=str(checkpoint))
        resumed = self.run(**cfg, restart_file=str(checkpoint))
        for part in (first, resumed):
            self.comparisons += compare_reference(part, dict.fromkeys(range(1, 6), full))
            self.comparisons += inactive_preserved(part)
        for layer in range(1, sizes['rd'] + 1):
            expected[4, 'rd', layer, 'hcap'] *= 2.
        check_metadata(resumed)
        self.record('common_and_cell_material_profiles', layers=list(sizes.values()), nvec=5,
                    separate_processes=True, permutation=True, masks=True, restart=True)

    def fai_profiles(self):
        # Distinguish a scalar, eight directions and the geometric default.
        directions = (.12, .21, .34, .43, .54, .65, .76, .87)
        heights = (.5, .75, 1., 1.25)
        cfg = dict(nvec=4, nblocks=2, nsteps=8, profile='WANG')
        options = dict(teb_ctype_z0_town="'MAC1998'")
        overrides = {'teb_fai(2,:)': ','.join(map(str, directions)), 'teb_fai(4,:)': '.28'}
        common = {**options, 'urb_h2w(:)': ','.join(map(str, heights))}
        cell_values = (.17, .23, .31, .48)
        for base in ('teb_fai', 'teb_fai(:)', None):
            # Exercise both orders and the geometric fallback.
            params = dict(common)
            if base is None:
                params['teb_fai'] = None
            elif base == 'teb_fai(:)':
                params[base] = ','.join(map(str, cell_values))
            params.update(overrides)
            if base == 'teb_fai':
                params[base] = ','.join(['.37'] * 8)
            expected = {}
            refs = {}
            for cell, hw in enumerate(heights, 1):
                default = .37 if base else 2. * hw * (1. - .4) / math.pi
                if base == 'teb_fai(:)':
                    default = cell_values[cell - 1]
                values = {2: directions, 4: (.28,) * 8}.get(cell, (default,) * 8)
                expected[cell] = values
                point = dict(options, urb_h2w=str(hw), teb_fai=','.join(map(str, values)))
                refs[cell] = self.run(**dict(cfg, nvec=1, source_nvec=4, sample_column=cell,
                                             parameters=point))

            def check(run):
                self.comparisons += compare_reference(run, refs)
                fields = [run.field(f'teb_fai[{i}]') for i in range(1, 9)]
                for record in run.before:
                    if tuple(record.data[i] for i in fields) != expected[record.meta[2]]:
                        raise AssertionError(f'FAI differs at step, block, cell {record.meta[:3]}')
                with (run.directory / 'parameters.csv').open(encoding='utf-8', newline='') as stream:
                    actual = {(int(r['block']), int(r['cell']), r['parameter']): float(r['value'])
                              for r in csv.DictReader(stream, delimiter=';') if r['parameter'].startswith('teb_fai_')}
                if actual != {(b, c, f'teb_fai_{i}'): value for b in (1, 2)
                              for c, values in expected.items() for i, value in enumerate(values, 1)}:
                    raise AssertionError(f'Incorrect FAI metadata: {run.directory}')

            run_cfg = dict(cfg, parameters=params, permute_step=2)
            check(self.run(**run_cfg))
            if base != 'teb_fai':
                label = 'cells' if base else 'geometry'
                checkpoint = self.work / 'checks' / f'fai_{label}_checkpoint.bin'
                check(self.run(**run_cfg, stop_after=5, checkpoint_file=str(checkpoint)))
                check(self.run(**run_cfg, restart_file=str(checkpoint)))
        self.record('common_and_cell_fai_profiles', nvec=4, nblocks=2, permutation=True, restart=True)

    def town_length_rules(self):
        # Both selectors are independent. Compare the entire binary record
        # stream and retain the user's spelling in the offline metadata.
        def run(z0, zd):
            params = {'teb_ctype_z0_town': repr(z0), 'teb_ctype_zd_town': repr(zd),
                      'urb_h_bld(:)': '10.,15.,20.', 'teb_fai(:)': '.2,.3,.4'}
            dump = self.run(nvec=3, nblocks=2, nsteps=6, profile='WANG', parameters=params)
            with (dump.directory / 'parameters.csv').open(encoding='utf-8', newline='') as stream:
                actual = {(int(r['block']), int(r['cell']), r['parameter']): r['value'].strip()
                          for r in csv.DictReader(stream, delimiter=';')
                          if r['parameter'] in ('urb_z0_town', 'urb_zd_town')}
            expected = {(b, c, key): value for b in (1, 2) for c in (1, 2, 3)
                        for key, value in (('urb_z0_town', z0), ('urb_zd_town', zd))}
            if actual != expected:
                raise AssertionError(f'Incorrect town length metadata: {dump.directory}')
            return (dump.directory / 'records.bin').read_bytes()

        rules = {'MAC1998': ('MACDONALD1998', 'Macdonald', 'MACDONALD98', 'mac1998'),
                 'MAC1998SQ': ('MACDONALD1998SQ', 'Macdonald98sq', 'mac1998sq')}
        for name, aliases in rules.items():
            z0_reference = run(name, 'H/3')
            zd_reference = run('0.1H', name)
            for alias in aliases:
                if run(alias, 'h/3') != z0_reference or run('0.1h', alias) != zd_reference:
                    raise AssertionError(f'Different town length results for {alias} and {name}')
        if run('0.5m', '2.') != run('0.5', '2M'):
            raise AssertionError('Explicit town lengths differ with and without units')
        if run('MAC1998', 'MAC1998SQ') == run('MAC1998SQ', 'MAC1998'):
            raise AssertionError('Different Macdonald layouts did not change results')
        self.record('town_length_rules', nvec=3, nblocks=2, aliases=sum(map(len, rules.values())))

    def csv_selection(self):
        # A changing storage order must not rename or silently reroute CSVs.
        cfg = dict(nvec=4, nblocks=3, nsteps=7, profile='COMBINED_EXT', model_log=True,
                   mask_stride=3, permute_step=3, scenario='RAMP', parameter='t', delta=1.)
        streams = ('output', 'emu', 'runoff')
        active = {(b, j) for b in (1, 2, 3) for j in (1, 2, 4)}
        full = self.run(**cfg)
        reference = full.directory

        def verify(result, pairs, kinds=streams):
            expected = {f'TEB_{kind}_b{b}_c{j}.csv' for b, j in pairs for kind in kinds}
            folder = result.directory
            actual = {p.name for p in folder.glob('TEB_*.csv')}
            if expected != actual:
                raise AssertionError(f'Incorrect CSV set in {folder}: {expected ^ actual}')
            for name in expected | {'cells.csv', 'parameters.csv', 'materials.csv', 'records.bin', 'fields.csv'}:
                if (folder/name).read_bytes() != (reference/name).read_bytes():
                    raise AssertionError(f'CSV selection affected {name} in {folder}')

        verify(full, active)
        for blocks, cells, pairs in (
                (None, None, {(1, 1)}), ('2', None, {(2, 1)}), (None, '2,4', {(1, 2), (1, 4)}),
                ('2', '1,4', {(2, 1), (2, 4)}), ('1,3', '2', {(1, 2), (3, 2)}),
                ('1,2,1', '2,2,4', {(1, 2), (2, 2), (1, 4)}),
                ('-1', None, {(b, 1) for b in (1, 2, 3)}),
                (None, '-1', {(1, j) for j in (1, 2, 4)}),
                ('1,3', '-1', {(b, j) for b in (1, 3) for j in (1, 2, 4)}),
                ('-1', '1,4', {(b, j) for b in (1, 2, 3) for j in (1, 4)})):
            verify(self.run(**cfg, parameters={'teb_log_block': blocks, 'teb_log_cell': cells}), pairs)
        for switch, kind in zip(('teb_lwrite_output', 'teb_lwrite_emu', 'teb_lwrite_runoff'), streams):
            result = self.run(**cfg, parameters={'teb_log_cell': '2', switch: 'F'})
            verify(result, {(1, 2)}, set(streams) - {kind})
        masked = self.run(**dict(cfg, mask_stride=1), parameters={'teb_log_block': None})
        if list(masked.directory.glob('TEB_*.csv')) or 'default CSV target' not in (masked.directory/'run.log').read_text():
            raise AssertionError('Expected a warning and no CSV files for an inactive default target')
        directory = self.work/'runs'/'explicit_masked'
        directory.mkdir()
        write_physics(directory/'parameters.nml', cfg, {'teb_log_cell': '3'})
        write_nml(directory/'block_test.nml', 'block_test', dict(cfg, param_nml='parameters.nml'))
        with (directory/'run.log').open('w') as log:
            result = subprocess.run([self.exe, '-config', 'block_test.nml', '-output', '.'],
                                    cwd=directory, env=self.env, stdout=log, stderr=subprocess.STDOUT)
        if not result.returncode or 'inactive cell 3' not in (directory/'run.log').read_text():
            raise AssertionError('Explicit inactive CSV target accepted')
        self.runs += 1
        self.record('csv_selection', nvec=4, nblocks=3, streams=streams)

    def strict_namelists(self):
        root = self.work / 'runs' / 'invalid_namelists'
        forcing = self.work / 'runs' / 'file_inputs' / 'forcing.nml'
        cases = {
            'floor_limit': ("&tebopts teb_nfloor_layer=4 / &tebparams /", 'floor requires five layers'),
            'csv_zero': ("&tebopts teb_log_cell=0 / &tebparams /", 'positive indices'),
            'csv_negative': ("&tebopts teb_log_block=-2 / &tebparams /", 'positive indices'),
            'csv_mixed': ("&tebopts teb_log_block=-1,1 / &tebparams /", '-1 alone'),
            'csv_mixed_cells': ("&tebopts teb_log_cell=2,-1 / &tebparams /", '-1 alone'),
            'csv_string': ("&tebopts teb_log_cell='ALL' / &tebparams /", 'expected an integer'),
            'csv_index': ("&tebopts teb_log_block(:)=1 / &tebparams /", 'indexed assignments'),
            'csv_length': ("&tebopts teb_log_block=1,2 teb_log_cell=2,3,4 / &tebparams /", 'equal lengths'),
            'csv_repeat': ("&tebopts teb_log_block=1,2,1 teb_log_cell=2,3,2 / &tebparams /", 'duplicate block/cell'),
            'csv_duplicate': ("&tebopts teb_log_block=1,1 teb_log_cell=-1 / &tebparams /", 'duplicate block/cell'),
            'csv_old_name': ("&tebopts teb_log_point=1 / &tebparams /", 'unknown parameter'),
            'csv_offline': ("&teboffline teb_lwrite_output=F / &tebparams /", 'belongs in &tebopts'),
            'negative_layers': ("&tebopts teb_nroof_layer=-1 / &tebparams /", 'teb_nroof_layer'),
            'zero_layers': ("&tebopts teb_nroad_layer=0 / &tebparams /", 'teb_nroad_layer'),
            'fractional_layers': ("&tebopts teb_nwall_layer=2.5 / &tebparams /", 'teb_nwall_layer'),
            'layer_count_list': ("&teboffline nvec=3 / &tebopts teb_nroof_layer=3,3,3 / &tebparams /", 'teb_nroof_layer'),
            'missing_depths': ("&tebopts teb_nroof_layer=3 / &tebparams /", 'urb_d_rf'),
            'depth_short': ("&tebopts / &tebparams urb_d_rf=.2,.3 /", 'expected 1 or 5'),
            'depth_invalid_default': ("&tebparams urb_d_rf=1.e20 /", 'reserved XUNDEF'),
            'depth_missing_cell': ("&teboffline nvec=3 / &tebopts teb_nroad_layer=2 / "
                                   "&tebparams urb_d_rd(3,:)=.1,.2 urb_d_rd(1,:)=.1 /", 'cell=2'),
            'depth_bad_cell': ("&teboffline nvec=2 / &tebparams urb_d_rf(:)=.1,0. urb_d_rf(2,:)=.1 /", 'cell=2'),
            'depth_bad_layer': ("&tebparams urb_d_rd(1,:)=.1,.2,.3,0.,.5 /", 'layer=4, cell=1'),
            'depth_short_list': ("&teboffline nvec=3 / &tebparams urb_d_wl(:)=.2 /", 'expected exactly 3'),
            'old_override': ("&tebparams urb_hcon_rf(:,1)=.1 /", 'Use urb_hcon_rf(i,:)'),
            'old_list': ("&teboffline nvec=2 / &tebparams urb_h_bld=10.,20. /", 'require urb_h_bld(:)'),
            'ordinary_profile': ("&tebparams urb_h_bld(1,:)=10. /", 'expected (:)'),
            'scalar_utc': ("&tebparams teb_utc_hour(:)=0 /", 'scalar only'),
            'scalar_garden': ("&tebparams proxy_phu_gdn(:)=.5 /", 'scalar only'),
            'scalar_greenroof': ("&tebparams proxy_phu_grf(:)=.5 /", 'scalar only'),
            'humidity_list': ("&teboffline nvec=2 / &tebparams proxy_phu_gdn=.4,.5 /", 'expected one scalar'),
            'short_height_list': ("&teboffline nvec=2 / &tebparams urb_h_bld(:)=15. /", 'expected exactly 2'),
            'long_height_list': ("&teboffline nvec=2 / &tebparams urb_h_bld(:)=15.,16.,17. /", 'expected exactly 2'),
            'depth_per_cell': ("&teboffline nvec=3 / &tebparams urb_d_rf="+','.join(['.1']*15)+" /", 'urb_d_rf'),
            'depth_negative': ("&tebopts / &tebparams urb_d_wl=.001,.1,-.1,.1,.001 /", 'urb_d_wl'),
            'depth_zero': ("&tebopts / &tebparams urb_d_rd=.001,.1,0.,.1,.001 /", 'urb_d_rd'),
            'depth_nan': ("&tebopts / &tebparams urb_d_rf=.001,.1,NaN,.1,.001 /", 'urb_d_rf'),
            'depth_inf': ("&tebopts / &tebparams urb_d_rf=.001,.1,Infinity,.1,.001 /", 'urb_d_rf'),
            'depth_repeat': ("&tebopts / &tebparams urb_d_rf=5*.1 /", 'urb_d_rf'),
            'depth_null': ("&tebopts / &tebparams urb_d_rf=.1,.1,,.1,.1 /", 'urb_d_rf'),
            'depth_wrong_group': ("&tebopts urb_d_rf=.001,.1,.1,.1,.001 / &tebparams /", 'urb_d_rf'),
            'material_short': ("&tebparams urb_hcon_rf=.1,.2 /", 'expected 1 or 5'),
            'material_out_of_range': ("&teboffline nvec=2 / &tebparams urb_hcap_wl(3,:)=1000000. /",
                                      'material cell index out of range'),
            'material_zero_index': ("&tebparams urb_hcon_rf(0,:)=.1 /", 'positive cell index'),
            'material_duplicate_override': ("&teboffline nvec=2 / &tebparams urb_hcon_rf(2,:)=.1 urb_hcon_rf(02,:)=.2 /",
                                            'duplicate parameter'),
            'material_duplicate_common': ("&tebparams urb_hcap_rf(:)=1000000. urb_hcap_rf(:)=2000000. /",
                                          'duplicate parameter'),
            'material_conflict': ("&tebparams urb_hcon_rd=.2 urb_hcon_rd(:)=.1 /", 'cannot combine'),
            'material_zero': ("&tebparams urb_hcap_wl(1,:)=0. /", 'finite positive material'),
            'material_negative': ("&tebparams urb_hcon_rf(:)=-2. /", 'finite positive material'),
            'material_nan': ("&tebparams urb_hcon_rf(:)=NaN /", 'finite positive material'),
            'material_inf': ("&tebparams urb_hcon_rf(:)=Inf /", 'finite positive material'),
            'material_wrong_group': ("&tebopts urb_hcon_rf(:)=.1 / &tebparams /", 'indexed assignments'),
            'count_wrong_group': ("&tebopts / &tebparams teb_nroof_layer=5 /", 'teb_nroof_layer'),
            'short_list': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=10.,20. /", 'urb_h_bld'),
            'long_list': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=10.,20.,30.,40. /", 'urb_h_bld'),
            'repeat': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=3*10. /", 'urb_h_bld'),
            'null': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=10.,,30. /", 'urb_h_bld'),
            'leading_null': ("&teboffline nvec=3 / &tebparams urb_h_bld=,10. /", 'urb_h_bld'),
            'indexed': ("&teboffline nvec=3 / &tebparams urb_h_bld(1)=10. /", 'urb_h_bld'),
            'duplicate': ("&teboffline nvec=3 / &tebparams urb_h_bld=10.,urb_h_bld=20. /", 'urb_h_bld'),
            'logical_array': ("&teboffline nvec=3 / &tebopts teb_lgarden=T,F,T / &tebparams /", 'teb_lgarden'),
            'selector_array': ("&teboffline nvec=3 / &tebopts teb_ctype_bem='DEF','BEM','DEF' / &tebparams /", 'teb_ctype_bem'),
            'scalar_array': ("&teboffline nvec=3,dt=300.,300.,300. / &tebparams /", 'dt'),
            'fai_short': ("&teboffline nvec=3 / &tebparams teb_fai=.1,.2 /", 'expected 1 or 8'),
            'fai_legacy': ("&teboffline nvec=3 / &tebparams teb_fai(:)=.1,.2,.3,.4,.5,.6,.7,.8 /",
                           'Use teb_fai ='),
            'fai_zero_in_list': ("&teboffline nvec=3 / &tebparams teb_fai(:)=.1,0.,.3 teb_fai(2,:)=.2 /", 'cell=2'),
            'fai_duplicate_base': ("&tebparams teb_fai=.2 teb_fai(:)=.3 /", 'cannot combine'),
            'fai_duplicate_common': ("&tebparams teb_fai(:)=.2 teb_fai(:)=.3 /", 'duplicate parameter'),
            'fai_duplicate_cell': ("&tebparams teb_fai(1,:)=.1 teb_fai(01,:)=.2 /", 'duplicate parameter'),
            'fai_invalid_index': ("&tebparams teb_fai(0,:)=.5 /", 'positive cell index'),
            'fai_out_of_range': ("&teboffline nvec=2 / &tebparams teb_fai(3,:)=.1 /", 'FAI cell index out of range'),
            'fai_partial': ("&tebparams teb_fai(1)=.1 /", 'expected (:)'),
            'fai_bad_count': ("&tebparams teb_fai(1,:)=.1,.2 /", 'expected 1 or 8'),
            'fai_bad_cell': ("&teboffline nvec=2 / &tebparams teb_fai(2,:)=.1,.2,Inf,.4,.5,.6,.7,.8 /",
                             'direction=3, cell=2'),
            'fai_bad_base': ("&tebparams teb_fai(1,:)=.4 teb_fai(:)=-.2 /", 'finite positive FAI'),
            'fai_zero_common': ("&tebparams teb_fai=.1,.2,.3,.4,.5,.6,.7,0. /", 'direction=8'),
            'fai_zero_cell': ("&teboffline nvec=2 / &tebparams teb_fai=.3 teb_fai(2,:)=0. /",
                              'direction=1, cell=2'),
            'fai_flattened': ("&teboffline nvec=3 / &tebparams teb_fai="+','.join(['.5']*24)+" /", 'teb_fai'),
            'wrong_group': ("&teboffline nvec=3 / &tebparams teb_lgarden=T /", 'teb_lgarden'),
            'removed_tebparam': ("&tebparam dt=300. /",
                                 '&tebparam is no longer supported. Use &tebopts and &tebparams.'),
            'mixed_formats': ("&teboffline nvec=3 / &tebparams / &TEBPARAM dt=300. /",
                              '&tebparam is no longer supported. Use &tebopts and &tebparams.'),
            'invalid_nvec': ("&teboffline nvec=0 / &tebparams /", 'nvec'),
            'real_nvec': ("&teboffline nvec=3.0 / &tebparams /", 'integer'),
            'missing_slash': ("&teboffline nvec=3 / &tebparams urb_h_bld=10.", 'terminating slash'),
            'missing_maps': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=10.,-1.,20. /",
                             'TEB_INTERFACE: urb_h_bld: -1 requests a map but TMAPS was not supplied (block=1, cell=2)'),
            'partial_layer_map': ("&tebparams urb_hcon_rd=2.,2.,-1.,2.,2. /", 'complete profile'),
            'partial_fai_map': ("&tebparams teb_fai=1.,1.,1.,1.,1.,1.,1.,-1. /", 'complete profile'),
            'bad_geometry': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=10.,-2.,20. /", 'geometry'),
            'nonfinite': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=10.,NaN,20. /", 'non-finite'),
            'long_selector': ("&teboffline nvec=3 / &tebopts teb_ctype_bem='BEM_extra' / &tebparams /", 'length'),
            'invalid_thermal_ratio': (
                "&tebopts teb_ctype_z0_o_z0h_gdn=1.e30 / &tebparams /", 'below XUNDEF'),
            'removed_garden_ratio_list': (
                "&teboffline nvec=2 / &tebopts teb_lgarden=T,teb_ctype_garden='EXT' / "
                "&tebparams urb_z0_o_z0h_gdn(:)=1.,4. /", 'use &tebopts teb_ctype_z0_o_z0h_gdn'),
            'removed_roof_ratio_list': (
                "&teboffline nvec=2 / &tebopts teb_lgreenroof=T,teb_ctype_greenroof='EXT_NEU' / "
                "&tebparams urb_z0_o_z0h_grf(:)=3.,4. /", 'use &tebopts teb_ctype_z0_o_z0h_grf'),
            'external_disabled': (
                "&tebopts teb_lgreenroof=F,teb_ctype_greenroof='EXT',teb_ctype_z0_o_z0h_grf='EXT' / "
                "&tebparams /", 'enabled EXT or EXT_NEU'),
            'external_proxy': (
                "&tebopts teb_lgarden=T,teb_ctype_garden='PROXY_NEW',teb_ctype_z0_o_z0h_gdn=-1 / "
                "&tebparams /", 'enabled EXT or EXT_NEU'),
            'external_road': ("&tebopts teb_ctype_z0_o_z0h_rd='EXT' / &tebparams /", 'KANDA07 or BRUT82'),
            'external_roof': ("&tebopts teb_ctype_z0_o_z0h_rf=-1 / &tebparams /", 'KANDA07 or BRUT82'),
            'garden_legacy_ratio': ("&tebopts / &tebparams urb_z0_o_z0h_gdn=4. /",
                                    'use &tebopts teb_ctype_z0_o_z0h_gdn'),
            'greenroof_conflict': ("&tebopts teb_ctype_z0_o_z0h_grf=3 / &tebparams urb_z0_o_z0h_grf=4. /",
                                   'use &tebopts teb_ctype_z0_o_z0h_grf'),
            'vegetation_named_rule': ("&tebopts teb_ctype_z0_o_z0h_gdn='KANDA07' / &tebparams /",
                                      'teb_ctype_z0_o_z0h_gdn'),
            'vegetation_rule_list': ("&teboffline nvec=2 / &tebopts teb_ctype_z0_o_z0h_grf=4.,5. / &tebparams /",
                                     'teb_ctype_z0_o_z0h_grf'),
            'nonfinite_rule': ("&tebopts teb_ctype_z0_o_z0h_town='NaN' / &tebparams /", 'finite ratio'),
            'bad_ratio_scalar': ("&tebopts teb_ctype_z0_o_z0h_rf=0.5 / &tebparams /", 'finite ratio'),
            'ratio_expression': ("&tebopts teb_ctype_z0_o_z0h_gdn='2+3' / &tebparams /", 'finite ratio'),
            'overlong_ratio': ("&tebopts teb_ctype_z0_o_z0h_grf=4.0000000000000001 / &tebparams /", 'length'),
            'invalid_road_z0h_rule': ("&tebopts teb_ctype_z0_o_z0h_rd='200 300' / &tebparams /",
                                     'expected a finite ratio >= 1, KANDA07 or BRUT82'),
            'roof_z0h_rule_list': ("&teboffline nvec=2 / &tebopts teb_ctype_z0_o_z0h_rf='200','BRUT82' / &tebparams /",
                                   'teb_ctype_z0_o_z0h_rf'),
            'deprecated_road_exchange': (
                "&tebopts teb_ctype_exch_road='MASC95' / &tebparams /",
                'teb_ctype_exch_road is deprecated. Use teb_ctype_exch_rd in &tebopts.'),
            'deprecated_roof_exchange_with_replacement': (
                "&tebopts teb_ctype_exch_rf='MASC95',teb_ctype_exch_roof='DELAGE' / &tebparams /",
                'teb_ctype_exch_roof is deprecated. Use teb_ctype_exch_rf in &tebopts.'),
        }
        cases.update({
            'deprecated_cbs_threshold': (
                "&tebopts teb_cbs_hw_thresh=0.5 / &tebparams teb_tau_hw_thresh=0.5 /",
                'teb_tau_hw_thresh is deprecated. Use teb_cbs_hw_thresh in &tebopts.'),
            'deprecated_cbs_width': ("&tebopts teb_tau_hw_width=0.25 / &tebparams /",
                                     'teb_tau_hw_width is deprecated. Use teb_cbs_hw_width in &tebopts.'),
            'cbs_wrong_group': ("&tebopts / &tebparams teb_cbs_hw_thresh=0.5 /",
                                'teb_cbs_hw_thresh belongs in &tebopts.'),
            'cbs_width_list': ("&teboffline nvec=2 / &tebopts teb_cbs_hw_width=0.25,0.30 / &tebparams /",
                               'teb_cbs_hw_width'),
            'dt_in_parameters': ("&tebopts / &tebparams dt=300. /", 'dt'),
            'numeric_wind_zero': ("&tebopts teb_ctype_wind=0 / &tebparams /", 'DEF or WANG'),
            'numeric_wind_one': ("&tebopts teb_ctype_wind=1 / &tebparams /", 'DEF or WANG'),
            'unknown_wind': ("&tebopts teb_ctype_wind='OTHER' / &tebparams /", 'length'),
            'unknown_wind_short': ("&tebopts teb_ctype_wind='BAD' / &tebparams /", 'DEF or WANG'),
            'wind_list': ("&teboffline nvec=2 / &tebopts teb_ctype_wind='DEF','WANG' / &tebparams /", 'teb_ctype_wind'),
            'zero_dt': ("&teboffline dt=0. / &tebparams /", 'dt'),
            'town_bad_layout': ("&tebopts teb_ctype_z0_town='MAC1998X' / &tebparams /", 'MAC1998 or MAC1998SQ'),
            'town_zero_divisor': ("&tebopts teb_ctype_zd_town='H/0' / &tebparams /", 'teb_ctype_zd_town'),
            'bad_option_prefix': ("&tebopts teb_snow_check=typo / &tebparams /", 'expected a logical value'),
            'bad_layer_count': ("&tebopts teb_nroad_layer=5. / &tebparams /", 'expected an integer'),
            'bad_cbs_literal': ("&tebopts teb_cbs_hw_width=2+3 / &tebparams /", 'expected a real number'),
            'bad_cbs_underflow': ("&tebopts teb_cbs_hw_width=1e-9999 / &tebparams /", 'underflows to zero'),
            'bad_ratio_literal': ("&tebopts teb_ctype_z0_o_z0h_grf='2+3' / &tebparams /", 'finite ratio'),
            'bad_cell_literal': ("&teboffline nvec=3 / &tebparams urb_h_bld(:)=10.,2+1,30. /", 'input=2+1, cell=2'),
            'bad_fai_literal': ("&teboffline nvec=2 / &tebparams teb_fai(2,:)=.1,.2,3-1,.4,.5,.6,.7,.8 /",
                                'input=3-1, direction=3, cell=2'),
            'bad_cell_layer': ("&teboffline nvec=2 / &tebparams urb_hcap_rd(2,:)=10 10 2+3 10 10 /",
                               'input=2+3, layer=3, cell=2'),
            'bad_continuation': ("&teboffline nvec=3 /\n&tebparams urb_z0_rf(:)=.1, ! more\n ! next cell\n 2-1,.3 /",
                                 'params.nml:4: &tebparams urb_z0_rf:'),
            'bad_base_overridden': ("&tebparams urb_hcon_rd=2+3 urb_hcon_rd(1,:)=1.0 /", 'expected a real number'),
            'bad_option_real': ("&tebopts teb_cbs_hw_width='wide' / &tebparams /", 'expected a real number'),
            'bad_option_logical': ("&tebopts teb_snow_check=abc / &tebparams /", 'expected a logical value'),
            'deprecated_z0_town': ("&tebparams urb_z0_town='0.1H' /", 'urb_z0_town is deprecated'),
            'z0_town_list': ("&tebopts teb_ctype_z0_town='0.1H','0.5' / &tebparams /", 'expected exactly 1'),
            'deprecated_zd_town': ("&tebopts teb_ctype_zd_town='H/3' / &tebparams urb_zd_town='H/3' /",
                                   'urb_zd_town is deprecated. Use teb_ctype_zd_town in &tebopts.'),
            'zd_town_wrong_group': ("&tebparams teb_ctype_zd_town='H/3' /",
                                    'teb_ctype_zd_town belongs in &tebopts.'),
            'zd_town_list': ("&teboffline nvec=2 / &tebopts teb_ctype_zd_town='H/3','0.4H' / &tebparams /",
                             'expected exactly 1'),
        })
        for key in ('urb_z0_rd', 'urb_z0_rf', 'urb_z0_snow'):
            cases[key + '_short'] = (f'&teboffline nvec=3 / &tebparams {key}(:)=.05,.06 /', 'expected exactly 3')
            cases[key + '_long'] = (f'&teboffline nvec=2 / &tebparams {key}(:)=.05,.06,.07 /', 'expected exactly 2')
            cases[key + '_zero'] = (f'&tebparams {key}=0. /', 'finite positive roughness')
            for suffix, bad in (('zero', '0.'), ('negative', '-.1'), ('nan', 'NaN'), ('inf', 'Inf')):
                cases[key + '_cell_' + suffix] = (f'&teboffline nvec=3 / &tebparams {key}(:)=.05,{bad},.07 /',
                                                 'cell=2')
        for suffix, model in (('gdn', 'garden'), ('grf', 'greenroof')):
            switch = f"teb_l{model}=T,teb_ctype_{model}='EXT'"
            cases['old_external_' + suffix] = (
                f"&tebopts {switch},teb_ctype_z0_o_z0h_{suffix}='EXTERNAL' / &tebparams /", "Use 'EXT'")
            for prop, bad in (('z0', '0.'), ('alb', '1.'), ('emis', '0.')):
                key = f'urb_{prop}_{suffix}'
                cases['disabled_' + key] = (
                    f"&tebopts teb_l{model}=F,teb_ctype_{model}='EXT' / &tebparams fr_garden=0.,{key}=-1 /", key)
                cases['internal_' + key] = (
                    f"&tebopts teb_l{model}=T,teb_ctype_{model}='PROXY_OLD' / &tebparams {key}=-1 /", key)
                for value in (bad, '-2.'):
                    cases['ext_' + key + value.rstrip('.')] = (
                        f'&teboffline nvec=2 / &tebopts {switch} / &tebparams {key}(:)=-1,{value} /', 'cell=2')
        for key in ('teb_itype_bem', 'teb_itype_natvent', 'teb_itype_bem_cool',
                    'teb_itype_bem_heat', 'teb_itype_wind', 'teb_type_garden', 'teb_type_greenroof'):
            cases['legacy_key_' + key] = (f"&tebopts {key}='DEF' / &tebparams /", key)
        for name, (text, expected) in cases.items():
            directory = root / name
            directory.mkdir(parents=True)
            (directory/'params.nml').write_text(text, encoding='utf-8')
            with (directory/'run.log').open('w') as log:
                result = subprocess.run([str(self.ordinary), '-param_nml', 'params.nml',
                                         '-forcing_nml', str(forcing), '-output', '.'],
                                        cwd=directory, env=self.env, stdout=log, stderr=subprocess.STDOUT)
            message = (directory/'run.log').read_text(errors='replace')
            if result.returncode == 0 or expected.lower() not in message.lower() or (directory/'completed.txt').exists():
                raise AssertionError(f'Strict namelist validation failed: {name}: {message[-800:]}')
            self.runs += 1
        self.record('strict_namelist_rejections', cases=len(cases))

    def files(self):
        case = self.work / 'runs' / 'file_inputs'
        case.mkdir(parents=True)
        shutil.copytree(ROOT / 'tests' / 'CAPITOUL' / 'input', case / 'input')
        forcing = case / 'forcing.nml'
        values = dict(forcing_path=(case / 'input').as_posix() + '/',
                      lon_teb=1.3, lat_teb=43.484, hlev_teb=28., teb_year=2004, teb_month=2, teb_day=20,
                      teb_hour=0, teb_min=0, nsteps=9, forc_step=1800.)
        write_nml(forcing, 'tebforcing', values)
        original = forcing.read_text(encoding='utf-8')
        invalid = {}
        for key in ('nsteps', 'forc_step'):
            line = f' {key}={nml_value(values[key])},\n'
            invalid['missing_' + key] = (original.replace(line, ''), f'{key}: required in &tebforcing')
        # A list of length nvec is still invalid in the shared forcing file.
        sections = original
        for key, value in values.items():
            token = nml_value(value)
            name = key + '(:)' if key in ('lon_teb', 'lat_teb', 'hlev_teb') else key
            sections = sections.replace(f' {key}=', f' {name}=')
            text = original.replace(f' {key}={token},', f' {name}={token}, {token},')
            invalid['list_' + key] = (text, f'{key}: received 2 values, expected exactly 1')
        for label, (text, expected) in invalid.items():
            out = case / label
            out.mkdir()
            (out / 'forcing.nml').write_text(text, encoding='utf-8')
            cfg = dict(nvec=2, profile='BEM', forcing_source='FILE', forcing_nml='forcing.nml', nsteps=0)
            write_physics(out / 'parameters.nml', cfg)
            write_nml(out / 'block_test.nml', 'block_test', dict(cfg, param_nml='parameters.nml'))
            with (out / 'run.log').open('w') as log:
                result = subprocess.run([self.exe, '-config', 'block_test.nml', '-output', '.'],
                                        cwd=out, env=self.env, stdout=log, stderr=subprocess.STDOUT)
            message = (out / 'run.log').read_text(errors='replace')
            if result.returncode == 0 or expected not in message or (out / 'completed.txt').exists():
                raise AssertionError(f'Invalid forcing {label} was not diagnosed: {message[-800:]}')
            self.runs += 1
        self.record('required_file_forcing_fields', cases=2)
        self.record('single_file_forcing_values', cases=len(values), nvec=2)

        section_file = case / 'sections.nml'
        section_file.write_text(sections, encoding='utf-8')
        cfg = dict(forcing_source='FILE', nsteps=0, profile='BEM', nvec=2, nblocks=2)
        bare = self.run(**cfg, forcing_nml=str(forcing))
        # The input file already contains kg/kg. Reversing a conversion to
        # kg/m3 would change the last bit at some of these CAPITOUL substeps.
        with (case / 'input' / 'Forc_QA.txt').open(encoding='ascii') as stream:
            humidity = [float(next(stream)) for _ in range(values['nsteps'])]
        cadence = int(values['forc_step'] / float(BASE_PARAMETERS['dt']))
        for rec in bare.before:
            k, j = divmod(rec.meta[0], cadence)
            expected = humidity[k] + j * ((humidity[k + 1] - humidity[k]) / cadence)
            if rec.data[bare.field('qv')] != expected:
                raise AssertionError(f'Specific humidity changed after interpolation at {rec.meta}')
        self.record('direct_specific_humidity', cadence=cadence)
        indexed = self.run(**cfg, forcing_nml=str(section_file))
        if (indexed.directory / 'records.bin').read_bytes() != (bare.directory / 'records.bin').read_bytes():
            raise AssertionError('Singleton coordinate sections changed the block results')
        self.record('file_forcing_singleton_sections', nvec=2, nblocks=2)

        for profile in ('DEF', 'BEM', 'WANG'):
            cfg = dict(forcing_source='FILE', forcing_nml=str(forcing), nsteps=0, profile=profile, model_log=True)
            scalar = self.run(**cfg)
            block = self.run(**cfg, nvec=7)
            self.comparisons += compare_reference(block, dict.fromkeys(range(1, 8), scalar))
            out = case / profile
            out.mkdir()
            # Both entry points read the same new-format physical namelist.
            shutil.copyfile(scalar.directory / 'parameters.nml', out / 'params.nml')
            (out / 'forcing.nml').write_text(forcing.read_text(encoding='utf-8').replace(
                (case / 'input').as_posix() + '/', '../input/'), encoding='utf-8')
            command([self.ordinary, '-forcing_nml', 'forcing.nml', '-param_nml', 'params.nml', '-output', '.'],
                    out, out / 'run.log', self.env, 'ENDS CORRECTLY')
            before = out / 'TEB_output_b1_c1.csv'
            after = scalar.directory / before.name
            if before.read_bytes() != after.read_bytes():
                a = list(csv.reader(before.open(), delimiter=';'))
                b = list(csv.reader(after.open(), delimiter=';'))
                if a[0] != b[0] or len(a) != len(b):
                    raise AssertionError(f'Ordinary/block CSV schema or row count mismatch: {profile}')
                for i, (ra, rb) in enumerate(zip(a[1:], b[1:])):
                    for j, (va, vb) in enumerate(zip(ra, rb)):
                        if va != vb:
                            raise AssertionError(f'Ordinary/block CSV mismatch {profile}: row={i}, '
                                                 f'column={a[0][j]}, ordinary={va}, block={vb}')
                raise AssertionError('CSV bytes differ despite identical rows')
            self.record('file_forcing_ordinary_identical', profile=profile, model_steps=48, csv_rows=8,
                        sha256=hashlib.sha256(before.read_bytes()).hexdigest())

        # With two substeps the last forcing sample is the midpoint of
        # each pair. Check the convention independently of the CSV writer.
        wind = case / 'wind'
        shutil.copytree(case / 'input', wind, ignore=shutil.ignore_patterns('Forc_WIND.txt', 'Forc_DIR.txt'))
        angles = (0, 0, 90, 90, 180, 180, 270, 270, 350, 10)
        for key, series in (('DIR', angles), ('WIND', (5.,) * len(angles))):
            (wind / f'Forc_{key}.txt').write_text(''.join(f'{x:20.5f}\n' for x in series), encoding='ascii')
        wind_nml = case / 'wind.nml'
        write_nml(wind_nml, 'tebforcing', dict(values, forcing_path=wind.as_posix() + '/',
                                               nsteps=len(angles), forc_step=600.))
        sample = self.run(forcing_source='FILE', forcing_nml=str(wind_nml), nsteps=0, dt=300., model_log=True)
        with (sample.directory / 'TEB_output_b1_c1.csv').open(encoding='utf-8') as stream:
            rows = list(csv.DictReader(stream, delimiter=';'))
        if len(rows) != len(angles) - 1:
            raise AssertionError(f'Unexpected number of wind samples: {len(rows)}')
        # Repeated directions give cardinal winds. The last pair straddles
        # north and reduces speed because the components are interpolated.
        for index, direction in ((0, 0.), (2, 90.), (4, 180.), (6, 270.), (8, 0.)):
            row = rows[index]
            speed, angle = float(row['Forc_WIND']), float(row['Forc_DIR'])
            expected = 5. * math.cos(math.radians(10.)) if index == 8 else 5.
            if (not math.isclose(speed, expected, rel_tol=1.e-12) or not 0. <= angle < 360.
                    or abs(math.remainder(angle - direction, 360.)) > 1.e-10):
                raise AssertionError(f'Wind sample {index+1}: expected {expected}, {direction}, got {speed}, {angle}')
        self.record('file_forcing_wind', cardinal=4, north_crossing=True)
        self.calm(case, values)

    def forcing_clock(self):
        """The block, its checkpoint and all CSV streams share one UTC timestamp."""
        cfg = dict(nvec=2, nsteps=6, profile='COMBINED_EXT', year=2004, month=2, day=28,
                   hour=23, minute=59, dt=20.25, model_log=True, permute_step=2)
        start = datetime(2004, 2, 28, 23, 59)
        times = [start + timedelta(seconds=(i + 1) * cfg['dt']) for i in range(cfg['nsteps'])]
        full = self.run(**cfg)
        checkpoint = self.work / 'checks' / 'clock.bin'
        self.run(**cfg, stop_after=2, checkpoint_file=str(checkpoint))
        resumed = self.run(**cfg, restart_file=str(checkpoint))
        self.comparisons += compare_reference(resumed, dict.fromkeys(full.cells, full))
        for run in (full, resumed):
            fields = [run.field('teb_' + k) for k in ('year', 'month', 'day', 'hour', 'min', 'sec', 'hour_seconds')]
            for row in run.after:
                stamp = times[row.meta[0]]
                seconds = (stamp - datetime.combine(stamp.date(), datetime.min.time())).total_seconds()
                if [row.data[k] for k in fields] != [*stamp.timetuple()[:6], seconds]:
                    raise AssertionError(f'Invalid block clock at {row.meta}')
            expected = [s.strftime('%Y-%m-%d %H:%M:%S') for s in times[run.first:run.last+1]]
            for cell in run.cells:
                for kind in ('output', 'emu', 'runoff'):
                    path = run.directory / f'TEB_{kind}_b1_c{cell}.csv'
                    with path.open(encoding='utf-8') as stream:
                        if [r['time'] for r in csv.DictReader(stream, delimiter=';')] != expected:
                            raise AssertionError(f'Incorrect UTC timestamps in {path}')

        # The day already advances within 1 us of midnight. A negative
        # remainder here would lose a whole second on the following step.
        dt = 60. - 5.e-7
        carry = self.run(year=2003, month=12, day=31, hour=23, minute=59, nsteps=2, dt=dt)
        if [r.data[carry.field('teb_hour_seconds')] for r in carry.after] != [0., dt]:
            raise AssertionError('Incorrect time after midnight carry')
        self.record('forcing_clock', leap_day=True, fractional_restart=True, midnight_carry=True)

    def road_watering(self):
        """Recover step depths from the dry, snow-free road water balance."""
        def check(run, cell, count, amount, steps, dt=300.):
            path = run.directory / f'TEB_output_b1_c{cell}.csv'
            with path.open(encoding='utf-8') as stream:
                rows = list(csv.DictReader(stream, delimiter=';'))
            if len(rows) != count:
                raise AssertionError(f'{path}: expected {count} model steps')
            storage = 0.
            depths = []
            for row in rows:
                water = float(row['WS_ROAD'])
                if not 0. <= water < 1.:
                    raise AssertionError(f'{path}: watering fixture reached the runoff threshold')
                # No rain, melt or runoff. URBAN_HYDRO uses XLVTT = 2500800 J/kg.
                depths.append(water - storage + dt * float(row['LE_ROAD_WAT']) / 2500800.)
                storage = water
            wet = [i for i, x in enumerate(depths, 1) if x > 1.e-12]
            if (wet != list(steps) or min(depths) < -1.e-12
                    or not math.isclose(math.fsum(depths), amount, abs_tol=1.e-12, rel_tol=0.)):
                raise AssertionError(f'{path}: expected {amount} mm on {steps}, got {depths}')
            return depths

        # On 19 August at Toulouse the 06:00 UTC step ends about 83 s
        # after 06:00 solar. A 72 s window straddles this same step boundary.
        cfg = dict(year=2004, month=8, day=19, lat=43.484, dt=300., model_log=True)
        day = self.run(**cfg, nvec=4, lon=1.3, hour=5, minute=30, nsteps=48, parameters={
            'teb_lroad_irrig': 'T', 'teb_rd_irrig_start_m(:)': '6,6,6,11',
            'teb_rd_irrig_end_m(:)': '8,8,8,2', 'teb_rd_irrig_start_h(:)': '6,6.01,7,6',
            'teb_rd_irrig_end_h(:)': '9,6.03,7,9', 'teb_rd_irrig_sum(:)': '1,.5,.25,1'})
        depths = check(day, 1, 48, 1., range(6, 43))
        if not (0. < depths[5] < depths[6] and 0. < depths[41] < depths[40]):
            raise AssertionError('Partial watering steps must receive only the overlapping depth')
        check(day, 2, 48, .5, [6, 7])
        check(day, 3, 48, .25, [18])
        check(day, 4, 48, 0., [])

        # Negative SUNPOS times before local midnight at a western longitude.
        night = self.run(**cfg, lon=-74., hour=4, minute=0, nsteps=24, parameters={
            'teb_lroad_irrig': 'T', 'teb_rd_irrig_start_m': '6', 'teb_rd_irrig_end_m': '8',
            'teb_rd_irrig_start_h': '23.5', 'teb_rd_irrig_end_h': '.5', 'teb_rd_irrig_sum': '.5'})
        check(night, 1, 24, .5, range(6, 19))

        # At this New Year SUNPOS jumps back by 65 s. A pulse within the
        # repeated interval belongs only to the step ending at 00:00 UTC.
        winter = self.run(year=2003, month=12, day=31, hour=23, minute=58, lon=0., lat=43.484,
                          dt=30., nsteps=8, model_log=True, parameters={
                              'teb_lroad_irrig': 'T', 'teb_rd_irrig_start_m': '11', 'teb_rd_irrig_end_m': '2',
                              'teb_rd_irrig_start_h': '23.96', 'teb_rd_irrig_end_h': '23.96', 'teb_rd_irrig_sum': '.5'})
        check(winter, 1, 8, .5, [4], dt=30.)
        self.record('road_watering', day_cells=4, night_cells=1, new_year=True, depth_tolerance_mm=1.e-12)

    def calm(self, case, values):
        """Exercise the speed floor after interpolation, including a cancellation."""
        folder = case / 'calm'
        shutil.copytree(case / 'input', folder, ignore=shutil.ignore_patterns('Forc_WIND.txt', 'Forc_DIR.txt'))
        # The repeated pairs sample each input exactly at the midpoint. The
        # last pair cancels despite both input speeds being well above 0.1.
        pairs = [(0., 0.), (.01, 45.), (.099, 90.), (.1, 0.), (.101, 90.)]
        samples = [pair for pair in pairs for _ in range(2)] + [(2., 0.), (2., 180.)]
        for key, series in zip(('WIND', 'DIR'), zip(*samples)):
            (folder / f'Forc_{key}.txt').write_text(''.join(f'{x:20.5f}\n' for x in series), encoding='ascii')
        path = case / 'calm.nml'
        write_nml(path, 'tebforcing', dict(values, forcing_path=folder.as_posix() + '/',
                                           nsteps=len(samples), forc_step=600.))
        common = dict(forcing_source='FILE', forcing_nml=str(path), nsteps=0, dt=300., model_log=True)
        fai = [j / 8 for j in range(1, 9)]
        for profile in ('DEF', 'WANG'):
            cfg = dict(common, profile=profile, parameters={'teb_fai': ','.join(map(str, fai))})
            run = self.run(**cfg)
            with (run.directory / 'TEB_output_b1_c1.csv').open(encoding='utf-8') as stream:
                rows = list(csv.DictReader(stream, delimiter=';'))
            if len(rows) != len(samples) - 1:
                raise AssertionError(f'{profile}: wrong number of calm wind samples')
            for row, (speed, angle) in zip(rows[::2], pairs + [(0., 0.)]):
                expected_dir = 1.e20 if speed < .1 else angle
                if (abs(float(row['Forc_WIND']) - speed) > 1.e-12
                        or abs(float(row['Forc_DIR']) - expected_dir) > 1.e-10):
                    raise AssertionError(f'{profile}: wrong forcing wind for {speed}, {angle}')

            # At the threshold the specified direction selects the first
            # sector. Use that same speed with uniform mean FAI as a calm reference.
            mean = self.run(**dict(cfg, parameters={'teb_fai': str(sum(fai) / 8)}))
            ref = mean.by_key[(12, 1, 1)].data
            canyon = run.field('teb_wind_canyon')
            top = run.field('teb_wind_top')
            if profile == 'WANG' and run.by_key[(12, 1, 1)].data[canyon] == ref[canyon]:
                raise AssertionError('Wang ignored the direction at exactly 0.1 m/s')
            for rec in run.after:
                u, v, uc, vc = (rec.data[run.field(name)] for name in ('u', 'v', 'teb_ucanyon', 'teb_vcanyon'))
                speed = math.sqrt(u*u + v*v)
                if speed < .1:
                    if uc != 0. or vc != 0. or rec.data[top] != ref[top] or rec.data[canyon] != ref[canyon]:
                        raise AssertionError(f'{profile}: wrong calm profile at {rec.meta}')
                elif not math.isclose(math.hypot(uc, vc), rec.data[canyon], rel_tol=1.e-12):
                    raise AssertionError(f'{profile}: missing directional transport at {rec.meta}')
                self.check_surface_humidity(run, rec, speed)
            # Interleave calm and moving air in one block and compare each
            # column against a separate process, including after permutation.
            mixed = dict(cfg, nvec=3, scenario='SINGLE', parameter='u', perturb_column=2,
                         from_step=0, delta=1., permute_step=7)
            block = self.run(**mixed)
            refs = self.refs(mixed, [2])
            self.comparisons += compare_reference(block, {1: run, 2: refs[2], 3: run})
            self.record('calm_wind', profile=profile, substeps=len(run.after), nvec=3)

    @staticmethod
    def check_surface_humidity(run, rec, speed):
        # Reconstruct the host pressure and Exner ratio from the input packet.
        # The same speed normalizes the conductance and recovers surface q.
        t, qv, ps, z, ch, le, qs = (rec.data[run.field(k)] for k in
                                   ('t', 'qv', 'ps', 'hlev_teb', 'teb_tch_town', 'teb_lhfl', 'teb_qstown_s'))
        rd, rv, g = 287.05, 6.0221367e23 * 1.380658e-23 / 18.0153e-3, 9.80665
        rho = ps / (t * rd * (1. + (rv / rd - 1.) * qv) + z * g)
        qa = qv * (ps / (ps - rho * g * z))**(rd / 1005.)
        exchange_wind = max(speed, .1, .1 * min(10., z))
        expected = qa + le / (rho * 2.5008e6 * ch * exchange_wind)
        if not math.isclose(qs, expected, rel_tol=1.e-12, abs_tol=1.e-15):
            raise AssertionError(f'Wrong surface humidity at {rec.meta}: {qs} != {expected}')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--out-root', type=Path, required=True, help='New external task directory')
    parser.add_argument('--build-root', type=Path)
    parser.add_argument('--exe', type=Path, help='Existing block executable; skips build')
    parser.add_argument('--ordinary-exe', type=Path, help='Ordinary executable for file-forcing comparison')
    parser.add_argument('--quick', action='store_true', help='Smaller 1,2,7 matrix for development')
    parser.add_argument('--skip-memory-probe', action='store_true',
                        help='Exe-only tests. Skip compiled configuration and memory checks')
    options = parser.parse_args()
    work = external(options.out_root)
    # Refuse a populated run directory so results always describe this execution.
    if (work / 'runs').exists() or (work / 'checks' / 'summary.json').exists():
        parser.error('Choose a new --out-root; existing test results are preserved')
    for name in ('logs', 'checks'):
        (work / name).mkdir(parents=True, exist_ok=True)
    env = os.environ.copy()
    env['PYTHONDONTWRITEBYTECODE'] = '1'
    if os.name == 'nt':
        env['PATH'] = 'C:/msys64/ucrt64/bin;C:/msys64/usr/bin;' + env['PATH']
    build = external(options.build_root or work / 'build')
    exe = (options.exe or build / 'bin' / 'TEB_offline_block_dev.exe').resolve()
    ordinary = (options.ordinary_exe or exe.with_name('TEB_offline_dev.exe')).resolve()
    if not options.exe:
        args = ['make', '-C', ROOT / 'src_dev', '-j4', 'offline-block', 'offline',
                'FC=gfortran', 'LD=gfortran', 'BUILD_ROOT=' + build.as_posix(), 'OTHERFLAGS=-fcheck=all']
        if os.name == 'nt':
            args += ['SHELL=C:/msys64/usr/bin/sh.exe', 'WRAP_LOCALE=1']
        command(args, work, work / 'logs' / 'build.log', env)
    if not exe.is_file() or not ordinary.is_file():
        parser.error('Both block and ordinary executables are required')
    metadata = dict(source=str(ROOT), block_executable=str(exe), ordinary_executable=str(ordinary),
                    block_sha256=hashlib.sha256(exe.read_bytes()).hexdigest(), quick=options.quick,
                    memory_instrumentation=not options.skip_memory_probe,
                    comparison='exact REAL64 equality, no numeric tolerance', started_utc=time.time())
    profile = exe.parent.parent / 'build-profile.txt'
    if profile.is_file():
        shutil.copyfile(profile, work / 'checks' / 'build-profile.txt')
        metadata['build_profile'] = str(profile)
    compiler = shutil.which('gfortran', path=env['PATH'])
    if compiler:
        metadata['compiler_version'] = subprocess.check_output(
            [compiler, '--version'], env=env, text=True, errors='replace').splitlines()[0]
    (work / 'checks' / 'metadata.json').write_text(json.dumps(metadata, indent=2) + '\n', encoding='utf-8')
    suite = Suite(work, exe, ordinary, env, options.quick)
    try:
        suite.csv_selection()
        suite.layers()
        suite.material_profiles()
        suite.fai_profiles()
        suite.town_length_rules()
        suite.surface_roughness()
        suite.disabled_surfaces()
        suite.zero_area_surfaces()
        suite.greenroof_inputs()
        suite.thermal_roughness()
        suite.uniform()
        suite.sensitivity()
        suite.memory()
        if not options.skip_memory_probe:
            suite.compiled_checks()
        suite.heterogeneous()
        suite.masks()
        suite.restart()
        suite.forcing_clock()
        suite.negative()
        suite.road_watering()
        suite.files()
        suite.unified_namelists()
        suite.strict_namelists()
    except Exception as error:
        suite.report(error)
        raise
    suite.report()
    print(f'PASS: {suite.runs} separate processes; {suite.comparisons} exact field comparisons; {work}', flush=True)


if __name__ == '__main__':
    main()
