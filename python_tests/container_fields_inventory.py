#!/usr/bin/env python
"""Inventory of the namelist / state containers of the dev tree: what each field is.

The inventory counts inherited fields once under the full physics type.
The declaring type distinguishes a column input from an internal parameter.

  * `param` - configuration and static parameters (namelist keys, geometry,
    material properties, BEM parameters).
  * `flux`  - the four anthropogenic heat flux inputs, including the two
    latent heat fluxes that default to zero.
  * `state` - prognostic state carried across sub-steps (layer temperatures,
    water and snow reservoirs, canyon air, indoor air);
  * `work`  - clock and per-step workspace (date, time step, autosize helpers,
    and the forcing of the sub-step, refilled by `TEB_FILL_FORCING`);
  * `reserved` - unused in TEB-MSU, kept as a SURFEX feature placeholder;
  * `dead`  - declared but not referenced anywhere outside the type, its `*_INIT`
    and the allocation module: SURFEX leftovers of this tree.

The category of every live field is listed in `CATEGORY` below (the contract);
the script verifies that

  * the parameter types inherit allocatable arrays and two scalar humidities,
  * column copies transfer every input exactly once, including complete profiles,
  * each parameter in these types has a writer in the preparation code
    when --enforce-param is used,
  * every declared field is either categorised or reported as `dead`, and
  * no categorised field has become `dead` (otherwise the table is stale).

`dead` fields are reported as a warning; `--strict` turns them into an error, so
the flag is the gate of the cleanup step (after the removal it passes).

Usage
-----
    python python_tests/container_fields_inventory.py
    python python_tests/container_fields_inventory.py --strict

Files written into `<out-root>` (ignored by git): `summary.md`,
`container_fields.csv`.
"""
from __future__ import annotations

import argparse
import re
import sys
from functools import lru_cache
from pathlib import Path

HERE = Path(__file__).resolve().parent
MODEL_DIR = HERE.parent

#: bookkeeping files of every type: a reference there does not count as a use
BOOKKEEPING = {'alloc_teb_struct.F90', 'dealloc_teb_struct.F90'}

#: Match assignments to the declaring type. Geometry may be derived in
#: BEM_MORPHO, but it must never overwrite an inherited column input.
OWNER_BY_TYPE = {
    'TEB_OPTIONS_t': {'teb_options_io.F90'},
    'BEM_OPTIONS_t': {'teb_options_io.F90'},
    'TEB_PARAMS_INP_t': {'modd_teb_paramsn.F90', 'teb_params_io.F90', 'teb_offline_host.F90'},
    'BEM_PARAMS_INP_t': {'modd_bem_paramsn.F90', 'teb_params_io.F90'},
    'TEB_PARAMS_t': {'teb_host.F90', 'bem_morpho.F90'},
    'BEM_PARAMS_t': {'bem_morpho.F90'},
    'TEB_PANEL_t': {'teb_host.F90'},
    'TEB_IRRIG_t': {'teb_host.F90'},
}

#: type -> (module file, code prefix); the prefix is the name of the variable
#: of the container in the code (module TEB_HOST: TOPTS, TPARAMS, ...)
TYPES = [
    ('TEB_OPTIONS_t', 'src_struct/modd_teb_optionn.F90', 'TOPTS'),
    ('TEB_t', 'src_struct/modd_tebn.F90', 'TSTATE'),
    ('TEB_PARAMS_t', 'src_struct/modd_teb_paramsn.F90', 'TPARAMS'),
    ('BEM_OPTIONS_t', 'src_struct/modd_bem_optionn.F90', 'BOPTS'),
    ('BEM_t', 'src_struct/modd_bemn.F90', 'BSTATE'),
    ('BEM_PARAMS_t', 'src_struct/modd_bem_paramsn.F90', 'BPARAMS'),
    ('TEB_PANEL_t', 'src_struct/modd_teb_paneln.F90', 'TPN'),
    ('TEB_IRRIG_t', 'src_struct/modd_teb_irrign.F90', 'TIR'),
    ('TEB_FORCING_t', 'src_struct/modd_teb_forcingn.F90', 'FORC'),
    ('TEB_EXT_SURF_t', 'src_struct/modd_teb_ext_surfn.F90', 'EXT'),
]

#: Count both the inherited host inputs and the working fields passed
#: through TPARAMS, BPARAMS or FORC to the physics.
PARENTS = {
    'TEB_PARAMS_t': 'TEB_PARAMS_INP_t',
    'BEM_PARAMS_t': 'BEM_PARAMS_INP_t',
    'TEB_FORCING_t': 'TEB_FORCING_INP_t',
}

# The two proxy humidities are shared by every cell in a block.
BLOCK_SCALARS = {'XPROXY_PHU_GDN', 'XPROXY_PHU_GRF'}

#: Classify live fields at their declaration site, including inherited inputs.
CATEGORY = {
    'TEB_OPTIONS_t': {
        'param': {
            'LCANOPY', 'LGARDEN', 'CROAD_DIR', 'CWALL_OPT',
            'CEXCH_ROAD', 'CEXCH_ROOF', 'CEXCH_CANYON', 'CTYPE_Z0_TOWN_DYNCORR',
            'CTYPE_ZD_TOWN_DYNCORR', 'TZ0H_ROAD', 'TZ0H_ROOF', 'TZ0H_TOWN',
            'TZ0H_GARDEN', 'TZ0H_GREENROOF',
            'NROOF_LAYER', 'NROAD_LAYER', 'NWALL_LAYER', 'NFLOOR_LAYER',
            'LCCH_DOE2', 'CBEM', 'LGREENROOF', 'LSOLAR_PANEL',
            'CTYPE_GARDEN', 'CTYPE_GREENROOF',
            'LCBS_SCHEME', 'XTAU_HW_THRESH', 'XTAU_HW_WIDTH',
            'CTYPE_WIND', 'LGREENROOF_EXT', 'TZ0_TOWN', 'TZD_TOWN',
            'LROAD_IRRIG', 'LSNOW_CHECK',
        },
        'reserved': {'CBLD_ATYPE', 'CTREE', 'LHYDRO'},
    },
    'TEB_t': {
        'state': {
            'XWS_ROOF', 'XWS_ROAD', 'XT_ROOF', 'XT_ROAD', 'XT_WALL_A', 'XT_WALL_B',
            'XT_CANYON', 'XQ_CANYON',
            'TSNOW_ROOF', 'TSNOW_ROAD',
        },
        'reserved': {'TSNOW_GARDEN'},
        'link': {'P'},
    },
    'TEB_PARAMS_INP_t': {
        'param': {
            'XROAD_DIR', 'XGARDEN', 'XGREENROOF', 'XBLD', 'XCAN_HW_RATIO', 'XBLD_HEIGHT',
            'XALB_ROOF', 'XEMIS_ROOF', 'XZ0_ROOF', 'XHC_ROOF', 'XTC_ROOF', 'XD_ROOF',
            'XALB_ROAD', 'XEMIS_ROAD', 'XZ0_ROAD', 'XHC_ROAD', 'XTC_ROAD', 'XD_ROAD',
            'XALB_WALL', 'XEMIS_WALL', 'XHC_WALL', 'XTC_WALL', 'XD_WALL', 'XZ0_SNOW',
            'XRESIDENTIAL', 'XDT_RES', 'XDT_OFF', 'NUTC_HOUR', 'XFAI',
            'XROUGH_DOE_ROOF', 'XROUGH_DOE_WALL',
            'XZ0_GD', 'XALB_GD', 'XEMIS_GD', 'XZ0_GR', 'XALB_GR', 'XEMIS_GR', *BLOCK_SCALARS,
            'XFRAC_PANEL', 'XRD_START_MONTH', 'XRD_END_MONTH', 'XRD_START_HOUR', 'XRD_END_HOUR',
            'XRD_24H_IRRIG',
        },
        'flux': {'XLE_TRAFFIC', 'XH_INDUSTRY', 'XLE_INDUSTRY', 'XH_TRAFFIC_MEAN'},
    },
    'TEB_PARAMS_t': {
        'param': {
            'XROAD', 'XWALL_O_HOR', 'XROAD_O_GRND', 'XGARDEN_O_GRND', 'XWALL_O_GRND',
            'XWALL_O_BLD', 'XSVF_ROAD', 'XSVF_GARDEN', 'XSVF_WALL',
            'XZ0_TOWN_NEUTRAL', 'XZD_TOWN_NEUTRAL',
        },
    },
    'BEM_OPTIONS_t': {
        'param': {'CCOOL_COIL', 'CHEAT_COIL', 'LAUTOSIZE', 'LBEM_AC', 'CNATVENT', 'LSHADE'},
    },
    'BEM_t': {
        'state': {
            'XTI_BLD', 'XT_FLOOR', 'XT_MASS', 'XQI_BLD', 'XT_WIN1', 'XT_WIN2',
            'LSHAD_DAY', 'LNATVENT_NIGHT',
        },
        'work': {
            'XAUX_MAX', 'XT_ADP', 'XCAP_SYS_RAT', 'XM_SYS_RAT',
            'XALB_WIN', 'XABS_WIN', 'XTRAN_WIN', 'XUGG_WIN',
        },
        'reserved': {'XSHADE', 'XNATVENT'},
        'link': {'P'},
    },
    'BEM_PARAMS_INP_t': {
        'param': {
            'XTCOOL_TARGET', 'XTHEAT_TARGET', 'XGR', 'XINF', 'XV_VENT', 'XCAP_SYS_HEAT', 'XCOP_RAT',
            'XTI_BLD_INIT', 'XQI_BLD_INIT', 'XCAP_SYS_RAT_INIT', 'XM_SYS_RAT_INIT',
            'XHC_FLOOR', 'XTC_FLOOR', 'XD_FLOOR',
            'XF_WASTE_CAN', 'XEFF_HEAT', 'XQIN', 'XQIN_FRAD', 'XSHGC', 'XSHGC_SH',
            'XU_WIN', 'XFLOOR_HEIGHT', 'XF_WATER_COND', 'XQIN_FLAT', 'XHR_TARGET',
        },
    },
    'BEM_PARAMS_t': {
        'param': {
            'XN_FLOOR', 'XGLAZ_O_BLD', 'XMASS_O_BLD', 'XFLOOR_HW_RATIO',
            'XF_FLOOR_MASS', 'XF_FLOOR_WALL', 'XF_FLOOR_WIN', 'XF_FLOOR_ROOF',
            'XF_WALL_FLOOR', 'XF_WALL_MASS', 'XF_WALL_WIN',
            'XF_WIN_FLOOR', 'XF_WIN_MASS', 'XF_WIN_WALL', 'XF_WIN_WIN',
            'XF_MASS_FLOOR', 'XF_MASS_WALL', 'XF_MASS_WIN',
        },
    },
    'TEB_PANEL_t': {
        'param': {'XEMIS_PANEL', 'XALB_PANEL', 'XEFF_PANEL', 'XFRAC_PANEL'},
        'state': {'XTHER_PRODC_DAY'},
    },
    'TEB_IRRIG_t': {
        'param': {
            'XRD_START_MONTH', 'XRD_END_MONTH', 'XRD_START_HOUR', 'XRD_END_HOUR', 'XRD_24H_IRRIG',
        },
        'reserved': {
            'LTEB_IRRIG', 'LPAR_GD_IRRIG', 'LPAR_GR_IRRIG',
            'XGD_START_MONTH', 'XGD_END_MONTH', 'XGD_START_HOUR', 'XGD_END_HOUR', 'XGD_24H_IRRIG',
            'XGR_START_MONTH', 'XGR_END_MONTH', 'XGR_START_HOUR', 'XGR_END_HOUR', 'XGR_24H_IRRIG',
        },
    },
    'TEB_FORCING_INP_t': {
        'work': {
            'TTIME', 'XLON', 'XLAT', 'XZREF', 'XU', 'XV', 'XTA', 'XQA', 'XPS',
            'XRHOA', 'XPA', 'XRAIN', 'XSNOW', 'XLW', 'XDIR_SW', 'XSCA_SW',
        },
    },
    'TEB_FORCING_t': {
        'work': {'XUREF', 'XZS', 'XCO2', 'XEXNS', 'XEXNA', 'XTSUN', 'XZENITH', 'XAZIM'},
    },
    'TEB_EXT_SURF_t': {
        'work': {
            # external greenroof (host -> TEB)
            'XZ0_GR', 'XZ0_O_Z0H_GR', 'XALB_GR', 'XEMIS_GR', 'XTSRAD_GR', 'XQV_GR',
            'XH_GR', 'XLE_GR', 'XEVAP_GR', 'XRUNOFF_GR',
            # external garden (host -> TEB)
            'XZ0_GD', 'XZ0_O_Z0H_GD', 'XALB_GD', 'XEMIS_GD', 'XTSRAD_GD', 'XQV_GD',
            'XH_GD', 'XLE_GD', 'XEVAP_GD', 'XRUNOFF_GD',
        },
    },
}

DECL = re.compile(r'::\s*([A-Z][A-Z0-9_]*)', re.I)


def type_fields(path: Path, typ: str) -> list:
    """Return (declaring type, field, comment) for the complete container."""
    text = path.read_text(encoding='utf-8', errors='replace')
    fields = []
    seen = set()
    owners = (PARENTS[typ], typ) if typ in PARENTS else (typ,)
    for owner in owners:
        block = re.search(
            rf'^\s*TYPE\b(?:\s*,\s*EXTENDS\s*\(\s*(\w+)\s*\))?\s*(?:::)?\s*{owner}\b'
            rf'(.*?)^\s*END\s+TYPE\s+{owner}\b', text, re.I | re.M | re.S)
        if not block:
            sys.exit(f'{owner}: type block not found in {path}')
        parent = PARENTS.get(owner, '')
        if (block[1] or '').upper() != parent.upper():
            sys.exit(f'{owner}: expected parent {parent or "none"}, found {block[1] or "none"}')
        declared = set()
        if owner != typ:
            routine = owner.removesuffix('_INP_t') + '_COPY_COLUMN'
            copy = re.search(rf'(?ims)^SUBROUTINE\s+{routine}\b(.*?)^END SUBROUTINE', source_code(text))
            if not copy:
                sys.exit(f'{owner}: missing {routine}')
            assignments = [''.join(line.upper().split()) for line in copy[1].splitlines()
                           if re.match(r'(?i)^\s*YDEST\s*%', line)]
        for line in block[2].splitlines():
            code, _, comment = line.partition('!')
            m = DECL.search(code)
            if not m:
                continue
            field = m[1].upper()
            if field in seen:
                sys.exit(f'{typ}: duplicate component {field} in {path}')
            seen.add(field)
            declared.add(field)
            if owner != typ:
                dims = re.search(r'(?i)\bDIMENSION\s*\(([^)]*)\)', code)
                if owner == 'TEB_FORCING_INP_t' and field == 'TTIME':
                    if not re.fullmatch(r'\s*TYPE\(DATE_TIME\)\s*::\s*TTIME\s*', code, re.I):
                        sys.exit(f'{owner}%{field}: expected scalar block timestamp')
                    expected = 'YDEST%TTIME=YSRC%TTIME'
                elif owner == 'TEB_PARAMS_INP_t' and field in BLOCK_SCALARS:
                    if not re.fullmatch(rf'\s*REAL\s*::\s*{field}\s*(?:=.*)?', code, re.I):
                        sys.exit(f'{owner}%{field}: expected scalar block humidity')
                    expected = f'YDEST%{field}=YSRC%{field}'
                else:
                    if not re.search(r'(?i)\bALLOCATABLE\b', code) or not dims:
                        sys.exit(f'{owner}%{field}: expected allocatable block input')
                    tail = ',:' * dims[1].count(',')
                    expected = f'YDEST%{field}(KDEST{tail})=YSRC%{field}(KSRC{tail})'
                if assignments.count(expected) != 1:
                    sys.exit(f'{routine}: expected one complete copy of {field}')
            fields.append((owner, field, comment.strip()))
        if owner != typ and len(assignments) != len(declared):
            sys.exit(f'{routine}: unexpected extra writes to the destination column')
        if typ in PARENTS:
            missing = set().union(*CATEGORY[owner].values()) - declared
            if missing:
                sys.exit(f'{owner}: missing components {", ".join(sorted(missing))}')
    return fields


def sources(tree: Path) -> dict:
    """All sources of the tree, by name (bookkeeping files are filtered later)."""
    out = {}
    for p in sorted(tree.rglob('*')):
        if p.suffix.lower() in ('.f90', '.f') and p.is_file():
            out[p.name] = p.read_text(encoding='utf-8', errors='replace')
    return out


@lru_cache(maxsize=None)
def source_code(text: str) -> str:
    """Remove comments and quoted diagnostic labels, then join continuations."""
    text = re.sub(r"""'[^'\n]*(?:''[^'\n]*)*'|"[^"\n]*(?:""[^"\n]*)*"|![^\n]*""", ' ', text)
    return re.sub(r'&\s*\n\s*&?', ' ', text)


@lru_cache(maxsize=None)
def parameter_outputs(code: str) -> set:
    """Identify the two neutral lengths written through URB_AERO_PARAMS."""
    outputs = set()
    for args in re.findall(r'\bCALL\s+URB_AERO_PARAMS\s*\((.*)\)', code, re.I):
        # Keep commas inside array sections out of the argument split.
        actuals = re.sub(r'\([^()]*\)', '', args).split(',')
        outputs.update(arg.strip().upper() for arg in actuals[-2:])
    return outputs


def scan(field: str, prefix: str, src: dict, own_module: str, parent: str = '') -> tuple:
    """(references outside the bookkeeping, files that assign to the field)."""
    # TPARAMS%XBLD and TPARAMS%TEB_PARAMS_INP_t%XBLD refer to the same field.
    component = rf'(?i:{parent}%)?' if parent else ''
    # sfc_teb imports the one-cell workspace under aliases, distinct from
    # the public input arguments and the offline block components.
    names = {'TPARAMS': '(?:TPARAMS|TCOL)', 'BPARAMS': '(?:BPARAMS|BCOL)'}
    pattern = rf'\b{names.get(prefix, prefix)}%{component}{field}\b'
    use = re.compile(pattern, re.I)
    write = re.compile(pattern + r'\s*(\([^)]*\))?\s*=(?!=)', re.I)
    refs, writers = 0, []
    for name, text in src.items():
        if name in BOOKKEEPING:
            continue
        text = source_code(text)
        if name == own_module:
            # Every inherited field has a verified column copy here.
            # Allocation, copies and defaults alone cannot keep a field live.
            if parent:
                writers.append(name)
            continue
        found = use.findall(text)
        if found:
            # Cold starts and external-surface emulation are real consumers.
            # Keep namelist, packet, metadata and API checks out of the count.
            bookkeeping = name.startswith('teb_offline_') and name not in {
                'teb_offline_driver.F90', 'teb_offline_surfaces.F90'}
            if not (parent and (bookkeeping or name in {'sfc_teb.F90', 'teb_params_io.F90'})):
                refs += len(found)
            if write.search(text) or (prefix == 'TPARAMS' and
                                      any(use.fullmatch(arg) for arg in parameter_outputs(text))):
                writers.append(name)
    return refs, writers


LEGEND = {
    'param': 'configuration or static column parameter',
    'flux': 'anthropogenic heat flux supplied or defaulted by the host',
    'state': 'prognostic state carried across sub-steps',
    'work': 'clock and per-step workspace',
    'reserved': 'unused in TEB-MSU, kept as a SURFEX feature placeholder',
    'link': 'pointer to another container (not a data field)',
    'dead': 'not referenced outside the type and its bookkeeping',
    'UNCLASSIFIED': 'MUST BE EMPTY: add the field to CATEGORY',
}


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument('--tree', default='src_dev', help='source tree (default: src_dev)')
    ap.add_argument('--out-root', default=str(HERE / 'container_fields'),
                    help='output directory (default: python_tests/container_fields)')
    ap.add_argument('--strict', action='store_true',
                    help='treat dead fields as an error (the gate of the cleanup step)')
    ap.add_argument('--enforce-param', action='store_true',
                    help='reject missing TEB/BEM parameter writers or assignments outside the owning modules')
    args = ap.parse_args()

    tree = (MODEL_DIR / args.tree).resolve()
    if not tree.is_dir():
        sys.exit(f'no such tree: {tree}')
    src = sources(tree)

    rows, dead, unclassified, stale = [], [], [], []
    violations = []
    counts = {}
    for typ, rel, prefix in TYPES:
        module = (tree / rel).resolve()
        if not module.is_file():
            sys.exit(f'{typ}: no module {module}')
        counts[typ] = {}
        for owner, field, comment in type_fields(module, typ):
            refs, writers = scan(field, prefix, src, module.name, owner if owner != typ else '')
            cat = next((c for c, names in CATEGORY[owner].items() if field in names), None)
            if refs == 0:
                if cat == 'reserved':
                    cat = 'reserved'
                else:
                    dead.append((typ, field))
                    if cat:
                        stale.append((typ, field, cat))
                    cat = 'dead'
            elif cat is None:
                unclassified.append((typ, field))
                cat = 'UNCLASSIFIED'
            rows.append((typ, field, cat, refs, ','.join(sorted(set(writers))), comment, owner))
            counts[typ][cat] = counts[typ].get(cat, 0) + 1
            if cat in ('param', 'flux'):
                stray = sorted({w for w in writers
                                if w not in OWNER_BY_TYPE[owner]})
                if typ in PARENTS and not writers:
                    stray.append('no writer')
                if stray:
                    violations.append((typ, field, cat, ','.join(stray)))

    out_root = Path(args.out_root)
    out_root.mkdir(parents=True, exist_ok=True)
    lines = ['type;field;category;refs;writers;declaration;declared_in']
    lines += [';'.join(str(v).replace(';', ',') for v in r) for r in rows]
    (out_root / 'container_fields.csv').write_text('\n'.join(lines) + '\n', encoding='utf-8')

    out = [f'# Container fields inventory ({args.tree})', '',
           'Generated by `python_tests/container_fields_inventory.py`. Inherited fields count'
           ' once under the full type. The CSV column `declared_in` identifies the declaring type.', '',
           '## Fields by category', '',
           '| type | category | count | meaning |', '| --- | --- | --- | --- |']
    for typ, _rel, _prefix in TYPES:
        for cat, n in sorted(counts[typ].items()):
            out.append(f'| `{typ}` | `{cat}` | {n} | {LEGEND.get(cat, "")} |')
    for cat, title in (('state', 'Prognostic state'), ('flux', 'Anthropogenic fluxes'),
                       ('work', 'Clock and workspace'),
                       ('reserved', 'Reserved SURFEX placeholders'), ('dead', 'Dead fields')):
        sel = [r for r in rows if r[2] == cat]
        if not sel:
            continue
        out += ['', f'## {title} ({len(sel)})', '',
                '| type | field | refs | written by |', '| --- | --- | --- | --- |']
        for typ, field, _c, refs, writers, _cmt, _owner in sel:
            out.append(f'| `{typ}` | `{field}` | {refs} | {writers or "-"} |')
    out += ['', '## Parameter and flux writers', '',
            'The host loads column parameters and fluxes before each physics call.'
            ' BEM_MORPHO writes only derived geometry. WINDOW_DATA updates BSTATE.'
            ' The library reader builds `TOPTS` and `BOPTS` before the first step.'
            ' The ownership check covers `param` and `flux` fields, the full column copies and'
            ' the outputs of `URB_AERO_PARAMS`.', '']
    if violations:
        out += ['| type | field | category | assigned by |', '| --- | --- | --- | --- |']
        out += [f'| `{t}` | `{f}` | {c} | {w} |' for t, f, c, w in violations]
    else:
        out.append('No violations.')
    (out_root / 'summary.md').write_text('\n'.join(out) + '\n', encoding='utf-8')

    print(f'Container fields inventory  [{args.tree}]')
    for typ, _rel, _prefix in TYPES:
        print(f'  {typ:<15}: ' + ', '.join(f'{c} {n}' for c, n in sorted(counts[typ].items())))
    print(f'  state: {sum(1 for r in rows if r[2] == "state")},'
          f' flux: {sum(1 for r in rows if r[2] == "flux")},'
          f' reserved: {sum(1 for r in rows if r[2] == "reserved")},'
          f' dead: {len(dead)}')
    if unclassified:
        print('  UNCLASSIFIED: ' + ', '.join(f'{t}:{f}' for t, f in unclassified))
    if stale:
        print('  STALE TABLE: ' + ', '.join(f'{t}:{f}' for t, f, _ in stale))
    if dead:
        print('  dead to remove: ' + ', '.join(f'{t}:{f}' for t, f in dead))
    if violations:
        print(f'  contract: {len(violations)} param/flux fields with missing or unexpected writers:')
        for typ, field, cat, files in violations[:8]:
            print(f'    {typ}:{field} ({cat}) <- {files}')
        if len(violations) > 8:
            print(f'    ... and {len(violations) - 8} more')
    print(f'  written: {out_root}')
    failed = bool(unclassified or stale or (args.strict and dead)
                  or (args.enforce_param and violations))
    print('  RESULT: ' + ('FAIL' if failed else 'OK'))
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())
