#!/usr/bin/env python
"""Inventory of the CALL_DRIVER signature: what each dummy argument is.

`CALL_DRIVER` (``src_driver/call_driver.F90``) receives the containers of the
model (DMT, TOPTS, TPARAMS, BOPTS, BPARAMS, TSTATE, BSTATE, TPN, TIR, FORC, EXT)
and, on top of them, a short list of individual variables. The contract is:

    CALL_DRIVER may take, besides the containers,

      * ``transient``  - step number and duration, cell and block indices,
        and the urban fraction;
      * ``host-export`` - the garden conductances that TEB writes and the host
        reads (the opposite of the external-surface inputs, which live in EXT);
      * ``host-state``  - the inverse Obukhov length carried by the host between
        completed substeps;
      * ``deferred``   - the duplicates that are knowingly still passed (each
        group has a phase that removes it, recorded in the history).

Every other dummy is a violation: `--strict` turns it into an error, so the
flag is the gate of the deduplication (after the last phase it passes).

Usage
-----
    python python_tests/call_signature_inventory.py
    python python_tests/call_signature_inventory.py --strict
    python python_tests/call_signature_inventory.py --expect 19

A markdown report is written into ``<out-root>/call_signature.md`` (ignored by
git). ``--expect N`` additionally fails if the signature length differs from N.
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
MODEL_DIR = HERE.parent
DEV = MODEL_DIR / 'src_dev'

SIGNATURE_FILE = DEV / 'src_driver' / 'call_driver.F90'
CALL_FILE = DEV / 'src_api' / 'sfc_teb.F90'
HOST_FILE = DEV / 'src_offline' / 'teb_offline_host.F90'

#: the only structured data that may cross the call
CONTAINERS = ['DMT', 'TOPTS', 'TPARAMS', 'BOPTS', 'BPARAMS', 'TSTATE', 'BSTATE',
              'TPN', 'TIR', 'FORC', 'EXT']

#: The timestamp and coordinates reach the driver through FORC.
TRANSIENT = ['ntstep', 'icell', 'iblock', 'dt', 'FR_URB']

#: the garden conductances TEB writes and the host reads back (TEB -> host);
#: the external-surface inputs moved into the EXT container
HOST_EXPORT = ['ZCH_GD', 'ZCD_GD']
HOST_STATE = ['PINV_L_TOWN_PREV']

#: debt: still passed, with the phase that removes each group (see the history)
DEFERRED = {
}

CONTAINER_SET = set(CONTAINERS)
TRANSIENT_SET = set(TRANSIENT)
HOST_EXPORT_SET = set(HOST_EXPORT)
HOST_STATE_SET = set(HOST_STATE)
DEFERRED_MAP = {n: g for g, names in DEFERRED.items() for n in names}


def read_lines(path: Path) -> list[str]:
    return path.read_text(encoding='utf-8', errors='replace').splitlines()


def extract_args(lines: list[str], marker: str, span: int = 120) -> list[str]:
    """Return the (dummy|actual) argument names of the first match of `marker`.

    The argument list is cut at its outermost parentheses and then split at the
    commas of nesting depth zero, so that ``teb_troad_now(i,:)`` stays one item.
    """
    start = next(i for i, l in enumerate(lines) if marker in l)
    text = ' '.join(l.rstrip() for l in lines[start:start + span])
    s = text.index('(')
    depth = 0
    end = None
    for j in range(s, len(text)):
        if text[j] == '(':
            depth += 1
        elif text[j] == ')':
            depth -= 1
            if depth == 0:
                end = j
                break
    inner = text[s + 1:end]
    items, depth, cur = [], 0, ''
    for ch in inner:
        if ch == '(':
            depth += 1
        elif ch == ')':
            depth -= 1
        if ch == ',' and depth == 0:
            items.append(cur)
            cur = ''
        else:
            cur += ch
    if cur.strip():
        items.append(cur)
    names = [' '.join(x.replace('&', ' ').split()) for x in items]
    return [n for n in names if n]


def check_block_api() -> int:
    """Check the read-only containers and the named offline call."""
    lines = read_lines(CALL_FILE)
    args = [arg.lower() for arg in extract_args(lines, 'SUBROUTINE teb_interface (')]
    call = extract_args(read_lines(HOST_FILE), 'CALL teb_interface(')
    if any('=' not in arg for arg in call):
        sys.exit('Expected named arguments in the offline teb_interface call')
    actuals = dict(re.split(r'\s*=\s*', arg.lower(), maxsplit=1) for arg in call)
    inputs = {'topts': 'TEB_OPTIONS_t', 'bopts': 'BEM_OPTIONS_t',
              'tparams': 'TEB_PARAMS_INP_t', 'bparams': 'BEM_PARAMS_INP_t',
              'tforc': 'TEB_FORCING_INP_t'}
    legacy = {'teb_year', 'teb_month', 'teb_day', 'teb_hour', 'teb_min', 'teb_sec', 'teb_hour_seconds',
              'lon_teb', 'lat_teb', 'hlev_teb', 'u', 'v', 't', 'qv', 'ps', 'prr_con', 'prs_con',
              'prr_gsp', 'prs_gsp', 'prg_gsp', 'lwd_s', 'swdir_s', 'swdifd_s'}
    if legacy.intersection(args):
        sys.exit('Forcing arguments must be supplied through TFORC')
    if any(a in ('material_profiles', 'teb_fr_panel') or a.startswith('teb_rd_irrig_') for a in args):
        sys.exit('A TPARAMS input was duplicated in the step signature')
    if args[:len(inputs)] != list(inputs) or len(set(args)) != len(args):
        sys.exit('Unexpected teb_interface argument list')
    if args[-1] != 'tmaps' or len(actuals) != len(call) or set(args[:-1]) != set(actuals):
        sys.exit('Offline argument list differs from teb_interface')
    body = '\n'.join(lines).split('SUBROUTINE teb_interface (', 1)[1].split('END SUBROUTINE', 1)[0]
    if not re.search(r'(?im)^\s*TYPE\(TEB_MAPS_t\),\s*OPTIONAL,\s*INTENT\(IN\)\s*::\s*tmaps\b', body):
        sys.exit('Expected a final optional read-only TMAPS input, omitted by the offline host')
    if ('rho' in args or actuals.get('teb_rhoa') != 'c%rho' or
            not re.search(r'(?im)^\s*REAL,\s*DIMENSION\(nvec\),\s*OPTIONAL,\s*INTENT\(OUT\)\s*::\s*teb_rhoa\b', body)):
        sys.exit('Expected the optional per-cell density output teb_rhoa in place of the old rho input')
    for name, typ in inputs.items():
        pattern = rf'(?im)^\s*TYPE\({typ}\),\s*INTENT\(IN\)\s*::\s*{name}\b'
        expected = 'c%forc_in' if name == 'tforc' else ('c%' if 'params' in name else '') + name
        if not re.search(pattern, body) or actuals[name] != expected:
            sys.exit(f'Expected {typ} input {name} from the offline host')
    return len(args)


def classify(name: str) -> str:
    if name in CONTAINER_SET:
        return 'container'
    if name in TRANSIENT_SET:
        return 'transient'
    if name in HOST_EXPORT_SET:
        return 'host-export'
    if name in HOST_STATE_SET:
        return 'host-state'
    if name in DEFERRED_MAP:
        return 'deferred'
    return 'violation'


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--strict', action='store_true',
                    help='fail if any dummy is outside the inventory categories')
    ap.add_argument('--expect', type=int, default=None,
                    help='fail if the signature length differs from N')
    ap.add_argument('--json', action='store_true', help='print the report as JSON')
    ap.add_argument('--out-root', default='python_tests/container_fields',
                    help='directory for the markdown report')
    args = ap.parse_args()

    dummies = extract_args(read_lines(SIGNATURE_FILE), 'SUBROUTINE CALL_DRIVER (')
    actuals = extract_args(read_lines(CALL_FILE), 'CALL CALL_DRIVER (')

    rows = []
    counts = {'container': 0, 'transient': 0, 'host-export': 0, 'host-state': 0,
              'deferred': 0, 'violation': 0}
    for name in dummies:
        cat = classify(name)
        counts[cat] += 1
        rows.append({'name': name, 'class': cat,
                     'group': DEFERRED_MAP.get(name, '')})

    matched = len(dummies) == len(actuals)
    block_args = check_block_api()

    out_root = Path(args.out_root)
    out_root.mkdir(parents=True, exist_ok=True)
    md = ['# CALL_DRIVER signature inventory', '',
          'Generated by `python_tests/call_signature_inventory.py` (read-only analysis):',
          'the class of every dummy argument of `CALL_DRIVER`.', '',
          f'`teb_interface` has {block_args} arguments. The offline host supplies all {block_args - 1} '
          'arguments other than the optional `TMAPS` input.', '',
          '| class | count | meaning |', '| --- | --- | --- |',
          '| `container` | %d | the model containers (DMT/TOPTS/TPARAMS/BOPTS/BPARAMS/TSTATE/BSTATE/TPN/TIR/FORC/EXT) |' % counts['container'],
          '| `transient` | %d | step number and duration, indices and urban fraction |' % counts['transient'],
          '| `host-export` | %d | garden conductances TEB writes and the host reads |' % counts['host-export'],
          '| `host-state` | %d | inverse Obukhov length carried between substeps |' % counts['host-state'],
          '| `deferred` | %d | duplicates knowingly kept (see below) |' % counts['deferred'],
          '| `violation` | %d | duplicates of container fields, to remove |' % counts['violation'],
          '']
    if counts['deferred']:
        md += ['## Deferred (still passed, with the removing phase)', '']
        for g, names in DEFERRED.items():
            md.append('- ' + g + ': `' + '`, `'.join(names) + '`')
        md.append('')
    if counts['violation']:
        md += ['## Violations (duplicates of the containers)', '',
               '| dummy |', '| --- |']
        md += [f'| `{r["name"]}` |' for r in rows if r['class'] == 'violation']
        md.append('')
    (out_root / 'call_signature.md').write_text('\n'.join(md) + '\n', encoding='utf-8')

    if args.json:
        print(json.dumps({'dummies': rows, 'counts': counts,
                          'signature_matches_call': matched, 'teb_interface_len': block_args,
                          'signature_len': len(dummies), 'call_len': len(actuals)},
                         ensure_ascii=False, indent=2))
        return 0

    print(f'teb_interface: {block_args} arguments, five required read-only containers and optional TMAPS')
    print('CALL_DRIVER signature inventory  [src_dev]')
    print(f'  dummies: {len(dummies)}  (transient {counts["transient"]},'
          f' container {counts["container"]}, host-export {counts["host-export"]},'
          f' host-state {counts["host-state"]},'
          f' deferred {counts["deferred"]}, violation {counts["violation"]})')
    if not matched:
        print(f'  signature/call lengths: {len(dummies)}/{len(actuals)} (should match)')
    if counts['violation']:
        print('  violations (duplicates to remove):')
        for r in rows:
            if r['class'] == 'violation':
                print(f'    {r["name"]}')
    if counts['deferred']:
        print('  deferred (kept on purpose):')
        for g, names in DEFERRED.items():
            print(f'    {g}: ' + ', '.join(names))
    print(f'  written: {out_root / "call_signature.md"}')

    failed = bool(counts['violation'] and args.strict) or not matched
    if args.expect is not None and len(dummies) != args.expect:
        print(f'  length {len(dummies)} != expected {args.expect}')
        failed = True
    print('  RESULT: ' + ('FAIL' if failed else 'OK'))
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())

