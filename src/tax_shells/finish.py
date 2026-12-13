"""Last step: companion files and manifest of one survey year's tax shells.

    python finish.py <config.yaml> <work_dir> <base> <interface_dir> <interface_run>

Needs every year's build_year.py output. Writes under <work_dir>/shells/<base>:

    child_slots.parquet        which return slot claims each child
    credit_params.csv          credit law by year and filing status
    population_agi_stats.csv   AGI percentiles and median by year
    source_run.csv             fingerprints of the income run's files
    manifest.json              what the shells were built from, and their id
"""

import hashlib
import json
import subprocess
import sys
from pathlib import Path

import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq
import yaml

from calculator import CREDIT_SECTIONS
from pin_calculator import ALTERNATIVE, folder_hash

REPO = Path(__file__).resolve().parents[2]


def file_hash(path, kind='md5'):
    digest = hashlib.new(kind)
    with open(path, 'rb') as f:
        for block in iter(lambda: f.read(1 << 22), b''):
            digest.update(block)
    return digest.hexdigest()


def source_run(cfg, base, allow_old=False):
    """The income run's files, as they are in its live folder now. The shells
    come from a snapshot, so each must still equal the snapshot unless
    allow_old is set."""
    snap = Path(cfg['affordability_index']['snapshot']) / str(base)
    live = Path(cfg['affordability_index']['live']) / str(base)
    names = [f'tax_units_{base}.parquet', f'contrib/signatures_{base}.parquet', f'contrib/donor_pool_{base}.parquet']
    names += [f.relative_to(snap).as_posix() for f in (snap / 'files').glob(f'*_m1_{base}_federal.parquet')]
    copied = [f'claim_links_{base}_edges.parquet', f'harmonized_{base}_split.parquet']
    rows = []
    for name in names + copied:
        ours = (Path(cfg['_work']) / f'links_{base}' if name in copied else snap) / name
        ours_md5 = file_hash(ours)
        live_file = live / name
        if live_file.exists() and file_hash(live_file) == ours_md5:
            info, md5 = live_file.stat(), ours_md5
        elif allow_old:
            print(f'WARNING: {live_file} differs from snapshot; recording snapshot hash (--allow-old-tax-inputs)',
                  file=sys.stderr)
            info, md5 = ours.stat(), ours_md5
        else:
            sys.exit(f'{live_file} is not the file these shells were built on. Rebuild from the newest income run.')
        rows.append({'run': cfg['affordability_index']['run'], 'year': base, 'file': name, 'live_path': str(live_file),
                     'size': info.st_size, 'mtime': info.st_mtime, 'md5': md5})
    return pd.DataFrame(rows)


def main(config_path, work_dir, base, interface_dir, interface_run, allow_old=False):
    cfg = yaml.safe_load(open(config_path))
    cfg['_work'] = work_dir
    out = Path(work_dir) / 'shells' / str(base)
    first, start, end = cfg['years'][str(base)]
    years = sorted({first} | set(range(start, end + 1)))
    parts = {name: pd.concat([pd.read_csv(out / f'parts/{name}_{y}.csv') for y in years], ignore_index=True)
             for name in ('credit_params', 'population', 'source')}

    law = parts['credit_params']
    law[law.credit.isin(CREDIT_SECTIONS)].to_csv(out / 'credit_params.csv', index=False)
    stats = parts['population']
    cuts = [c for c in stats.columns if c.startswith('p') and c[1:].isdigit()]
    if len(stats) != len(years) or not stats.median_agi_4.gt(0).all() or not (stats[cuts].diff(axis=1).iloc[:, 1:] > 0).all(axis=None):
        sys.exit('population AGI statistics are missing a year or out of order')
    stats.to_csv(out / 'population_agi_stats.csv', index=False)
    kids = pq.read_table(f'{work_dir}/people_{base}.parquet').to_pandas()
    kids = kids[['hh_id', 'parent_unit_id', 'child_id', 'claim_slot']]
    pq.write_table(pa.Table.from_pandas(kids, preserve_index=False), out / 'child_slots.parquet')
    source_run(cfg, base, allow_old=allow_old).to_csv(out / 'source_run.csv', index=False)

    keys = None
    for y in years:
        k = pq.read_table(out / f'shells_{y}.parquet', columns=['hh_id', 'parent_unit_id', 'return_slot', 'emp_state']).to_pandas()
        k = k[~k.emp_state.str.endswith('_101')].reset_index(drop=True)
        if keys is not None and not k.equals(keys):
            sys.exit(f'{y} has other parent units or work states than {years[0]}')
        keys = k

    states = Path(interface_dir) / f'acs_tax_states_{base}.csv'
    shells = hashlib.sha256()
    for y in years:
        shells.update(file_hash(out / f'shells_{y}.parquet', 'sha256').encode())
    for name in ('credit_params.csv', 'population_agi_stats.csv', 'child_slots.parquet'):
        shells.update(file_hash(out / name, 'sha256').encode())
    git = subprocess.run(['git', '-C', str(REPO), 'rev-parse', 'HEAD'], capture_output=True, text=True).stdout.strip()
    manifest = {
        'shell_id': f"{cfg['affordability_index']['run']}_{base}_{shells.hexdigest()[:12]}",
        'base_year': base, 'years': years, 'rows_per_year': len(keys),
        'interface': {'run': interface_run, 'file': states.name, 'md5': file_hash(states)},
        'income_run': cfg['affordability_index']['run'], 'income_snapshot': cfg['affordability_index']['snapshot'],
        'tax_data_vintage': cfg['tax_data']['vintage'],
        'calculator_commit': (Path(work_dir) / 'calculator/PINNED_COMMIT').read_text().strip(),
        'calculator_law': ALTERNATIVE,
        'calculator_law_hash': folder_hash(Path(work_dir) / 'calculator/config/scenarios/tax_law/alternatives' / ALTERNATIVE),
        'index_source': sorted({str(x) for x in parts['source'].index_source}), 'draw_seed': cfg['calculator']['draw_seed'],
        'years_with_charity_double_run': [int(y) for y in parts['source'].query('charity_two_legs').year],
        'growth_hash': {f: file_hash(f'{work_dir}/{f}_{base}.csv') for f in ('growth', 'wage_growth')},
        'ecec_commit': git,
    }
    (out / 'manifest.json').write_text(json.dumps(manifest, indent=2) + '\n')
    print(json.dumps(manifest, indent=2))


if __name__ == '__main__':
    args = [a for a in sys.argv[1:] if a != '--allow-old-tax-inputs']
    allow_old = '--allow-old-tax-inputs' in sys.argv[1:]
    main(args[0], args[1], int(args[2]), args[3], args[4], allow_old=allow_old)
