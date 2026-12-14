"""Check 1: pinned tax-simulator-gpu against the Affordability-Index federal file.

    python verify_v10.py <config.yaml> <out_dir> <base> [n_rows]

Same returns, default law, observed earnings. Affordability-Index ran the R
Tax-Simulator, so differences are expected where the two calculators differ
(random draws, separate filers' earned income credit); the table splits them.
"""

import sys
import numpy as np
import pandas as pd
import yaml

from calculator import Calculator
import returns as rt

COMPARE = ['agi', 'liab_iit_net', 'eitc', 'ctc_ref', 'ctc_nonref', 'liab_pr_ee', 'liab_fica', 'liab_seca', 'liab_add_med', 'txbl_ss']


def structure(d):
    return np.select([d.is_dependent_return, d.mars.eq(2), d.mars.eq(3), d.part.isin([1, 2])],
                     ['Dependent return', 'Joint', 'Separate', 'Unmarried split couple'], 'Single or head')


def main(config_path, out_dir, base, n_rows=None):
    cfg = yaml.safe_load(open(config_path))
    snap = cfg['affordability_index']['snapshot']
    fed = rt.read_federal(snap, base, extra=[c for c in COMPARE if c not in rt.FEDERAL_COLUMNS])
    if n_rows:
        fed = fed.sample(n_rows, random_state=1).sort_values('row')
    sig = rt.read_signatures(snap, base)
    donors = rt.read_donors(snap, base, fed.donor_id, cfg['tax_data']['dir'])
    calc = Calculator(base, seed=cfg['calculator']['draw_seed'])
    keep = set(COMPARE) | {'itemizing', 'liab_bc', 'qbi_ded', 'auto_int_ded', 'liab_amt', 'txbl_inc'}
    out = []
    for start in range(0, len(fed), 100_000):
        rows = fed.iloc[start:start + 100_000]
        out.append(calc.run(rt.overlay(rows, sig, donors), keep=keep))
        print(f'  {start + len(rows):,} of {len(fed):,}', flush=True)
    out = pd.concat(out).set_index('id').loc[fed.row]
    d = fed.reset_index(drop=True)
    d['structure'] = structure(d)
    table = []
    for v in COMPARE:
        g, a = out[v].to_numpy(), d[v].to_numpy(float)
        for s in ['All'] + sorted(set(d.structure)):
            m = np.ones(len(d), bool) if s == 'All' else d.structure.eq(s).to_numpy()
            w, e = d.hhwt.to_numpy()[m], (g - a)[m]
            table.append(dict(base=base, variable=v, structure=s, n=int(m.sum()),
                              within_1_dollar=float(np.mean(np.abs(e) <= 1)), p99_abs=float(np.quantile(np.abs(e), .99)),
                              max_abs=float(np.abs(e).max()), mean_error=float(np.average(e, weights=w)),
                              total_gpu_bil=float((w * g[m]).sum() / 1e9), total_v10_bil=float((w * a[m]).sum() / 1e9)))
    table = pd.DataFrame(table)
    table.to_csv(f'{out_dir}/v10_check_{base}.csv', index=False)
    pd.set_option('display.width', 250); pd.set_option('display.max_rows', 500)
    print(table.to_string(float_format='%.4f'))
    both = pd.concat([d[['row', 'tu_id', 'part', 'mars', 'filer', 'structure', 'donor_id', 'hhwt'] + COMPARE],
                      out.reset_index(drop=True).add_suffix('_gpu')], axis=1)
    both.to_parquet(f'{out_dir}/v10_check_{base}.parquet', index=False)


if __name__ == '__main__':
    main(sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4]) if len(sys.argv) > 4 else None)
