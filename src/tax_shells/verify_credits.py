"""Check 2, calculator half: the pinned calculator with the credits on.

    python verify_credits.py <config.yaml> <work_dir> <out_dir> <base> <year>

For the model's returns in each work state, writes the credits-off shell beside
what the calculator pays with (A) the child and earned income credits on and
(B) all three on, at several levels of care expenses. verify_credits.R then
computes the same credits with the model's R functions and compares.

The calculator sees at most three dependents per return (the youngest), so the
shell here carries that count as well as the full one. Its child care credit
goes to nine returns in ten by a random draw; the draw is written out.
"""

import sys

import numpy as np
import pandas as pd
import yaml

from build_year import KEEP, age, in_state, load_records, shell
from calculator import Calculator
from pin_calculator import ALTERNATIVE

CARE = (0, 1500, 3000, 6000, 12000, 'puf')
CREDITS = ['agi', 'eitc', 'ctc_nonref', 'ctc_ref', 'cdctc_nonref', 'cdctc_ref', 'liab_iit_net', 'liab_bc', 'nonref']


def main(config_path, work_dir, out_dir, base, year):
    from taxmodel.frame.draws import draw_uniform

    cfg = yaml.safe_load(open(config_path))
    seed = cfg['calculator']['draw_seed']
    rec, m, _ = load_records(work_dir, base)
    rec, wage = age(rec, base, year, work_dir)
    off = Calculator(year, alternative=ALTERNATIVE, seed=seed)
    no_care = Calculator(year, alternative='ecec_cdctc_off', seed=seed)
    full = Calculator(year, seed=seed)
    params = full.credit_params()
    # the years' credit law, where load_credit_params() looks for it
    params.to_csv(f'{out_dir}/credit_params_{base}_{year}.csv', index=False)
    kinds = np.select([rec.n_dep.ge(4), m.mars.eq(3), m.mars.eq(2), m.part.gt(0)],
                      ['Four or more dependents', 'Separate', 'Joint', 'Unmarried split couple'], 'Single or head')
    three = sum(rec[f'dep_ctc{k}'].fillna(0) * (rec[f'dep_age{k}'] <= 16) for k in (1, 2, 3))
    young = sum(rec[f'dep_ctc{k}'].fillna(0) * (rec[f'dep_age{k}'] <= 5) for k in (1, 2, 3))
    u13 = sum((rec[f'dep_age{k}'] <= 12).astype(int) for k in (1, 2, 3))
    out, legs = [], []
    for state in ('none', 'pt', 'ft'):
        r = in_state(rec, m, state, wage)
        s = shell(r, m, off.run(r, keep=KEEP), state, wage, params)
        s['id'], s['kind'] = r['id'].to_numpy(), kinds
        s['many_ctc'] = (three >= 3).to_numpy()
        s['n3_young'], s['n3_old'], s['n3_u13'] = young.to_numpy(), (three - young).to_numpy(), u13.to_numpy()
        s['n3_odc'] = (rec.n_dep - three).to_numpy()
        s['takeup'] = draw_uniform(r['id'].to_numpy(), seed, 'r.cdctc_takeup') < 0.9
        a = no_care.run(r, keep=set(CREDITS)).set_index('id').loc[r['id']].reset_index(drop=True)
        for c in CREDITS:
            s[f'A.{c}'] = a[c].to_numpy()
        for care in CARE:
            q = r if care == 'puf' else r.assign(care_exp=float(care))
            b = full.run(q, keep=set(CREDITS)).set_index('id').loc[r['id']].reset_index(drop=True)
            s[f'B{care}.care_exp'] = q.care_exp.to_numpy()
            for c in ('cdctc_nonref', 'cdctc_ref', 'ctc_nonref', 'ctc_ref', 'eitc', 'liab_iit_net', 'agi'):
                s[f'B{care}.{c}'] = b[c].to_numpy()
        out.append(s)
        # how often the cheaper charitable form depends on the credits
        flip = (s['A.agi'] - s['agi']).abs() > 0.01
        legs.append({'base': base, 'year': year, 'emp_state': state, 'two_legs': full.double_run, 'returns': len(s),
                     'agi_differs': int(flip.sum()), 'mean_agi_gap_if_differs': float((s['A.agi'] - s['agi'])[flip].mean()) if flip.any() else 0.0,
                     'itemizing_or_tax_gap_if_differs': float((s['A.liab_bc'] - s['liab_bc'])[flip].mean()) if flip.any() else 0.0})
        print(year, state, flush=True)
    pd.concat(out, ignore_index=True).to_parquet(f'{out_dir}/credits_{base}_{year}.parquet', index=False)
    pd.DataFrame(legs).to_csv(f'{out_dir}/charity_{base}_{year}.csv', index=False)


if __name__ == '__main__':
    main(sys.argv[1], sys.argv[2], sys.argv[3], int(sys.argv[4]), int(sys.argv[5]))
