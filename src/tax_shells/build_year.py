"""Tax shells for one survey year and one simulation year.

    python build_year.py <config.yaml> <work_dir> <base> <year>

Ages the base records' dollars to the year, sets the caregiver's earnings for
each work state, and runs the pinned calculator under that year's law with the
child care, child tax and earned income credits off. Writes under <work_dir>:

    shells/<base>/shells_<year>.parquet    one row per return slot and work state
    shells/<base>/parts/                   the year's population AGI statistics,
                                           credit law, and source run
"""

import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq
import yaml

import returns as rt
from base_records import SE_LINES, STATES, WAGE_PARTS
from calculator import Calculator, needed_columns
from growth import LABOR
from pin_calculator import ALTERNATIVE

KEEP = {'agi', 'gross_inc', 'itemizing', 'txbl_ss', 'txbl_kg', 'net_rent', 'net_estate', 'ei1', 'ei2', 'ei', 'se1', 'se2',
        'liab_bc', 'liab_niit', 'liab_surtax', 'ed_nonref', 'savers_nonref', 'caregiver_cred_nonref', 'ref', 'nonref',
        'liab_iit_net', 'cdctc_nonref', 'cdctc_ref', 'ctc_nonref', 'ctc_ref', 'eitc', 'liab_fica', 'liab_fica_er1',
        'liab_fica_er2', 'liab_seca', 'liab_seca_er', 'liab_add_med', 'liab_pr_ee', 'rebate'}
SE_FLOOR, SE_SHARE, MFS_FLOOR = 400, 0.9235, 5


def age(rec, base, year, work_dir):
    """Dollar inputs grown from the base year, weights untouched."""
    growth = pd.read_csv(f'{work_dir}/growth_{base}.csv').query('year == @year').set_index('variable').ratio
    wage = pd.read_csv(f'{work_dir}/wage_growth_{base}.csv').set_index('year').wage_growth[year]
    rec = rec.copy()
    for c in rec.columns:
        if c in LABOR:
            rec[c] = rec[c] * wage
        elif c in growth.index:
            rec[c] = rec[c] * growth[c]
    return rec, wage


def in_state(rec, m, state, wage):
    """Records with the caregiver's earnings for one work state. `rec` is aged
    already; amounts in `m` are in base-year dollars."""
    out = rec.copy()
    moves = m['cg_moves'].to_numpy(bool)
    second = m['cg_slot'].to_numpy() == 2
    none = state == 'none'

    def put(col, caregiver, other):
        one = np.where(second, other, caregiver)
        two = np.where(second, caregiver, other)
        out[f'{col}1'] = np.where(moves, one, rec[f'{col}1'])
        out[f'{col}2'] = np.where(moves, two, rec[f'{col}2'])

    cg = m[f'wages_cg.{state}'].to_numpy() * wage
    other = m['wages_other'].to_numpy() * wage
    put('wages', cg, other)
    for p in WAGE_PARTS:
        rate = m[f'rate_{p}'].to_numpy()
        put(p, rate * cg, rate * other)
    # the occupation flag for tips belongs to whoever has tips: both earners after the split
    flag = np.maximum(rec.tips_lh1, rec.tips_lh2)
    out['tips_lh1'] = np.where(moves, flag, rec.tips_lh1)
    out['tips_lh2'] = np.where(moves, flag, rec.tips_lh2)

    share = m['se_cg_share'].to_numpy()
    total = {line: rec[f'{line}1'].to_numpy() + rec[f'{line}2'].to_numpy() for line in SE_LINES}
    own = {line: np.zeros(len(rec)) if none else total[line] * share for line in SE_LINES}
    if not none:
        # no further than zero unless the caregiver already reported a loss
        have = np.maximum(sum(own.values()), 0)
        own['sole_prop'] = own['sole_prop'] + np.maximum(m[f'se_change.{state}'].to_numpy() * wage, -have)
    for line in SE_LINES:
        put(line, own[line], total[line] * (1 - share))
    if none:
        for slot, mine in ((1, ~second), (2, second)):
            out[f'part_se{slot}'] = np.where(moves & mine, 0.0, rec[f'part_se{slot}'])
        # deductions that need self-employment income go with it
        left = sum(out[f'{c}{j}'].to_numpy() for c in SE_LINES + ('part_se',) for j in (1, 2))
        for c in ('se_health', 'keogh_contr'):
            out[c] = np.where(moves & (left <= 0), 0.0, rec[c])
    return out.copy()


def law_value(params, section, param, status):
    p = params[(params.credit == section) & (params.param == param)].set_index('filing_status').value
    return pd.Series(status).map(p).to_numpy(float)


def filing_decision(rec, m, t, state, params):
    """Keep the donor's filing decision only for unchanged earnings."""
    status = rec.filing_status.to_numpy(int)
    std = law_value(params, 'std_ded', 'value', status)
    need = np.where(status == 3, MFS_FLOOR, std)
    gross = t.gross_inc.to_numpy()
    # All positive earners file under the model's take-up assumption. For
    # single dependents without earnings, apply the unearned-income floor.
    floor = law_value(params, 'std_ded', 'dep_floor', status)
    floor = floor + (rec.age1.to_numpy() >= 65) * law_value(params, 'std_ded', 'bonus', status)
    required = np.where(rec.dep_status.to_numpy() == 1, gross > floor, gross >= need)
    se = np.maximum(t.se1, t.se2).to_numpy() * SE_SHARE
    files = required | (se >= SE_FLOOR) | (t.ei.to_numpy() > 0)
    own = ~m.cg_moves.to_numpy(bool) | m[f'observed.{state}'].to_numpy(bool)
    return np.where(own, m.donor_filer, files)


def shell(rec, m, taxes, state, wage, params):
    """Shell columns for one state from the calculator's credits-off run."""
    t = taxes.set_index('id').loc[rec['id']].reset_index(drop=True)
    if (t[['cdctc_nonref', 'cdctc_ref', 'ctc_nonref', 'ctc_ref', 'eitc']].abs().to_numpy() > 1e-9).any():
        raise ValueError('the credits-off law still pays one of the three credits')
    status = rec.filing_status.astype(int).to_numpy()
    law = lambda name: law_value(params, 'liab', name, status) == 0
    ftc = np.where(law('repeal_ftc'), rec.ftc, 0.0)
    old = np.where(law('repeal_old'), rec.old_cred, 0.0)
    after = (np.where(law('repeal_res_energy'), rec.res_energy_cred, 0.0) + np.where(law('repeal_gbc'), rec.gbc, 0.0)
             + rec.prior_yr_cred + np.where(law('repeal_other'), rec.other_nonref, 0.0))
    bc = t.liab_bc.to_numpy()
    before = np.minimum(ftc + t.ed_nonref + t.savers_nonref + t.caregiver_cred_nonref + old, bc)
    # the calculator's own total must come back
    if np.abs(np.minimum(before + after, bc) - t.nonref).max() > 0.01:
        raise ValueError('nonrefundable credits do not add up to the calculator\'s total')
    fica_er = (t.liab_fica_er1 + t.liab_fica_er2).to_numpy()
    fica_ee = t.liab_fica.to_numpy() - fica_er
    joint = status == 2
    moved_w = (np.where(m.cg_moves, (m[f'wages_cg.{state}'] - m.wages_cg_obs), 0.0)).astype(float) * wage
    tot_wages = rec.wages1.to_numpy(float) + rec.wages2.to_numpy(float)
    base_pretax = np.maximum(m.y_gap.to_numpy(float), 0.0) * wage
    raw_pretax = base_pretax + (m[f'gross_change.{state}'].to_numpy(float) * wage - moved_w)
    pretax_wages = np.where(m.cg_moves.to_numpy(bool), np.maximum(raw_pretax, 0.0), base_pretax)
    pretax_wages = np.where(tot_wages <= 0.0, 0.0, pretax_wages)
    pens_exempt = np.maximum(rec.gross_pens_dist.to_numpy(float) - rec.txbl_pens_dist.to_numpy(float), 0.0)
    ss_exempt = np.maximum(rec.gross_ss.to_numpy(float) - t.txbl_ss.to_numpy(float), 0.0)
    magi = t.agi + pretax_wages + rec.exempt_int + pens_exempt + ss_exempt
    filer = filing_decision(rec, m, t, state, params)
    inv = (rec.txbl_int + rec.exempt_int + rec.div_ord + rec.div_pref + np.maximum(t.txbl_kg, 0)
           + np.maximum(t.net_rent + t.net_estate, 0))
    out = pd.DataFrame({
        'hh_id': m.hh_id.astype('int64'), 'parent_unit_id': m.parent_unit_id, 'return_slot': m.return_slot.astype('int32'),
        'emp_state': state,
        'agi': t.agi, 'magi': magi, 'filer': filer.astype('int32'),
        'liab_bc': bc, 'liab_niit': t.liab_niit, 'liab_surtax': t.liab_surtax,
        'nonref_before_cdctc': np.minimum(ftc, bc), 'nonref_before_ctc': before, 'nonref_after_ctc': np.maximum(after, 0),
        'other_ref': t.ref,
        'liab_pr_hh': fica_ee + t.liab_seca + t.liab_add_med, 'liab_pr_er': fica_er,
        'liab_pr_ctc_base': fica_ee + t.liab_seca - t.liab_seca_er,
        'earned_inc': t.ei1 + np.where(joint, t.ei2, 0.0), 'earned_inc1': t.ei1, 'earned_inc2': np.where(joint, t.ei2, 0.0),
        'inv_inc': inv, 'taxed_earnings_pc': m[f'earnings_pc.{state}'] * wage,
        'filing_status': status.astype('int32'), 'dep_status': rec.dep_status.astype('int32'),
        'age1': rec.age1, 'age2': rec.age2, 'n_dep': rec.n_dep.astype('int32'),
        'n_dep_ctc_young': m.n_dep_ctc_young.astype('int32'), 'n_dep_ctc_old': m.n_dep_ctc_old.astype('int32'),
        'n_dep_ctc_age17': m.n_dep_ctc_age17.astype('int32'), 'n_dep_ctc_newborn': m.n_dep_ctc_newborn.astype('int32'),
        'n_dep_odc': m.n_dep_odc.astype('int32'), 'n_dep_cdctc': m.n_dep_cdctc.astype('int32'),
        'n_dep_eitc': rec.n_dep_eitc.astype('int32'), 'dep_ssn_ok': 1,
    })
    return out


def zero_shells(m, state, wage, columns):
    """A slot whose adult's tax unit filed no return: no income, no tax."""
    out = pd.DataFrame(0.0, index=m.index, columns=columns)
    out['hh_id'], out['parent_unit_id'], out['return_slot'] = m.hh_id.astype('int64'), m.parent_unit_id, m.return_slot
    out['emp_state'] = state
    out['taxed_earnings_pc'] = m[f'earnings_pc.{state}'] * wage
    return out


def load_records(work_dir, base):
    all_ = pq.read_table(f'{work_dir}/records_{base}.parquet').to_pandas()
    meta = [c for c in all_.columns if c.startswith('m.')]
    filed = all_['m.mars'] > 0
    rec = all_.loc[filed, [c for c in all_.columns if c not in meta]].reset_index(drop=True)
    m = all_.loc[filed, meta].rename(columns=lambda c: c[2:]).reset_index(drop=True)
    m0 = all_.loc[~filed, meta].rename(columns=lambda c: c[2:]).reset_index(drop=True)
    for c in m.columns:
        if c.startswith('observed.') or c == 'cg_moves':
            m[c] = m[c].astype(bool)
        elif c not in ('parent_unit_id', 'tu_id'):
            m[c] = pd.to_numeric(m[c])
    return rec, m, m0


def population(cfg, base, year, calc, work_dir):
    """AGI over the whole filing population: what the model needs of it."""
    snap = cfg['affordability_index']['snapshot']
    fed = rt.read_federal(snap, base)
    sig = rt.read_signatures(snap, base)
    donors = rt.read_donors(snap, base, fed.donor_id, cfg['tax_data']['dir'])
    donors = donors[[c for c in donors.columns if c in set(needed_columns()) | {'filing_status'}]]
    parts = []
    for start in range(0, len(fed), 100_000):
        rows = fed.iloc[start:start + 100_000]
        rec, _ = age(rt.overlay(rows, sig, donors), base, year, work_dir)
        agi = calc.run(rec, keep={'agi'}).agi.to_numpy()
        under18 = sum((rec[f'dep_age{k}'] < 18).astype(int) for k in (1, 2, 3))
        parts.append(pd.DataFrame({'agi': agi, 'weight': rows.hhwt.to_numpy(), 'filer': rows.filer.to_numpy(),
                                   'dep_status': rec.dep_status.to_numpy(), 'n': (1 + (rows.mars == 2).to_numpy() + under18).to_numpy()}))
    pop = pd.concat(parts)

    def quantile(d, qs):
        d = d.sort_values('agi')
        share = (d.weight.cumsum() - 0.5 * d.weight) / d.weight.sum()
        return np.interp(qs, share, d.agi)

    units = pop[pop.dep_status == 0]
    four = units[(units.filer == 1) & (units.n == 4)]
    qs = [.2, .4, .6, .8, .9, .95, .99]
    row = {'year': year, 'median_agi_4': quantile(four, [.5])[0], **dict(zip([f'p{int(q * 100)}' for q in qs], quantile(units, qs))),
           'n_units': units.weight.sum(), 'n_four_person_returns': four.weight.sum()}
    return pd.DataFrame([row])


def main(config_path, work_dir, base, year):
    cfg = yaml.safe_load(open(config_path))
    seed = cfg['calculator']['draw_seed']
    out_dir = Path(work_dir) / 'shells' / str(base)
    parts = out_dir / 'parts'
    parts.mkdir(parents=True, exist_ok=True)
    rec, m, m0 = load_records(work_dir, base)
    rec, wage = age(rec, base, year, work_dir)
    full = Calculator(year, seed=seed)
    params = full.credit_params()
    params.to_csv(parts / f'credit_params_{year}.csv', index=False)
    off = Calculator(year, alternative=ALTERNATIVE, seed=seed)
    frames = []
    for state in (STATES if year == base else STATES[:3]):
        rec_state = in_state(rec, m, state, wage)
        taxes = off.run(rec_state, keep=KEEP)
        one = shell(rec_state, m, taxes, state, wage, params)
        frames.append(one)
        if len(m0):
            frames.append(zero_shells(m0, state, wage, one.columns))
        print(f'  {year} {state}: {len(one):,} returns', flush=True)
    out = pd.concat(frames, ignore_index=True)
    for c in ('return_slot', 'filer', 'filing_status', 'dep_status', 'n_dep', 'n_dep_ctc_young', 'n_dep_ctc_old',
              'n_dep_ctc_age17', 'n_dep_ctc_newborn', 'n_dep_odc', 'n_dep_cdctc', 'n_dep_eitc', 'dep_ssn_ok'):
        out[c] = out[c].astype('int32')
    number = out.select_dtypes('number').columns
    if out[[c for c in number if c != 'age2']].isna().any().any():
        raise ValueError('missing values in the shells')
    if out.duplicated(['hh_id', 'parent_unit_id', 'return_slot', 'emp_state']).any():
        raise ValueError('repeated shell keys')
    out = out.sort_values(['hh_id', 'parent_unit_id', 'return_slot', 'emp_state']).reset_index(drop=True)
    pq.write_table(pa.Table.from_pandas(out, preserve_index=False), out_dir / f'shells_{year}.parquet', compression='zstd')
    population(cfg, base, year, off, work_dir).to_csv(parts / f'population_{year}.csv', index=False)
    pd.DataFrame([{'year': year, 'alternative': ALTERNATIVE, 'index_source': full.index_source, 'seed': seed,
                   'charity_two_legs': full.double_run, 'wage_growth': wage, 'n_rows': len(out)}]
                 ).to_csv(parts / f'source_{year}.csv', index=False)


if __name__ == '__main__':
    main(sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4]))
