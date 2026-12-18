"""Base-year calculator records for the parent units of one survey-year interface.

    python base_records.py <config.yaml> <interface_dir> <out_dir> <base>

Reads acs_tax_states_<base>.csv (written by 1b) and the Affordability-Index
returns, and writes to <out_dir>:

    records_<base>.parquet   one calculator record per (parent unit, return slot)
    people_<base>.parquet    which return each of the unit's children is claimed on
    coverage_<base>.csv      counts of the cases described below

Return slots. Slot 1 is the return the primary caregiver is on, as filer,
spouse or dependent. Slot 2 is the other parent's return when that is a
different one: cohabiting parents, spouses filing separately, or a couple filing
two unmarried returns. Slot 3 holds a dependent caregiver's own income. The
claimant's return, child claims and original random draw IDs stay fixed.
Caregiver units (no parent present) never move. An adult without a return
record gets a slot with mars 0.
"""

import shutil
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pyarrow.parquet as pq
import yaml

import returns as rt
from calculator import needed_columns

STATES = ('none', 'pt', 'ft', 'pt_101', 'ft_101')
MAGI_COLUMNS = ['exempt_int', 'gross_pens_dist', 'txbl_pens_dist', 'gross_ss']
SE_LINES = ('sole_prop', 'farm')
WAGE_PARTS = ('tips', 'ot', 'trad_contr_er')


def copy_links(cfg, base, out_dir):
    """Copy the person-level claim files beside the records. Affordability-Index
    overwrites its live folder when a new run is promoted."""
    target = Path(out_dir) / f'links_{base}'
    target.mkdir(exist_ok=True)
    for name in (f'claim_links_{base}_edges.parquet', f'harmonized_{base}_split.parquet'):
        if not (target / name).exists():
            shutil.copyfile(Path(cfg['affordability_index']['live']) / str(base) / name, target / name)
    return target


def qualifying_child(e):
    """Affordability-Index's is_qualifying_child() (R/03_income/00_qualifying_child.R)."""
    return e.dep_kind.eq('qualifying_child') & ((e.dep_age < 19) | ((e.dep_age < 24) & e.dep_student) | e.dep_disabled)


def dependents(links, base, fed):
    """One row per claimed dependent with the return (tu_id, part) that claims
    it. A couple on two returns divides its dependents as Affordability-Index's
    04_harmonize.R does: youngest first, qualifying children 1..k1 to part 1,
    the rest to part 2, others to the part with more qualifying children."""
    e = pq.read_table(f'{links}/claim_links_{base}_edges.parquet',
                      columns=['claimant_tu_id', 'hh_id', 'dep_pernum', 'dep_age', 'dep_student', 'dep_disabled',
                               'dep_kind']).to_pandas()
    for c in ('dep_student', 'dep_disabled'):
        e[c] = e[c].fillna(False).astype(bool)
    e['qc'] = qualifying_child(e)
    # k1: children of the earned income credit on part 1, from the per-spouse table
    sp = pq.read_table(f'{links}/harmonized_{base}_split.parquet', columns=['tu_id', 'part', 'n_qc_eitc']).to_pandas()
    sp = sp.pivot(index='tu_id', columns='part', values='n_qc_eitc')
    two = fed.loc[fed.part.isin([1, 2]), 'tu_id'].unique()
    e['order'] = np.arange(len(e))
    e = e.sort_values(['claimant_tu_id', 'dep_age', 'order'], kind='stable')
    rank = e.groupby('claimant_tu_id').qc.cumsum()
    k1 = e.claimant_tu_id.map(sp[1])
    k2 = e.claimant_tu_id.map(sp[2])
    part = np.select([e.qc & (rank <= k1), e.qc, k1 >= k2], [1, 2, 1], 2)
    whole = ~e.claimant_tu_id.isin(two)
    part_whole = e.claimant_tu_id.map(fed.drop_duplicates('tu_id').set_index('tu_id').part)
    e['part'] = np.where(whole, part_whole, part).astype(int)
    # the division must reproduce each return's count of dependents
    n = e.groupby(['claimant_tu_id', 'part']).size()
    have = fed.set_index(['tu_id', 'part'])['n_dep']
    off = (n.reindex(have.index).fillna(0) != have).sum()
    if off:
        raise ValueError(f'{off} returns have a different number of dependents than the claim links give')
    return e.drop(columns='order')


def dependent_counts(e):
    """Dependents by credit category, every dependent counted."""
    ctc = e.dep_kind.eq('qualifying_child')
    out = pd.DataFrame({'claimant_tu_id': e.claimant_tu_id, 'part': e.part,
                        'n_dep_ctc_young': ctc & (e.dep_age < 6),
                        'n_dep_ctc_old': ctc & (e.dep_age >= 6) & (e.dep_age < 17),
                        'n_dep_ctc_age17': ctc & (e.dep_age == 17),
                        'n_dep_ctc_newborn': ctc & (e.dep_age == 0),
                        'n_dep_cdctc': e.dep_age < 13, 'n_dep_all': True})
    out = out.groupby(['claimant_tu_id', 'part']).sum().astype(int)
    out['n_dep_odc'] = out.n_dep_all - out.n_dep_ctc_young - out.n_dep_ctc_old
    return out


def dependent_slots(wide, cg):
    """Affordability-Index keys dependent returns off the original partition,
    even when a later claim optimization has changed the claimant."""
    mask = cg.dependent & wide.caregiver_unit.ne(1)
    unit = wide.index[mask]
    key = cg.loc[mask, 'tu_id'] + '-D' + wide.loc[mask, 'hhm_id_pc'].astype('int64').astype(str)
    return wide.loc[mask, ['hh_id', 'parent_unit_id']].assign(
        unit=unit, return_slot=3, id=2 * len(wide) + unit, tu_id=key, part=0,
        has_return=True, cg_moves=True, cg_role='primary')


def calculator_records(filed, fed, dependent_fed, cg, sig, snap, base, tax_dir):
    """Overlay actual records. A dependent without an own return starts with
    a blank single return, never a copy of the claimant's income or credits."""
    dep = filed.return_slot.eq(3).to_numpy()
    main = fed.set_index(['tu_id', 'part'])
    rows = main.loc[pd.MultiIndex.from_frame(filed.loc[~dep, ['tu_id', 'part']])].reset_index()
    if dependent_fed.tu_id.duplicated().any():
        raise ValueError('more than one return per dependent')
    own = dependent_fed.set_index('tu_id').reindex(filed.loc[dep, 'tu_id'])
    rows.index = filed.index[~dep]
    own = own.reset_index()
    own.index = filed.index[dep]
    rows = pd.concat([rows, own]).loc[filed.index].reset_index(drop=True)
    rows['row'] = filed.id.to_numpy()
    missing = rows.donor_id.isna()
    if (missing & ~dep).any():
        raise ValueError('missing donor on a primary return')
    actual = rows.loc[~missing].astype({'donor_id': 'int64'})
    donors = rt.read_donors(snap, base, actual.donor_id, tax_dir)
    rec = rt.overlay(actual, sig, donors)
    rec.index = actual.index
    rec = rec.reindex(rows.index, fill_value=0.0)
    unit = filed.unit.to_numpy()[missing]
    rec.loc[missing, 'id'] = rows.loc[missing, 'row']
    rec.loc[missing, ['filing_status', 'dep_status']] = 1
    rec.loc[missing, 'age1'] = cg.loc[unit, 'AGE'].to_numpy()
    rec.loc[missing, 'male1'] = cg.loc[unit, 'SEX'].eq(1).to_numpy(float)
    rec.loc[missing, ['age2', 'dep_age1', 'dep_age2', 'dep_age3']] = np.nan
    rows.loc[missing, 'mars'] = 1
    rows.loc[missing, 'hhwt'] = cg.loc[unit, 'HHWT'].to_numpy()
    rows.loc[missing, ['filer', 'y_wages', 'y_wages_box1', 'acs_wages_box1']] = 0
    if (rec.loc[dep, ['dep_status', 'filing_status', 'n_dep', 'n_dep_eitc']].to_numpy() != [1, 1, 0, 0]).any():
        raise ValueError('dependent caregiver must be single with no claims')
    # Slot 3 replaces all own business earnings from the ACS work choice.
    for line in SE_LINES + ('part_se',):
        rec.loc[dep, [line + '1', line + '2']] = 0.0
    rec.loc[dep, ['se_health', 'keogh_contr']] = 0.0
    return rows, rec, int(missing.sum())


def reconcile_earnings(meta, u, choices, rec, joint, moves, se_proxy, cg_se_obs):
    """Handle positive survey work that a donor + dollar change would erase.

    Anchor the whole work schedule (including 1% raises) to the same observed
    amount. Use survey earnings directly only where the donor has no anchor.
    All arrays follow filed-record order. The partner's amount stays fixed.
    """
    dependent = np.asarray(meta['return_slot']) == 3
    wages = (rec.wages1 + rec.wages2).to_numpy()
    gross = wages + meta['y_gap']
    cw, cs = u.wages_obs.to_numpy(float), u.se_obs.to_numpy(float)
    other = np.where(joint, u.wages_partner + u.se_partner.clip(lower=0), 0.)
    partnership = np.where(meta['cg_slot'] == 2, rec.part_se2, rec.part_se1)
    ordinary = moves & ~dependent
    se_only = ordinary & (cs > 0) & (cw == 0)
    # When all labor income is on the wage line, apportion the gross dollars
    # before moving the caregiver's share to Schedule C. Do not add a second
    # copy of those dollars. Leave the partner's share of pretax wages in MAGI.
    # Existing partnership earnings preclude imputing missing business
    # income. They do not preclude scaling an existing Schedule C below.
    missing_business = (cg_se_obs == 0) & (partnership == 0)
    transfer = se_only & missing_business & (wages > 0)
    share = np.divide(cs, cs + other, out=np.zeros(len(u)), where=transfer)
    meta['wages_other'][transfer] = (wages * (1 - share))[transfer]
    meta['y_gap'][transfer] *= 1 - share[transfer]
    meta['wages_cg_obs'][transfer] = 0.
    # Small positive donors can also hit zero under the additive rule. In
    # that case keep the observed return and scale both working choices.
    clipped = np.zeros(len(u), dtype=bool)
    for s in ('pt', 'ft'):
        clipped |= (choices[s].se_choice.to_numpy() > 0) & (cg_se_obs + meta[f'se_change.{s}'] <= 0)
    scale = ordinary & ~se_proxy & (cs > 0) & (cg_se_obs > 0) & clipped
    no_labor = ordinary & (wages == 0) & missing_business & ~se_proxy
    fallback = no_labor & ((cw > 0) | (cs > 0))
    direct = dependent | fallback
    se_anchor = np.where(transfer, gross * share, cg_se_obs)
    se_rate = np.divide(se_anchor, cs, out=np.zeros(len(u)), where=transfer | scale)
    # A dependent's return uses only that person's wage conversion, never
    # the claimant's premium tier. With no donor, assume no pretax deductions.
    taxable = np.divide(wages, gross, out=np.ones(len(u)), where=(wages > 0) & (gross > 0))
    meta['wages_cg_obs'][direct] = 0.
    meta['y_gap'][direct] = 0.
    meta['wages_other'][direct] = 0.
    for s in STATES:
        st = choices[s]
        gross_s = np.zeros(len(u)) if s == 'none' else st.ref_wages.to_numpy() * st.wages_choice.to_numpy()
        se_s = np.zeros(len(u)) if s == 'none' else st.se_choice.to_numpy()
        meta[f'wages_cg.{s}'][transfer] = 0.
        meta[f'gross_change.{s}'][transfer] = 0.
        meta[f'se_change.{s}'][transfer | scale] = (se_rate * se_s - cg_se_obs)[transfer | scale]
        meta[f'wages_cg.{s}'][direct] = (taxable * gross_s)[direct]
        meta[f'gross_change.{s}'][direct] = gross_s[direct]
        meta[f'se_change.{s}'][direct] = (st.ref_se.to_numpy() * se_s)[direct]
        # The income run's filing decision cannot describe synthetic earnings.
        meta[f'observed.{s}'][direct | transfer] = False
    return {'wages reassigned to caregiver business': int(transfer.sum()),
            'caregiver business scaled to prevent clipping': int(scale.sum()),
            'no donor labor income, ACS fallback': int(fallback.sum())}


def main(config_path, interface_dir, out_dir, base):
    cfg = yaml.safe_load(open(config_path))
    snap = cfg['affordability_index']['snapshot']
    # The ACS role flag is separate from the income run's filing decision (donor_filer).
    states = pd.read_csv(f'{interface_dir}/acs_tax_states_{base}.csv').rename(
        columns={'filer_pc': 'pc_is_primary_or_spouse'})
    children = pd.read_csv(f'{interface_dir}/acs_children_{base}.csv')
    # Restrict shells to modeled parent units (those with at least one child under 5)
    u5_units = children.loc[children.age < 5, ['hh_id', 'parent_unit_id']].drop_duplicates()
    states = states.merge(u5_units, on=['hh_id', 'parent_unit_id'], how='inner')
    children = children[children.age < 5].reset_index(drop=True)
    fed = rt.read_federal(snap, base)
    sig = rt.read_signatures(snap, base)
    dependent_fed = fed[fed.is_dependent_return]
    fed = fed[~fed.is_dependent_return].copy()
    persons = pq.read_table(f'{snap}/{base}/tax_units_{base}.parquet',
                            columns=['SERIAL', 'PERNUM', 'hh_id', 'tu_id', 'person_role', 'AGE', 'SEX', 'HHWT']).to_pandas()
    persons = persons.astype({'SERIAL': 'int64', 'PERNUM': 'int64'})
    if persons.duplicated(['SERIAL', 'PERNUM']).any():
        raise ValueError('two persons share a household serial and person number')
    deps = dependents(copy_links(cfg, base, out_dir), base, fed)
    counts = dependent_counts(deps)

    # -- the return each person is on ---------------------------------------
    persons = persons[persons.SERIAL.isin(states.hh_id.unique())].copy()
    d = deps.set_index(['hh_id', 'dep_pernum'])[['claimant_tu_id', 'part']]
    if d.index.duplicated().any():
        raise ValueError('a person is claimed on two returns')
    d = d.reindex(pd.MultiIndex.from_frame(persons[['hh_id', 'PERNUM']]))
    persons['dependent'] = d.claimant_tu_id.notna().to_numpy()
    persons['ret_tu'] = np.where(persons.dependent, d.claimant_tu_id.to_numpy(), persons.tu_id)
    two = set(fed.loc[fed.part.isin([1, 2]), 'tu_id'])
    whole_part = fed.drop_duplicates('tu_id').set_index('tu_id').part
    persons['ret_part'] = np.select(
        [persons.dependent, persons.ret_tu.isin(two) & persons.person_role.eq('spouse'), persons.ret_tu.isin(two)],
        [d.part.to_numpy(), 2, 1], persons.ret_tu.map(whole_part))
    persons['has_return'] = persons.ret_part.notna()
    # a person neither filer, spouse nor claimed dependent is on no return
    persons.loc[~persons.dependent & ~persons.person_role.isin(['primary', 'spouse']), 'has_return'] = False
    persons['ret_part'] = persons.ret_part.fillna(0).astype(int)
    p = persons.set_index(['SERIAL', 'PERNUM'])[['ret_tu', 'ret_part', 'has_return', 'dependent',
                                                'person_role', 'tu_id', 'AGE', 'SEX', 'HHWT']]

    def on_return(hh, pernum):
        found = p.reindex(pd.MultiIndex.from_arrays([hh, pernum]))
        if found.ret_tu.isna().any():
            raise ValueError(f'{int(found.ret_tu.isna().sum())} people are not in the tax-unit file')
        found['has_return'] = found.has_return.astype(bool)
        found['dependent'] = found.dependent.astype(bool)
        return found.reset_index(drop=True)

    # -- parent units, two slots ---------------------------------------------
    wide = states.drop(columns=['emp_state', 'wages_choice', 'se_choice', 'earnings_pc', 'box1_state'])
    wide = wide.drop_duplicates(['hh_id', 'parent_unit_id']).reset_index(drop=True)
    cg = on_return(wide.hh_id, wide.hhm_id_pc.astype('int64'))
    other_pn = np.where(wide.primary_caregiver.eq(1), wide.hhm_id2, wide.hhm_id1)
    has_other = pd.notna(other_pn)
    units1 = wide[['hh_id', 'parent_unit_id']].assign(return_slot=1, tu_id=cg.ret_tu, part=cg.ret_part,
                                                      has_return=cg.has_return, unit=wide.index)
    units1['cg_moves'] = (cg.has_return & ~cg.dependent & wide.caregiver_unit.ne(1)
                          & wide.pc_is_primary_or_spouse.fillna(1).ne(0))
    units1['cg_role'] = cg.person_role
    o = on_return(wide.hh_id[has_other], other_pn[has_other].astype('int64'))
    units2 = wide.loc[has_other, ['hh_id', 'parent_unit_id']].reset_index().rename(columns={'index': 'unit'})
    units2 = units2.assign(return_slot=2, tu_id=o.ret_tu, part=o.ret_part, has_return=o.has_return, cg_moves=False, cg_role='')
    first = units1.set_index('unit')
    same = (first.tu_id.reindex(units2.unit).to_numpy() == units2.tu_id) & \
           (first.part.reindex(units2.unit).to_numpy() == units2.part)
    units2 = units2[~same.to_numpy()]
    slots = pd.concat([units1, units2], ignore_index=True).sort_values(['unit', 'return_slot']).reset_index(drop=True)
    slots['id'] = slots.unit * 2 + slots.return_slot - 1   # same id in every work state and year: same random draws

    # -- calculator records ---------------------------------------------------
    # Only the original slots participate in the child claim lookup below.
    extras = dependent_slots(wide, cg)
    filed = pd.concat([slots[slots.has_return], extras], ignore_index=True)
    if filed.id.duplicated().any():
        raise ValueError('return slots must have distinct calculator IDs')
    rows, rec, synthetic = calculator_records(filed, fed, dependent_fed, cg, sig, snap, base, cfg['tax_data']['dir'])
    keep = sorted(set(needed_columns()) & set(rec.columns) | set(MAGI_COLUMNS) | {'id', 'ei_prior_yr', 'care_exp'})
    out = rec[keep].copy()
    out.index = filed.index
    cnt = counts.reindex(pd.MultiIndex.from_frame(filed[['tu_id', 'part']])).fillna(0).astype(int)
    meta = {'hh_id': filed.hh_id, 'parent_unit_id': filed.parent_unit_id, 'return_slot': filed.return_slot,
            'tu_id': filed.tu_id, 'part': filed.part, 'mars': rows.mars.to_numpy(), 'donor_filer': rows.filer.to_numpy(),
            'hhwt': rows.hhwt.to_numpy(), 'cg_moves': filed.cg_moves,
            'y_gap': np.maximum(rows.y_wages - rows.y_wages_box1, 0.0).to_numpy(copy=True)}
    meta.update({c: cnt[c].to_numpy() for c in ('n_dep_ctc_young', 'n_dep_ctc_old', 'n_dep_ctc_age17',
                                                'n_dep_ctc_newborn', 'n_dep_odc', 'n_dep_cdctc')})

    # -- earner slots ---------------------------------------------------------
    u = wide.loc[filed.unit].reset_index(drop=True)
    moves = filed.cg_moves.to_numpy()
    joint = rows.mars.eq(2).to_numpy()
    cg_slot = np.where(moves & joint & filed.cg_role.eq('spouse').to_numpy(), 2, np.where(moves, 1, 0))
    W = rec.wages1.to_numpy() + rec.wages2.to_numpy()
    puf_se = sum(rec[f'{line}1'].to_numpy() + rec[f'{line}2'].to_numpy() for line in SE_LINES)
    cw, pw = u.wages_obs.to_numpy(float), u.wages_partner.to_numpy(float)
    pw = np.where(joint, pw, 0.0)
    acs = cw + pw
    donor_cg = np.where(cg_slot == 2, rec.wages2, rec.wages1)
    with np.errstate(invalid='ignore', divide='ignore'):
        share = np.where(~joint, 1.0, np.where(acs > 0, cw / acs, np.where(W > 0, donor_cg / W, 0.0)))
    cg_w = W * share
    k = np.where((rows.acs_wages_box1.to_numpy() > 0) & (rows.y_wages_box1.to_numpy() > 0),
                 rows.y_wages_box1 / rows.acs_wages_box1.replace(0, np.nan), 1.0)
    meta['cg_slot'] = cg_slot
    meta['wages_cg_obs'] = np.where(moves, cg_w, 0.0)
    meta['wages_other'] = np.where(moves, W - cg_w, 0.0)
    # tips, overtime and retirement contributions per dollar of the return's wages
    for part in WAGE_PARTS:
        total = rec[f'{part}1'].to_numpy() + rec[f'{part}2'].to_numpy()
        meta[f'rate_{part}'] = np.where(W > 0, total / np.where(W > 0, W, 1), 0.0)
    # self-employment lines by earner: ACS SE shares; when the donor holds earnings in SE rather than
    # wages (W <= 0, puf_se > 0), split by total ACS earnings so a wage earner's Schedule C moves too
    cs, ps = u.se_obs.abs().to_numpy(float), np.where(joint, u.se_partner.abs().to_numpy(float), 0.0)
    se_share_std = np.where(~joint, 1.0, np.where(cs + ps > 0, cs / np.where(cs + ps > 0, cs + ps, 1), 0.0))
    earn_cg, earn_tot = cw + cs, cw + pw + cs + ps
    se_share_w0 = np.where(~joint, 1.0, np.where(earn_tot > 0, earn_cg / np.where(earn_tot > 0, earn_tot, 1), 0.0))
    se_share = np.where((W <= 0) & (puf_se > 0), se_share_w0, se_share_std)
    meta['se_cg_share'] = se_share
    # wage-reporting caregivers matched to a zero-wage Schedule C/farm donor scale Schedule C instead of wages
    se_proxy = moves & (W <= 0) & (puf_se > 0) & (cw > 0)
    cg_se_obs = puf_se * se_share
    acs_cg_obs = cw + np.maximum(u.se_obs.to_numpy(float), 0.0)
    k_se = np.where(se_proxy, np.minimum(cg_se_obs / np.where(acs_cg_obs > 0, acs_cg_obs, 1.0), 1.0), 0.0)

    gross_ref = u.ref_wages.to_numpy(float)
    by_state = states.set_index(['hh_id', 'parent_unit_id', 'emp_state'])
    choices = {}
    for s in STATES:
        st = by_state.loc[pd.MultiIndex.from_arrays([u.hh_id, u.parent_unit_id, [s] * len(u)])]
        choices[s] = st
        observed = (st.employment_observed.to_numpy() == s) & (s != 'none')
        d_box1 = k * (st.box1_state.to_numpy() - st.box1_obs.to_numpy())
        w = 0.0 if s == 'none' else np.maximum(cg_w + np.where(observed, 0, d_box1), 0)
        meta[f'wages_cg.{s}'] = np.where(moves & ~se_proxy, w, 0.0)
        meta[f'gross_change.{s}'] = np.where(moves & ~se_proxy & ~observed, gross_ref * (st.wages_choice - st.wages_obs), 0.0)
        se_std = np.where(moves & ~observed, st.ref_se * (st.se_choice - st.se_obs), 0.0)
        se_prx = 0.0 if s == 'none' else np.where(~observed, k_se * (st.earnings_pc.to_numpy() - acs_cg_obs), 0.0)
        meta[f'se_change.{s}'] = np.where(se_proxy, se_prx, se_std)
        meta[f'earnings_pc.{s}'] = st.earnings_pc.to_numpy()
        obs = st.employment_observed.to_numpy()
        meta[f'observed.{s}'] = (s != 'none') & ((obs == s) | (obs + '_101' == s))
    diagnostics = reconcile_earnings(meta, u, choices, rec, joint, moves, se_proxy, cg_se_obs)
    meta = pd.DataFrame({k_: np.asarray(v) for k_, v in meta.items()}, index=filed.index)
    out = pd.concat([out, meta.add_prefix('m.')], axis=1)

    # parent units' slots with no return
    empty = slots[~slots.has_return]
    empty = pd.DataFrame({'id': empty.id, 'm.hh_id': empty.hh_id, 'm.parent_unit_id': empty.parent_unit_id,
                          'm.return_slot': empty.return_slot, 'm.tu_id': empty.tu_id, 'm.part': 0, 'm.mars': 0})
    for s in STATES:
        st = by_state.loc[pd.MultiIndex.from_arrays([empty['m.hh_id'], empty['m.parent_unit_id'], [s] * len(empty)])]
        empty[f'm.earnings_pc.{s}'] = st.earnings_pc.to_numpy()
    out = pd.concat([out, empty], ignore_index=True).sort_values('id').reset_index(drop=True)
    out.to_parquet(f'{out_dir}/records_{base}.parquet', index=False)

    # -- which slot claims each child -----------------------------------------
    kids = children[['hh_id', 'parent_unit_id', 'child_id', 'age']].reset_index(drop=True)
    ret = on_return(kids.hh_id, kids.child_id.astype('int64'))
    kids['tu_id'], kids['part'] = ret.ret_tu.to_numpy(), ret.ret_part.to_numpy()
    ok = (ret.has_return & ret.dependent).to_numpy()
    link = slots.loc[slots.has_return, ['hh_id', 'parent_unit_id', 'return_slot', 'tu_id', 'part']]
    kids = kids.merge(link, on=['hh_id', 'parent_unit_id', 'tu_id', 'part'], how='left')
    kids['claim_slot'] = np.where(ok, kids.return_slot, np.nan)
    kids['claim_slot'] = kids.claim_slot.fillna(0).astype(int)
    kids[['hh_id', 'parent_unit_id', 'child_id', 'age', 'claim_slot', 'tu_id', 'part']].to_parquet(
        f'{out_dir}/people_{base}.parquet', index=False)

    # -- coverage -----------------------------------------------------------------
    f = out[out['m.mars'] > 0]
    young = kids[kids.age < 5]
    shared = f.duplicated(['m.tu_id', 'm.part'], keep=False)
    table = {
        'parent units': len(wide), 'return slots': len(out), 'units with a partner return': len(units2),
        'dependent caregiver returns': len(extras), 'of which synthetic': synthetic,
        **diagnostics,
        'slots with no return (mars 0)': int((out['m.mars'] == 0).sum()),
        'slots whose return never moves': int((~f['m.cg_moves'].astype(bool)).sum()),
        'slots: joint': int((f['m.mars'] == 2).sum()), 'slots: single or head, one return': int((f['m.mars'].isin([1, 4]) & (f['m.part'] == 0)).sum()),
        'slots: separate': int((f['m.mars'] == 3).sum()), 'slots: unmarried split couple': int((f['m.mars'].isin([1, 4]) & (f['m.part'] > 0)).sum()),
        'slots: four or more dependents': int((f.n_dep > 3).sum()),
        'returns under two or more parent units': int(f.loc[shared].drop_duplicates(['m.tu_id', 'm.part']).shape[0]),
        'children under 5': len(young), 'children under 5 on slot 1': int((young.claim_slot == 1).sum()),
        'children under 5 on slot 2': int((young.claim_slot == 2).sum()), 'children under 5 on no return of the unit': int((young.claim_slot == 0).sum()),
        'moving single returns with donor wages but no ACS wages': int((f['m.cg_moves'].astype(bool) & (f['m.mars'] != 2) & (f['m.wages_cg_obs'] > 0)
                                                                     & (f['m.observed.pt'].astype(bool) | f['m.observed.ft'].astype(bool))
                                                                     & (f['m.earnings_pc.pt'].fillna(0) + f['m.earnings_pc.ft'].fillna(0) == 0)).sum()),
        'moving returns with partnership self-employment': int((f['m.cg_moves'].astype(bool) & ((f.part_se1 != 0) | (f.part_se2 != 0))).sum()),
    }
    table = pd.DataFrame({'base': base, 'case': list(table), 'n': list(table.values())})
    table.to_csv(f'{out_dir}/coverage_{base}.csv', index=False)
    print(table.to_string(index=False))


if __name__ == '__main__':
    main(sys.argv[1], sys.argv[2], sys.argv[3], int(sys.argv[4]))
