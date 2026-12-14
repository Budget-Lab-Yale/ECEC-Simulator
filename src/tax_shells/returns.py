"""Affordability-Index federal returns as calculator records.

Each ACS return is a Tax-Data record (its donor) with the ACS unit's filing
status, dependents and ages written over it, as Affordability-Index's
overlay_signature() (R/03_income/06_tax_contrib.R) does.
"""

from pathlib import Path

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

FEDERAL_COLUMNS = ['hh_id', 'tu_id', 'part', 'mars', 'filer', 'is_dependent_return', 'donor_id', 'sig_id',
                   'hhwt', 'n_dep', 'agi', 'txbl_ss', 'y_wages', 'y_wages_box1', 'y_social_security',
                   'acs_wages_box1', 'wage_premium_tier']
SIGNATURE_COLUMNS = ['mars', 'n_dep', 'dep_age1', 'dep_age2', 'dep_age3', 'dep_ctc1', 'dep_ctc2', 'dep_ctc3',
                     'age1', 'age2', 'n_qc_eitc', 'dep_status']


def federal_path(snapshot, base):
    return Path(snapshot) / str(base) / 'files' / f'B_m1_{base}_federal.parquet'


def read_federal(snapshot, base, extra=()):
    """Every return of implicate 1, with a stable row number `row`."""
    frame = pq.read_table(federal_path(snapshot, base), columns=FEDERAL_COLUMNS + list(extra)).to_pandas()
    frame['row'] = np.arange(len(frame))
    frame['donor_id'] = frame['donor_id'].astype('int64')
    frame['is_dependent_return'] = frame['is_dependent_return'].astype(bool)
    return frame


def read_signatures(snapshot, base):
    sig = pq.read_table(Path(snapshot) / str(base) / 'contrib' / f'signatures_{base}.parquet').to_pandas()
    return sig.set_index('sig_id')[SIGNATURE_COLUMNS]


def read_donors(snapshot, base, ids, tax_data_dir):
    """Donor rows in Tax-Data form: the income run's pool, then the Tax-Data
    year file for donors dropped from the pool after the run."""
    ids = np.unique(np.asarray(ids, dtype='int64'))
    pool = pq.read_table(Path(snapshot) / str(base) / 'contrib' / f'donor_pool_{base}.parquet').to_pandas()
    pool['id'] = pool['id'].astype('int64')
    pool = pool[pool['id'].isin(ids)]
    missing = np.setdiff1d(ids, pool['id'].to_numpy())
    if len(missing):
        extra = []
        for chunk in pd.read_csv(Path(tax_data_dir) / f'tax_units_{base}.csv', chunksize=100_000, low_memory=False):
            extra.append(chunk[chunk['id'].isin(missing)])
        extra = pd.concat(extra)
        print(f'  {len(missing)} donors not in the pool, {len(extra)} found in Tax-Data')
        pool = pd.concat([pool, extra[[c for c in extra.columns if c in pool.columns]]], ignore_index=True)
    missing = np.setdiff1d(ids, pool['id'].to_numpy())
    if len(missing):
        raise ValueError(f'{len(missing)} donors are in neither the pool nor Tax-Data {base}, for example {missing[:5]}')
    return pool.set_index('id')


def overlay(rows, signatures, donors, dep_ssn=1):
    """Calculator records, one per row of `rows` and in its order. `id` is set
    to the row's `row`; callers that need another key overwrite it."""
    sig = signatures.loc[rows['sig_id']].reset_index(drop=True)
    if (sig['mars'].to_numpy() != rows['mars'].to_numpy()).any():
        raise ValueError('a return\'s filing status differs from its signature')
    rec = donors.loc[rows['donor_id']].reset_index(drop=True)
    if (rec['filing_status'].to_numpy() != sig['mars'].to_numpy()).any():
        raise ValueError('a donor\'s filing status differs from the return\'s')
    rec = rec.drop(columns=[c for c in ('donor_vintage', 'rng_rank') if c in rec.columns])
    missing_if_negative = lambda x: x.astype(float).where(x >= 0)
    new = {'n_dep': sig['n_dep'].astype(float), 'n_dep_eitc': sig['n_qc_eitc'].astype(float),
           'age1': sig['age1'].astype(float), 'age2': missing_if_negative(sig['age2']),
           'dep_status': sig['dep_status'].astype(float)}
    for k in (1, 2, 3):
        age = missing_if_negative(sig[f'dep_age{k}'])
        new[f'dep_age{k}'] = age
        new[f'dep_ctc{k}'] = np.where(age.notna(), sig[f'dep_ctc{k}'], 0).astype(float)
        new[f'dep_ssn{k}'] = np.where(age.notna(), dep_ssn, 0).astype(float)
    for k, v in new.items():
        rec[k] = np.asarray(v)
    numeric = rec.columns
    rec[numeric] = rec[numeric].apply(pd.to_numeric, errors='coerce').astype(float)
    rec['id'] = rows['row'].to_numpy('int64')
    return rec.copy()
