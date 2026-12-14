"""Growth of each dollar input from the survey year to each projection year.

    python growth.py <config.yaml> <out_dir> <base>

For each Tax-Data dollar column: the total in the target year over the total in
the base year, both over the records present in both years and both at BASE-year
weights. Holding weights and records fixed leaves out Tax-Data's reweighting to
future populations, so a ratio is growth in dollars per record. Tagged
billionaires are left out; they are a handful of records with outsize totals.
Labor income does not use these ratios: wages, tips, overtime, retirement
contributions and self-employment grow with the model's hourly wage.

Writes <out_dir>/growth_<base>.csv: year, variable, ratio.
"""

import sys

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.csv as pc
import yaml

from calculator import needed_columns

LABOR = ('wages', 'wages1', 'wages2', 'tips', 'tips1', 'tips2', 'ot', 'ot1', 'ot2', 'trad_contr_er1', 'trad_contr_er2',
         'sole_prop', 'sole_prop1', 'sole_prop2', 'farm', 'farm1', 'farm2', 'part_se', 'part_se1', 'part_se2', 'ei_prior_yr')
NOT_DOLLARS = ('id', 'weight', 'filer', 'dep_status', 'filing_status', 'male1', 'male2', 'age1', 'age2', 'blind1', 'blind2',
               'n_dep', 'n_dep_eitc', 'dep_age1', 'dep_age2', 'dep_age3', 'dep_ssn1', 'dep_ssn2', 'dep_ssn3', 'dep_ctc1',
               'dep_ctc2', 'dep_ctc3', 'tips_lh1', 'tips_lh2', 'divorce_year', 'kg_lt_years_held', 'sstb_sole_prop',
               'sstb_part', 'sstb_scorp', 'sstb_farm', 'first_mort_year', 'second_mort_year', 'q_death1', 'q_death2',
               'forbes_flag', 'nols', 'kg_st_carryover', 'kg_lt_carryover')
BALANCE_SHEET = ('value.', 'basis.', 'accruals.')   # wealth, estate tax only: not read by anything kept


def dollar_columns():
    return [c for c in needed_columns()
            if c not in LABOR and c not in NOT_DOLLARS and not c.startswith(BALANCE_SHEET)]


def read_year(cfg, year, columns):
    path = f"{cfg['tax_data']['dir']}/tax_units_{year}.csv"
    with open(path) as f:
        have = f.readline().strip().replace('"', '').split(',')
    use = [c for c in columns if c in have]
    types = {c: pa.int64() if c == 'id' else pa.float64() for c in use}
    table = pc.read_csv(path, convert_options=pc.ConvertOptions(include_columns=use, column_types=types,
                                                                null_values=['NA', ''], strings_can_be_null=True))
    return table.to_pandas().set_index('id').sort_index()


def main(config_path, out_dir, base):
    cfg = yaml.safe_load(open(config_path))
    cols = dollar_columns()
    first = read_year(cfg, base, ['id', 'weight', 'forbes_flag'] + cols)
    first = first[first.forbes_flag.fillna(0).eq(0)]
    _, start, end = cfg['years'][str(base)]
    rows = []
    for year in range(max(start, base), end + 1):
        if year == base:
            rows += [(year, c, 1.0) for c in cols]
            continue
        later = read_year(cfg, year, ['id'] + cols)
        ids = first.index.intersection(later.index)
        w = first.weight.loc[ids].to_numpy()
        for c in cols:
            if c not in first or c not in later:
                rows.append((year, c, 1.0))
                continue
            a, b = first[c].loc[ids].fillna(0).to_numpy(), later[c].loc[ids].fillna(0).to_numpy()
            total = (w * a).sum()
            ratio = (w * b).sum() / total if total != 0 else 1.0
            if not np.isfinite(ratio) or ratio < 0:
                raise ValueError(f'{c} {base} to {year}: growth {ratio}')
            rows.append((year, c, ratio))
        print(f'  {year}: {len(ids):,} of {len(first):,} records in both years', flush=True)
    out = pd.DataFrame(rows, columns=['year', 'variable', 'ratio'])
    if base != start:
        out = pd.concat([pd.DataFrame({'year': base, 'variable': cols, 'ratio': 1.0}), out])
    out.drop_duplicates(['year', 'variable']).to_csv(f'{out_dir}/growth_{base}.csv', index=False)


if __name__ == '__main__':
    main(sys.argv[1], sys.argv[2], int(sys.argv[3]))
