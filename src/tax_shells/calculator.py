"""Run the pinned calculator on a table of records.

Import this only from a process whose PYTHONPATH is the pinned copy's src/ and
whose working directory is the pinned copy (the calculator reads its law and
calibration files by relative path). `launch.sh` sets both.
"""

import dataclasses
import os
from pathlib import Path

import numpy as np
import pandas as pd

BATCH_ROWS = 100_000

# Law sections whose values by filing status go into credit_params.csv
CREDIT_SECTIONS = ('cdctc', 'ctc', 'eitc')


def required_columns():
    """Tax-Data columns a record must have."""
    from taxmodel.frame import build_frame, prepare
    from taxmodel.run.batch import MADE_BY_THE_MODEL
    from taxmodel.taxes import statutory_order

    need = set(statutory_order.RECORD_COLUMNS) | set(build_frame.FRAME_STEP_RECORD_COLUMNS)
    # the net-worth step reads the balance sheet
    need |= set(statutory_order.ESTATE_RECORD_COLUMNS)
    need -= MADE_BY_THE_MODEL | set(prepare.DRAW_COLUMNS)
    return need


def needed_columns():
    """Columns to carry: the required ones and the totals they are split from."""
    from taxmodel.frame import prepare

    return sorted(required_columns() | set(prepare.OVERLAPPING_COLUMNS))


class Calculator:
    """One law year, loaded once. `run(records)` returns the chain's columns."""

    def __init__(self, year, alternative=None, seed=76):
        import taxmodel
        from taxmodel.config import check_toolchain
        from taxmodel.frame import build_frame
        from taxmodel.scenario import law_by_year, provenance
        from taxmodel.taxes import statutory_order

        where = Path(taxmodel.__file__).resolve()
        here = Path.cwd().resolve()
        if here not in where.parents:
            raise RuntimeError(f'taxmodel was imported from {where}, not from the pinned copy {here}. '
                               'Run through src/tax_shells/launch.sh.')
        check_toolchain()
        growth, self.index_source = provenance.index_series()
        scenario = provenance.load_scenario([year], alternative=alternative, growth=growth)
        series = law_by_year.bind_annual_laws(scenario.values, scenario.years, [year])
        self.year, self.seed, self.alternative = year, seed, alternative
        self.annual = series.by_year[0]
        self.double_run = statutory_order.charity_double_run_applies(self.annual.calculator)
        self.builder = build_frame.make_frame_builder(scenario.indexes, scenario.cluster_death_weight_cap)

    def run(self, records, keep=None):
        """Taxes for records with unique `id`s. `keep` limits the columns returned."""
        parts = []
        for start in range(0, len(records), BATCH_ROWS):
            parts.append(self._run_batch(records.iloc[start:start + BATCH_ROWS], keep))
        return pd.concat(parts, ignore_index=True)

    def _run_batch(self, frame, keep):
        from taxmodel.frame import prepare
        from taxmodel.run import batch

        frame = prepare.add_zero_carryovers_where_absent(frame)
        if not frame['id'].is_unique:
            raise ValueError('record ids are not unique')
        missing = sorted(required_columns() - set(frame.columns))
        if missing:
            raise ValueError(f'records lack columns the calculator reads: {missing}')
        columns = sorted((set(needed_columns()) & set(frame.columns)) | {'id'})
        frame = frame[columns]
        taxes, _, _ = batch.run_chain(frame, self.year, self.annual, self.builder,
                                      self.double_run, self.seed, False)
        out = {'id': frame['id'].to_numpy(np.int64)}
        for k, v in taxes.items():
            if keep is None or k in keep:
                out[k] = np.asarray(v, dtype=np.float64)
        return pd.DataFrame(out)

    def credit_params(self):
        """Statutory credit parameters by filing status, long form."""
        rows = []
        for section in CREDIT_SECTIONS + ('std_ded', 'liab'):
            law = getattr(self.annual.calculator, section)
            for field in dataclasses.fields(law):
                value = np.asarray(getattr(law, field.name), dtype=np.float64)
                if value.ndim == 0:
                    value = np.broadcast_to(value, (4,))
                value = value.reshape(4, -1)
                for status in range(4):
                    for slot in range(value.shape[1]):
                        name = field.name if value.shape[1] == 1 else f'{field.name}.{slot + 1}'
                        rows.append((self.year, status + 1, section, name, value[status, slot]))
        return pd.DataFrame(rows, columns=['year', 'filing_status', 'credit', 'param', 'value'])


def calculator_root():
    return Path(os.environ['ECEC_CALCULATOR'])
