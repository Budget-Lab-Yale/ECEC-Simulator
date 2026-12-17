"""Synthetic checks for caregiver work choices. No survey or tax data required."""
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

from base_records import STATES, calculator_records, dependent_slots, reconcile_earnings
from build_year import filing_decision, in_state


class CaregiverTest(unittest.TestCase):
    def test_dependent_id_and_pinned_unit(self):
        u = pd.DataFrame(dict(hh_id=[10, 20, 30], parent_unit_id=[1, 1, 1],
                              hhm_id_pc=[2, 3, 4], caregiver_unit=[0, 1, 0]))
        cg = pd.DataFrame(dict(dependent=[False, True, True], tu_id=['a', 'b', 'c'],
                               ret_tu=['a', 'b', 'different-claimant']))
        slots = dependent_slots(u, cg)
        self.assertEqual(slots.tu_id.tolist(), ['c-D4'])
        self.assertEqual(slots.return_slot.tolist(), [3])
        self.assertGreater(slots.id.iloc[0], 2 * len(u) - 1)

    def test_interleaved_returns(self):
        filed = pd.DataFrame(dict(unit=[0, 0, 1], id=[4, 0, 5], return_slot=[3, 1, 3],
                                  tu_id=['a-D2', 'a', 'b-D3'], part=0))
        cg = pd.DataFrame(dict(AGE=[20, 19], SEX=[2, 1], HHWT=[100, 200]))
        fed = pd.DataFrame(dict(tu_id=['a', 'b-D3'], part=0, donor_id=[31, 45], mars=1))
        def overlay(rows, sig, donors):
            self.assertEqual(rows.donor_id.tolist(), [31, 45])
            return pd.DataFrame(dict(id=rows.row.to_numpy(), filing_status=1, dep_status=[0, 1],
                                     n_dep=[2, 0], n_dep_eitc=[1, 0], age1=[50, 19],
                                     se_health=[100, 200], keogh_contr=[35, 60], txbl_int=[42, 10]))

        with patch('base_records.rt.read_donors'), patch('base_records.rt.overlay', overlay):
            rows, rec, missing = calculator_records(filed, fed.iloc[:1], fed.iloc[1:], cg, None, '', 2024, '')
        self.assertEqual(missing, 1)
        self.assertEqual(rec.id.tolist(), filed.id.tolist())
        self.assertEqual(rec.age1.tolist(), [20, 50, 19])
        self.assertEqual(rec.txbl_int.tolist(), [0, 42, 10])
        self.assertEqual(rec.se_health.tolist(), [0, 100, 0])
        self.assertEqual(rec.keogh_contr.tolist(), [0, 35, 0])

    def test_filing(self):
        params = pd.DataFrame(dict(credit='std_ded', filing_status=1,
                                   param=['value', 'dep_floor', 'bonus'], value=[14600, 1300, 1950]))
        rec = pd.DataFrame(dict(filing_status=1, dep_status=[1, 1, 1, 0, 0, 0], age1=20))
        m = pd.DataFrame({'cg_moves': True, 'donor_filer': 0, 'observed.ft': [False] * 5 + [True]})
        t = pd.DataFrame(dict(gross_inc=[1300, 1301, 100, 1301, 15000, 100],
                              ei=[0, 0, 100, 0, 0, 100], se1=0, se2=0))
        self.assertEqual(filing_decision(rec, m, t, 'ft', params).tolist(), [0, 1, 1, 0, 1, 0])

    def test_work_choices(self):
        # A joint wage-only donor, a blank donor, a small business donor,
        # a fixed claimant, a dependent's own return, and an ordinary return.
        n = 6
        u = pd.DataFrame(dict(wages_obs=[0, 0, 0, 0, 20000, 0], se_obs=[20000, 20000, 20000, 20000, 0, 20000],
                              wages_partner=[60000, 0, 0, 0, 0, 0], se_partner=0))
        rec = pd.DataFrame(0., index=u.index, columns=[
            f'{k}{i}' for i in (1, 2) for k in ('wages', 'sole_prop', 'farm', 'part_se', 'tips',
                                               'ot', 'trad_contr_er', 'tips_lh')] + ['se_health', 'keogh_contr'])
        rec['wages1'] = [72000, 0, 0, 80000, 0, 0]
        rec['sole_prop1'] = [0, 0, 6000, 0, 0, 22000]
        rec.loc[2, 'part_se1'] = 800.
        u.loc[0, 'se_partner'] = -4000.
        u.loc[2, 'wages_obs'] = 5000.
        moves = np.array([True, True, True, False, True, True])
        m = dict(return_slot=[1, 1, 1, 1, 3, 1], cg_moves=moves,
                 cg_slot=np.array([2, 1, 1, 0, 1, 1]), y_gap=np.array([8000., 0, 0, 0, 0, 0]),
                 wages_cg_obs=np.zeros(n), wages_other=rec.wages1.to_numpy(float, copy=True),
                 se_cg_share=np.ones(n), rate_tips=0., rate_ot=0., rate_trad_contr_er=0.)
        choices = {}
        for s, ratio in zip(STATES, [0., .5, 1., .505, 1.01]):
            choices[s] = u.assign(wages_choice=u.wages_obs * ratio, se_choice=u.se_obs * ratio,
                                  ref_wages=1., ref_se=1.)
            m['se_change.' + s] = u.se_obs.to_numpy() * (ratio - 1.)
            m['gross_change.' + s] = np.zeros(n)
            m['wages_cg.' + s] = np.zeros(n)
            m['observed.' + s] = np.full(n, s.startswith('ft'))
        reconcile_earnings(m, u, choices, rec, np.arange(n) == 0, moves,
                           np.zeros(n, bool), rec.sole_prop1.to_numpy())
        self.assertEqual(m['y_gap'][0], 6000)
        self.assertFalse(m['observed.ft'][0])
        self.assertTrue(m['observed.ft'][2])
        # build_year.age applies wage growth to donor dollars before in_state.
        aged = rec * 1.25
        for s, ratio in zip(STATES, [0., .5, 1., .505, 1.01]):
            out = in_state(aged, pd.DataFrame(m), s, 1.25)
            self.assertEqual(out.wages1[0], 54000 * 1.25)
            self.assertEqual(out.sole_prop2[0], 20000 * ratio * 1.25)
            self.assertEqual(out.sole_prop1[1], 20000 * ratio * 1.25)
            self.assertAlmostEqual(out.sole_prop1[2], 6000 * ratio * 1.25)
            self.assertEqual(out.part_se1[2], 0 if s == 'none' else 800 * 1.25)
            self.assertEqual(out.wages1[3], 80000 * 1.25)
            self.assertEqual(out.wages1[4], 20000 * ratio * 1.25)
            self.assertAlmostEqual(out.sole_prop1[5], 0 if ratio == 0 else (22000 + (ratio - 1.) * 20000) * 1.25)


if __name__ == '__main__':
    unittest.main()
