# Tax shells

Precalculated federal taxes for every parent unit in the model. For each return, work choice, and simulation year, a shell holds the taxes and other amounts the model needs, with three credits left out: the child and dependent care credit (CDCTC), the child tax credit (CTC), and the earned income tax credit (EITC). The model computes those three itself (README, *Tax shells* and *Taxes in the model*).

The build runs on Bouchet only. It uses the IRS public use file, which cannot leave the cluster. Do not copy its output off the cluster or commit it.

## When to rebuild

- A full 1b run changes `acs_tax_states_<year>.csv`. A sampled calibration (`-a` below 100) reuses the original run's earnings and tax rows and needs no rebuild.
- John Iselin promotes a new income run. Every run checks this and stops.
- The calculator commit, Tax-Data vintage, or draw seed in `config/tax_shells.yaml` changes.
- The macro projections' wage growth changes.

Calibration must be rerun after a rebuild. A run that reuses older demand parameters stops.

## Inputs

`config/tax_shells.yaml` names the calculator commit (`tax-simulator-gpu`), the snapshot and live folder of the Affordability-Index income run, and the Tax-Data vintage. The other input is one 100 percent ACS interface per survey year: a run folder from `Rscript src/main.R -r <runscript> --nsece-year <year> --acs-only`.

Keep the full run's `acs_parent_units_<year>.csv` and `acs_tax_states_<year>.csv` in `<run id>/estimation/data` under the output root. Sampled runs use the run ID from the manifest to find both files. Use the default `-a 100` for a new shell build.

## Steps

Anyone in the pi_nrs36 group can run the build from their own clone. Every input in `config/tax_shells.yaml` is in a group-readable folder, and the calculator's Python is a shared environment. When the calculator commit changes, rebuild that environment on a login node with `src/tax_shells/make_env.sh <env_dir>`, and set `calculator.python` to the `<env_dir>/python` it writes. Put `<env_dir>` and the finished shells under the shared `model_data/ECEC-Simulator` folder, not in a personal folder.

`launch.sh <work_dir> <script.py> [arguments]` runs a step with the calculator's Python, on CPU. Submit everything but step 1 as Slurm jobs. `<work_dir>` holds intermediate files, and `<data>` is the ACS run's `estimation/data` folder.

| Step | Command | Needs |
|---|---|---|
| 1. Extract the calculator and write the laws with credits off | `python src/tax_shells/pin_calculator.py <work_dir>` | a few seconds |
| 2. Growth of each dollar amount, by year | `launch.sh <work_dir> growth.py $PWD/config/tax_shells.yaml <work_dir> <base>` | 48 GB, 15 minutes |
| 3. The model's wage growth, by year | `Rscript src/tax_shells/wage_growth.R <base> 2055 <work_dir>/wage_growth_<base>.csv` | seconds |
| 4. Calculator records for the parent units | `launch.sh <work_dir> base_records.py $PWD/config/tax_shells.yaml <data> <work_dir> <base>` | 48 GB, 10 minutes |
| 5. Shells for one year (a Slurm array over years) | `launch.sh <work_dir> build_year.py $PWD/config/tax_shells.yaml <work_dir> <base> <year>` | 32 GB, 15 minutes |
| 6. Companion files and manifest | `launch.sh <work_dir> finish.py $PWD/config/tax_shells.yaml <work_dir> <base> <data> <run id>` | 8 GB, 10 minutes |

Step 2 reads Tax-Data for every year from the base year to 2055. The copy of vintage `2026111310_rebuild_issue33` in `tax_data.dir` has years only through 2026, so for that vintage skip step 2 and copy `growth_<base>.csv` from `tax_data.growth` into `<work_dir>`. John Ricco built those files from the full run, and their hashes match his build's manifest. Growth depends only on the Tax-Data vintage and the base year, so the files stay valid when John Iselin promotes a new income run on the same vintage. A new vintage needs all its years and a new step 2.

`<base>` is 2019 or 2024. Years are 2019 and 2024 to 2055 for base 2019, and 2024 to 2055 for base 2024. The finished folders are `<work_dir>/shells/2019` and `<work_dir>/shells/2024`. Copy them into one folder and point `Tax-Shells` in `config/default_paths.yaml` (or `--tax-shells-dir`) at it.

## Parity checks

Run both after a change to the calculator commit, the build, or the model's credit functions.

1. `launch.sh <work_dir> verify_v10.py $PWD/config/tax_shells.yaml <verify_dir> <base>` runs the calculator on every return of the income run and compares it with the taxes in that run's own files.
2. `launch.sh <work_dir> verify_credits.py $PWD/config/tax_shells.yaml <work_dir> <verify_dir> <base> <year>` runs the calculator on the parent units' returns with the credits on, and `Rscript src/tax_shells/verify_credits.R <verify_dir> <base> <years>` compares the model's R credits on the shells with it. Test A covers the CTC and EITC, and test B adds the CDCTC at several levels of care expenses.

For caregiver changes, run `launch.sh <work_dir> test_caregivers.py` for synthetic cases. Run `Rscript src/tax_shells/verify_caregivers.R <original/base> <rebuilt/base> <year> <data>/acs_tax_states_<base>.csv` on two builds of the same interface and tax law, before and after adding dependent returns. It checks that MAGI moves with positive earnings outside pinned units. It also checks that claimants, partners, child claims and population statistics stay fixed for dependent caregivers and that the R budget counts the caregiver's income and taxes exactly once.

## Rules

- **Returns.** Shells cover parent units with a child under 5. Slot 1 holds the return covering the primary caregiver, including a claimant's return. Slot 2 holds the other parent's return if different. Only the caregiver's own earnings change. The model pins employment in caregiver units where no parent is present.
- **Dependent caregivers.** The claimant and child assignments stay fixed. Slot 3 holds the caregiver's separate single return with dependent status and no child claims. The builder uses the original Affordability-Index tax unit ID plus `-D<person number>` to find the caregiver's own return. It retains that return's nonlabor inputs, uses its taxable share of wages, and replaces labor earnings with the caregiver's ACS choice in calendar-year dollars. If no return exists, the builder starts one with no other income or deductions and treats gross wages as taxable. The R model sums resources across returns and computes each return's credits separately. The whole-population AGI benchmarks still use the original income run.
- **Earnings.** `none` removes the caregiver's labor income. Normally, observed work keeps the matched return's earnings, and unobserved work adds the ACS change in Box 1 wages and business income. A wage earner matched to a zero-wage business donor scales business earnings instead. If the caregiver reports only self-employment and the donor has wages but no caregiver business or partnership income, use the caregiver's share of ACS earnings to move gross pay from wages to Schedule C. Reduce the remaining wages and pretax amount proportionally. Hold the partner's share fixed. With no donor labor dollars available, use the caregiver's own ACS earnings. If an additive change would erase a positive Schedule C or farm amount for a positive work choice, scale the existing amount by the ratio of choice to observed earnings. Both 1% wage perturbations use the same allocation.
- **Filing.** The ACS columns `filer` (crosswalk) and `filer_pc` (tax states) identify a primary taxpayer or spouse. The shell builder stores the federal return's separate `filer` flag as `donor_filer`. A return keeps that flag where its earnings are its own. Where the caregiver's earnings were changed, it files if the law requires it or if it has any earned income.
- **MAGI** is AGI plus non-negative pre-tax wages (gross wages less Box 1 wages, zero when total wages are zero), tax-exempt interest, non-negative nontaxable pensions, and non-negative nontaxable Social Security.
- **Random elections.** The calculator draws some elections at random by return id. A return keeps one id across work choices and years, so its draws never change.
- **Charitable deduction.** When the law lets a filer take a gift either above the line or as an itemized deduction, the calculator computes the return both ways and keeps the cheaper, and that choice could depend on the credits left out here. In the years the model uses (2019 and 2024 on) the law has no such choice: the 2026 deduction for filers who do not itemize is taken after AGI. `build_year.py` records whether it applies, and `verify_credits.py` counts returns whose AGI changes when the credits are turned on (none).
