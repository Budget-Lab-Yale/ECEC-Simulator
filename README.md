# ECEC-Simulator

A microsimulation model of the U.S. early childhood education and care (ECEC) market. Simulates behavioral responses to policy interventions by solving for equilibrium between childcare demand (families) and supply (providers).

## Overview

ECEC-Simulator evaluates childcare policy proposals by:
- Modeling family decisions over employment and childcare arrangements using a structural discrete choice model
- Solving for market equilibrium prices across four care sectors
- Computing fiscal costs, distributional impacts, and poverty effects
- Decomposing effects into mechanical (policy generosity) and behavioral (response) components
- Projecting outcomes forward across multi-decade horizons (e.g. 2026-2055)

**Data Foundation**: IPUMS USA (ACS), corrected Census ACS-SPM tax units, NSECE (National Survey of Early Care and Education), precalculated tax returns (the Budget Lab's federal tax calculator run on ACS tax units), Macro-Projections

## Quick Start

```bash
# Basic run with a test scenario
Rscript src/main.R --runscript speed_test

# Reuse all processed data from a prior run
Rscript src/main.R -r speed_test -C 202601151200

# Process and calibrate 1% of ACS households against the existing tax shells
Rscript src/main.R -r baseline_reuse_test -a 1 --setup-only

# Simulate 1% using a finished run's ACS data and calibration
Rscript src/main.R -r speed_test -C 202601151200 --sim-sample 1

# See all options
Rscript src/main.R --help
```

### Command-Line Arguments

| Argument | Short | Description |
|----------|-------|-------------|
| `--runscript` | `-r` | Runscript ID (required, e.g., `speed_test`) |
| `--nsece-interface` | `-N` | Reuse NSECE data from prior run |
| `--acs-interface` | `-A` | Reuse ACS data from prior run |
| `--calibration-interface` | `-C` | Reuse all estimation data (NSECE + ACS + calibration) from prior run |
| `--baseline-interface` | `-b` | Reuse converged baseline results from prior run (skips baseline equilibrium solves) |
| `--calib-sample` | `-a` | ACS household percentage for calibration (1–100, default 100). Smaller samples reuse earnings and tax states from the full ACS run named in the tax-shell manifest. |
| `--sim-sample` | | ACS household percentage for simulation. Defaults to `--calib-sample` and may be smaller. |
| `--setup-only` | | Run processing + calibration only, skip simulation |
| `--n-draws-per-record` | `-n` | Monte Carlo draws per record for discrete simulation (default: 10) |
| `--expected-only` | | Skip the Monte Carlo choice draws. Outputs linear in the choice probabilities are computed exactly; poverty, distributional tables and switch counts are not produced (see Expected-only mode below). Cannot be combined with `-b`; `-n` is ignored |
| `--seed` | `-s` | Seed offset for Gumbel epsilon draws (default: 0) |
| `--solver-workers` | | Worker processes that evaluate demand for the equilibrium solver (default: the CPUs of the SLURM allocation; 1 = main process only). See Equilibrium below |
| `--fiscal-npv` | `-f` | Enable child fiscal NPV calculations (requires Tax-Simulator-Full-MTR) |
| `--reference` | `-R` | Timestamp of prior run for regression comparison |
| `--no-price-wedge` | | Disable price wedge heterogeneity (set all wedges to 1.0) |
| `--no-labor-cost-multipliers` | | Drop the employer labor-cost multipliers, which are on by default (alias: `--no-stanford-multipliers`; see Equilibrium below) |
| `--no-employment-targeting` | | Skip employment targeting in equilibrium solver |
| `--allow-old-tax-inputs` | | Run with tax shells and crosswalks older than John Iselin's newest production income run. The run warns instead of stopping (see Tax shells below) |
| `--tax-shells-dir` | | Tax-shell folder (with `2019/` and `2024/` inside) to use instead of `Tax-Shells` in `config/default_paths.yaml` |
| `--output-root` | | Folder for run output instead of the `output` root in `config/default_paths.yaml`. Interfaces (`-N`, `-A`, `-C`, `-b`) are read from it too |
| `--acs-only` | | Stop after the NSECE and ACS processing. Produces the ACS data a tax-shell build reads |
| `--calib-data-only` | | With `--setup-only`: the redesigned calibration saves its inner-loop data (`estimation/data/calibration_inner_data_<year>.rds`, also saved on every full run) and stops before fitting. For diagnostics such as `tests/debug_calib_target_b.R` |
| `--calib-care-target` | | Redesigned calibration, target (a): center own-price elasticity (default -1.0) |
| `--calib-care-measure` | | Outcome of target (a): `participation` (children in center care, default) or `hours` (center child-hours) |
| `--calib-emp-target` | | Target (b): caregiver employment w.r.t. care cost (default -0.15) |
| `--calib-hours-target` | | Target (c): caregiver hours w.r.t. income (default -0.05) |
| `--calib-lambda` | | Fix the nest parameter lambda in (0, 1] and search beta and rho only |
| `--calib-start` | | Reference point of the outer loop, `beta,rho,lambda` (default: `CALIB_DEFAULT_START` in `constants.R`, the last production solution) |
| `--calib-grid` | | Pick the reference point from a coarse constants-only grid instead (adds about 20 minutes) |
| `--calib-max-evals` | | Outer-loop evaluations (default 60) |
| `--nsece-year` | | NSECE survey year to calibrate on: `2024` (default, production) or `2019` (comparison). Sets the paired ACS year, which is the model base year (see Calibration year below). Pass the same value when reusing a run with `-N`, `-A`, or `-C` |
| `--calib-target1-name` | | First calibration target (default: `part_cost`) |
| `--calib-target1-value` | | Value for first calibration target |
| `--calib-target2-name` | | Second calibration target (default: `hours_income`) |
| `--calib-target2-value` | | Value for second calibration target |
| `--slurm-phase` | | SLURM job array phase: `setup`, `year`, or `finalize` |
| `--slurm-scratch` | | Path to scratch directory for inter-job communication |
| `--slurm-year-index` | | 1-based year index (maps to `$SLURM_ARRAY_TASK_ID`) |
| `--help` | `-h` | Show help and exit |

**Interface hierarchy**: Each level implies the ones below it. `-C` includes ACS and NSECE, `-A` includes NSECE, and `-N` stands alone.

**Baseline reuse** (`-b`): Because the baseline is policy-invariant, a completed run's converged baseline (equilibrium prices, employment shifts, collapsed choices) can be reused, roughly halving run time when iterating on counterfactual policies. Requirements — enforced by startup validation and per-year integrity assertions:
- Identical baseline policies, `--calib-sample`/`--sim-sample`, `--seed`, and `-n` as the source run
- The same tax shells as the source run
- Same estimation data — combine with `-C` pointing at the same run (e.g., `-r my_runs -C 202603111322 -b 202603111322`)
- The source run must cover every year in the current runscript, and its baseline must have converged in each

Percentage-type employer subsidies additionally need equilibrium wages in the source run's `supply_<year>.yaml`, which older runs predate.

The baseline scenario writes exact binary copies for reuse in `simulation/baseline/data/`: `parent_units_<year>.rds` (the drawn choices) and `baseline_equilibrium_<year>.rds` (prices, wages, and employment shifts). A source run without the second file still works: prices and shifts are then read from `supply_<year>.yaml` and `employment_targeting_<year>.csv`, which keep 15 digits, and the gain and loss shares in `distributional_impact.csv` can differ slightly from the source run's.

## Project Structure

```
src/
├── main.R                    # Entry point
├── misc/config.R             # CLI parsing, interface hierarchy, scenario config
├── 1_processing/             # NSECE + ACS data processing
├── 2_calibration/            # Model parameter estimation (CRRA demand)
├── 3_simulation/             # Equilibrium solver & choice simulation (3e: --expected-only accounting)
├── 4_output/                 # Summaries, deltas, Excel workbooks
├── shared_functions/         # Reusable utilities (one function per file)
└── tax_shells/               # Builds the precalculated taxes (Python, Bouchet only)

config/
├── default_paths.yaml        # File system paths & data dependencies
├── tax_shells.yaml           # Tax-shell build: calculator commit, income run, Tax-Data vintage
├── runscripts/               # Scenario definitions (CSV files)
├── policy_demand/            # Demand-side subsidy policies
├── policy_supply/            # Supply-side policies
├── cdctc/                    # Child & Dependent Care Tax Credit policies
├── policy_ctc/               # Child Tax Credit policies
├── policy_eitc/              # Earned Income Tax Credit policies
├── policy_tax/               # Other tax changes by work choice
├── policy_transfer/          # Choice-dependent cash transfer policies
├── employer_subsidy/         # Employer wage subsidy configs (YAML)
├── wage_floor/               # Wage floor configs (YAML)
├── demand/                   # Calibrated demand parameters (timestamped)
└── supply/                   # Calibrated supply parameters (timestamped)

tests/                        # testthat suite (run_tests.R) + analyze_ecec_imputation_cv.R
slurm/                        # SLURM parallel execution scripts
```

## Model Flow

1. **Processing** - Process NSECE (supply-side) and ACS (demand-side) microdata. Imputes earnings (Heckman selection), childcare enrollment (an NSECE-trained chain of care-type, sibling, and hours models; see "ECEC Enrollment Imputation" below), prices (quantile random forest), and SPM poverty units. Tax units and AGI come from the Affordability-Index files in both years (see "ACS files and tax units" below). Taxes come from those same units' returns, computed ahead of the run (see "Tax shells" below).

   **NSECE survey year.** `run_nsece_processing(nsece_year)` in `src/1_processing/1a_nsece_processing.R` reads the 2024 public-use files (ICPSR 39466) by default and the 2019 survey with `--nsece-year 2019`. `get_nsece_year_settings()` holds each year's file names. `get_center_price_cut()` computes the household-side low/high center price cut from the processed data: the within-year weighted median hourly out-of-pocket price of paid regular center care for children under 5. The `harmonize_nsece_2024_*()` functions recode the 2024 reserve codes, respondent-sex items, and negative rate codes to the 2019 conventions. The rules below apply in both years unless they say otherwise. `docs/nsece_2024/decisions.md` gives the reason and evidence for each, and "Mismatches between the two years" in `docs/nsece_2019_to_2024_crosswalk.md` gives the detail. `docs/nsece_2024_methods.tex` describes every current method in one document.

   - Administrative-data centers (public-school programs with no prices or workforce data) stay out of the price medians and the workforce ratios. The free ones join Unpaid Center-Based. The paying ones join Low- and High-Priced Center-Based. They are split by the FTE shares of interviewed paying public-school programs in each (71.9% Low in 2024, 85.1% in 2019), since the 2024 file withholds their price. Each uses its own total staff count, split by the BA share of interviewed public-school centers with the same payment status. The 2024 counts NORC imputed are refit by a random forest on log enrollment, funding sources, poverty density, and urban density, trained on the counts that come from the records.
   - The 2019 run puts its care-type coding on the 2024 rules (`recode_2019_center_coding()`). The 2024 survey's new item C17 moved some arrangements from other organizational care to center care. So some 2019 children with only other organizational care move to center care, until the weighted share with any center use rises by OPRE's factors scaled to leave out Head Start and public pre-K, which 2019 already codes as centers (5.8% under age 3, 8.2% at ages 3 to 5; OPRE: 7.2% and 8.7%). Logit calibration sets each child's chance of being moved so that the moved children match the 2024 C17-moved children (without Head Start and pre-K) on weekly-hours group, payment, and household income (details in `docs/nsece_2019_to_2024_crosswalk.md`).
   - The NSECE part-time work line is set by year (`NSECE_WORK_LINE` in `constants.R`: 26 hours in 2019, 28 in 2024), so the NSECE share of working caregivers below it matches the ACS share below 35 hours. The care-choice imputation uses the same line for NSECE partners. The ACS line stays at 35.
   - The price wedge forest draws its training sample and grows its trees from `random_seed_base + 6`, so it no longer depends on random draws earlier in the run. Each care type's wedge model follows `PRICE_WEDGE_SPECS` (see Price-wedge models below), and hourly prices from filled-in hours (`hours_imputed`, below) stay out of its training data.
   - Posted rates NORC censors at the 5th and 95th percentiles (deleted in 2019, set to the cap in 2024) are filled with the lognormal mean beyond the cut (`fill_censored_rates()`). The 2019 run reads the 2024 center file to fit which tail each censored rate is in. Posted weekly center rates above $2,000 are set to missing (unit errors).
   - A payment of don't know or refused is missing, not unpaid. 2019 centers that answered "don't know" to whether families pay get a missing price, not a free one, as in 2024. One exception: a home-based arrangement whose payment is unknown is still typed Home-Based, since Paid and Unpaid Home-Based form one care option; it stays out of every price calculation.
   - Home-based enrollment and worker sums use the provider weight (`hb_weight`). They were unweighted, which made home care under 1% of `L_0`.
   - Paid and unpaid home-based care form one sector, Home-Based (13 care choices per child: 39 choices for one child, 507 for two or more). Families that pay nothing have a price wedge of 0. A home-based arrangement with an unknown cost stays Home-Based and stays out of every price calculation.
   - The home-based supply price, from paying families only, is total paid divided by total hours (child weights), not the mean of each arrangement's hourly price. The mean rose 38% from 2019 to 2024 because of high hourly prices on short part-time arrangements.
   - Missing work hours: the survey blanks both parents' calendar work hours (code −10) when either has a missing calendar block. A parent with no hours who said yes to "worked last week" (D1a) gets the hours of their own adult calendar where the 2024 calendar file (`39466-0004`) has one (`parent_calendar_hours()`), else the reported hours of a donor by predictive mean matching: a weighted regression forest fit on parents who worked last week and reported positive hours predicts hours, and the parent takes the hours of a random donor among the 5 with the closest out-of-bag predictions. The same fill covers a parent who said yes but has zero calendar hours. Its inputs are the youngest child's weekly hours of regular care, household income quintile and log income, hourly wage band and log pay, parent age, sex, the child's age in months, the number of parents, the poverty ratio, region, and urban density. Earner rank was dropped on 2026-12-20 (the calendar's HI / LO slot is the parent with more hours, so it carried the target), and matching replaced the forest mean, which put nearly every parent above the work line (`docs/nsece_2019_to_2024_crosswalk.md`, Fill methods). One who said no gets zero.
   - Typical-week children (2024 households that answered for a typical week, `HH9_METH_QUEXVERSION` 2 or 3, instead of the weekly calendar) keep the care they reported, as in 2019. The usual-week concept puts both versions on the same week, so no fill is needed. The no-parent care distribution and the sibling tie rate (1b) use all households.
   - Usual-week concept (`impute_usual_week_hours()`, both years): a regular arrangement with zero reported hours (a calendar household's regular provider who gave no care that week, or a typical-week arrangement with no hours) counts as care. It takes the weekly hours of a donor by predictive mean matching: a regression forest (child weights, 500 trees, leaf size 10) predicts hours from the child's other regular care, type of care, child age, prior relationship, both parents' work hours, poverty group, care location, region, and questionnaire version (set to typical week for the arrangements being filled), and the arrangement takes the hours of a random donor among the 5 with the closest out-of-bag predictions. Weekly payment and payment status were dropped as inputs on 2026-12-20: NORC builds the payment from the rate and the calendar hours, so an arrangement with 0 hours is coded free. In a masking check (3 repeats of 5 folds, `nsece_evidence/uw1130` on Bouchet), it puts 80% (2019) and 78% (2024) of arrangements on the right side of 20 hours, against 71% and 70% for the earlier donor matched on type of care and payment. Filled rows carry `hours_imputed = TRUE`: they count for care type but stay out of every price statistic (the Low/High cut, the home-based supply price, the Other Paid base price, and the price-wedge forests). In the fill tests of 2026-12-17, filled hours put paid center arrangements on the right side of the cut only 69% (2019) and 71% (2024) of the time.
   - Household size coded don't know (−1, 18 households in 2019) takes the household roster count.
   - Children whose household income ties with others get the middle income percentile the tie spans, not the lowest (`assign_income_pctile()`, used by the care forest, the price forest, and the price wedge cache).
   - A grandparent-in-household flag is built (`gp`): NSECE `HHCOMP_RELATIONS_GPARENT`, and in the ACS a grandparent of any child 12 and under found from parent links and relationship to the householder (14% of ACS and 13% of NSECE children under 5 with a parent, weighted). The care-choice chain does not use it in production; the model-selection harness tests it.
   - In the ACS, a parent works if at work in the reference week, civilian or armed forces (`EMPSTATD` 10 or 14). A parent with a job but not at work counts as not working, as in the NSECE. The one exception is the second-parent work test in the demand policies (Universal, Means-Tested, Smooth Phaseout): a second parent with a job but not at work (`EMPSTATD` 12 or 15: temporarily absent from a job, for example on leave, sick, or on vacation) passes it. In CPS ASEC respondents linked across two years, 96.3 percent of such second parents worked the next year (98.6 percent of second parents at work), and the 97.4 percent with past-year earnings earned the same the next year. The ACS keeps families with a parent under 18, as the NSECE training data do.

   The 2019 don't-know payment rule, the $2,000 rate cap, and the home-based weights change 2019 results compared with `main`.

   **Calibration year and ACS pairing.** The model is calibrated on one NSECE survey and the ACS year paired with it (`NSECE_ACS_YEAR_PAIRS` in `src/shared_functions/constants.R`): the 2024 NSECE with the 2024 ACS (default, production), or the 2019 NSECE with the 2019 ACS (comparison). The ACS year is the model base year: utility is measured in its dollars, growth factors and population aging start from it, the tax shells are built for it, and estimation files carry its suffix (`acs_*_<year>.csv`, `supply_<year>.yaml`, `demand_params_<year>.yaml`, `alpha_*_<year>.rds`). The NSECE household tables keep the survey year (`nsece_*_2024.csv`). When the survey year differs from the base year, 1a converts NSECE dollars to base-year dollars (care worker wages by the hourly wage index, the non-labor price residuals and the Other Paid price by CPI-U) and records the factors and the survey-year values in the supply YAML. The price-model cache is `cache/price_models/price_qrf_models.rds` for 2019 and `price_qrf_models_<survey year>.rds` otherwise.

   **ACS files and tax units.** 1b reads the ACS from the `ACS-<year>` dependency in `config/default_paths.yaml` when one exists (`ACS-2024`), else from `ACS` (the 2019 records). The 2023 ACS is not used as a stand-in. Tax units and AGI come from a tax-unit crosswalk in both years. 1b stops when the crosswalk is missing.
   - The crosswalk is `tax_unit_crosswalk_r1_<year>.csv`, beside `ipums_usa.csv` in that ACS folder (`raw_data/ACS/v1/2024/` for 2024, `raw_data/ACS/v1/2023/` for the 2019 records), with a `.provenance.txt` beside it. It holds, for each person, the Census serial number and person number (`serialno`, `sporder`), a numeric unit id unique across households (`tax_unit`), the unit's values (`agi`, `magi`, `mars`, `n_returns`, `agi_wages` — the matched return's W-2 Box 1 wages in `agi`, `acs_wages_box1` — the unit's ACS wages on the Box 1 concept), and person-level fields: `premium_tier` (the pre-tax health premium tier on that person's own return, 0 if none) and `filer` (1 for the unit's primary filer or spouse). 1b stops if any of these is missing.
   - The file comes from the Affordability-Index tax units and returns (`Budget-Lab-Yale/Affordability-Index`, described in Open item 3 of `docs/nsece_2019_to_2024_crosswalk.md`). `Rscript src/misc/make_tax_unit_crosswalk.R <year> <ai_income_dir> <out.csv>` converts one income run: units from `tax_units_<year>.parquet`, and AGI and MAGI from the implicate-1 file `*_m1_<year>_federal.parquet` (primary returns only, the two returns of a couple living together added). The converter also reads the run's `contrib/donor_pool_<year>.parquet` for tax-exempt interest and the pension split. A return whose donor is not in the pool takes those values from the Tax-Data year file the pool came from, linked as `<ai_income_dir>/<year>/taxdata/tax_units_<year>.csv`, and the converter stops if the donor is in neither. Add `--check` to see whether the input files are newer than the crosswalk.
   - `mars` is the filing status of the unit's return (1 single, 2 joint, 3 separate, 4 head of household, 0 no return), and 1b uses it as the unit's filing status. A couple with two unmarried returns (single and single or head of household) is written as 2, because 1b keeps the couple in one unit. The tax shells keep the two returns apart.
   - The crosswalks and tax shells come from John Iselin's newest production income run, and we rebuild both whenever he promotes a newer one. That run is `R1_census` (promoted 12 December 2026, his decision D192). It is `V10_census` (promoted 9 December 2026, D191, on Tax-Simulator `41ab251`) with one change: a unit that reports retirement income draws only donors with a pension or an IRA distribution. Its donors come from Tax-Data `2026111310_rebuild_issue33`, as in `V10_census`. Couples living together may file separately, and a unit whose spouse lives elsewhere may be half of a joint return. The run is in his `budget-lab/Affordability-Index` clone, under `data/interim/weights_census/income/<year>/`, and not in the shared folder, and a promotion overwrites those folders, so each build copies the files it reads into a snapshot first, in the shared `model_data/ECEC-Simulator/ai_income/<run>/` (`affordability_index.snapshot` in `config/tax_shells.yaml`). The crosswalk and the shells use the same implicate (1), so they describe the same returns. In the `R1_census` files every unit has a return and every donor is in the donor pool, for both 2019 and 2024. Crosswalks from older runs (`_v10_`, `_v9_`, `_magi_`, and unversioned files) stay in the shared folders for older code.
   - Every run checks this at the start (`check_tax_inputs_current()`). The tax-shell folder holds `source_run.csv`, which records the size, modification time, and MD5 checksum of each file of John's run that the build read. The run compares those against the folder configured as `affordability_index.live` in `config/tax_shells.yaml` (currently pinned to the `R1_census` snapshot so WIP writes in John's working `data/interim` folder do not stop runs; falls back to `live_path` in `source_run.csv` if unconfigured) and stops if the content of any file changed. A run that cannot read that folder, or a shell folder with no record, gives a warning and continues. `--allow-old-tax-inputs` turns the stop into a warning, for rerunning past results.
   - Utility income uses modified AGI (MAGI), decided with Harris Eppsteiner and John Iselin on 2026-12-04: `MAGI = AGI + pre-tax retirement contributions + pre-tax health premiums + tax-exempt interest + nontaxable pensions + nontaxable Social Security`. Each unit's values come from its matched Affordability-Index return. The pre-tax contributions and premiums are the return's gross wages (`y_wages`) minus its Box 1 wages. Nontaxable Social Security is the return's gross benefit minus `txbl_ss`. The demand policies' income tests, the CDCTC, and the AGI groups in the output tables use AGI, because the policies we model (Murray-Kaine and BBBA) and the tax law test AGI, a legal concept.
   - The primary caregiver has three work choices: none, part-time (under 35 usual hours a week), or full-time (35 hours or more). For the two choices the caregiver did not make, earnings are the caregiver's hourly earnings times the caregiver's predicted weekly hours and annual weeks in that choice (`fill_cf_hours_weeks()`). Four weighted regressions predict them, for hours and weeks under part-time and full-time work, each trained on parent caregivers observed in that choice. The inputs leave out the caregiver's own hourly wage and use household income minus the caregiver's own earnings: for workers, hourly earnings are annual earnings divided by hours × weeks, so either input would let the fill rebuild the hours and weeks it predicts (Dec 2026; the regressions replaced forests that used those inputs). The choice the caregiver made keeps the caregiver's own hours and weeks. A caregiver not at work in the survey week who reported usual hours and weeks for the past 12 months uses those for the work choice they match (part-time under 35 hours, full-time otherwise). The other work choice uses the regression. 1b writes the caregiver's wages and self-employment income in each choice to `acs_tax_states_<year>.csv`, which the tax-shell build reads. In the shells, gross wages (and MAGI) change by the change in gross wages, and Box 1 wages (and AGI) change by `k × (change in Box 1 wages)`, where `k = matched return's Box 1 wages / unit's ACS Box 1 wages`. Self-employment income gets neither deduction.
   - `compute_box1_wages()` converts gross wages `g` to Box 1 wages by John Iselin's rule: `w = g / (1 + r)`, then `Box 1 = w − min(p, 0.25w)`. `r` is the pre-tax retirement contribution rate for the wage band of `g`, about 1 to 7 percent (SOI Form W-2 study, tax year 2019 for 2019 and tax year 2020 for 2024, `WAGE_BOX1_RATES`). `p` is the average employee health premium in private-sector plans (MEPS-IC). For 2024, `p` is $1,789 for single coverage, $4,707 for employee-plus-one, and $7,216 for family. On a joint return (`n_returns = 1`), the higher-wage filer with employer coverage pays `p`. On a two-return couple (`n_returns = 2`, unmarried or married filing separately), each partner keeps their own return's observed `premium_tier`, and 1b computes Box 1 changes on the caregiver's return alone (`wages_partner = 0`) so the partner's return stays fixed across work choices.
   - The Affordability-Index AGI and MAGI are in calendar-year dollars. The ACS reports income over the past 12 months, so John Iselin multiplies Box 1 wages by a reference-period scalar after the rule above (1.0236 for 2019 and 1.0276 for 2024) and self-employment income by its own scalar (1.0212 and 1.0264). 1b applies the same scalars to the work-choice wages and self-employment income (`ACS_REF_PERIOD_SCALAR`). With them, the rule reproduces John's ACS Box 1 wages for each unit.

   **Tax shells.** Federal taxes come from files computed ahead of the run, one set per survey year (2019 and 2024) and one file per simulation year. `src/tax_shells/` (Bouchet only, because the returns are built on the IRS public use file) runs the Budget Lab's tax calculator, `tax-simulator-gpu`, on each parent unit's own returns in each work choice, with the CDCTC, CTC, and EITC turned off. The simulation then computes those three credits from the year's tax law. `src/tax_shells/README.md` describes the build.
   - Slot 1 holds the return covering the primary caregiver. Slot 2 holds the other parent's return if different. When another taxpayer claims the caregiver, slot 1 keeps the claimant's income and child claims fixed and slot 3 holds the caregiver's own dependent return. The model pools the returns' resources and calculates taxes and credits separately on each. Caregiver units (children with no parent in the household) stay fixed.
   - If a self-employed caregiver matches to a return with wages alone, the model uses the caregiver's share of survey earnings to divide those dollars between the caregiver's business and the partner's wages. If there are no donor earnings to divide, the model uses the caregiver's survey work choices. See the [tax-shell rules](src/tax_shells/README.md#rules) for details.
   - `shells_<year>.parquet` has one row per parent unit, return slot, and work choice: AGI, MAGI, whether the return files, income tax before credits, net investment income tax and surtax, the other nonrefundable credits (those applied before the CTC and those applied after), other refundable credits, employee and employer payroll tax, earned income, investment income, and dependents by credit category. The base year adds two rows with caregiver earnings 1 percent higher, for the calibration's wage elasticities.
   - The same folder holds `credit_params.csv` (the CDCTC, CTC, and EITC law by year and filing status, from the calculator), `population_agi_stats.csv` (the national AGI percentiles for the income groups in the output, and the median AGI of four-person filers that sets the means-tested eligibility lines), `child_slots.parquet` (which return claims each child), `source_run.csv`, and `manifest.json`.
   - Future years start from the same base-year returns. Wages and self-employment income grow with the model's hourly wage projection. Every other dollar amount grows with Tax-Data's per-return growth in that amount, measured at base-year weights. The calculator then applies each year's law.
   - The shells hold each parent unit's taxes at the earnings 1b gave it. Full-sample runs check the MD5 of `acs_tax_states_<year>.csv` against `manifest.json`. Calibration records the shell ID in the demand parameters. Reusing a calibration (`-C`) or baseline (`-b`) requires the same shells.
   - For a calibration smoke test, `-a 1` draws and reweights 1% of ACS households. For any `-a` below 100, 1b takes each sampled parent's hours, weeks and earnings for all three work choices and all five tax states from the full run named in the manifest. It skips the Heckman and hours/weeks fits. Enrollment, employment probabilities and demand calibration still run. The original run's `estimation/data` must be available under the output root or, when using `--output-root`, the shared output directory. Calibration and simulation verify the original tax file's MD5 and compare sampled rows by household, parent unit and work state.
   - When reusing sampled ACS data (`-A`) or calibration (`-C`), pass the same `-a` as the source run. For a quick simulation with a full calibration, use `-C <run> --sim-sample 1`.

   **Taxes in the model.** `compute_policy_components()` computes the budget of each parent unit in each choice, for the calibration, the equilibrium solver, the results after the solve, and the mechanical cost of a policy.
   - Order of the credits on each return: the EITC first (fully refundable), then the CDCTC against income tax left after the foreign tax credit (counting the return's modeled children under 5, with 100% take-up and continuous phaseouts), then the CTC against income tax left after the CDCTC and the other credits that come before it. The refundable part of the CTC uses what is left, with the law's earnings formula and, for three or more children, its payroll tax alternative. Other nonrefundable credits use any income tax that remains.
   - `taxes` is federal income tax after all credits except the CDCTC, plus employee and self-employment payroll tax, plus any `policy_tax` change. The CDCTC is kept apart as `cdctc`, so cost of care is `gross cost - subsidy - CDCTC` and income is `MAGI - taxes + transfers`. The CTC and EITC are already inside `taxes`. The outputs report their cost in memo columns (`total_ctc_cost`, `total_eitc_cost`) that must not be added to the budget effect.
   - A scenario in which a larger CDCTC leaves less income tax for the CTC to offset pays a smaller CTC, and that loss shows up in `taxes`.

   **2024 weights and staffing.** The 2024 NSECE runs with its published survey weights and with center staffing from the workforce file, as 2019 does.

   Each run rebuilds the price-model cache in `cache/price_models/`, so runs with different settings must not share one code folder at the same time.

2. **Calibration** - Estimates CRRA demand parameters (beta, rho) by targeting empirical elasticities. Backs out household-level preference heterogeneity (alpha matrices) from observed/imputed choice probabilities.
   - **Redesigned calibration** (`docs/calibration_redesign_memo.md`; first real-data runs under way, parameters not final): a nested logit with employment nests replaces the family-by-family alpha inversion. `run_calibration()` calls `run_calibration_redesign()` whenever the ACS enrollment tables come from the care-choice chain. It builds the inner-loop data (`build_calibration_inner_data()`: budgets at baseline prices and policies, ML features, imputed care labels, the 3+ child budget term), takes a reference point (`--calib-start`, else `CALIB_DEFAULT_START`, or a coarse grid with `--calib-grid`), and searches (beta, rho, lambda) with the tree structures frozen (`calibrate_outer()`; Nelder-Mead, stopping once every target is within about 1% or when the best error improves by less than 0.5% over 10 evaluations, or at `--calib-max-evals`) to hit three targets: (a) center own-price participation -1.0 (median of the literature estimates for center use among all families; see `DEFAULT_CARE_ELASTICITY_TARGET`), (b) employment w.r.t. care cost -0.15, (c) hours w.r.t. income -0.05 (`calib_elasticities()`). Outputs: `demand_params_<year>.yaml` (`model: nested_logit`, beta, rho, lambda, targets, achieved), `calibration_model_<year>.rds`, per-row demand inputs `alpha_<type>_<year>.rds` (`export_nested_demand()`), the outer-loop trace and diagnostics, and the inner-loop data (`estimation/data/calibration_inner_data_<year>.rds`; `--calib-data-only` stops after saving it; `calib_max_evals` caps the outer loop). In the simulation, 3c matches the per-row inputs to parent units, computes probabilities with `compute_nested_probs()` (employment shifts on the working nests' preferences), takes the 3+ child budget term off net income at current prices (`nested_budget_term()`, other children's care held at calibration), and draws with `draw_nested_choices()`. Per-row preferences stay fixed over simulation years, as the old alphas did. Components, in `src/shared_functions/`:
     - `compute_nested_probs()`: choice probabilities (one dissimilarity parameter; 3+ child families choose employment once on the pair-averaged inclusive value; pinned nests for caregiver units).
     - `draw_nested_choices()`: discrete choices with Cardell's shocks (nest shocks from Kanter's positive-stable draws, care shocks streamed as before; lambda = 1 reproduces the current draws). A family with m >= 3 under-5 children makes one employment draw from its K = choose(m, 2) pairs' realized excesses G_p (each pair's best care value in the nest minus its inclusive value, iid standard Gumbel). Since Dec 19, 2026 they are combined by **average over pairs** (`pair_rule = 'average'`, default): the family term is the Gumbel quantile of F_K(mean_p G_p), F_K the CDF of the mean of K standard Gumbels (`gumbel_mean_to_gumbel()`), so it is again standard Gumbel and the employment probabilities are unchanged, but every pair's care shocks count equally. `pair_rule = 'max'` keeps the earlier rule (max over pairs minus log K, i.e. the luckiest pair) for comparison. Families with m <= 2 draw exactly as before. F_K is tabulated in `resources/gumbel_mean_cdf.csv` for K up to 66 (m <= 12; the 2019 and 2024 ACS have m <= 10) by FFT convolution; `Rscript src/misc/make_gumbel_mean_cdf.R --write` rebuilds it (raise `M_MAX` there if larger families appear; the lookup stops with that instruction).
     - `fit_calibration_inner()` / `predict_calibration_inner()` / `calib_inner_diagnostics()` (`fit_calibration_{inner,care,employment,trees}.R`): the inner loop. Care preferences are boosted trees fit by maximum likelihood to the imputed care probabilities within each family's observed nest (custom xgboost objective), alternating with exact care and sibling-concordance constants; employment preferences are fit to observed employment with the inclusive values as offset; final constants make aggregate care shares (by nest), concordance, and employment shares (overall and by the 8 targeting groups) exact. Caregiver units get constants only. The tree structures can be frozen and refit for the outer loop.
     - `calib_care_kernels()` (`src/shared_functions/cpp/calib_care_kernels.cpp`): compiled kernels for the inner loop's hot spots (care gradients of the custom objective, tree traversal and margins, the constants solver's block moments, the frozen replays' leaf values), compiled with Rcpp on first use (needs Rcpp and a C++ compiler; falls back to the R code with a warning). They give the R code's results up to floating-point rounding and run their rows in `kernel_threads` OpenMP threads; the employment CV grid runs in `emp_cv_workers` R worker processes. Both default to the SLURM allocation's CPUs (option `ecec_calib_workers` overrides) and do not change results. `compiled_kernels = FALSE` in the inner-loop control uses the R code. `Rscript tests/analyze_calib_speed.R` profiles a reference fit and a frozen evaluation on saved inner-loop data.
     - `child_oop_matrices()` (`compute_policy_components.R`): per-child out-of-pocket cost (approach B, Dec 2026). Each child pays its gross cost, less its own demand subsidy, less its part of the CDCTC, which is split by each child's share of net-of-subsidy expenses (the expenses the credit is computed on). The two parts add up to the pair's cost C. With zero subsidies, as in calibration, this is exactly the earlier split by gross-cost share (approach A), so calibration results do not change. Before, a subsidy that differs by child was misallocated: an infant costing $10,000 with an 80 percent subsidy and a 4-year-old costing $5,000 with none (20 percent credit on $6,000) pay $1,657 and $4,143; approach A gave $3,867 and $1,933. Limits: the credit is split at the pair level by expense shares, so a pair whose children are on two returns with different credit rates, or one child on no return, does not get each return's credit assigned to its own child; credits of 3+ child families are computed per pair of children. A return that claims only one of a pair's children (`compute_tax_matrices()`) counts that child's share of net-of-subsidy expenses, not of gross cost.
     - Intercept-only variants for calibration experiments (off by default; the production path is unchanged): `calib_inner_control()` fields `care_cells` (care intercepts by nest, care option and the child's cell, `data$care_cell`, in place of the care trees), `emp_cells` (employment constants additive in the family's cell, `data$emp_cell`, and the targeting group, exact by both; with `emp_max_rounds = 0` there are no employment trees), and `cell_min_n` / `cell_pseudo_n` (cells with fewer than 30 families are fit to their shares blended with the pooled shares, pseudo-count 10 families). `calibrate_mle()` / `calib_loglik()` (`calibrate_mle.R`) estimate (beta, rho, lambda) by maximum likelihood with the intercepts profiled out, instead of targeting elasticities. `tests/analyze_calib_mle_experiments.R` runs the pooled and by-cell experiments on saved inner-loop data.
   - `pseudofamily_split()` adds `pair_factor` (m/2 on pair rows of families with m >= 3 under-5 children) and `prepare_parent_units()` adds `per_weight_pair` = family weight x `pair_factor` = W/(m-1), the weight that counts each child once. 3d uses it for the demand subsidy, CDCTC, and supply and employer subsidies, and the poverty module counts a family's changes once instead of once per pair. In the distributional tables, each pair row's care-cost part of its net income change (and its burden level) is scaled by m/2, so averaging a family's pair rows with family weights gives the change in income less the care costs of all its children.
   - The reported wage and return-to-work elasticities use the tax shells' rows with caregiver earnings 1 percent higher, so they include the slope of every tax and credit. The demand parameters do not depend on this, because calibration targets the price and hours elasticities.

3. **Simulation** - For each year: ages the population, applies macro projections, loads policies, and solves for market equilibrium. Post-equilibrium, expands with Gumbel epsilon shocks and collapses to discrete choices via argmax.
   - Household total income is not aged. Only processing (the fills and forests in 1a and 1b) uses it, on reported income, and the simulation takes only region from the household table.

4. **Output** - Writes level summaries and delta files (scenario minus baseline), generates formatted Excel workbooks.
   - The poverty measure sets each family's earnings from the parents' gross earnings in the chosen work, not from AGI, which leaves out pre-tax deductions.
   - Child earnings effects use the test-score effect matrices `resources/late_matrix_0-3yr.csv` and `late_matrix_3-4yr.csv` (row = care option a child moves from, column = option moved to) times 0.131, the earnings change per standard deviation of test scores from Chetty and others (2011).
   - `Rscript src/misc/make_late_matrices.R` rebuilds those matrices by the three steps in the published report: sub-effects by counterfactual care (inverse-variance weights, with bootstrap standard errors for effects implied by complier shares), additivity, and a quality adjustment from a 2019 NSECE quality index. It reads the study estimates from `resources/late_study_estimates.csv` and the complier shares from `resources/late_complier_shares.csv`. For children under 3, non-relative care stands in for home-based care and relative care for other care. All three Herbst (2013) estimates come from Table 10, Panel B, whose categories do not overlap. The standard error of each difference between two estimates from one study assumes zero covariance, since neither study reports it. The quality index needs the 2019 NSECE files (Bouchet, or `--nsece-root`), or a saved index (`--quality-csv`). Output goes to `--out-dir` (default `local/late_matrices/`), and the script prints a comparison with the matrices in `resources/`. `--write` overwrites those matrices. The matrices in `resources/` came from this script on December 15, 2026, and replace the published matrices, which were added in December 2025 without the code that built them. The new effects of moving a child from parental care to center care are smaller: 0.22 to 0.27 standard deviations at ages 3 and 4, down from 0.30 to 0.33, and about 0.015 under age 3, down from about 0.025. Runs before that date used the published matrices.
   - The original matrices (December 2025) had no derivation script, and the rebuild does not yet reproduce them. The pooled parent-to-center effect is 0.015 against 0.025 for children under 3, and the non-center effect is 0.275 against 0.333 for ages 3 and 4.

## Key Design Features

### Equilibrium

Solves for market-clearing prices across four care sectors (unpaid center-based, low-priced center-based, high-priced center-based, home-based) using L-BFGS-B with warm-start from the previous year. Demand is multinomial logit over choices of employment, care type, and care hours. Supply is constant-elasticity labor supply.

The base-year labor supply `L_0` is the provider-side workforce from the NSECE: `L_req` times each sector's child-hours (1a). Calibration does not read it. Labor demanded at survey prices is below it (81% without a BA and 73% with one in 2019), so the base-year simulation solves wages below the survey wage.

Labor cost uses employer cost multipliers hardcoded in `constants.R` (`LABOR_COST_MULTIPLIERS`, derived in `src/misc/make_labor_cost_multipliers.R`, which can be run with `--check` to verify parity or `--nsece-year 2019|2024|all` to print sector blends): **1.183** for private centers (statutory FICA + FUTA + DOL ETA SUTA + BLS ECEC Private workers' compensation = +9.6%, plus BLS ECEC Private Service Occupations insurance and retirement = +8.7%, cross-checked against BEA NIPA Social Assistance at 1.188), **1.471** for public-school centers (BLS ECEC State & Local Government Elementary & Secondary Schools: +7.3% legally required and +39.8% insurance and retirement), **1.096** for home-based helpers (statutory payroll tax and workers' compensation only), and **0.80** for home-based owners (`HB_OWNER_EARNINGS_DISCOUNT`, a separate self-employed earnings discount assumption vs. center wages with 0% employer nonwage wedge). Each center sector's multiplier by education group is the NSECE staff-weighted blend of private and public-school centers (`CB9_METH_PUBSCHFLAG`, including administrative-data centers); the home-based multiplier is the hours-weighted owner and helper mix of listed providers. The multipliers enter cost only: unit labor cost is `(L_req * M) %*% w` (`get_labor_cost_matrix()`), where `M` is the 4 x 2 multiplier matrix saved as `labor_cost_multipliers` in the supply YAML. Staff ratios (`L_req`), labor demand, and `L_0` stay in worker-hours, and the percentage wage subsidy (`employer_tax_credit.yaml`) pays its rate on wages (`L_req %*% w`), not on benefits. Base-year prices do not change, and the non-labor residuals absorb the change. `--no-labor-cost-multipliers` (alias `--no-stanford-multipliers`) turns the multipliers off. Older supply files without `labor_cost_multipliers` fold the multipliers into staffing, so rerun 1a rather than reuse them.

**Solver workers.** One evaluation of the solver's objective builds every parent unit's budget, utility and choice probabilities at a price vector, row by row, and a solve takes about 35 evaluations (L-BFGS-B with numerical gradients). When the run has more than one CPU, `run_scenario()` splits each parent unit type's rows over worker R processes (`src/shared_functions/solver_workers.R`; the pair rows of a 3+ child family stay together). Each worker runs the same functions as the main process on its rows (`compute_base_utility_matrix()`, `probs_from_base_utility()`), and the main process solves the employment shifts and adds up the rows' sector hours in the original row order. The number of workers is `--solver-workers`, else option `ecec_solver_workers`, else the CPUs of the SLURM allocation (`SLURM_CPUS_PER_TASK`), else 1; with 1 the solver runs in the main process as before. Results do not depend on the number of workers beyond floating-point rounding (on the 2024 data: identical output files at 1 and 100 percent samples, largest difference 1e-9 dollars on a record at 10 percent, no changed choices). The workers are separate processes (PSOCK), started once per run, and need no extra packages. Each scenario's solve time and evaluation count are printed. In the SLURM array, year jobs have one CPU unless `launch_array.sh --year-cpus <n>` is given.

### ECEC Enrollment Imputation

ACS households have no observed child care, so 1b imputes care probabilities from NSECE. The imputation predicts **actual** care given each family's observed employment; it no longer produces care under counterfactual employment states, and the ACS employment-probability random forest has been removed (`p_employment` is now the observed-state indicator). **Calibration (2a) has not yet been redesigned for this change and stops with an explanatory error on interfaces built by this code.**

The care choice of a child, or of a pair of under-5 siblings, is factored into NSECE-trained stages (structure and production specs: `src/shared_functions/get_ecec_imputation_specs.R`):

| Stage | Predicts | Training rows (NSECE) | Weights |
|---|---|---|---|
| A | care type | all under-5 children in parent units | child weight |
| C1 | full- vs part-time, given own type | A rows in non-parental care | child weight |
| B | younger sibling's type, given the older sibling's type and hours | all choose(m, 2) under-5 pairs per parent unit, older child first | (w_older + w_younger) / (m - 1) |
| C2 | younger sibling's hours | B rows in non-parental care | pair weight |
| BR | older sibling's type, given the younger sibling's type and hours | the B pairs, reversed (`reverse_ecec_pairs()`) | pair weight |
| C2R | older sibling's hours | BR rows in non-parental care | pair weight |

A pair's joint is the symmetric average of the two conditioning orders, ½[A(older) C1(older) B C2 + A(younger) C1(younger) BR C2R], so it does not depend on which child is conditioned on (adopted Nov 12, 2026 after the harness's D3 challenger: +0.026 held-out pair log-likelihood, about 2.8 household SEs). BR and C2R reuse the B and C2 column names on the reversed table: the Stage A vector and `older_type`/`older_hours` describe the conditioning child, and `age_y`/`male_y`/`ecec_type_y`/`ecec_hours_y` the predicted child.

One pooled model per stage covers single- and two-parent units and all family sizes. Features (`build_ecec_features()`): child age and sex, household income percentile, household size, Census region, partner present, caregiver and partner ages, single father, caregiver and partner employment (point-in-time), and number of under-5s; placeholders mark values that do not apply (no partner). Stage A also uses the youngest/oldest other under-5 sibling's ages (dropped Nov 12, 2026 on 2019 data; restored Dec 19, 2026 for Stage A only after the 2024 harness challenger met the pre-committed rule: +0.0040 held-out log-likelihood, 2.03 household SE). Stage A also uses the mother's education (`mom_educ`: NSECE `HH*_MOMSCH_X`, ACS `EDUCD` of the unit's female parent, 7 levels plus `no_mother`; adopted Dec 20, 2026 after the 2024 challenger-only harness run: +0.0073, 2.25 household SE), which also enters the calibration's care preferences (`CALIB_CARE_FEATURES`). Child race/ethnicity and Hispanic origin were tested and not adopted. `tests/analyze_ecec_imputation_cv.R --winners-from <specs.rds>` reruns only the challengers with fixed specs, for use after the NSECE tables change. All factors are unordered. Children in caregiver units (no parent in the household) are not imputed by the chain: they take the NSECE no-parent care distribution by caregiver work, and the sibling tie rate for pairs (see below). Current production specs (2024 harness run of Dec 17, 2026, `hre2/v2dev_review/imputation_cv_2024/`; all families eligible): boosted trees (xgboost) for A, BR and C2R, a Gini randomForestSRC forest for C1, an xgboost random forest for B, and a lasso multinomial logit with interactions (glmnet) for C2. Boosted trees choose their number of rounds by household-grouped 5-fold cross-validation (`xgb.cv`, early stopping on the mean held-out log-loss) and are then refit on all training rows. In production each boosted stage is a 5-seed ensemble (`ECEC_XGB_N_SEEDS`, spec field `n_seeds`): every member draws its own CV folds, chooses its own rounds and is refit with its own subsampling, and the members' predicted probabilities are averaged. The CV is run per member rather than once, so that the seed noise in the round choice also averages out. The harness scores single-seed candidates. Each stage's spec sets the model family (`ranger`, `glmnet`, `xgboost`, `grf` (honest probability forest, clustered by household), `xgboost_rf` (xgboost random-forest mode, split on the log-likelihood), `rfsrc` (randomForestSRC forest with a choice of Gini or entropy splits), `baseline`, or an `ensemble`), its hyperparameters, and `lambda`, the shrinkage of predictions toward the stage baseline. Forests use survey weights through a weighted bootstrap (`case.weights`, with replacement) on the raw NSECE rows.

Outputs (`estimation/data/`):
- `acs_enrollment_<year>.csv`: one row per under-5 child x care class, `p_enrollment` = A x C1
- `acs_enrollment_joint_<year>.csv.gz` (gzipped; `fread` reads it directly): one row per sibling pair x (younger class, older class), `p_joint`, for **every** under-5 pair in each parent unit (the pseudofamilies built by `pseudofamily_split()`), stored youngest-first (`child_id_1` = younger child). Calibration stops if a pseudofamily's joint does not sum to 1 instead of falling back to independent marginals.

Diagnostics (`estimation/models/`): `ecec_stage_{A,C1,B,C2,BR,C2R}.txt`, `ecec_chain_diagnostics.txt` (each child's own marginal vs its pair-implied marginal), and `nsece_acs_comp.csv` / `nsece_parent_count_comp.csv` (NSECE observed shares vs the ACS shares calibration consumes).

**Model selection harness.** `tests/analyze_ecec_imputation_cv.R` compares candidates for each stage by household-grouped cross-validation (5 folds x 5 repeats, survey-weighted held-out log-likelihood, tuned shrinkage, one-SE rule with a household-level paired standard error that treats households as independent clusters; Nadeau-Bengio, fold-level and repeat-level SEs are reported alongside; per-row out-of-fold log-likelihoods are saved for every candidate and challenger), flags shrinkage weights at the grid boundary, selects BR and C2R as stages of their own, tests the structural choices above (pooling, adding the sibling-age features back, older-first or younger-first only vs the symmetric average, stacked hours models), writes reliability tables, and reports a nested-CV estimate for the winning chain (selection repeated inside each outer training fold). It uses the same feature and fit/predict functions as 1b. Rerun it and update `get_ecec_production_specs()` when features, data, or candidates change:

```bash
module load R
srun --mem=64G --cpus-per-task=32 --time=06:00:00 \
  Rscript tests/analyze_ecec_imputation_cv.R --interface <timestamp> --out <dir> --cores 32 \
    --exclude-families rfsrc
```

The candidate grid includes ranger, glmnet, xgboost, honest `grf` forests, xgboost random-forest mode and randomForestSRC forests. `--exclude-families` drops families from the selection and nested CV; the Nov 2026 runs excluded `rfsrc` (see the caveat below; it concerns the entropy rule, and the Dec 2026 C1 pick uses Gini). To score only some families against a prior full run (same folds and seeds; the prior run's per-row log-likelihoods supply its winner and best ranger), add `--families grf,xgboost_rf --compare-dir <prior run dir>` (stages missing from the prior run, such as BR/C2R in runs before Nov 12, 2026, are skipped). This writes `cv_family_candidates.csv` (tuned shrinkage, held-out share, household and Nadeau-Bengio paired differences vs the prior winner and best ranger), `cv_family_insample.csv` and `cv_family_summary.txt`, and skips selection, challengers and nested CV. With `--families rfsrc`, the run compares Gini and entropy splits in randomForestSRC on the ranger grid (weighted bootstrap with replacement, every split point) and writes `cv_family_rfsrc_split_compare.csv`: paired entropy-minus-Gini differences by configuration and at each arm's best, plus Gini vs the prior run's ranger at the same configuration. `--rfsrc-top N` restricts this to the prior run's N best ranger configurations per stage. Caveat: in randomForestSRC 3.2.3 the entropy rule ignores `nodesize` on continuous features and grows near-singleton leaves, so its scores reflect that implementation, not entropy splitting as such. rfsrc `nodesize` is also not the same as ranger's `min.node.size` (the size a node needs before it can be split): its leaves differ in size at the same setting.

### Parent Unit Types

Families are classified into 2 types by number of children:
- **c1**: 1-child families (39 choice alternatives)
- **c2plus**: 2+ child families (507 choice alternatives)

Each choice combines: primary caregiver employment (FT/PT/NW) x child care arrangements (type x hours per child). There are 13 care choices per child: Parent Only, plus pt/ft for each of 6 types (High-, Low-Priced and Unpaid Center-Based, Home-Based, Other Paid, Other Unpaid).

**Home-Based sector.** Paid and unpaid home-based care form one market sector (sector 4). Unpaid users (zero net household payment in the NSECE) are captured by a price wedge of exactly 0: the home wedge model is trained on all home-based providers with net hourly cost >= 0, and the home wedge clip allows 0. Zero-wedge families pay nothing, so they receive no new subsidy, but their hours count in sector-4 labor demand. The sector's supply price and per-unit residual still come from paid users only. The LATE matrices in `resources/` give Home-Based the unadjusted literature effect: its potential (the `Parent Only` column) is the simple mean of the former paid and unpaid tiers, which equals the pooled home-based effect (0.0121 above Parent Only at both 0-3 and 3-4; the matrix entry from Home-Based to Parent Only is -0.0121), because in `make_late_matrices.R` the paid/unpaid split comes only from a quality-index scaling constrained to average to the pooled effect. Supply YAML keys use `home_based` (supply files written before Dec 17, 2026 used `paid_home_based`; rerun 1a).

**Price-wedge models.** Each care type (low- and high-priced center, Home-Based, Other Paid) has its own wedge model, set in `PRICE_WEDGE_SPECS` (`constants.R`) and chosen by household-grouped 5-fold cross-validation on the 2024 NSECE (`tests/analyze_price_wedge_cv.R`: pinball loss averaged over percentiles 1-99, simplest model within one standard error of the best). Low-Priced Center uses a quantile forest with leaves of about 20 original providers and one split candidate per node (`mtry` 1); Home-Based about 40 providers and `mtry` 2; Other Paid about 160 providers and `mtry` 2; High-Priced Center uses survey-weighted quantiles within household-income terciles. Forests train on a 50,000-row survey-weighted resample with `min.node.size = ceiling(k * 50000 / n)`; survey weights enter only through the resample, since ranger's quantile predictions ignore `case.weights`. The same specs apply to 2019 runs. Held-out loss is 14-19% below the previous forests (`mtry` 4, about 20 providers per leaf), which spread prices too thinly; mean wedges are unchanged to within about 2%. `compute_price_wedge_cache()` predicts through `predict_price_wedge_quantiles()` and stops if the cached models were trained under different specs (rerun 1a). 1a also saves the wedge training rows (`cache/price_models/price_qrf_training_data.rds`) next to the models for out-of-sample checks.

Children with no parent in the household (about 3.6% of ACS children under 5 in households) get a caregiver in 1b. The ACS names no caregiver. It gives each person's relationship to the householder and asks grandparents whether they are responsible for most of the basic needs of grandchildren in the household (IPUMS `GCRESPON`). The caregiver is a grandparent 18 or older who answers yes (the householder if among them, else the one listed first). Otherwise it is the householder, at any age. In the 3,249 ACS 2024 households where a grandparent reports being the caregiver, the householder is that caregiver 87.6% of the time, and data-based pickers (cell averages, a random forest, a conditional logit, donors) do no better in 5-fold cross-validation (85.3% to 88.1%). In the 2024 ACS, of children under 5 in households, 0.97% have a responsible grandparent and 2.67% take the householder. `GCRESPON` comes from `grandparent_caregivers_<year>.csv` (`SERIAL`, `PERNUM`, `GCRESPON`) beside `ipums_usa.csv`. Without that file, 1b uses the householder rule and prints a warning. A caregiver who is already a parent in the household takes the child into that parent unit. Otherwise the child forms a caregiver unit (`caregiver_unit = 1`). The caregiver is treated like a father: their work stays at what was observed, and only the children's care responds to prices and policy. Their care probabilities are the NSECE care distribution of no-parent children by whether the caregiver worked last week (`no_parent_care_dist` in 1b, `cg_works` from 1a: the guardian the NSECE names in `PRGCH`, else the respondent), not the care forest. The ACS caregiver's observed hours pick the distribution. Two children in a caregiver unit share the same care with probability `sibling_tie_rate`, the excess same-care rate of sibling pairs in NSECE calendar households with parents (0.63 in 2024), and otherwise draw from their own distribution. 1b first links an unlinked grandchild to a mother when exactly one woman grandchild of the householder 15 to 45 years older lives there, since the ACS records great-grandchildren as grandchildren and IPUMS does not link grandchild to grandchild. Caregiver units have zero weight in the calibration elasticity targets, take `pc_group = 'caregiver'` (no employment targeting), and are left out of parental employment results.

No child with no parent is dropped. Children in group quarters are already excluded.

The primary caregiver is the mother in a two-parent family. In a same-sex couple it is the parent with fewer weekly work hours, and on a tie the parent listed first (`get_primary_caregiver()` in 1b). In NSECE couples where both sexes are known, the parent who works less is the mother about 75% of the time.

### Two-Stage Choice Simulation

1. **Equilibrium**: Uses softmax probabilities (smooth, differentiable)
2. **Post-equilibrium**: Expands with Gumbel epsilon shocks, collapses to discrete choices via argmax

### Expected-only mode

With `--expected-only`, step 2 is skipped (`src/3_simulation/3e_expected_only.R`). Each household keeps one row with its weights unchanged. Its budget items (`agi`, `taxes`, `gross_ecec_cost`, `subsidy`, `cdctc`, `ctc`, `eitc`, `transfer`, `net_income`) are expectations over its choice probabilities, and `p_emp_choice.{none,pt,ft}` give the primary caregiver's employment probabilities. There is no `choice`, `employment_choice`, `ecec_type.*`, `ecec_hours.*` or `epsilon_id`. The accounting in 3d uses the probability matrices directly, with the same weights as the draws (pair weights for 3+ child families). Outputs and their status:

| Output | Expected-only |
|--------|---------------|
| `allocation.csv`, `parental_employment.csv`, `budget_effect.csv` (levels and deltas, including the mechanical effect) | Exact expectation; same files and columns. `budget_effect` has no sector or hours breakdown, which is not written anyway |
| `child_earnings_overall.csv`, `child_earnings_by_quintile.csv`, `child_earnings_by_age.csv`, `fiscal_npv.csv`, `fiscal_npv_by_quintile.csv` (with `-f`) | Expectation under the additive LATE matrices (L[x,y] = g(y) - g(x), checked at run time). Parent rank comes from expected baseline AGI, where the draws rank each draw's AGI. Switcher columns (`n_children_switched`, `pct_switched`, `avg_*_switchers`, `n_switchers`) are NA |
| `child_earnings_by_transition.csv` | Not written (needs the joint of baseline and policy draws) |
| `poverty_impact.csv`, `distributional_impact.csv` | Not computed (nonlinear in the choice) |
| `data/parent_units_<type>_<year>.csv` | One row per household with expected budget items and `p_emp_choice.*`. The baseline `.rds` copy for `-b` is not written |
| Prices, wages, solver diagnostics, supply YAML, price deltas | Unchanged (they come from the equilibrium) |

Each scenario's `totals/EXPECTED_ONLY.txt` repeats this list. Without the flag, outputs are unchanged.

### Effect Decomposition

Results decompose policy impacts into mechanical (pure generosity change at baseline behavior) and behavioral (additional impact from changed choices) components.

## Policy Channels

The simulator supports eight independent policy channels, all specified per-scenario in the runscript CSV:

| Channel | Config directory | Function | Description |
|---------|-----------------|----------|-------------|
| Demand subsidies | `config/policy_demand/` | `do_demand_policy()` | Returns the subsidy by child, `list(child1 = , child2 = )` (n_units x n_choices each; `child2` NULL for one-child units); the pair total (`subsidy_matrix`) is their sum. A family-level copay must be allocated between the children: the policies here split it by each child's share of subsidizable cost. A policy may still return one matrix (the pair total, the interface before December 2026); it is then split by gross-cost share, with a note once per session |
| CDCTC | `config/cdctc/` | `do_cdctc_policy()` | Child & Dependent Care Tax Credit: nonrefundable and refundable parts by choice. `arpa.R` is the 2021 law |
| CTC | `config/policy_ctc/` | `do_ctc_policy()` | Child Tax Credit by work choice, before the cap at income tax. `arpa.R` is the 2021 law |
| EITC | `config/policy_eitc/` | `do_eitc_policy()` | Earned Income Tax Credit by work choice. `expand_20pct.R` raises the credit 20 percent |
| Supply | `config/policy_supply/` | `do_supply_policy()` | Transforms market prices to supplier-received prices |
| Other taxes | `config/policy_tax/` | `do_tax_policy()` | Any other tax change by work choice, such as a universal child credit. Written to `policy_tax_adj.{none,pt,ft}` (negative = tax cut) and added to taxes |
| Transfers | `config/policy_transfer/` | `do_transfer_policy()` | Choice-dependent cash transfers (n_units x n_choices). They enter income, not care costs, with their own budget line |
| Employer subsidies | `config/employer_subsidy/` | YAML config | Percentage or dollar wage subsidies to providers. A dollar subsidy must set `base_year`, the year its dollar amounts are in. The model grows it by hourly wages from that year. Since 2026-12-08 the model stops when `base_year` is missing, where it used 2019 before |

See existing policy files for function signatures and examples.

## Runscripts

Scenarios are defined in CSV files under `config/runscripts/`. The score runscript, `report_runs.csv`, is kept on Bouchet and is not in this repository (`.gitignore` lists it). Example from `smooth_match_ref.csv`:

```csv
id,policy_demand,policy_supply,policy_cdctc,policy_tax,employer_subsidy,wage_floor,years,phase_in_years
baseline,baseline,baseline,baseline,baseline,none,none,2026:2035,
universal,universal,baseline,baseline,baseline,none,none,2026:2035,5
smooth_phaseout,smooth_phaseout,baseline,baseline,baseline,none,none,2026:2035,5
```

| Column | Description |
|--------|-------------|
| `id` | Scenario identifier (first row must be `baseline`) |
| `policy_demand` | Demand policy file (without `.R`) |
| `policy_supply` | Supply policy file |
| `policy_cdctc` | CDCTC policy file |
| `policy_ctc` | CTC policy file (optional, default `baseline` = the year's law) |
| `policy_eitc` | EITC policy file (optional, default `baseline` = the year's law) |
| `policy_tax` | Other tax policy file |
| `policy_transfer` | Transfer policy file (optional, default `baseline` = none) |
| `employer_subsidy` | Employer subsidy config (without `.yaml`) |
| `wage_floor` | Wage floor config (without `.yaml`) |
| `years` | Year range, colon-separated (e.g., `2026:2055`) |
| `phase_in_years` | Optional linear ramp from 0% to 100% over N years |

Not all columns are required. A runscript can omit columns that have defaults, such as `policy_transfer`.

## Output Structure

```
{output_root}/{timestamp}/
├── metadata/
│   ├── run_info.txt            # Command line args, runtime parameters, data dependency paths
│   ├── tax_shells.yaml         # Id of the tax shells the run used
│   └── runscript.csv           # Copy of the runscript used
├── estimation/                 # Processed data, models, calibrated params
└── simulation/
    ├── baseline/
    │   └── totals/levels/      # Aggregated outcomes (allocation, employment, budget, poverty)
    └── {scenario_id}/
        └── totals/
            ├── levels/         # Absolute values
            └── deltas/         # Differences from baseline
```

Each scenario also gets an Excel workbook with formatted summary tables.

The distributional impact tables (`aggregate_all_groups()` in `3d_accumulate_results.R`) break families out by income quintile (tax-filer and parent cutoffs), AGI bracket, marital status, number of children, and the primary caregiver's age, race and ethnicity, and education. Race and ethnicity: Hispanic first, then White, Black, Asian or Pacific Islander, and other or multiple (ACS `HISPAN`, `RACE`). Education: less than high school, high school, some college, bachelor's or more (ACS `EDUC`, with `EDUCD` moving 12th grade with no diploma to less than high school and less than one year of college to some college, so the groups match the NSECE within 2 points). These groups are for reporting only. The care-choice model does not use them.

`Rscript src/4_output/report_figures.R <timestamp> [out_dir] [snapshot_year] [--output-root=<path>]` builds the report's figures and tables from a finished run of the score runscript. It writes to `<run>/figures/`, or to `out_dir` when given. `--output-root` names the folder that holds the run when it was made with `main.R --output-root`; the default is the `output` root in `config/default_paths.yaml`. The years come from the run: the first simulated year is the dollar year and starts the three 10-year budget windows, and the enrollment, employment, wage, and price figures show `snapshot_year` (default 2030), which must be a run year. Besides the PNG files and the budget and NPV CSVs, it writes `report_data/`, one CSV per report table and figure (`T1`, `F1` to `F9`, `T3`, `T4`), and `meta.csv`, which records the dollar year, the snapshot year, and the first budget-window year. Those files have the sheet names and columns of the published data download (`TBL-Data-ECEC-Subsidies-202604.xlsx`), and they keep its label "Provider Tax Credit" for the `wage_subsidy` scenario. `F1` and `F2` plot the subsidy schedules for a hypothetical family. The script reads the three-person median income for those schedules from the run's own `simulation/baseline/totals/levels/median_income_thresholds.csv` (column `family_size_3`, row 2026), the same threshold the policies test against. It stops if that file or row is missing. On run `202608172156` that income is $93,108, and the files match the published download in every sheet except one column. In the published `F2`, the "Income-Limited Subsidy" column is zero at every income and cost of care. The script gives that policy the same schedule as the universal subsidy for families below 250 percent of the median income. That schedule follows `config/policy_demand/means_tested.R`, the download's own `F1` at a $20,000 cost of care, and the report text on Figure 2, which says both subsidies "grow dollar-for-dollar with care costs above each family's copay." The current-law credit in both figures phases down from $15,000 of AGI for every filing status, as in the tax shells' `credit_params.csv`. The published version used $30,000 for joint filers. The change moves no plotted value, because the family's income tax caps the credit wherever the two rules differ.

`Rscript src/4_output/report_chart_data.R <report_data dir> [out_dir] [--engine=<path>]` turns those CSVs into input for the Budget Lab chart engine: one folder per report figure or table, each with a spec (`chart.yaml` or `table.yaml`) and a `data.csv`. It writes to `<report_data dir>/../charts/`, or to `out_dir` when given. The folders keep the report's numbering: `ecec-subsidies/fig01-subsidy-by-agi` to `fig09-economic-value`, `tab01-summary` to `tab04-fiscal-npv`, and `tabA1-care-credit` for publication 1476, and `ecec-model/tabA1-test-score-studies` for publication 1477. The specs set the titles, axes, colors, labels, and notes of the recreated report charts. The titles, notes, and row labels follow Budget Lab style, with sentence-case titles, units spelled out, and abbreviations defined, so they differ in wording from the publication. The layouts follow the publication. Figures 5 to 8 are grouped bars with the policies in the legend. Figure 9 has one row per policy, with the value in dollars on the left and as a percentage of baseline AGI on the right, a dashed line between the quintiles and the groups within the top quintile, and an asterisk for Q1 in the percentage panes. Its panes in each column share one y range. Each policy has the engine palette color it has in every other figure, and every table centers its data columns and headers. Figures 5 to 8 print each bar's value just beyond its end, with its unit ("$32.99", "359K", "$21K", "$132"), as the publication does. Figures 5 to 7 also print the percentage change from the baseline in parentheses, in white inside the top of each policy bar, as the publication does. The values are 8 pixels and the percentages 7 pixels, so both fit a bar at the report's 900-pixel width. Below about 800 pixels the bars are too narrow and the labels overlap. Figure 3 prints each share inside its segment with the change from the baseline in parentheses, in percentage points, as the publication does. A segment under 10 percent gets one line, the others two. The baseline bar shows shares only. Figure 1 names each line at its end instead of in a legend. Figures 1 and 2 draw the Income-Limited Subsidy dashed, because it is the same line as the Universal Subsidy below its income limit. Figures 1, 2, 6, and 7 print thousands with a capital K on both axes, the value labels, and hover ("$20K"), as the publication does, so their `data.csv` holds thousands of dollars or workers. Table 1 defines the recovery ratio in footnote a, as the publication does. Its enrollment and maternal employment rows keep the leading plus sign ("+5.9"), as the publication does, through the engine's `showPlus` format. The wage rows are text and keep their sign as written. Table 4 prints its dollar columns with a dollar sign ("$91"). Table 3 shows each policy as a heading, with the net budget effect and, under it, direct subsidy costs and the effect on tax revenue, each in dollars and as a percentage of GDP. `T3.csv` holds the GDP share of the net effect only, so the script computes the other rows' shares with the same GDP. The specs need chart engine v1.23.0 plus callouts on grouped bars, from the engine branch `feat/grouped-bar-callouts`, with the callout keys `halo` and `fontSize` and the table format key `showPlus` (commit of 2026-12-17 on that branch). With v1.23.0 alone, Figures 5 to 8 draw no value labels. Released v1.22.0 rejects 10 of the 16 specs. The snapshot year in the figure titles, the dollar year in the subtitles and the Table 1 note, and Table 3's period labels come from `meta.csv`. The script takes its scenarios from the run's report data (`F3.csv` and `T3.csv`). It keeps the report's order and colors for the report's scenarios and leaves out any the run does not have. A scenario new to the report goes after them, with a spare engine color (rose, russet, then the light tiers). Each figure and table names only the scenarios in its own sheet. The script warns about missing and new scenarios, about a Table 1 row with no Budget Lab label (shown with its own name), and about a policy with no Table 2 text (its cells read "Not described"). It skips Table A1 when the run has no Expanded Care Credit. It also warns when `config/cdctc/arpa.R` or `config/policy_tax/child_ubi_1k.R` no longer holds a value that Tables 2 and A1 state ($8,000, $125,000, $400,000, the 50% rate, full refundability, indexing, and the $1,000 allowance). The chart engine is not in this repo. With `--engine=<engine>/dist/cli/index.js`, the script also validates each spec and renders an `index.html` next to it, and it stops if any spec fails. The rendered page is 900 pixels wide, so that the three panes of Figure 2 fit in one row (each pane needs at least 240 pixels). Tables 2 and A1 of publication 1476 are text typed from the publication. Table A1 gives the current-law threshold as "$15,000 (all filers)", where the publication says "$15,000 / $30,000 (single/joint)", and the current-law expense cap as $3,000 for one child and $6,000 for two or more, where the publication says "$3,000" per child. The studies table reads its estimates from `resources/late_study_estimates.csv`. Its title, columns, row text, and notes follow Appendix Table 1 of the January 2027 methods draft: design, treatment, comparison, age, sample years, and estimate. Notes a to f, on the study rows, are the draft's footnotes 11 to 16, and the table note defines IV, DD/IV, and "Mix".

## SLURM Parallelization

Simulation years can be processed in parallel via SLURM job arrays:

```bash
./slurm/launch_array.sh -r report_runs -n 20 -C 202602052017 --sim-sample 20 -f
```

To keep a test out of the shared folders, add `--output-root`, `--tax-shells-dir`, `--scratch-dir`, and `--log-dir`. `--job-prefix` starts each job's name. `--year-cpus <n>` gives each year job n CPUs, which the equilibrium solver uses for its demand evaluations (see Solver workers above); the default is 1.

The launcher takes `--expected-only` and `-b`, and passes anything after `--` to `main.R`. Year jobs cannot warm-start from the previous year's prices, so each starts its solve from fixed prices: the first year matches a single-process run exactly, and later years match to solver tolerance (prices within about $0.0005 per hour at 1%), which can move a few drawn choices.

Three-phase architecture: (1) setup — processing + calibration, (2) year workers — one SLURM array task per year, (3) finalize — combine results and write output.

## Configuration

Edit `config/default_paths.yaml` to set data paths:

```yaml
roots:
  input: '/path/to/input/data'
  output: '/path/to/output'

dependencies:
  NSECE: '/raw_data/NSECE/v1'
  ACS: '/raw_data/ACS/v1/2023'       # Holds the 2019 records; any year without its own ACS-<year> key
  ACS-2024: '/raw_data/ACS/v1/2024'  # 2024 ACS (no TAXID, ADJGINC, or SPM yet)
  Census-ACS-SPM: '/raw_data/Census-ACS-SPM/v1/2019'  # Corrected tax-unit crosswalk
  Macro-Projections: '/model_data/Macro-Projections/v3/.../baseline'
  Tax-Shells: '/model_data/ECEC-Simulator/tax_shells/...'  # Precalculated taxes, with 2019/ and 2024/ inside
  Tax-Simulator-Full-MTR: '/model_data/Tax-Simulator/v1/.../baseline'  # Required for --fiscal-npv
  Tax-Data: '/model_data/Tax-Data/v1/.../baseline'
```

## Requirements

- R 4.0+
- Key packages: arrow, data.table, tidyverse, yaml, ranger, glmnet, xgboost, grf, randomForestSRC, openxlsx, sampleSelection, Hmisc, matrixStats (testthat for `Rscript tests/run_tests.R`)
