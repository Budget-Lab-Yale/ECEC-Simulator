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

# Run with reduced sample for quick testing (reuses a finished run's ACS data and calibration)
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
| `--calib-sample` | `-a` | ACS sample percentage for calibration, 1-100 (default: 100). The tax shells are built on 100 percent ACS data, so any other value stops the run unless shells were built on that sample too (see Tax shells below) |
| `--sim-sample` | | ACS sample percentage for simulation, 1-100 (must be <= `--calib-sample`) |
| `--setup-only` | | Run processing + calibration only, skip simulation |
| `--n-draws-per-record` | `-n` | Monte Carlo draws per record for discrete simulation (default: 10) |
| `--seed` | `-s` | Seed offset for Gumbel epsilon draws (default: 0) |
| `--fiscal-npv` | `-f` | Enable child fiscal NPV calculations (requires Tax-Simulator-Full-MTR) |
| `--reference` | `-R` | Timestamp of prior run for regression comparison |
| `--no-price-wedge` | | Disable price wedge heterogeneity (set all wedges to 1.0) |
| `--no-stanford-multipliers` | | Drop the Stanford labor-cost multipliers, which are on by default (see Equilibrium below) |
| `--no-employment-targeting` | | Skip employment targeting in equilibrium solver |
| `--allow-old-tax-inputs` | | Run with tax shells and crosswalks older than John Iselin's newest production income run. The run warns instead of stopping (see Tax shells below) |
| `--tax-shells-dir` | | Tax-shell folder (with `2019/` and `2024/` inside) to use instead of `Tax-Shells` in `config/default_paths.yaml` |
| `--output-root` | | Folder for run output instead of the `output` root in `config/default_paths.yaml`. Interfaces (`-N`, `-A`, `-C`, `-b`) are read from it too |
| `--acs-only` | | Stop after the NSECE and ACS processing. Produces the ACS data a tax-shell build reads |
| `--nsece-year` | | NSECE survey year to calibrate on: `2019` (default) or `2024`. Sets the paired ACS year, which is the model base year (see Calibration year below). Pass the same value when reusing a run with `-N`, `-A`, or `-C` |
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
- State runs: the source run must cover every state in the current runscript; each state's baseline (parent units, solver results, supply, employment targeting) is ported from the source run's `states/<ST>/` folder

Percentage-type employer subsidies additionally need equilibrium wages in the source run's `supply_<year>.yaml`, which older runs predate.

## Project Structure

```
src/
├── main.R                    # Entry point
├── misc/config.R             # CLI parsing, interface hierarchy, scenario config
├── 1_processing/             # NSECE + ACS data processing
├── 2_calibration/            # Model parameter estimation (CRRA demand)
├── 3_simulation/             # Equilibrium solver & choice simulation
├── 4_output/                 # Summaries, deltas, Excel workbooks
├── shared_functions/         # Reusable utilities (one function per file)
└── tax_shells/               # Builds the precalculated taxes (Python, Bouchet only)

config/
├── default_paths.yaml        # File system paths & data dependencies
├── substate_geographies.csv  # Sub-state geographies (NYC) by county FIPS; read by constants.R + ACS Python scripts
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
├── supply/                   # Calibrated supply parameters (timestamped)
└── state/                    # State inputs: demand, demand_counts, supply, employment (per geography)

tests/                        # Rscript checks (state machinery, solver guards)
slurm/                        # SLURM parallel execution scripts
```

## Model Flow

1. **Processing** - Process NSECE (supply-side) and ACS (demand-side) microdata. Imputes earnings (Heckman selection), childcare enrollment and prices (random forest), employment (random forest), and SPM poverty units. Tax units and AGI come from the Affordability-Index files in both years (see "ACS files and tax units" below). Taxes come from those same units' returns, computed ahead of the run (see "Tax shells" below).

   **NSECE survey year.** `run_nsece_processing(nsece_year)` in `src/1_processing/1a_nsece_processing.R` reads the 2019 survey by default and the 2024 public-use files (ICPSR 39466) with `--nsece-year 2024`. `get_nsece_year_settings()` holds each year's file names. `get_center_price_cut()` computes the household-side low/high center price cut from the processed data: the within-year weighted median hourly out-of-pocket price of paid regular center care for children under 5. The `harmonize_nsece_2024_*()` functions recode the 2024 reserve codes, respondent-sex items, and negative rate codes to the 2019 conventions. The rules below apply in both years unless they say otherwise. `docs/nsece_2024/decisions.md` gives the reason and evidence for each, and "Mismatches between the two years" in `docs/nsece_2019_to_2024_crosswalk.md` gives the detail. `docs/nsece_2024_methods.tex` describes every current method in one document.

   - Administrative-data centers (public-school programs with no prices or workforce data) stay out of the price medians and the workforce ratios. The free ones join Unpaid Center-Based. The paying ones join Low- and High-Priced Center-Based. They are split by the FTE shares of interviewed paying public-school programs in each (71.9% Low in 2024, 85.1% in 2019), since the 2024 file withholds their price. Each uses its own total staff count, split by the BA share of interviewed public-school centers with the same payment status. The 2024 counts NORC imputed are refit by a random forest on log enrollment, funding sources, poverty density, and urban density, trained on the counts that come from the records.
   - The 2019 run puts its care-type coding on the 2024 rules (`recode_2019_center_coding()`). The 2024 survey's new item C17 moved some arrangements from other organizational care to center care. So some 2019 children with only other organizational care move to center care, until the weighted share with any center use rises by OPRE's factors scaled to leave out Head Start and public pre-K, which 2019 already codes as centers (5.8% under age 3, 8.2% at ages 3 to 5; OPRE: 7.2% and 8.7%). Logit calibration sets each child's chance of being moved so that the moved children match the 2024 C17-moved children (without Head Start and pre-K) on weekly-hours group, payment, and household income (details in `docs/nsece_2019_to_2024_crosswalk.md`).
   - The NSECE part-time work line is set by year (`NSECE_WORK_LINE` in `constants.R`: 26 hours in 2019, 28 in 2024), so the NSECE share of working caregivers below it matches the ACS share below 35 hours. The ACS line stays at 35.
   - The price wedge forest draws its training sample and grows its trees from `random_seed_base + 6`, so it no longer depends on random draws earlier in the run.
   - Posted rates NORC censors at the 5th and 95th percentiles (deleted in 2019, set to the cap in 2024) are filled with the lognormal mean beyond the cut (`fill_censored_rates()`). The 2019 run reads the 2024 center file to fit which tail each censored rate is in. Posted weekly center rates above $2,000 are set to missing (unit errors).
   - A payment of don't know or refused is missing, not unpaid. 2019 centers that answered "don't know" to whether families pay get a missing price, not a free one, as in 2024.
   - Home-based enrollment and worker sums use the provider weight (`hb_weight`). They were unweighted, which made home care under 1% of `L_0`.
   - The paid home-based supply price is total paid divided by total hours (child weights), not the mean of each arrangement's hourly price. The mean rose 38% from 2019 to 2024 because of high hourly prices on short part-time arrangements.
   - Missing work hours: the survey blanks both parents' calendar work hours (code −10) when either has a missing calendar block. A parent with no hours who said yes to "worked last week" (D1a) gets the hours of their own adult calendar where the 2024 calendar file (`39466-0004`) has one (`parent_calendar_hours()`), else the mean prediction of a weighted regression forest fit on parents who worked last week and reported positive hours. The same forest fills a parent who said yes but has zero calendar hours. Its inputs are earner rank, the youngest child's weekly hours of regular care, household income quintile and log income, hourly wage band and log pay, parent age, sex, the child's age in months, the number of parents, the poverty ratio, region, and urban density. One who said no gets zero.
   - Typical-week children (2024 households that answered for a typical week, `HH9_METH_QUEXVERSION` 2 or 3, instead of the weekly calendar) keep the care they reported, as in 2019. The usual-week concept puts both versions on the same week, so no fill is needed. The no-parent care distribution and the sibling tie rate (1b) use all households.
   - Usual-week concept (`impute_usual_week_hours()`, both years): a regular arrangement with zero reported hours (a calendar household's regular provider who gave no care that week, or a typical-week arrangement with no hours) counts as care. It takes the weekly hours of a donor by predictive mean matching: a regression forest (child weights, 500 trees, leaf size 10) predicts hours from the child's other regular care, type of care, child age, prior relationship, both parents' work hours, weekly payment, payment status, poverty group, care location, region, and questionnaire version (set to typical week for the arrangements being filled), and the arrangement takes the hours of a random donor among the 5 with the closest out-of-bag predictions. In a masking check (3 repeats of 5 folds, `nsece_evidence/uw1130` on Bouchet), it puts 80% (2019) and 78% (2024) of arrangements on the right side of 20 hours, against 71% and 70% for the earlier donor matched on type of care and payment.
   - Household size coded don't know (−1, 18 households in 2019) takes the household roster count.
   - Children whose household income ties with others get the middle income percentile the tie spans, not the lowest (`assign_income_pctile()`, used by the care forest, the price forest, and the price wedge cache).
   - The care forests use a grandparent-in-household flag (`gp`): NSECE `HHCOMP_RELATIONS_GPARENT`, and in the ACS a grandparent of any child 12 and under found from parent links and relationship to the householder (14% of ACS and 13% of NSECE children under 5 with a parent, weighted).
   - In the ACS, a parent works if at work in the reference week, civilian or armed forces (`EMPSTATD` 10 or 14). A parent with a job but not at work counts as not working, as in the NSECE. The one exception is the second-parent work test in the demand policies (Universal, Means-Tested, Smooth Phaseout): a second parent with a job but not at work (`EMPSTATD` 12 or 15: temporarily absent from a job, for example on leave, sick, or on vacation) passes it. In CPS ASEC respondents linked across two years, 96.3 percent of such second parents worked the next year (98.6 percent of second parents at work), and the 97.4 percent with past-year earnings earned the same the next year. The ACS keeps families with a parent under 18, as the NSECE training data do.

   The 2019 don't-know payment rule, the $2,000 rate cap, and the home-based weights change 2019 results compared with `main`.

   **Calibration year and ACS pairing.** The model is calibrated on one NSECE survey and the ACS year paired with it (`NSECE_ACS_YEAR_PAIRS` in `src/shared_functions/constants.R`): the 2019 NSECE with the 2019 ACS (default), or the 2024 NSECE with the 2024 ACS. The ACS year is the model base year: utility is measured in its dollars, growth factors and population aging start from it, the tax shells are built for it, and estimation files carry its suffix (`acs_*_<year>.csv`, `supply_<year>.yaml`, `demand_params_<year>.yaml`, `alpha_*_<year>.rds`). The NSECE household tables keep the survey year (`nsece_*_2024.csv`). When the survey year differs from the base year, 1a converts NSECE dollars to base-year dollars (care worker wages by the hourly wage index, the non-labor price residuals and the Other Paid price by CPI-U) and records the factors and the survey-year values in the supply YAML. The price-model cache is `cache/price_models/price_qrf_models.rds` for 2019 and `price_qrf_models_<survey year>.rds` otherwise.

   **ACS files and tax units.** 1b reads the ACS from the `ACS-<year>` dependency in `config/default_paths.yaml` when one exists (`ACS-2024`), else from `ACS` (the 2019 records). The 2023 ACS is not used as a stand-in. Tax units and AGI come from a tax-unit crosswalk in both years. 1b stops when the crosswalk is missing.
   - The crosswalk is `tax_unit_crosswalk_r1_<year>.csv`, beside `ipums_usa.csv` in that ACS folder (`raw_data/ACS/v1/2024/` for 2024, `raw_data/ACS/v1/2023/` for the 2019 records), with a `.provenance.txt` beside it. It holds, for each person, the Census serial number and person number (`serialno`, `sporder`), a numeric unit id unique across households (`tax_unit`), and the unit's values: `agi`, `magi`, `mars`, `agi_wages` (the matched return's W-2 Box 1 wages in `agi`), `acs_wages_box1` (the unit's ACS wages on the Box 1 concept), `premium_tier` (the unit's pre-tax health premium tier, 0 if none), and `filer` (1 for the unit's primary filer or spouse). 1b stops if any of these is missing.
   - The file comes from the Affordability-Index tax units and returns (`Budget-Lab-Yale/Affordability-Index`, described in Open item 3 of `docs/nsece_2019_to_2024_crosswalk.md`). `Rscript src/misc/make_tax_unit_crosswalk.R <year> <ai_income_dir> <out.csv>` converts one income run: units from `tax_units_<year>.parquet`, and AGI and MAGI from the implicate-1 file `*_m1_<year>_federal.parquet` (primary returns only, the two returns of a couple living together added). The converter also reads the run's `contrib/donor_pool_<year>.parquet` for tax-exempt interest and the pension split. A return whose donor is not in the pool takes those values from the Tax-Data year file the pool came from, linked as `<ai_income_dir>/<year>/taxdata/tax_units_<year>.csv`, and the converter stops if the donor is in neither. Add `--check` to see whether the input files are newer than the crosswalk.
   - `mars` is the filing status of the unit's return (1 single, 2 joint, 3 separate, 4 head of household, 0 no return), and 1b uses it as the unit's filing status. A couple with two unmarried returns (single and single or head of household) is written as 2, because 1b keeps the couple in one unit. The tax shells keep the two returns apart.
   - The crosswalks and tax shells come from John Iselin's newest production income run, and we rebuild both whenever he promotes a newer one. That run is `R1_census` (promoted 12 December 2026, his decision D192). It is `V10_census` (promoted 9 December 2026, D191, on Tax-Simulator `41ab251`) with one change: a unit that reports retirement income draws only donors with a pension or an IRA distribution. Its donors come from Tax-Data `2026111310_rebuild_issue33`, as in `V10_census`. Couples living together may file separately, and a unit whose spouse lives elsewhere may be half of a joint return. The run is in his `budget-lab/Affordability-Index` clone, under `data/interim/weights_census/income/<year>/`, and not in the shared folder, and a promotion overwrites those folders, so each build copies the files it reads into a snapshot first, in the shared `model_data/ECEC-Simulator/ai_income/<run>/` (`affordability_index.snapshot` in `config/tax_shells.yaml`). The crosswalk and the shells use the same implicate (1), so they describe the same returns. In the `R1_census` files every unit has a return and every donor is in the donor pool, for both 2019 and 2024. Crosswalks from older runs (`_v10_`, `_v9_`, `_magi_`, and unversioned files) stay in the shared folders for older code.
   - Every run checks this at the start (`check_tax_inputs_current()`). The tax-shell folder holds `source_run.csv`, which records the size, modification time, and MD5 checksum of each file of John's run that the build read. The run compares those with his live files and stops if the content of any file changed, which means he promoted a newer run. Rebuild the crosswalks and the tax shells from the new run. A run that cannot read his folder, or a shell folder with no record, gives a warning and continues. `--allow-old-tax-inputs` turns the stop into a warning, for rerunning past results.
   - Utility income uses modified AGI (MAGI), decided with Harris Eppsteiner and John Iselin on 2026-12-04: `MAGI = AGI + pre-tax retirement contributions + pre-tax health premiums + tax-exempt interest + nontaxable pensions + nontaxable Social Security`. Each unit's values come from its matched Affordability-Index return. The pre-tax contributions and premiums are the return's gross wages (`y_wages`) minus its Box 1 wages. Nontaxable Social Security is the return's gross benefit minus `txbl_ss`. The demand policies' income tests, the CDCTC, and the AGI groups in the output tables use AGI, because the policies we model (Murray-Kaine and BBBA) and the tax law test AGI, a legal concept.
   - The primary caregiver has three work choices: none, part-time (under 35 usual hours a week), or full-time (35 hours or more). For the two choices the caregiver did not make, earnings are the caregiver's hourly earnings times the caregiver's predicted weekly hours and annual weeks in that choice (`fill_cf_hours_weeks()`). Four regression forests predict them, for hours and weeks under part-time and full-time work, each trained on parent caregivers observed in that choice. The choice the caregiver made keeps the caregiver's own hours and weeks. A caregiver not at work in the survey week who reported usual hours and weeks for the past 12 months uses those for the work choice they match (part-time under 35 hours, full-time otherwise). The other work choice uses the forest. 1b writes the caregiver's wages and self-employment income in each choice to `acs_tax_states_<year>.csv`, which the tax-shell build reads. In the shells, gross wages (and MAGI) change by the change in gross wages, and Box 1 wages (and AGI) change by `k × (change in Box 1 wages)`, where `k = matched return's Box 1 wages / unit's ACS Box 1 wages`. Self-employment income gets neither deduction.
   - `compute_box1_wages()` converts gross wages `g` to Box 1 wages by John Iselin's rule: `w = g / (1 + r)`, then `Box 1 = w − min(p, 0.25w)`. `r` is the pre-tax retirement contribution rate for the wage band of `g`, about 1 to 7 percent (SOI Form W-2 study, tax year 2019 for 2019 and tax year 2020 for 2024, `WAGE_BOX1_RATES`). `p` is the average employee health premium in private-sector plans (MEPS-IC). For 2024, `p` is $1,789 for single coverage, $4,707 for employee-plus-one, and $7,216 for family. Only the higher-wage filer with employer coverage pays it.
   - The Affordability-Index AGI and MAGI are in calendar-year dollars. The ACS reports income over the past 12 months, so John Iselin multiplies Box 1 wages by a reference-period scalar after the rule above (1.0236 for 2019 and 1.0276 for 2024) and self-employment income by its own scalar (1.0212 and 1.0264). 1b applies the same scalars to the work-choice wages and self-employment income (`ACS_REF_PERIOD_SCALAR`). With them, the rule reproduces John's ACS Box 1 wages for each unit.

   **Tax shells.** Federal taxes come from files computed ahead of the run, one set per survey year (2019 and 2024) and one file per simulation year. `src/tax_shells/` (Bouchet only, because the returns are built on the IRS public use file) runs the Budget Lab's tax calculator, `tax-simulator-gpu`, on each parent unit's own returns in each work choice, with the CDCTC, CTC, and EITC turned off. The simulation then computes those three credits from the year's tax law. `src/tax_shells/README.md` describes the build.
   - A parent unit has one return or two. Slot 1 is the primary caregiver's return. Slot 2 is the other parent's, when that is a different return: cohabiting parents, spouses filing separately, or a couple John's income run assigned two unmarried returns. Each return keeps its own filing status and dependents. Credits are computed return by return and added up.
   - The caregiver's earnings change only the caregiver's own side of the caregiver's own return. The returns of caregiver units (children with no parent in the household) and of caregivers who are someone's dependent stay the same in all three choices.
   - `shells_<year>.parquet` has one row per parent unit, return slot, and work choice: AGI, MAGI, whether the return files, income tax before credits, net investment income tax and surtax, the other nonrefundable credits (those applied before the CTC and those applied after), other refundable credits, employee and employer payroll tax, earned income, investment income, and dependents by credit category. The base year adds two rows with caregiver earnings 1 percent higher, for the calibration's wage elasticities.
   - The same folder holds `credit_params.csv` (the CDCTC, CTC, and EITC law by year and filing status, from the calculator), `population_agi_stats.csv` (the national AGI percentiles for the income groups in the output, and the median AGI of four-person filers that sets the means-tested eligibility lines), `child_slots.parquet` (which return claims each child), `source_run.csv`, and `manifest.json`.
   - Future years start from the same base-year returns. Wages and self-employment income grow with the model's hourly wage projection. Every other dollar amount grows with Tax-Data's per-return growth in that amount, measured at base-year weights. The calculator then applies each year's law.
   - The shells belong to one ACS interface, because they hold each parent unit's taxes at the earnings 1b gave it. Every run compares the fingerprint of its `acs_tax_states_<year>.csv` with the one in `manifest.json` and stops if they differ. Calibration writes the shells' id into the demand parameter file, and reuse of that file (`-C`) or of a baseline (`-b`) stops if the shells have changed since. For a fast test, use `-C` or `-A` with `--sim-sample 1`.

   **Taxes in the model.** `compute_policy_components()` computes the budget of each parent unit in each choice, for the calibration, the equilibrium solver, the results after the solve, and the mechanical cost of a policy.
   - Order of the credits on each return: the EITC first (fully refundable), then the CDCTC against income tax left after the foreign tax credit (counting the return's modeled children under 5, with 100% take-up and continuous phaseouts), then the CTC against income tax left after the CDCTC and the other credits that come before it. The refundable part of the CTC uses what is left, with the law's earnings formula and, for three or more children, its payroll tax alternative. Other nonrefundable credits use any income tax that remains.
   - `taxes` is federal income tax after all credits except the CDCTC, plus employee and self-employment payroll tax, plus any `policy_tax` change. The CDCTC is kept apart as `cdctc`, so cost of care is `gross cost - subsidy - CDCTC` and income is `MAGI - taxes + transfers`. The CTC and EITC are already inside `taxes`. The outputs report their cost in memo columns (`total_ctc_cost`, `total_eitc_cost`) that must not be added to the budget effect.
   - A scenario in which a larger CDCTC leaves less income tax for the CTC to offset pays a smaller CTC, and that loss shows up in `taxes`.

   **2024 weights and staffing.** The 2024 NSECE runs with its published survey weights and with center staffing from the workforce file, as 2019 does.

   Each run rebuilds the price-model cache in `cache/price_models/`, so runs with different settings must not share one code folder at the same time.

2. **Calibration** - Estimates CRRA demand parameters (beta, rho) by targeting empirical elasticities. Backs out household-level preference heterogeneity (alpha matrices) from observed/imputed choice probabilities.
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

Solves for market-clearing prices across four care sectors (unpaid center-based, low-priced center-based, high-priced center-based, paid home-based) using L-BFGS-B with warm-start from the previous year. Demand is multinomial logit over choices of employment, care type, and care hours. Supply is constant-elasticity labor supply. For quantity-limited policies, sector offer rates are additional equilibrium objects solved by a nested root-find at each price evaluation (state-conditional choice probabilities do not depend on the offer rates, so the inner solve works on precomputed per-state aggregates).

The base-year labor supply `L_0` is the provider-side workforce from the NSECE: `L_req` times each sector's child-hours (1a). Calibration does not read it. Labor demanded at survey prices is below it (81% without a BA and 73% with one in 2019), so the base-year simulation solves wages below the survey wage.

Labor cost uses the Stanford Childcare Model's employer cost multipliers (`STANFORD_WAGE_MULTIPLIERS` in `constants.R`): 1.25 times the wage at centers for fringe benefits, 1.1 for home-based helpers for payroll tax, and 0.8 for home-based owners as a self-employment discount. The home-based multiplier for each education group is the weighted owner and helper mix of listed providers (about 0.93 without a BA and 0.90 with one). The multipliers raise cost only, as in the Stanford model: unit labor cost is `(L_req * M) %*% w` (`get_labor_cost_matrix()`), where `M` is the 4 x 2 multiplier matrix saved as `labor_cost_multipliers` in the supply YAML. Staff ratios (`L_req`), labor demand, and `L_0` stay in worker-hours, and the percentage wage subsidy (`employer_tax_credit.yaml`) pays its rate on wages (`L_req %*% w`), not on benefits. Base-year prices do not change, and the non-labor residuals absorb the change. `--no-stanford-multipliers` turns the multipliers off. Older supply files without `labor_cost_multipliers` fold the multipliers into staffing, so rerun 1a rather than reuse them.

### Parent Unit Types

Families are classified into 2 types by number of children:
- **c1**: 1-child families (45 choice alternatives)
- **c2plus**: 2+ child families (675 choice alternatives)

Each choice combines: primary caregiver employment (FT/PT/NW) x child care arrangements (type x hours per child).

Children with no parent in the household (about 3.6% of ACS children under 5 in households) get a caregiver in 1b. The ACS names no caregiver. It gives each person's relationship to the householder and asks grandparents whether they are responsible for most of the basic needs of grandchildren in the household (IPUMS `GCRESPON`). The caregiver is a grandparent 18 or older who answers yes (the householder if among them, else the one listed first). Otherwise it is the householder, at any age. In the 3,249 ACS 2024 households where a grandparent reports being the caregiver, the householder is that caregiver 87.6% of the time, and data-based pickers (cell averages, a random forest, a conditional logit, donors) do no better in 5-fold cross-validation (85.3% to 88.1%). In the 2024 ACS, of children under 5 in households, 0.97% have a responsible grandparent and 2.67% take the householder. `GCRESPON` comes from `grandparent_caregivers_<year>.csv` (`SERIAL`, `PERNUM`, `GCRESPON`) beside `ipums_usa.csv`. Without that file, 1b uses the householder rule and prints a warning. A caregiver who is already a parent in the household takes the child into that parent unit. Otherwise the child forms a caregiver unit (`caregiver_unit = 1`). The caregiver is treated like a father: their work stays at what was observed, and only the children's care responds to prices and policy. Their care probabilities are the NSECE care distribution of no-parent children by whether the caregiver worked last week (`no_parent_care_dist` in 1b, `cg_works` from 1a: the guardian the NSECE names in `PRGCH`, else the respondent), not the care forest. The ACS caregiver's observed hours pick the distribution. Two children in a caregiver unit share the same care with probability `sibling_tie_rate`, the excess same-care rate of sibling pairs in NSECE calendar households with parents (0.63 in 2024), and otherwise draw from their own distribution. 1b first links an unlinked grandchild to a mother when exactly one woman grandchild of the householder 15 to 45 years older lives there, since the ACS records great-grandchildren as grandchildren and IPUMS does not link grandchild to grandchild. Caregiver units have zero weight in the calibration elasticity targets, take `pc_group = 'caregiver'` (no employment targeting), and are left out of parental employment results.

No child with no parent is dropped. Children in group quarters are already excluded.

The primary caregiver is the mother in a two-parent family. In a same-sex couple it is the parent with fewer weekly work hours, and on a tie the parent listed first (`get_primary_caregiver()` in 1b). In NSECE couples where both sexes are known, the parent who works less is the mother about 75% of the time.
Family preparation retains pseudo-family IDs in samples with no families of three or more children and adds missing second-child slots in samples containing only one-child families. `Rscript tests/test_pseudofamily_split.R` checks these cases and verifies that splitting larger families preserves family and child weights.

### Two-Stage Choice Simulation

1. **Equilibrium**: Uses softmax probabilities (smooth, differentiable)
2. **Post-equilibrium**: Expands with Gumbel epsilon shocks, collapses to discrete choices via argmax

### Effect Decomposition

Results decompose policy impacts into mechanical (pure generosity change at baseline behavior) and behavioral (additional impact from changed choices) components.

## Policy Channels

The simulator supports eight independent policy channels, all specified per-scenario in the runscript CSV:

| Channel | Config directory | Function | Description |
|---------|-----------------|----------|-------------|
| Demand subsidies | `config/policy_demand/` | `do_demand_policy()` | Returns subsidy matrix (n_units x n_choices) |
| CDCTC | `config/cdctc/` | `do_cdctc_policy()` | Child & Dependent Care Tax Credit: nonrefundable and refundable parts by choice. `arpa.R` is the 2021 law |
| CTC | `config/policy_ctc/` | `do_ctc_policy()` | Child Tax Credit by work choice, before the cap at income tax. `arpa.R` is the 2021 law |
| EITC | `config/policy_eitc/` | `do_eitc_policy()` | Earned Income Tax Credit by work choice. `expand_20pct.R` raises the credit 20 percent |
| Supply | `config/policy_supply/` | `do_supply_policy()` | Transforms market prices to supplier-received prices |
| Other taxes | `config/policy_tax/` | `do_tax_policy()` | Any other tax change by work choice, such as a universal child credit. Written to `policy_tax_adj.{none,pt,ft}` (negative = tax cut) and added to taxes |
| Transfers | `config/policy_transfer/` | `do_transfer_policy()` | Choice-dependent cash transfers (n_units x n_choices). They enter income, not care costs, with their own budget line |
| Employer subsidies | `config/employer_subsidy/` | YAML config | Percentage or dollar wage subsidies to providers. A dollar subsidy must set `base_year`, the year its dollar amounts are in. The model grows it by hourly wages from that year. Since 2026-12-08 the model stops when `base_year` is missing, where it used 2019 before |

See existing policy files for function signatures and examples.

### Quantity-Limited (Rationed) Demand Policies

Demand policies can limit program slots by paid sector (e.g., New York's 2K
program). Offers are drawn **per eligible child, per rationed sector** as
independent Bernoulli lotteries; the equilibrium solves sector offer rates
(nested inside each price evaluation) so that expected take-up — counted in
weighted children — equals the slot count, or the offer rate hits 1 with slack
when the program is undersubscribed.

A rationed policy file (see `config/policy_demand/ny_2k_style.R`) additionally
defines:

- `rationing$slots` — length-4 slot counts by market sector (sector 1 must be
  0), or a `function(year)` for a slot schedule (program ramps should use this
  rather than the runscript `phase_in_years` column, to avoid double-counting)
- `is_child_program_eligible(parent_units_df, child_idx)` — which units' child
  can enter the lottery (must match the eligibility the subsidy function
  applies internally)
- `do_demand_policy(..., offered1, offered2)` — offer-conditional subsidies

Existing (unrationed) policies need no changes. Post-equilibrium, the discrete
stage draws actual offers per record from a dedicated RNG stream (epsilon
draws stay aligned with the baseline) and persists them as `offer_child*.j`
columns. The mechanical effect uses **Option A**: baseline records inherit the
policy run's offer draws, so mechanical take-up intentionally differs from the
slot count (windfall to lottery-winning inframarginal users; see
`docs/mechanical_effect_rationed_programs.html`). Per-scenario diagnostics
land in `models/equilibrium/rationing_<year>.csv` (slots, offer rates,
expected/realized/mechanical take-up) and in the solver results file.

Rationed policies are supported for counterfactual scenarios only (not the
baseline).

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
| `state` | Optional state-level analysis: USPS postal code(s), semicolon-separated (e.g., `NY` or `NY;CA`). Absent/blank/`all` = national run |

Not all columns are required. A runscript can omit columns that have defaults, such as `policy_transfer`.

## State-Level Analysis

Setting the `state` runscript column (USPS codes, semicolon-separated, e.g. `NY;CA`) runs the simulation for each geography instead of nationally. `NYC` can be named beside the states. `config/runscripts/state_targets_smoke.csv` runs KY, NJ, NY, and VA. `state_targets_all.csv` runs the 50 states, DC, and NYC. The full design is in `docs/state_level_analysis.md`, the method is in the memo `state_data/docs/methodology-<date>.pdf`, and the input builds are in [state_data/README.md](state_data/README.md).

The national run (no `state` column, default settings) is main's. State machinery adds inputs and switches but does not change the national run. Processing and calibration stay national. Households are filtered to the geography at simulation initialization, before any `--sim-sample` subsampling. Each geography solves its own equilibrium, summary tibbles gain a `state` column, and output goes to `simulation/{scenario_id}/states/<ST>/`. Run provenance is written to `metadata/state_analysis.yaml`.

### State Inputs

| Input | Location | Description |
|-------|----------|-------------|
| Demand | `config/state/demand/<GEO>_<year>.csv` | Base-year annual hours by care type, one file per base year (`--nsece-year`). Re-anchors the calibrated alpha matrices with a per-care-type contraction (`adjust_alpha_for_state.R`). |
| Supply | `config/state/supply/<GEO>_<year>.yaml` | Same schema as `supply_2019.yaml`. State wages, staffing scaled by NSECE observed staffing (region x urban density), and a local non-labor residual: local base-year price (NDCP county prices at the NSECE national level; fills for missing counties, years, and states in `docs/state_level_analysis.md` §7) minus local labor cost. Elasticities stay national. |
| Employment | `config/state/employment/<GEO>.csv` | State employment growth in place of the national CBO path. |

`state_data/code/00_build_demand_targets.R` writes the demand files, and `resources/supply/state_supply_params.R` writes the supply files. NYC households are selected by STATEFIP 36 and the five borough county FIPS (`config/substate_geographies.csv`), which needs an ACS pull with `COUNTYFIP`. A state run needs an interface that stores `STATEFIP`, `p0`, and child weights with the alpha matrices.

Staffing uses NSECE observed staffing by Census region and urban density. The
October 1, 2019 legal ratios stay as a frozen diagnostic,
`resources/supply/licensing_ratios_reviewed_2019.csv`; see
[state_data/README.md](state_data/README.md#legal-staffing-ratios-diagnostic-only).
The files that built and audited them were removed on 4 November 2026; commit
f96978c holds them.

Rebuild supply inputs with `Rscript resources/supply/00_update_state_supply.R`.
It builds annual wages and all supply YAMLs. `--skip-annual-wages` reuses an
existing annual panel. `state_supply_params.R --check` validates annual wage paths
as well as staffing. `Rscript tests/test_state_staffing_inputs.R` checks the frozen
legal ratios, population normalization, and all 52 saved YAML staffing payloads.
`Rscript tests/test_state_orchestration.R` checks national delegation and state
isolation across sequential, parallel, and finalization paths using small fixtures.
Configured raw-data roots take precedence over repository resources, including
nested source folders; check with `Rscript tests/test_raw_data_paths.R`.

NY and NYC retain their own production calibration. The NY demand target is the
NYC target plus a rest-of-state target built from the common-rank partition
sidecar of `acs_p0_shares.R`, so NY minus NYC equals rest of state exactly; the
NY/NYC diagnostic checks this and passes `--strict-additivity`.
See `Rscript tests/test_nyc_partition.R`.

### Settings

| Variable | Values | Description |
|----------|--------|-------------|
| `ECEC_URBAN_DENSITY` | `0` (default), `1` | `1` sets the center tier line by region, urban density, and age band. `0` uses the national median by age band, as main. State setup uses `1`. |
| `ECEC_INCOME_RANK` | `national`, `national_rpp` | `national` ranks nominal income, as main. `national_rpp` divides income by the state price level (BEA RPP). Unset, it follows `ECEC_URBAN_DENSITY` (`1` -> `national_rpp`, the state baseline; `0` -> `national`, as main). |
| `ECEC_STATE_ALPHA_PRICE` | `state` (default), `national` | `state` rebuilds each state's alpha at the state's own 2019 supply prices before re-anchoring, and checks the base-year identity and sector hours. `national` keeps the alpha at national prices. National runs do not read it. |

Each calibration stage records both settings, and a later stage stops if its setting differs from the interface's.

### Price Wedge

Each parent unit with a child under 5 gets one price multiplier for each paid care type. The multiplier is a quantile of a quantile regression forest (`ranger`, 500 trees) trained on NSECE provider rows. The forest target is the household payment divided by the base price. Its features are income percentile, Census region, number of parents, and mean age of the children under 5. ACS parent units rank baseline AGI, and NSECE ranks household income, both under `ECEC_INCOME_RANK`. One percentile from 1 to 99 is drawn for each parent unit and shared across care types. The multiplier is clipped to [0.1, 5]. 1a writes the diagnostics to `estimation/models/`.

Year preparation checks finite positive wedges against the cache by household and parent-unit keys. Constant wedges are valid in small samples. Missing or duplicate cache keys and changed joined values stop the run. Check this guard with `Rscript tests/test_price_wedge_integrity.R`.

### Center Price Tiers

A paid center is high-priced at or above a tier line. Centers use their posted price and families use their hourly payment. With `ECEC_URBAN_DENSITY=0` the line is the national median posted price for the age band, weighted by survey weight times FTE enrollment. With `ECEC_URBAN_DENSITY=1` it is the line for the region, community urban density, and age band (`src/shared_functions/urban_density.R`). 1a writes the line to `estimation/data/nsece_tier_thresholds_2019.csv`.

### Recalibration

State demand targets, supply files, employment paths, simulation code, policies, and runscripts take effect at simulation start. Reuse an interface with `-C`. A new ACS pull, a new `--calib-sample`, processing or calibration code, or new national supply parameters need a new interface (`--setup-only`). After one, update the state inputs in order:

```bash
# 1. p0 summaries on the new interface (cluster); replace outputs in resources/acs and state_data/out
Rscript state_data/cluster/acs_p0_shares.R <interface> <out.csv>
# 2. NSECE constants, if NSECE processing changed; copy them into 00_ and 05_
Rscript state_data/code/02_derive_nsece_constants.R
# 3. Demand targets
Rscript state_data/code/00_build_demand_targets.R --all --check
# 4. Copy estimation/supply/supply_2019.yaml over resources/supply/US_NSECE__national_supply_parameters__2019.yaml, then
Rscript resources/supply/00_update_state_supply.R
# 5. Tests
Rscript tests/test_state_analysis.R
Rscript tests/test_state_staffing_inputs.R
```

A fresh clone also needs `cache/price_models/price_qrf_models.rds`, which is not in git. Copy it from an existing checkout or run 1a.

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

`Rscript src/4_output/report_figures.R <timestamp> [out_dir] [snapshot_year]` builds the report's figures and tables from a finished run of the score runscript. It writes to `<run>/figures/`, or to `out_dir` when given. The years come from the run: the first simulated year is the dollar year and starts the three 10-year budget windows, and the enrollment, employment, wage, and price figures show `snapshot_year` (default 2030), which must be a run year. Besides the PNG files and the budget and NPV CSVs, it writes `report_data/`, one CSV per report table and figure (`T1`, `F1` to `F9`, `T3`, `T4`), and `meta.csv`, which records the dollar year, the snapshot year, and the first budget-window year. Those files have the sheet names and columns of the published data download (`TBL-Data-ECEC-Subsidies-202604.xlsx`), and they keep its label "Provider Tax Credit" for the `wage_subsidy` scenario. `F1` and `F2` plot the subsidy schedules for a hypothetical family. The script reads the three-person median income for those schedules from the run's own `simulation/baseline/totals/levels/median_income_thresholds.csv` (column `family_size_3`, row 2026), the same threshold the policies test against. It stops if that file or row is missing. On run `202608172156` that income is $93,108, and the files match the published download in every sheet except one column. In the published `F2`, the "Income-Limited Subsidy" column is zero at every income and cost of care. The script gives that policy the same schedule as the universal subsidy for families below 250 percent of the median income. That schedule follows `config/policy_demand/means_tested.R`, the download's own `F1` at a $20,000 cost of care, and the report text on Figure 2, which says both subsidies "grow dollar-for-dollar with care costs above each family's copay." The current-law credit in both figures phases down from $15,000 of AGI for every filing status, as in the tax shells' `credit_params.csv`. The published version used $30,000 for joint filers. The change moves no plotted value, because the family's income tax caps the credit wherever the two rules differ.

`Rscript src/4_output/report_chart_data.R <report_data dir> [out_dir]` turns those CSVs into chart-engine input: one folder per report figure or table, each with a `data.csv`. It writes to `<report_data dir>/../charts/`, or to `out_dir` when given. The folders keep the report's numbering: `ecec-subsidies/fig01-subsidy-by-agi` to `fig09-economic-value` (plus `fig09b-economic-value-pct`), `tab01-summary` to `tab04-fiscal-npv`, and `tabA1-care-credit` for publication 1476, and `ecec-model/tabA1-test-score-studies` for publication 1477. The chart specs (`chart.yaml`, `table.yaml`) are not written here. Table 3's period labels come from `meta.csv`. Tables 2 and A1 of publication 1476 are text typed from the publication. Table A1 gives the current-law threshold as "$15,000 (all filers)", where the publication says "$15,000 / $30,000 (single/joint)". The studies table reads its estimates from `resources/late_study_estimates.csv`.

## SLURM Parallelization

Simulation years can be processed in parallel via SLURM job arrays:

```bash
./slurm/launch_array.sh -r report_runs -n 20 -C 202602052017 --sim-sample 20 -f
```

To keep a test out of the shared folders, add `--output-root`, `--tax-shells-dir`, `--scratch-dir`, and `--log-dir`. `--job-prefix` starts each job's name.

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

## State supply input updates

`resources/supply/00_update_state_supply.R` rebuilds state supply files using NSECE observed staffing and annual wage ratios. National runs retain their existing supply inputs.

1. Acquire annual BEA/BLS data: `python resources/supply/acquire_annual_supply_data.py` (requires `lxml`). Store OEWS all-data ZIPs in `resources/bls_oews/` and BEA archives in `resources/bea/`. Download URLs and hashes are recorded in `resources/supply/annual_supply_sources.json`.
2. Rebuild supply: `Rscript resources/supply/00_update_state_supply.R`. While annual BLS files are pending, explicitly pass `--skip-annual-wages` to retain 2019 wage anchors.
3. Regenerate care-mix weights from the calibration interface, with `ECEC_URBAN_DENSITY=1`, `ECEC_INCOME_RANK=national_rpp`. The price comparison requires a `.provenance.txt` sidecar beside its p0-by-age input.
4. Run `Rscript state_data/code/16_ndcp_model_prices.R`; run `Rscript state_data/code/17_historical_price_validation.R <macro_dir> [run_root ...]` for historical price validation of centres and paid homes (`ndcp_historical_*`, `ndcp_historical_home_*`). Historical comparisons hold 2019 county population and care-mix weights fixed. Optional run roots add a projected-year check: simulated equilibrium prices (`solver_results_<yr>.txt`) vs the latest NDCP year grown with CPI (`ndcp_projected_*`).

Annual wage paths multiply each education group's 2019 wage by its local-to-national ratio change, in addition to national wage growth. The last observed ratio is carried forward; missing interior years stop the run. Annual all-items RPPs are available through `get_regional_price_parity()` for survey-year matching; the 2019 training ranks remain fixed. Non-labor residuals stay at their 2019 local values and grow with CPI. Staffing evidence and source status are recorded in `state_data/docs/SOURCES.csv` and the detailed licensing audit registry.

## Requirements

- R 4.0+
- Key packages: arrow, data.table, tidyverse, yaml, ranger, openxlsx, sampleSelection, Hmisc, matrixStats

State input diagnostics: `Rscript state_data/code/analyze_annual_wages.R` checks saved annual wage paths. `Rscript state_data/code/analyze_national_care_totals.R` writes six care-type gaps against the price-adjusted national calibration, excluding NYC. Historical price validation uses the fixed 2019 local residuals with CPI growth. Adaptive employment-shift bounds are covered by `Rscript tests/test_employment_shift_bounds.R`.
