# ECEC-Simulator

A microsimulation model of the U.S. early childhood education and care (ECEC) market. Simulates behavioral responses to policy interventions by solving for equilibrium between childcare demand (families) and supply (providers).

## Overview

ECEC-Simulator evaluates childcare policy proposals by:
- Modeling family decisions over employment and childcare arrangements using a structural discrete choice model
- Solving for market equilibrium prices across four care sectors
- Computing fiscal costs, distributional impacts, and poverty effects
- Decomposing effects into mechanical (policy generosity) and behavioral (response) components
- Projecting outcomes forward across multi-decade horizons (e.g. 2026-2055)

**Data Foundation**: IPUMS USA (ACS), corrected Census ACS-SPM tax units, NSECE (National Survey of Early Care and Education), Tax-Simulator output, Macro-Projections

## Quick Start

```bash
# Basic run with a test scenario
Rscript src/main.R --runscript speed_test

# Reuse all processed data from a prior run
Rscript src/main.R -r speed_test -C 202601151200

# Run with reduced sample for quick testing
Rscript src/main.R -r speed_test -a 1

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
| `--use-cached-etrs` | `-c` | Use cached effective tax rates |
| `--use-cached-donors` | `-d` | Use cached donor pool instead of rebuilding |
| `--calib-sample` | `-a` | ACS sample percentage for calibration, 1-100 (default: 100) |
| `--sim-sample` | | ACS sample percentage for simulation, 1-100 (must be <= `--calib-sample`) |
| `--setup-only` | | Run processing + calibration only, skip simulation |
| `--n-draws-per-record` | `-n` | Monte Carlo draws per record for discrete simulation (default: 10) |
| `--seed` | `-s` | Seed offset for Gumbel epsilon draws (default: 0) |
| `--fiscal-npv` | `-f` | Enable child fiscal NPV calculations (requires Tax-Simulator-Full-MTR) |
| `--reference` | `-R` | Timestamp of prior run for regression comparison |
| `--no-price-wedge` | | Disable price wedge heterogeneity (set all wedges to 1.0) |
| `--no-stanford-multipliers` | | Drop the Stanford labor-cost multipliers, which are on by default (see Equilibrium below) |
| `--no-employment-targeting` | | Skip employment targeting in equilibrium solver |
| `--allow-old-tax-inputs` | | Run with tax donors and crosswalks older than John Iselin's newest production income run. The run warns instead of stopping (see Tax donors below) |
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
- Same estimation data — combine with `-C` pointing at the same run (e.g., `-r my_runs -C 202603111322 -b 202603111322`)
- The source run must cover every year in the current runscript, and its baseline must have converged in each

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
└── shared_functions/         # Reusable utilities (one function per file)

config/
├── default_paths.yaml        # File system paths & data dependencies
├── runscripts/               # Scenario definitions (CSV files)
├── policy_demand/            # Demand-side subsidy policies
├── policy_supply/            # Supply-side policies
├── cdctc/                    # Child & Dependent Care Tax Credit policies
├── policy_tax/               # Tax policies (CTC-like credits)
├── policy_transfer/          # Choice-dependent cash transfer policies
├── employer_subsidy/         # Employer wage subsidy configs (YAML)
├── wage_floor/               # Wage floor configs (YAML)
├── demand/                   # Calibrated demand parameters (timestamped)
└── supply/                   # Calibrated supply parameters (timestamped)

tests/                        # testthat test suite
slurm/                        # SLURM parallel execution scripts
```

## Model Flow

1. **Processing** - Process NSECE (supply-side) and ACS (demand-side) microdata. Imputes earnings (Heckman selection), childcare enrollment and prices (random forest), employment (random forest), taxes (percentile-based donor matching), and SPM poverty units. Tax units and AGI come from the Affordability-Index files in both years (see "ACS files and tax units" below). The tax donors are those same ACS tax units' returns run through Tax-Simulator (see "Tax donors" below).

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

   **Calibration year and ACS pairing.** The model is calibrated on one NSECE survey and the ACS year paired with it (`NSECE_ACS_YEAR_PAIRS` in `src/shared_functions/constants.R`): the 2019 NSECE with the 2019 ACS (default), or the 2024 NSECE with the 2024 ACS. The ACS year is the model base year: utility is measured in its dollars, growth factors and population aging start from it, Tax-Simulator donors and the OASI tax maximum are taken for it, and estimation files carry its suffix (`acs_*_<year>.csv`, `supply_<year>.yaml`, `demand_params_<year>.yaml`, `alpha_*_<year>.rds`). The NSECE household tables keep the survey year (`nsece_*_2024.csv`). When the survey year differs from the base year, 1a converts NSECE dollars to base-year dollars (care worker wages by the hourly wage index, the non-labor price residuals and the Other Paid price by CPI-U) and records the factors and the survey-year values in the supply YAML. The price-model cache is `cache/price_models/price_qrf_models.rds` for 2019 and `price_qrf_models_<survey year>.rds` otherwise.

   **ACS files and tax units.** 1b reads the ACS from the `ACS-<year>` dependency in `config/default_paths.yaml` when one exists (`ACS-2024`), else from `ACS` (the 2019 records). The 2023 ACS is not used as a stand-in. Tax units and AGI come from a tax-unit crosswalk in both years. 1b stops when the crosswalk is missing.
   - The crosswalk is `tax_unit_crosswalk_v10_<year>.csv`, beside `ipums_usa.csv` in that ACS folder (`raw_data/ACS/v1/2024/` for 2024, `raw_data/ACS/v1/2023/` for the 2019 records), with a `.provenance.txt` beside it. It holds, for each person, the Census serial number and person number (`serialno`, `sporder`), a numeric unit id unique across households (`tax_unit`), and the unit's values: `agi`, `magi`, `mars`, `agi_wages` (the matched return's W-2 Box 1 wages in `agi`), `acs_wages_box1` (the unit's ACS wages on the Box 1 concept), `premium_tier` (the unit's pre-tax health premium tier, 0 if none), and `filer` (1 for the unit's primary filer or spouse). 1b stops if any of these is missing.
   - The file comes from the Affordability-Index tax units and returns (`Budget-Lab-Yale/Affordability-Index`, described in Open item 3 of `docs/nsece_2019_to_2024_crosswalk.md`). `Rscript src/misc/make_tax_unit_crosswalk.R <year> <ai_income_dir> <out.csv>` converts one income run: units from `tax_units_<year>.parquet`, and AGI and MAGI from the implicate-1 file `*_m1_<year>_federal.parquet` (primary returns only, the two returns of a couple living together added). The converter also reads the run's `contrib/donor_pool_<year>.parquet` for tax-exempt interest and the pension split. A return whose donor is not in the pool takes those values from the Tax-Data year file the pool came from, linked as `<ai_income_dir>/<year>/taxdata/tax_units_<year>.csv`, and the converter stops if the donor is in neither. Add `--check` to see whether the input files are newer than the crosswalk.
   - `mars` is the filing status of the unit's return (1 single, 2 joint, 3 separate, 4 head of household, 0 no return), and 1b uses it as the unit's filing status. A couple with two unmarried returns (single and single or head of household) is written as 2. A couple filing separately stays one unit, takes tax rates from joint donors, and gets no CDCTC (`config/cdctc/`). `prepare_donor_pool()` drops separate returns from the donor pool.
   - The crosswalks and tax donors come from John Iselin's newest production income run, and we rebuild both whenever he promotes a newer one. That run is `V10_census` (promoted 9 December 2026, his decision D191, on Tax-Simulator `41ab251`). Couples living together may file separately, and a unit whose spouse lives elsewhere may be half of a joint return. The run is in his `data/interim/weights_census/income/<year>/` and not in the shared folder, and a promotion overwrites those folders, so each build copies the files it reads into a snapshot first. The crosswalk and the donors use the same implicate (1), so each unit's observed AGI and its donor's tax rates come from the same return. In the `V10_census` files every unit has a return and every donor is in the donor pool, for both 2019 and 2024. Crosswalks from older runs (`_v9_`, `_magi_`, and unversioned files) stay in the shared folders for older code.
   - Every run checks this at the start (`check_tax_inputs_current()`). The donor folder holds `source_run.csv`, which records the size, modification time, and MD5 checksum of each file of John's run that the build read. The run compares those with his live files and stops if the content of any file changed, which means he promoted a newer run. Rebuild the crosswalks and the donors from the new run, then write a new record with `Rscript src/misc/make_acs_puf_tax_donors.R record <run> <donor folder>`. The record stage stops unless the snapshot still matches his live files. A run that cannot read his folder, or a donor folder with no record, gives a warning and continues. `--allow-old-tax-inputs` turns the stop into a warning, for rerunning past results.
   - Utility income uses modified AGI (MAGI), decided with Harris Eppsteiner and John Iselin on 2026-12-04: `MAGI = AGI + pre-tax retirement contributions + pre-tax health premiums + tax-exempt interest + nontaxable pensions + nontaxable Social Security`. Each unit's values come from its matched Affordability-Index return. The pre-tax contributions and premiums are the return's gross wages (`y_wages`) minus its Box 1 wages. Nontaxable Social Security is the return's gross benefit minus `txbl_ss`. The demand policies' income tests, the CDCTC, the tax donor match, and the AGI groups in the output tables use AGI, because the policies we model (Murray-Kaine and BBBA) and the tax law test AGI, a legal concept.
   - The primary caregiver has three work choices: none, part-time (under 35 usual hours a week), or full-time (35 hours or more). For the two choices the caregiver did not make, earnings are the caregiver's hourly earnings times the caregiver's predicted weekly hours and annual weeks in that choice (`fill_cf_hours_weeks()`). Four regression forests predict them, for hours and weeks under part-time and full-time work, each trained on parent caregivers observed in that choice. The choice the caregiver made keeps the caregiver's own hours and weeks. A caregiver not at work in the survey week who reported usual hours and weeks for the past 12 months uses those for the work choice they match (part-time under 35 hours, full-time otherwise). The other work choice uses the forest. In those choices, MAGI changes by the change in gross earnings. AGI changes by `k × (change in Box 1 wages) + (change in self-employment income)`, where `k = matched return's Box 1 wages / unit's ACS Box 1 wages`. Self-employment income gets neither deduction.
   - `compute_box1_wages()` converts gross wages `g` to Box 1 wages by John Iselin's rule: `w = g / (1 + r)`, then `Box 1 = w − min(p, 0.25w)`. `r` is the pre-tax retirement contribution rate for the wage band of `g`, about 1 to 7 percent (SOI Form W-2 study, tax year 2019 for 2019 and tax year 2020 for 2024, `WAGE_BOX1_RATES`). `p` is the average employee health premium in private-sector plans (MEPS-IC). For 2024, `p` is $1,789 for single coverage, $4,707 for employee-plus-one, and $7,216 for family. Only the higher-wage filer with employer coverage pays it.
   - The Affordability-Index AGI and MAGI are in calendar-year dollars. The ACS reports income over the past 12 months, so John Iselin multiplies Box 1 wages by a reference-period scalar after the rule above (1.0236 for 2019 and 1.0276 for 2024) and self-employment income by its own scalar (1.0212 and 1.0264). 1b applies the same scalars to the work-choice changes in AGI and MAGI (`ACS_REF_PERIOD_SCALAR`). With them, the rule reproduces John's ACS Box 1 wages for each unit.
   - Income tax for each choice is `tax donor's average rate × observed AGI + tax donor's marginal rate × (change in AGI)`. The model computes the CDCTC from the tax rules for each choice. The CTC and EITC change across choices only through the marginal rate. Payroll tax applies to gross earnings.

   **Tax donors.** The donor pool comes from the same Affordability-Index ACS tax units, not from Tax-Simulator's run on the Tax-Data PUF records. `src/misc/make_acs_puf_tax_donors.R` (Bouchet) builds it:
   - Each ACS unit's return in John Iselin's income build (implicate 1) is a Tax-Data record with the unit's filing status, dependents, and ages written over it. For each year, the script takes that record's Tax-Data lines for the year, writes the same unit's details over them, and runs John's pinned Tax-Simulator on the result (`41ab251` for `V10_census`, from the Affordability-Index file `config/income/tax_simulator_pin.csv`). The script sources John's income code at the commit that built the run (`f6aa519` for `V10_census`), not his current checkout.
   - The law is the baseline with the CDCTC set to zero, because the model computes the CDCTC itself. The marginal tax rate schedule over wage percentiles uses the same method as the earlier donors (Tax-Simulator branch `mtr-all-type`, `calc_mtrs_all()`, income tax only).
   - Years: 2019 from the 2019 ACS units, and 2024 to 2055 from the 2024 ACS units. The same units and household weights carry into every later year, while Tax-Data grows their incomes. The weights are the published files' census-revised household weights.
   - Tax-Data lines come from Tax-Data's rebuild of 13 November 2026 (issue 33, run 3), the version John's `V10_census` build used. The returns (implicate 1, census-revised weights) and their signatures come from the snapshot of the income run, in the converter's layout: `<year>/files/` and `<year>/contrib/signatures_<year>.parquet`.
   - The script stops if a return's donor is missing from a year's Tax-Data file, since dropping it would lose its household's weight.
   - The script's `check` stage reproduces John's AGI and net income tax exactly on 20,000 returns in each of 2019 and 2024.
   - The script reads its Bouchet paths (work folder, John's Affordability-Index code and Tax-Simulator clone, the income-run snapshot, Tax-Data lines) from `config/tax_donor_paths.yaml`, which git ignores. Copy `config/tax_donor_paths.example.yaml` to that name, fill it in, and run the script from the repo root.
   - The output keeps the Tax-Simulator layout (`static/detail/<year>.csv`, `static/supplemental/percentiles_<year>.csv`), and `Tax-Simulator` in `config/default_paths.yaml` points at it. `Tax-Simulator-Full-MTR`, which the fiscal present-value calculation uses for children's future earnings, still points at the Tax-Simulator PUF run.
   - The donors also set the median-income thresholds by family size, so they move the means-tested eligibility lines. The threshold is the weighted median AGI of four-person filers over all returns in that year's tax file, before married-filing-separately returns are dropped from the donors (`median_agi_4` in `prepare_donor_pool()`), as in the published model.

   **2024 weights and staffing.** The 2024 NSECE runs with its published survey weights and with center staffing from the workforce file, as 2019 does.

   Each run rebuilds the price-model cache in `cache/price_models/`, so runs with different settings must not share one code folder at the same time.

2. **Calibration** - Estimates CRRA demand parameters (beta, rho) by targeting empirical elasticities. Backs out household-level preference heterogeneity (alpha matrices) from observed/imputed choice probabilities.
   - The reported wage elasticity raises caregiver wages by 1 percent. For consistency with the simulation, AGI and MAGI change by the same rules as in the work choices (`agi_wage_share` and `magi_wage_share` from 1b), and income tax applies to the change in AGI. The demand parameters do not depend on this, because calibration targets the price and hours elasticities.

3. **Simulation** - For each year: ages the population, applies macro projections, loads policies, and solves for market equilibrium. Post-equilibrium, expands with Gumbel epsilon shocks and collapses to discrete choices via argmax.
   - The observed AGI that matches tax donors and sets the average-rate income tax grows with GDP per capita, as the rest of AGI does, so it stays in step with the donor percentile thresholds, which are in each projection year's dollars.
   - The change in AGI and MAGI from a work choice is a change in earnings, so it grows with hourly wages, as earnings do. A projection year's AGI is `observed AGI × GDP per capita growth + change in AGI × hourly wage growth`.
   - Household total income is not aged. Only processing (the fills and forests in 1a and 1b) uses it, on reported income, and the simulation takes only region from the household table.

4. **Output** - Writes level summaries and delta files (scenario minus baseline), generates formatted Excel workbooks.
   - The poverty measure sets each family's earnings from the parents' gross earnings in the chosen work, not from AGI, which leaves out pre-tax deductions.
   - Child earnings effects use the test-score effect matrices `resources/late_matrix_0-3yr.csv` and `late_matrix_3-4yr.csv` (row = care option a child moves from, column = option moved to) times 0.131, the earnings change per standard deviation of test scores from Chetty and others (2011).
   - `Rscript src/misc/make_late_matrices.R` rebuilds those matrices by the three steps in the published report: sub-effects by counterfactual care (inverse-variance weights, with bootstrap standard errors for effects implied by complier shares), additivity, and a quality adjustment from a 2019 NSECE quality index. It reads the study estimates from `resources/late_study_estimates.csv` and the complier shares from `resources/late_complier_shares.csv`. The quality index needs the 2019 NSECE files (Bouchet, or `--nsece-root`), or a saved index (`--quality-csv`). Output goes to `--out-dir` (default `local/late_matrices/`), and the script prints a comparison with the matrices in `resources/`. `--write` overwrites those matrices.
   - The original matrices (December 2025) had no derivation script, and the rebuild does not yet reproduce them. The pooled parent-to-center effect is 0.015 against 0.025 for children under 3, and the non-center effect is 0.275 against 0.333 for ages 3 and 4.

## Key Design Features

### Equilibrium

Solves for market-clearing prices across four care sectors (unpaid center-based, low-priced center-based, high-priced center-based, paid home-based) using L-BFGS-B with warm-start from the previous year. Demand is multinomial logit over choices of employment, care type, and care hours. Supply is constant-elasticity labor supply.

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

### Two-Stage Choice Simulation

1. **Equilibrium**: Uses softmax probabilities (smooth, differentiable)
2. **Post-equilibrium**: Expands with Gumbel epsilon shocks, collapses to discrete choices via argmax

### Effect Decomposition

Results decompose policy impacts into mechanical (pure generosity change at baseline behavior) and behavioral (additional impact from changed choices) components.

## Policy Channels

The simulator supports six independent policy channels, all specified per-scenario in the runscript CSV:

| Channel | Config directory | Function | Description |
|---------|-----------------|----------|-------------|
| Demand subsidies | `config/policy_demand/` | `do_demand_policy()` | Returns subsidy matrix (n_units x n_choices) |
| CDCTC | `config/cdctc/` | `do_cdctc_policy()` | Child & Dependent Care Tax Credit |
| Supply | `config/policy_supply/` | `do_supply_policy()` | Transforms market prices to supplier-received prices |
| Tax credits | `config/policy_tax/` | `do_tax_policy()` | CTC-like credits that modify total tax by employment status |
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
| `policy_tax` | Tax policy file |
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

## SLURM Parallelization

Simulation years can be processed in parallel via SLURM job arrays:

```bash
./slurm/launch_array.sh -r report_runs -a 20 -n 20 -N 202602052017 -f
```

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
  Tax-Simulator: '/model_data/Tax-Simulator/v1/.../baseline_ex_cdctc'
  Tax-Simulator-Full-MTR: '/model_data/Tax-Simulator/v1/.../baseline'  # Required for --fiscal-npv
  Tax-Data: '/model_data/Tax-Data/v1/.../baseline'
```

## Requirements

- R 4.0+
- Key packages: data.table, tidyverse, yaml, ranger, openxlsx, sampleSelection, Hmisc
