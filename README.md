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
| `--no-employment-targeting` | | Skip employment targeting in equilibrium solver |
| `--calib-target1-name` | | First calibration target (default: `part_cost`) |
| `--calib-target1-value` | | Value for first calibration target |
| `--calib-target2-name` | | Second calibration target (default: `hours_income`) |
| `--calib-target2-value` | | Value for second calibration target |
| `--slurm-phase` | | SLURM job array phase: `setup`, `year`, or `finalize` |
| `--slurm-scratch` | | Path to scratch directory for inter-job communication |
| `--slurm-year-index` | | 1-based year index (maps to `$SLURM_ARRAY_TASK_ID`) |
| `--help` | `-h` | Show help and exit |

**Interface hierarchy**: Each level implies the ones below it: `-C` includes ACS + NSECE; `-A` includes NSECE; `-N` is standalone.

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

tests/                        # testthat suite (run_tests.R) + analyze_ecec_imputation_cv.R
slurm/                        # SLURM parallel execution scripts
```

## Model Flow

1. **Processing** - Process NSECE (supply-side) and ACS (demand-side) microdata. Imputes earnings (Heckman selection), childcare enrollment (an NSECE-trained chain of care-type, sibling, and hours models; see below), prices (quantile random forest), taxes (percentile-based donor matching), and SPM poverty units. Tax units use the Census Bureau's corrected April 2024 ACS-SPM `Tax_unit` identifiers (joined via a crosswalk; the legacy IPUMS `TAXID` splits nearly all married couples into separate tax units), with unit AGI reconstructed from deduplicated legacy fragments (`src/shared_functions/reconstruct_tax_unit_agi.R`; see `docs/ecec_team_taxid_memo_2026-08-17.md`).

2. **Calibration** - Estimates CRRA demand parameters (beta, rho) by targeting empirical elasticities. Backs out household-level preference heterogeneity (alpha matrices) from observed/imputed choice probabilities.

3. **Simulation** - For each year: ages the population, applies macro projections, loads policies, and solves for market equilibrium. Post-equilibrium, expands with Gumbel epsilon shocks and collapses to discrete choices via argmax.

4. **Output** - Writes level summaries and delta files (scenario minus baseline), generates formatted Excel workbooks.

## Key Design Features

### Equilibrium

Solves for market-clearing prices across four care sectors (unpaid center-based, low-priced center-based, high-priced center-based, home-based) using L-BFGS-B with warm-start from the previous year. Demand is multinomial logit over (employment, care type, care hours) choices; supply is constant elasticity labor supply.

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

One pooled model per stage covers single- and two-parent units and all family sizes. Features (`build_ecec_features()`): child age and sex, household income percentile, household size, Census region, partner present, caregiver and partner ages, single father, caregiver and partner employment (point-in-time), and number of under-5s; placeholders mark values that do not apply (no partner). The youngest/oldest other under-5 sibling's ages are still built but are no longer features (dropped Nov 12, 2026: no held-out gain); the harness tests adding them back. All factors are unordered. Zero-parent children are excluded. Current production specs (harness run v4 of 2026-11-13, merged Home-Based type): boosted trees (xgboost) for A, C1, C2 and BR, a lasso multinomial logit with interactions (glmnet) for B, and a probability forest (ranger) for C2R. Boosted trees choose their number of rounds by household-grouped 5-fold cross-validation (`xgb.cv`, early stopping on the mean held-out log-loss) and are then refit on all training rows. In production each boosted stage is a 5-seed ensemble (`ECEC_XGB_N_SEEDS`, spec field `n_seeds`): every member draws its own CV folds, chooses its own rounds and is refit with its own subsampling, and the members' predicted probabilities are averaged. The CV is run per member rather than once, so that the seed noise in the round choice also averages out. The harness scores single-seed candidates. Each stage's spec sets the model family (`ranger`, `glmnet`, `xgboost`, `grf` (honest probability forest, clustered by household), `xgboost_rf` (xgboost random-forest mode, split on the log-likelihood), `rfsrc` (randomForestSRC forest with a choice of Gini or entropy splits), `baseline`, or an `ensemble`), its hyperparameters, and `lambda`, the shrinkage of predictions toward the stage baseline. Forests use survey weights through a weighted bootstrap (`case.weights`, with replacement) on the raw NSECE rows.

Outputs (`estimation/data/`):
- `acs_enrollment_2019.csv`: one row per under-5 child x care class, `p_enrollment` = A x C1
- `acs_enrollment_joint_2019.csv.gz` (gzipped; `fread` reads it directly): one row per sibling pair x (younger class, older class), `p_joint`, for **every** under-5 pair in each parent unit (the pseudofamilies built by `pseudofamily_split()`), stored youngest-first (`child_id_1` = younger child). Calibration stops if a pseudofamily's joint does not sum to 1 instead of falling back to independent marginals.

Diagnostics (`estimation/models/`): `ecec_stage_{A,C1,B,C2,BR,C2R}.txt`, `ecec_chain_diagnostics.txt` (each child's own marginal vs its pair-implied marginal), and `nsece_acs_comp.csv` / `nsece_parent_count_comp.csv` (NSECE observed shares vs the ACS shares calibration consumes).

**Model selection harness.** `tests/analyze_ecec_imputation_cv.R` compares candidates for each stage by household-grouped cross-validation (5 folds x 5 repeats, survey-weighted held-out log-likelihood, tuned shrinkage, one-SE rule with a household-level paired standard error that treats households as independent clusters; Nadeau-Bengio, fold-level and repeat-level SEs are reported alongside; per-row out-of-fold log-likelihoods are saved for every candidate and challenger), flags shrinkage weights at the grid boundary, selects BR and C2R as stages of their own, tests the structural choices above (pooling, adding the sibling-age features back, older-first or younger-first only vs the symmetric average, stacked hours models), writes reliability tables, and reports a nested-CV estimate for the winning chain (selection repeated inside each outer training fold). It uses the same feature and fit/predict functions as 1b. Rerun it and update `get_ecec_production_specs()` when features, data, or candidates change:

```bash
module load R
srun --mem=64G --cpus-per-task=32 --time=06:00:00 \
  Rscript tests/analyze_ecec_imputation_cv.R --interface <timestamp> --out <dir> --cores 32 \
    --exclude-families rfsrc
```

The candidate grid includes ranger, glmnet, xgboost, honest `grf` forests, xgboost random-forest mode and randomForestSRC forests. `--exclude-families` drops families from the selection and nested CV; the Nov 2026 runs exclude `rfsrc` (see the caveat below). To score only some families against a prior full run (same folds and seeds; the prior run's per-row log-likelihoods supply its winner and best ranger), add `--families grf,xgboost_rf --compare-dir <prior run dir>` (stages missing from the prior run, such as BR/C2R in runs before Nov 12, 2026, are skipped). This writes `cv_family_candidates.csv` (tuned shrinkage, held-out share, household and Nadeau-Bengio paired differences vs the prior winner and best ranger), `cv_family_insample.csv` and `cv_family_summary.txt`, and skips selection, challengers and nested CV. With `--families rfsrc`, the run compares Gini and entropy splits in randomForestSRC on the ranger grid (weighted bootstrap with replacement, every split point) and writes `cv_family_rfsrc_split_compare.csv`: paired entropy-minus-Gini differences by configuration and at each arm's best, plus Gini vs the prior run's ranger at the same configuration. `--rfsrc-top N` restricts this to the prior run's N best ranger configurations per stage. Caveat: in randomForestSRC 3.2.3 the entropy rule ignores `nodesize` on continuous features and grows near-singleton leaves, so its scores reflect that implementation, not entropy splitting as such. rfsrc `nodesize` is also not the same as ranger's `min.node.size` (the size a node needs before it can be split): its leaves differ in size at the same setting.

### Parent Unit Types

Families are classified into 2 types by number of children:
- **c1**: 1-child families (39 choice alternatives)
- **c2plus**: 2+ child families (507 choice alternatives)

Each choice combines: primary caregiver employment (FT/PT/NW) x child care arrangements (type x hours per child). There are 13 care choices per child: Parent Only, plus pt/ft for each of 6 types (High-, Low-Priced and Unpaid Center-Based, Home-Based, Other Paid, Other Unpaid).

**Home-Based sector.** Paid and unpaid home-based care form one market sector (sector 4). Unpaid users (zero net household payment in the NSECE) are captured by a price wedge of exactly 0: the home wedge quantile forest is trained on all home-based providers with net hourly cost >= 0, and the home wedge clip allows 0. Zero-wedge families pay nothing, so they receive no new subsidy, but their hours count in sector-4 labor demand. The sector's supply price and per-unit residual still come from paid users only. The LATE matrices in `resources/` give Home-Based the unadjusted literature effect: its potential (the `Parent Only` column) is the simple mean of the former paid and unpaid tiers (-0.0215 at both 0-3 and 3-4), because the paid/unpaid split came only from a quality-index scaling constrained to simple-average to the literature LATE. Supply YAML keys keep the name `paid_home_based` for compatibility.

**Price-wedge quantile forests.** Each of the four wedge forests (low- and high-priced center, Home-Based, Other Paid) is trained on a 50,000-row survey-weighted resample of the NSECE providers with `min.node.size` scaled so a leaf holds about 20 original providers (`ceiling(20 * 50000 / n)`). The earlier setting, a node size of 10 resampled rows, meant leaves of under one original provider with 200-600 providers per type. 1a also saves the wedge training rows (`cache/price_models/price_qrf_training_data.rds`) next to the models for out-of-sample checks.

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
| Transfers | `config/policy_transfer/` | `do_transfer_policy()` | Choice-dependent cash transfers (n_units x n_choices); enter income, not care costs, with their own budget line |
| Employer subsidies | `config/employer_subsidy/` | YAML config | Percentage or dollar wage subsidies to providers |

See existing policy files for function signatures and examples.

## Runscripts

Scenarios are defined in CSV files under `config/runscripts/`. Example from `report_runs.csv`:

```csv
id,policy_demand,policy_supply,policy_cdctc,policy_tax,employer_subsidy,wage_floor,years,phase_in_years
baseline,baseline,baseline,baseline,baseline,none,none,2026:2055,
universal,universal,baseline,baseline,baseline,none,none,2026:2055,5
means_tested,means_tested,baseline,baseline,baseline,none,none,2026:2055,5
```

| Column | Description |
|--------|-------------|
| `id` | Scenario identifier (first row must be `baseline`) |
| `policy_demand` | Demand policy file (without `.R`) |
| `policy_supply` | Supply policy file |
| `policy_cdctc` | CDCTC policy file |
| `policy_tax` | Tax policy file |
| `policy_transfer` | Transfer policy file (optional; default `baseline` = none) |
| `employer_subsidy` | Employer subsidy config (without `.yaml`) |
| `wage_floor` | Wage floor config (without `.yaml`) |
| `years` | Year range, colon-separated (e.g., `2026:2055`) |
| `phase_in_years` | Optional linear ramp from 0% to 100% over N years |

Not all columns are required. Simpler runscripts (e.g., `speed_test.csv`) can omit columns that have defaults.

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
  ACS: '/raw_data/ACS/v1/2023'
  Census-ACS-SPM: '/raw_data/Census-ACS-SPM/v1/2019'  # Corrected tax-unit crosswalk
  Macro-Projections: '/model_data/Macro-Projections/v3/.../baseline'
  Tax-Simulator: '/model_data/Tax-Simulator/v1/.../baseline_ex_cdctc'
  Tax-Simulator-Full-MTR: '/model_data/Tax-Simulator/v1/.../baseline'  # Required for --fiscal-npv
  Tax-Data: '/model_data/Tax-Data/v1/.../baseline'
```

## Requirements

- R 4.0+
- Key packages: data.table, tidyverse, yaml, ranger, glmnet, xgboost, grf, randomForestSRC, openxlsx, sampleSelection, Hmisc (testthat for `Rscript tests/run_tests.R`)
