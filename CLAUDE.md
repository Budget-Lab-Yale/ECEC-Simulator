# Claude Code Configuration

## Documentation Maintenance

**IMPORTANT**: When implementing new features or making meaningful changes to the codebase, update the README.md to reflect those changes. This includes:
- New command-line arguments or configuration options
- New policy files or runscripts
- Changes to output structure or metrics
- Architectural changes or new modules
- Breaking changes or migration steps


## Coding Style Preferences

### R Code Style
- **Quotes**: Always use single quotes (`'`) instead of double quotes (`"`) for strings
- **Docstring format**: Use `(int)` instead of `(integer)` for integer parameters in function documentation
- **File structure**: Prefer modular code with helper functions in separate files
- **Comments**: Use `#` comments extensively for code documentation
- **Spacing**: Three lines separate function definitions
- **Assignment**: Use `<-` for assignment, not `=`
- **Piping**: Use `%>%` from magrittr/dplyr for data transformations

### General Preferences
- **Approach**: Prefer editing existing files over creating new ones unless explicitly required
- **Directory assumptions**: Assume output directories exist by definition
- **Console output**: Use informative `cat()` statements to show progress
- **Error handling**: Provide clear error messages with next steps


## Project Structure

The model flow is linear and can be traced through numbered scripts:

```
src/
├── main.R                              # Entry point + interface copy helpers
├── misc/
│   └── config.R                        # CLI parsing, interface hierarchy, scenario config
├── 1_processing/                       # NSECE + ACS data processing
│   ├── 1a_nsece_processing.R          # run_nsece_processing() + all NSECE helpers
│   └── 1b_acs_processing.R            # run_acs_processing() + ACS/earnings/ECEC/labor/SPM helpers
├── 2_calibration/                      # Model parameter estimation
│   └── 2a_calibration.R               # run_calibration() + calibration data + demand estimation
├── 3_simulation/                       # Equilibrium solver & choice simulation
│   ├── 3a_initialize_simulation.R     # initialize_simulation() (load data, params, price cache)
│   ├── 3b_run_simulation_year.R       # run_simulation_year() (age data, prepare PUs, taxes)
│   ├── 3c_run_scenario.R             # run_scenario() (equilibrium, Gumbel, discrete choices)
│   ├── 3d_accumulate_results.R        # accumulate_year_results() (all output aggregation)
│   └── slurm.R                        # SLURM parallel execution handlers
├── 4_output/
│   └── 4a_finalize_output.R          # finalize_simulation() (summaries, deltas, Excel)
├── tax_shells/                         # Tax-shell build (Python, Bouchet only; see its README)
└── shared_functions/                   # One function per file (multi-caller utilities)
    ├── constants.R                    # Global constants (care hours, Box 1 wage rates, optimizer, parent unit types)
    ├── get_choice_catalog.R           # Choice set definitions + catalog cache
    ├── get_working_choice_mask.R      # Working choice mask for employment targeting
    ├── compute_probs_from_alpha.R    # Choice probability computation from alpha matrices
    ├── compute_policy_components.R   # Taxes, credits, subsidies, cost, income by choice (2a, 3c, 3d)
    ├── prepare_parent_units.R         # Parent units for demand: choices, tax shells, pseudofamilies
    ├── load_tax_shells.R              # Tax shells: read a year, check they belong to the run
    ├── load_credit_params.R           # CTC, EITC, CDCTC law for a year
    ├── load_scenario_policies.R       # All of a scenario's policy functions, tax policies applied
    ├── calc_eitc.R                    # EITC formula
    ├── calc_ctc.R                     # CTC formula (before the cap at income tax)
    ├── calc_cdctc.R                   # CDCTC formula
    ├── stack_credits.R                # Nonrefundable credit ordering on one return
    ├── check_tax_inputs_current.R     # Stops when the income run behind the shells was replaced
    ├── reconstruct_tax_unit_agi.R     # Corrected-tax-unit AGI from legacy fragments
    ├── compute_price_wedge_cache.R   # Price wedge cache computation
    ├── load_policy.R                  # Base policy loader (isolated environments)
    ├── load_cdctc_policy.R            # CDCTC policy loader
    ├── load_demand_policy.R           # Demand policy loader
    ├── load_supply_policy.R           # Supply policy loader
    ├── add_simulation_variables.R     # Simulation context column management
    ├── prepare_year_context.R         # Year-level data preparation (shared by 3b + slurm)
    ├── get_hourly_wage_growth_factor.R          # Hourly wage growth projection
    ├── get_employment_rate_growth_factor.R      # Employment rate growth projection
    └── get_cpi_growth_factor.R                  # CPI growth projection

config/
├── default_paths.yaml        # File system paths & data dependencies
├── runscripts/               # Scenario definitions (CSV files)
├── policy_demand/            # Demand-side subsidy policies
├── policy_supply/            # Supply-side policies
├── tax_shells.yaml           # Tax-shell build settings
├── cdctc/                    # Child & Dependent Care Tax Credit policies
├── policy_ctc/               # Child Tax Credit policies
├── policy_eitc/              # Earned Income Tax Credit policies
├── policy_tax/               # Other tax changes by work choice
├── policy_transfer/          # Choice-dependent cash transfer policies
├── employer_subsidy/         # Employer wage subsidy configs (YAML)
├── wage_floor/               # Wage floor configs (YAML)
├── demand/                   # Calibrated demand parameters (timestamped)
└── supply/                   # Calibrated supply parameters (timestamped)

cache/                        # Cached price models
docs/                         # Documentation & memos
```


## Key Architectural Patterns

### Parent Unit Classification
Parent units are split 2 ways by number of children:
- `c1`: 1-child families (39 choices)
- `c2plus`: 2+ child families (507 choices, uses 2-child choice set)

### Policy Functions
Policies are pluggable R functions. See existing files for full signatures:
- Demand: `config/policy_demand/*.R` — `do_demand_policy()` returns the subsidy by child, `list(child1 = , child2 = )` (n_units x n_choices each, `child2` NULL for one child); their sum is the pair total `subsidy_matrix`. A bare matrix (pair total) is still accepted and split by gross-cost share
- Supply: `config/policy_supply/*.R` — `do_supply_policy(P)` returns supplier-received prices
- CDCTC: `config/cdctc/*.R` — `do_cdctc_policy()` returns nonrefundable and refundable credit by choice for one return and work choice
- CTC: `config/policy_ctc/*.R` — `do_ctc_policy()` returns the credit before the cap at income tax, and the cap on the refundable part
- EITC: `config/policy_eitc/*.R` — `do_eitc_policy()` returns the credit
- Tax: `config/policy_tax/*.R` — `do_tax_policy()` writes `policy_tax_adj.{none,pt,ft}`, added to taxes
- Transfer: `config/policy_transfer/*.R` — `do_transfer_policy()` returns choice-dependent cash transfer matrix (n_units x n_choices); enters income (Y), not care cost (C)
- Employer subsidy: `config/employer_subsidy/*.yaml` — percentage or dollar wage subsidies

### Equilibrium Solving
- Uses L-BFGS-B optimizer with softmax demand (smooth for convergence)
- After equilibrium: expand with Gumbel epsilon shocks, collapse to discrete choices
- Warm-start: previous year's prices used as initial guess

### Tax Integration
- Tax shells: federal taxes computed ahead of the run by `src/tax_shells/` (Bouchet only) for every parent unit, return, work choice, and year, with the CDCTC, CTC, and EITC off. `Tax-Shells` in `config/default_paths.yaml`, or `--tax-shells-dir`
- The simulation computes the three credits on each return: EITC, then CDCTC, then CTC
- `taxes` = federal income and payroll tax after all credits except the CDCTC. The CDCTC lowers the cost of care instead. CTC and EITC costs in the outputs are memo columns, already inside `taxes`
- One function, `compute_policy_components()`, computes taxes and income for the calibration, the solver, and the results. Do not write a second copy of the arithmetic
- A run stops if its ACS data or demand parameters do not belong to the tax shells


## Code Organization Guidelines

- Keep functions focused and single-purpose
- Use clear, descriptive variable names
- Separate concerns (I/O, processing, configuration)
- Include comprehensive function documentation with:
  - Description of purpose
  - Params section with types and descriptions
  - Returns section describing output
- Load policies via `load_supply_policy()` / `load_demand_policy()` (isolated environments)
- Avoid global state; pass data explicitly through function parameters


## Testing

- Unit tests (testthat) cover the care-choice imputation chain, the Home-Based merge, the inversion calibration, the price wedges by hours, the reference labor quantity, the run metadata and the SLURM array handoff: `Rscript tests/run_tests.R` (run through `srun` or `sbatch`, not on a login node). `tests/analyze_ecec_imputation_cv.R` is the imputation model-selection harness, not a unit test.
- `tests/` holds synthetic R tests (no real data needed): `tests/two_return_box1.R` (checks per-return `premium_tier`, `n_returns`, and independent-return Box 1 wages for two-return couples), and `tests/labor_cost_multipliers.R` (checks `LABOR_COST_MULTIPLIERS` parity with `src/misc/make_labor_cost_multipliers.R`, center public/private and home-based blending, and `get_labor_cost_matrix()`). Run them locally with `Rscript tests/<file>.R` from the project root.
- Check a code change with the 1% test below. Production is the 2024 survey; 2019 is for comparison. Run it on Bouchet through `slurm/launch_array.sh` for both survey years (`--nsece-year 2019` and `--nsece-year 2024`).
- After the run, check the logs for errors, solver convergence, the tax-input check, and the tax-shell check.
- A change to the tax-shell build or to the credit functions (`calc_ctc.R`, `calc_eitc.R`, `calc_cdctc.R`, `stack_credits.R`) also needs the parity checks in `src/tax_shells/README.md`.


## Common Tasks

### Adding a New Policy
1. Create `config/policy_demand/my_policy.R` with `do_demand_policy()` function
2. Add scenario to a runscript CSV in `config/runscripts/`
3. Update README.md if the policy represents a significant addition

### Running the Simulation
```bash
Rscript src/main.R --runscript policy_bc_smoke
Rscript src/main.R -r policy_bc_smoke -C 202601151200
```

### Minimal Testing (Quick Verification)
When doing a quick smoke test to verify code changes, simulate a 1% sample on a finished calibration:
```bash
# Reuse a finished calibration (and its ACS data); 1% of households in the simulation
Rscript src/main.R -r policy_bc_smoke -C <calibration run id> --sim-sample 1
# After a change to 2a or to taxes: reuse a finished ACS interface and calibrate again (100% calibration, about 20 minutes)
Rscript src/main.R -r policy_bc_smoke -A <ACS interface run id> --sim-sample 1
# After a change to 1a or 1b: processing only (about 12 minutes on 8 CPUs), then compare its tables with the previous interface
Rscript src/main.R -r policy_bc_smoke --acs-only
```
The first command runs the full policy_bc_smoke runscript with 1% of the ACS sample for fast verification. The run ids must be folders under the output root (`--output-root`, or the default in `config/default_paths.yaml`).

Things to know for these tests:
- Processing and calibration always use the full ACS sample (`-a` below 100 was removed with the older calibration method; the run stops with a message). Only the simulation is sub-sampled, with `--sim-sample`.
- A calibration can be simulated only by code that has the same rule for the reference labor quantity `L_0` and the same `--wedge-by-hours` setting. Calibrations made before Dec 29, 2026 have no `estimation/reference_labor_<year>.yaml` and stop with a message: calibrate again with `-A <ACS interface run id>`.
- The baseline of a full-sample run for the data year itself (runscript years `2024:2024`) must solve at survey wages and base prices (`L / L_0` = 1 in `solver_results_2024.txt`). A sub-sample does so only up to sampling error, because `L_0` is computed on the full sample.
- Processing gives the same tax-state table on any number of CPUs (its regressions run on one linear-algebra thread); 8 CPUs is only faster. A change to 1b that changes `acs_tax_states_<year>.csv` needs a new tax-shell build (`src/tax_shells/README.md`). The same holds for a new income run or calculator version.

### Debugging Equilibrium Issues
- Check `models/equilibrium/` output for solver diagnostics
- Verify convergence: both optimizer code=0 AND residual gap < threshold
