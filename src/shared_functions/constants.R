#------------------------------------------------------------------------------
# constants.R
#
# Centralized constants for the ECEC Simulator.
#
# This file contains all global constants used throughout the simulation.
# Constants are organized by domain:
#   - Care hours and schedule
#   - Optimizer settings
#   - Demand model parameters
#   - Employment targeting groups
#   - Parent unit types
#   - Simulation variable columns
#
# Called from: all phases (1a, 1b, 2a, 3a, 3b, 3c, 3d, 4a)
#------------------------------------------------------------------------------



#------------------------------------------------------------------------------
# Care Hours and Schedule
#------------------------------------------------------------------------------

# Weekly care hours by type
FT_CARE_HOURS  <- 40   # Full-time care hours per week
PT_CARE_HOURS  <- 10   # Part-time care hours per week

# Annual schedule
WEEKS_PER_YEAR <- 50   # Weeks of care per year (assumes 2 weeks off)

# Annual hours by care intensity (hours_choice -> annual hours)
HOURS_ANNUAL <- c(
  'none' = 0,
  'pt'   = PT_CARE_HOURS * WEEKS_PER_YEAR,
  'ft'   = FT_CARE_HOURS * WEEKS_PER_YEAR
)

# Sector mapping (ecec_type -> sector_id)
SECTOR_MAPPING <- tibble(
  ecec_type = c('Unpaid Center-Based', 'Low-Priced Center-Based',
                'High-Priced Center-Based', 'Home-Based'),
  sector_id = c(1, 2, 3, 4)
)



#------------------------------------------------------------------------------
# Taxable (W-2 Box 1) wages from gross ACS wages -- John Iselin's
# Affordability-Index rule (R/03_income/04_harmonize.R wage_box1(), D68), so
# 1b's AGI in unchosen work choices uses same wage concept as AI AGI:
#   Box 1 = max(gross / (1 + rate(band of gross)) - premium, 0)
# rate = pre-tax elective retirement deferrals per dollar of Box 1 wages, by
# size of wage income, SOI Form W-2 study (AI config/income/wage_box1_<TY>.csv,
# commit eeaad8f, 2026-11-17). Premium = unit's section 125 health premium
# tier (crosswalk premium_tier, ACS-year dollars), charged to unit's top-wage
# filer, capped at WAGE_BOX1_PREMIUM_CAP_SHARE of that filer's wages.
# ACS 2019 -> TY2019 table; ACS 2024 -> TY2020 table (latest published, as AI).
# Band edges in table-year dollars, applied to base-year wages as AI does.
#------------------------------------------------------------------------------

WAGE_BOX1_BAND_LOWER <- c(1, 5000, 10000, 15000, 20000, 25000, 30000, 40000, 50000,
                          75000, 100000, 200000, 500000, 1e6, 1.5e6, 2e6, 5e6, 1e7)

WAGE_BOX1_RATES <- list(
  '2019' = c(0.034951, 0.014949, 0.011602, 0.014690, 0.016931, 0.020863, 0.025593, 0.032808, 0.041665,
             0.053403, 0.062351, 0.049187, 0.025355, 0.014277, 0.009617, 0.005456, 0.002294, 0.000716),
  '2024' = c(0.033183, 0.013395, 0.013456, 0.014581, 0.018635, 0.020724, 0.027420, 0.033301, 0.042216,
             0.054257, 0.069225, 0.049391, 0.025816, 0.014463, 0.009593, 0.005523, 0.002382, 0.000667)
)

WAGE_BOX1_PREMIUM_CAP_SHARE <- 0.25  # AI harmonize_params.csv premium_cap_share

# John Iselin's reference-period scalars (AI D15, config/income/
# reference_period_scalars_<yr>.csv, Macro-Projections 2026022522): ACS
# income covers rolling past 12 months, centred ~6 months before calendar
# year t, so AI scales each line by sqrt(level_t / level_{t-1}) (wages: NIPA
# wages, salaries, applied to Box 1 wages after Box 1 rule, 04_harmonize.R;
# self-employment: nominal GDP). Crosswalk AGI, MAGI in those calendar-year
# dollars -- 1b scales work-choice wage, self-employment changes by same
# factors. m1204 check: AI acs_wages_box1 = scalar x compute_box1_wages(ACS
# wages)
ACS_REF_PERIOD_SCALAR <- list(
  '2019' = c(wages = 1.0236177063905028, self_employment = 1.0211604028189323),
  '2024' = c(wages = 1.0275557417961347, self_employment = 1.0263771293661086)
)



#------------------------------------------------------------------------------
# Calibration year: NSECE survey year and the ACS year paired with it
#
# The model is calibrated on one NSECE survey and one ACS year. The ACS year
# is the model's base year: incomes and utility are measured in its dollars,
# growth factors and population aging start from it, tax shells are built
# for it, and estimation files carry its suffix. NSECE dollar
# values (care worker wages, provider prices) are converted from the survey
# year to the base year in 1a when the two differ.
#
# 2019: the 2019 NSECE with the 2019 ACS (the default).
# 2024: the 2024 NSECE with the 2024 ACS. 2024 extract (config key ACS-2024)
#       lacks IPUMS tax-unit (TAXID, ADJGINC) and SPM variables -- not yet
#       released. 1b reads own tax units from tax_unit_crosswalk_r1_2024.csv
#       beside ipums_usa.csv (Affordability-Index units, AGI via
#       src/misc/make_tax_unit_crosswalk.R), stops
#       w/o it; SPM poverty output off. 2023 ACS deliberately not used as a
#       stand-in.
#------------------------------------------------------------------------------

DEFAULT_NSECE_YEAR <- 2024  # production; 2019 for comparison (Harris, 2026-12-17)

NSECE_ACS_YEAR_PAIRS <- c(
  '2019' = 2019,
  '2024' = 2024
)

# NSECE part-time work line (weekly hrs, primary caregiver): below it = 'pt'
# in forest training data. Set by rank so NSECE part-time share of working
# caregivers matches ACS share below 35 hrs (23.1% 2024, 23.8% 2019 -- ACS
# 52% report exactly 40 usual hrs, NSECE 12%). ACS line stays 35. Anna,
# 2026-12-01: year-specific lines for comparability.
NSECE_WORK_LINE <- c(
  '2019' = 26,
  '2024' = 28
)

# Employer labor-cost multipliers (derived in src/misc/make_labor_cost_multipliers.R):
# cost = multiplier x wage. Private centers (1.183) = statutory FICA/FUTA +
# DOL ETA SUTA + BLS ECEC Private WC (9.6%) + BLS ECEC Service health &
# retirement (8.7%). Public-school centers (1.471) = BLS ECEC State & Local Gov
# Elementary & Secondary Schools (legally required 7.3% + health & retirement
# 39.8%). Home-based helpers (1.096) = statutory payroll tax + WC only.
# Home-based owners use a separate self-employed earnings discount assumption
# vs center wages (HB_OWNER_EARNINGS_DISCOUNT, 0% employer nonwage wedge).
# On by default, both survey years; --no-labor-cost-multipliers (alias
# --no-stanford-multipliers) turns off.
HB_OWNER_EARNINGS_DISCOUNT <- 0.80
LABOR_COST_MULTIPLIERS <- c(
  center_private = 1.183,
  center_public  = 1.471,
  hb_helper      = 1.096,
  hb_owner       = HB_OWNER_EARNINGS_DISCOUNT
)



#------------------------------------------------------------------------------
# Price-Wedge Models (household price / provider price, by care type)
#------------------------------------------------------------------------------

# One specification per care type, picked by household-grouped 5-fold CV on
# the 2024 NSECE (tests/analyze_price_wedge_cv.R; pinball loss averaged over
# percentiles 1-99; simplest model within 1 SE of the best). Used for 2019
# runs too, so the two survey years differ only in data. Held-out loss vs the
# previous forest (mtry 4, ~20 providers per leaf): -14% to -19% in 2024.
#   - type 'qrf': quantile forest on income percentile, region, number of
#       parents and child age, trained on a 50,000-row survey-weighted
#       resample; min_original_per_leaf = leaf size in ORIGINAL providers;
#       mtry = split candidates per node
#   - type 'income3': survey-weighted quantiles within household income
#       terciles (percentiles 1-33, 34-66, 67-100)
PRICE_WEDGE_SPECS <- list(
  center_low_price  = list(type = 'qrf', min_original_per_leaf = 20,  mtry = 1),
  center_high_price = list(type = 'income3'),
  home_price        = list(type = 'qrf', min_original_per_leaf = 40,  mtry = 2),
  other_paid_price  = list(type = 'qrf', min_original_per_leaf = 160, mtry = 2)
)

# Income-tercile breaks for 'income3' wedge models (percentiles 1-100)
PRICE_WEDGE_INCOME_BREAKS <- c(0, 33, 66, 100)

# Price wedges by hours of care (--wedge-by-hours scaled, the default; off =
# one wedge per family and care type at any hours). A survey arrangement
# under WEDGE_HOURS_CUT hours a week is part-time, one at or above it
# full-time
WEDGE_HOURS_CUT <- 20

# Price-wedge columns (price_wedge.<type>) and the model behind each
PRICE_WEDGE_TYPES <- c(
  center_low  = 'center_low_price',
  center_high = 'center_high_price',
  home        = 'home_price',
  other_paid  = 'other_paid_price'
)

# Lowest and highest wedge a family can be given, by type (Home-Based allows
# exactly 0: unpaid users)
PRICE_WEDGE_BOUNDS <- list(
  center_low  = c(0.1, 5.0),
  center_high = c(0.1, 5.0),
  home        = c(0.0, 5.0),
  other_paid  = c(0.1, 5.0)
)



#------------------------------------------------------------------------------
# Equilibrium Solver Settings
#------------------------------------------------------------------------------

# Offset of the nested logit's nest-shock seed from the type's draw seed
# (draw_nested_choices(); same in every scenario for common random numbers)
NESTED_ETA_SEED_OFFSET <- 7919L

# Initial prices for optimizer (sector 1 fixed at 0)
INITIAL_PRICES <- c(0, 1, 1, 1)

# Price bounds for L-BFGS-B optimizer ($/hour)
PRICE_LOWER_BOUND <- 0.01   # Minimum price (prevents degenerate solutions)
PRICE_UPPER_BOUND <- 100    # Maximum reasonable childcare price

# Optimizer tolerance (factr parameter for L-BFGS-B)
# factr = 1e10 gives approximately 3 decimal place accuracy
# Lower values (e.g., 1e7) give more precision but slower convergence
OPTIMIZER_TOLERANCE <- 1e10

# Maximum acceptable residual gap for equilibrium convergence
# Solver is only considered converged if both optimizer converges AND
# the sum of squared residual gaps is below this threshold
EQUILIBRIUM_RESIDUAL_THRESHOLD <- 1e6

# Maximum acceptable delta gap (in $/hour) for equilibrium convergence
# Convergence requires max|delta_gap| <= this threshold, where:
#   delta_gap = (P_supply - unit_cost) - target_delta
EQUILIBRIUM_MAX_ABS_DELTA_GAP <- 0.01



#------------------------------------------------------------------------------
# Demand Model Parameters
#------------------------------------------------------------------------------

# Large negative value for infeasible/NA net incomes in logit
# Used to effectively zero out probability of infeasible choices
INFEASIBLE_NET_INCOME <- -1e9

# Minimum probability floor to avoid log(0) in V = log(p) calculations
# Used when computing log-probabilities for discrete simulation with Gumbel shocks
LOG_PROB_FLOOR <- 1e-300

# Minimum share floor to avoid log(0) in elasticity calculations
# Used when computing employment and care shares for percentage changes
SHARE_FLOOR <- 1e-12

# Rule for the simulation's weights and budget totals. Written into every
# baseline's baseline_equilibrium_<year>.rds and checked by -b
# (check_baseline_weight_rule()): a baseline solved under another rule has
# other aged weights, employment-target populations and budget totals, and
# cannot be reused. Change the value whenever the aging of weights or the
# weights of the budget totals change.
#   'family_follows_children_2026_12_25': families with a child under 5 are
#   aged with their children's growth factors (age_demographics()), and
#   child-level dollars are summed with children's weights
#   (get_budget_weights())
SIM_WEIGHT_RULE <- 'family_follows_children_2026_12_25'

# Rule for the reference labor quantity L_0 of the wage equation
# (w = w_0 x wage growth x (L / L_0)^(1/e)): the calibrated model's own labor
# demand at base prices in the data year, held fixed over the projection
# (compute_reference_labor(), run at the end of calibration). Recorded in
# reference_labor_<year>.yaml and the run metadata; read_reference_labor()
# stops on a calibration made under another rule. Before Dec 29, 2026, L_0
# was the provider-reported workforce of the supply file
REFERENCE_LABOR_RULE <- 'model_labor_demand_at_base_prices_fixed_2026_12_29'

# Own-price elasticity of paid center-based care (High- and Low-Priced Center-Based):
# target (a) of the calibration (both methods), a participation elasticity (use
# of those two options), all families with children under 5. -1.0 (Harris,
# Dec 19 2026): median of the five literature estimates of center use among
# all families, working or not (Blau & Hagy -0.24, Chaplin et al. -0.62,
# Heeb & Kilburn -0.97, Michalopoulos & Robins ~-1.0, Powell -1.40;
# hre2/elasticity_audit/elasticity_audit_summary.md). Replaces -0.468 (a
# spreadsheet artifact) and the interim -1.3 (Stanford team's review).
# Decided Dec 25, 2026 (Harris Eppsteiner, John Ricco, Anna Rachwalski) after
# full-sample runs of the inversion calibration at -1.0 to -1.4
# (hre2/v2dev_review/inversion_full_sample.md)
DEFAULT_CARE_ELASTICITY_TARGET <- -1.0

# Redesigned calibration, outer loop (calibrate_outer()). Stop once every
# target is within about 1% (squared relative error summed over the three
# targets below 3e-4), or when the best error improves by less than 0.5% over
# 10 evaluations (targets not jointly reachable; Dec 17 trace: stops at
# evaluation 43, err 0.463 vs 0.462 after 52). Speed audit option A
CALIB_OUTER_STOP_TOL     <- 3e-4
CALIB_OUTER_STALL_WINDOW <- 10L
CALIB_OUTER_STALL_REL    <- 0.005

# Default reference point (beta, rho, lambda) of the outer loop, used instead
# of the coarse start grid (speed audit option C; --calib-grid restores the
# grid, --calib-start overrides). Near where target (a) of about -1.0 to -1.3
# sits at lambda near 1 (Dec 17-18 diagnostics); update to the last
# production solution after each calibration
CALIB_DEFAULT_START <- c(beta = 3e-4, rho = 0.06, lambda = 0.9)

# Care cost employment elasticity target for demand calibration
# Measures employment response to childcare cost changes
# Alpha-based CRRA utility model: V = beta * u(NI) where NI = Y - C
DEFAULT_CARE_COST_ELASTICITY_TARGET <- -0.15

# Caregiver work hours w.r.t. non-labor income (lump sum), third target of
# the calibration redesign (2a's previous default second target)
DEFAULT_INCOME_ELASTICITY_TARGET <- -0.05

# Wage elasticity target for demand calibration
# Measures employment response to wage changes
DEFAULT_WAGE_ELASTICITY_TARGET <- 0.35

# Paid care elasticity target for demand calibration
# Measures paid care hours response to cost changes
DEFAULT_PAID_CARE_ELASTICITY_TARGET <- -0.5



#------------------------------------------------------------------------------
# Employment Targeting Groups
#
# Groups (sex x age bin):
#   - F_u25: Female, age < 25
#   - M_u25: Male, age < 25
#   - F_25_35: Female, 25 <= age < 35
#   - M_25_35: Male, 25 <= age < 35
#   - F_35_45: Female, 35 <= age < 45
#   - M_35_45: Male, 35 <= age < 45
#   - F_45plus: Female, age >= 45
#   - M_45plus: Male, age >= 45
#
# Called from: 3b (run_simulation_year), 3c (run_scenario / equilibrium)
#------------------------------------------------------------------------------

# Group order used throughout employment targeting
EMPLOYMENT_TARGETING_GROUPS <- c('F_u25', 'M_u25', 'F_25_35', 'M_25_35',
                                  'F_35_45', 'M_35_45', 'F_45plus', 'M_45plus')



#------------------------------------------------------------------------------
# Parent Unit Types
#
# Parent units are split by number of children only:
#   - c1: 1 child (39 choices)
#   - c2plus: 2+ children (507 choices, uses 2-child model)
#
# The p1/p2 (single vs married parent) distinction was removed as all
# parameters were identical across n_parents. The n_children distinction
# remains because choice set sizes differ.
#
# Called from: 3b, 3c, 3d
#------------------------------------------------------------------------------

# Names for the 2 parent unit types (used as list names)
PARENT_UNIT_NAMES <- c('c1', 'c2plus')

# Effective n_children for choice set size (1 -> 39 choices, 2 -> 507 choices)
# 2+ children are treated as 2 for the choice set
PARENT_UNIT_N_CHILDREN <- c(1, 2)

# Child category labels (for reporting/display)
PARENT_UNIT_CHILD_CATEGORY <- c('1', '2+')



#------------------------------------------------------------------------------
# Simulation Variable Columns
#
# Column names added by add_simulation_variables().
# These will be removed before writing output to disk.
#------------------------------------------------------------------------------

SIMULATION_VARIABLE_COLS <- c(
  'median_income',
  'cpi_factor_2019',
  'cpi_chain_factor_2019',
  'cpi_chain_factor_2026',
  'wage_growth_factor_2019',
  'wage_growth_factor_2026'
)



#------------------------------------------------------------------------------
# NSECE fills (1a) -- forests for parent sex, parent work hours, unpriced
# center cells, admin center full-time share
#------------------------------------------------------------------------------

NSECE_FILL_RF_NUM_TREES     <- 500L   # Trees per forest
NSECE_FILL_RF_MIN_NODE_SIZE <- 10L    # ranger min.node.size



#------------------------------------------------------------------------------
# Forest settings chosen by 2026-12-08 settings test (crosswalk doc "Forest
# settings"; seeds 77-80 confirmed). mtry 'sqrt' = floor(sqrt(n predictors)),
# 'half' = ceiling(n / 2)
#------------------------------------------------------------------------------

# Care, employment forests (1b) keep published settings -- tuned settings
# reverted 2026-12-09 (Anna: keep settings of forests in published model)

# Admin staff forest (1a, 2024): 500 trees, mtry half, min node 5 -- total-staff
# bias +18% -> +15% (weak pass, Anna adopted 2026-12-09)
ADMIN_STAFF_RF_NUM_TREES     <- 500L
ADMIN_STAFF_RF_MIN_NODE_SIZE <- 5L
