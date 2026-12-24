#------------------------------------------------------------------------------
# test_base_employment_rates.R
#
# Employment targets: the base rates are the data year's group shares on
# un-aged weights, computed once and used in every simulated year by the
# single-process loop and by SLURM year jobs.
#------------------------------------------------------------------------------

make_base_tables <- function() {
  # Six parent units: (hh, unit, caregiver is parent 1 or 2, sexes, ages, weights, observed state, children under 5,
  # caregiver unit). Unit 6 has no child under 5 and unit 5 is a caregiver unit: neither counts
  units <- tribble(
    ~hh_id, ~parent_unit_id, ~primary_caregiver, ~male1, ~male2, ~age1, ~age2, ~per_weight1, ~per_weight2, ~observed, ~caregiver_unit,
    1L,     1L,              1L,                 0L,     1L,     30L,   33L,   100,          120,          'ft',      0L,
    2L,     1L,              2L,                 1L,     0L,     40L,   31L,   80,           60,           'none',    0L,
    3L,     1L,              1L,                 0L,     NA,     22L,   NA,    50,           NA,           'pt',      0L,
    4L,     1L,              1L,                 1L,     0L,     47L,   44L,   70,           75,           'ft',      0L,
    5L,     1L,              1L,                 0L,     NA,     30L,   NA,    500,          NA,           'ft',      1L,
    6L,     1L,              1L,                 0L,     NA,     30L,   NA,    900,          NA,           'none',    0L
  )
  parent_units <- units %>%
    expand_grid(employment_choice = c('none', 'pt', 'ft')) %>%
    mutate(p_employment = as.integer(employment_choice == observed)) %>%
    select(-observed)
  children <- tribble(
    ~hh_id, ~parent_unit_id, ~child_id, ~age,
    1L, 1L, 1L, 2L,
    2L, 1L, 1L, 0L,
    2L, 1L, 2L, 3L,
    2L, 1L, 3L, 4L,     # three children under 5: three pair rows in the simulation
    3L, 1L, 1L, 1L,
    4L, 1L, 1L, 4L,
    5L, 1L, 1L, 2L,
    6L, 1L, 1L, 7L      # no child under 5
  )
  list(parent_units = parent_units, children = children)
}


test_that('base rates are the data-year weighted shares of caregivers at work, by group', {
  b <- make_base_tables()
  rates <- compute_base_employment_rates(b$parent_units, b$children)

  expect_identical(names(rates), EMPLOYMENT_TARGETING_GROUPS)
  # F_25_35: unit 1 (weight 100, works) and unit 2 (caregiver is parent 2, weight 60, does not work)
  expect_equal(rates[['F_25_35']], 100 / 160)
  expect_equal(rates[['F_u25']], 1)          # unit 3
  expect_equal(rates[['M_45plus']], 1)       # unit 4, caregiver is parent 1 (male, 47)
  # No family in the other groups; the caregiver unit and the unit without a child under 5 do not enter
  expect_equal(unname(rates[c('M_u25', 'M_25_35', 'F_35_45', 'M_35_45', 'F_45plus')]), rep(0, 5))

  # An interface without caregiver units (no caregiver_unit column): unit 5 then counts as a family
  rates_old <- compute_base_employment_rates(select(b$parent_units, -caregiver_unit), b$children)
  expect_equal(rates_old[['F_25_35']], (100 + 500) / (160 + 500))
})


test_that('a 3+ child family counts once with its whole weight, as its pair rows do in the simulation', {
  b <- make_base_tables()
  # The simulation's rows for unit 2: choose(3, 2) = 3 pair rows, each with a third of the weight, same probabilities.
  # The group rate over rows (what the solver's group rates use) is the family-level rate computed here
  rows <- tibble(emp = c(1, 0, 0, 0), w = c(100, 60 / 3, 60 / 3, 60 / 3))
  expect_equal(compute_base_employment_rates(b$parent_units, b$children)[['F_25_35']], sum(rows$emp * rows$w) / sum(rows$w))
})


test_that('base rates and targets do not depend on a simulated year\'s weights', {
  b <- make_base_tables()
  base <- compute_base_employment_rates(b$parent_units, b$children)

  # Aging reweights people (here: unit 1's caregiver x 1.3, unit 2's x 0.8). Rates on aged weights differ, which is
  # why the base rates are computed once on the un-aged tables and passed along
  aged <- b$parent_units %>%
    mutate(per_weight1 = per_weight1 * if_else(hh_id == 1L, 1.3, 1), per_weight2 = per_weight2 * if_else(hh_id == 2L, 0.8, 1))
  expect_false(isTRUE(all.equal(compute_base_employment_rates(aged, b$children)[['F_25_35']], base[['F_25_35']])))

  # Targets: base rate x projected growth, the same call in both run paths; identical on repeated calls, equal to the
  # base rates in the data year, and capped below 1
  macro <- tibble(year = 2024:2030)
  targets <- function(y) suppressWarnings(withr::with_dir(test_path('..', '..'), get_employment_targets(base, macro, 2024, y)))
  expect_equal(targets(2024), pmin(base, 0.999999))
  expect_identical(targets(2030), targets(2030))
  growth <- suppressWarnings(withr::with_dir(test_path('..', '..'), get_employment_rate_growth_factor(macro, 2024, 2030)))
  expect_equal(targets(2030), pmin(base * growth, 0.999999))
  expect_true(all(targets(2030) <= 0.999999))
})


test_that('the single-process loop and SLURM year jobs take their targets from the same stored base rates', {
  # Neither path may compute group rates on a simulated year's parent units again. Both must call
  # get_employment_targets() on the vector initialize_simulation() stores (the handoff carries it to year jobs)
  src <- function(f) paste(readLines(test_path('..', '..', 'src', '3_simulation', f)), collapse = '\n')
  init <- src('3a_initialize_simulation.R'); loop <- src('3b_run_simulation_year.R'); slurm <- src('slurm.R')

  expect_match(init, 'compute_base_employment_rates(sim_base_hh$parent_units, sim_base_hh$children)', fixed = TRUE)
  expect_match(init, 'base_employment_rates    = base_employment_rates', fixed = TRUE)
  expect_match(loop, 'base_employment_rates = sim_ctx$base_employment_rates', fixed = TRUE)
  expect_match(slurm, 'base_employment_rates = sim_ctx$base_employment_rates', fixed = TRUE)   # into the handoff
  expect_match(slurm, 'base_employment_rates <- ctx$base_employment_rates', fixed = TRUE)      # out of it
  for (code in list(loop, slurm)) {
    expect_match(code, 'get_employment_targets(', fixed = TRUE)
    expect_false(grepl('parent_units_list)[^\n]*employment_rates|employment_rates\\(parent_units_list', code))
    expect_false(grepl('get_employment_rate_growth_factor(', code, fixed = TRUE))
  }
})


test_that('baseline reuse refuses a baseline solved for other employment targets', {
  # The check inside load_baseline_year_result(), on its inputs: recorded targets of the source run against this run's
  fn <- paste(deparse(load_baseline_year_result), collapse = '\n')
  expect_match(fn, 'Employment targets differ from baseline interface', fixed = TRUE)
  expect_match(fn, 'max(target_gap) > 1e-09', fixed = TRUE)
})
