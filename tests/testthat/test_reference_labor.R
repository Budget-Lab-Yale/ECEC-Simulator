#------------------------------------------------------------------------------
# test_reference_labor.R
#
# Tests for the reference labor quantity L_0 of the wage equation: the
# calibrated model's own labor demand at base prices in the data year
# (compute_reference_labor()), read by the simulation in place of the supply
# file's provider-side workforce.
#------------------------------------------------------------------------------

source(test_path('..', '..', 'src', '3_simulation', '3c_run_scenario.R'), local = TRUE)
source(test_path('..', '..', 'src', '3_simulation', '3a_initialize_simulation.R'), local = TRUE)



make_reference_supply <- function() {

  #----------------------------------------------------------------------------
  # Small supply side: staffing, multipliers, survey wages, residuals.
  #
  # Returns: (list) supply parameters without L
  #----------------------------------------------------------------------------

  list(
    L_req   = matrix(c(0.05, 0.06, 0.08, 0.02, 0.09, 0.05, 0.10, 0.01), nrow = 4, byrow = TRUE),
    M       = matrix(c(1.4, 1.4, 1.2, 1.2, 1.2, 1.2, 1.1, 0.8), nrow = 4, byrow = TRUE),
    w       = c(16.8, 24.3),
    e       = c(4, 2),
    delta_0 = c(-3, 1.5, 4.5, 2.5),
    nominal_wage_factor = 1,
    cpi_factor = 1
  )
}



test_that('base prices are labor cost at survey wages plus the residual; unpaid centers are free', {
  sp <- make_reference_supply()
  P <- get_base_prices(sp)
  expect_equal(P[1], 0)
  expect_equal(P[2:4], as.vector((sp$L_req * sp$M) %*% sp$w)[2:4] + sp$delta_0[2:4])
  # In a later year wages and the residual grow with their own factors
  sp$nominal_wage_factor <- 1.1
  sp$cpi_factor <- 1.05
  expect_equal(get_base_prices(sp)[3], sum(sp$L_req[3, ] * sp$M[3, ] * sp$w) * 1.1 + 4.5 * 1.05)
})



test_that('with L_0 equal to labor demand at base prices, wages are survey wages and the gaps are zero', {
  sp <- make_reference_supply()
  P  <- get_base_prices(sp)
  Qd <- c(1.8e9, 3.1e9, 3.2e9, 1.4e9)
  # The labor compute_supply_residuals() counts, as run_scenario(demand_only = TRUE) returns it
  sp$L <- colSums(sp$L_req * Qd)
  res <- compute_supply_residuals(P, Qd, sp)
  expect_equal(res$L, sp$L)
  expect_equal(res$w, sp$w, tolerance = 1e-12)
  expect_lt(max(abs(res$delta_gap[2:4])), 1e-10)

  # On the provider-side workforce (45% more hours) the same demand gives
  # wages below survey wages and prices above cost: not an equilibrium
  sp_old <- sp
  sp_old$L <- sp$L * 1.45
  res_old <- compute_supply_residuals(P, Qd, sp_old)
  expect_equal(res_old$w, sp$w * 1.45^(-1 / sp$e), tolerance = 1e-12)
  expect_true(all(res_old$delta_gap[2:4] > 0.1))

  # L_0 is fixed over the projection: fewer care hours later lower wages
  # relative to survey wages grown by the wage factor
  sp$nominal_wage_factor <- 1.2
  res_later <- compute_supply_residuals(get_base_prices(sp), Qd * 0.9, sp)
  expect_equal(res_later$w, sp$w * 1.2 * 0.9^(1 / sp$e), tolerance = 1e-12)
})



test_that('the simulation refuses a calibration without the reference labor quantity or under another rule', {
  est <- file.path(tempfile('reflabor_'), 'estimation')
  dir.create(est, recursive = TRUE)
  expect_error(read_reference_labor(est, 2024), 'has no reference labor quantity')
  expect_error(read_reference_labor(est, 2024), 'run the calibration again')

  path <- get_reference_labor_path(est, 2024)
  expect_equal(basename(path), 'reference_labor_2024.yaml')
  good <- list(year = 2024L, rule = REFERENCE_LABOR_RULE, labor_demand = list(no_ba = 1.425e9, ba = 6.1e8))
  yaml::write_yaml(good, path, precision = 15)
  ref <- read_reference_labor(est, 2024)
  expect_equal(c(ref$labor_demand$no_ba, ref$labor_demand$ba), c(1.425e9, 6.1e8))

  yaml::write_yaml(modifyList(good, list(rule = 'provider_side')), path)
  expect_error(read_reference_labor(est, 2024), 'another rule')
  yaml::write_yaml(modifyList(good, list(labor_demand = list(no_ba = 0, ba = 6.1e8))), path)
  expect_error(read_reference_labor(est, 2024), 'missing or not positive')
})



test_that('the code paths are wired: demand-only before any output, simulation reads the file, calibration copies carry it', {
  # deparse() wraps long calls: compare with whitespace collapsed
  flat <- function(fn) gsub('\\s+', ' ', paste(deparse(fn), collapse = ' '))
  scenario <- flat(run_scenario)
  at_demand <- regexpr('if (demand_only)', scenario, fixed = TRUE)
  expect_gt(at_demand, 0)
  # Returned before the scenario's supply file is written and before any solve
  expect_lt(at_demand, regexpr('write_yaml', scenario, fixed = TRUE))
  expect_lt(at_demand, regexpr('solve_prices_newton', scenario, fixed = TRUE))
  expect_match(scenario, 'colSums(supply_params$L_req * demand$Qd)', fixed = TRUE)

  init <- flat(initialize_simulation)
  expect_match(init, 'read_reference_labor(', fixed = TRUE)
  expect_match(init, 'L = L_reference', fixed = TRUE)

  ref <- flat(compute_reference_labor)
  expect_match(ref, 'initialize_simulation(for_reference_labor = TRUE)', fixed = TRUE)
  expect_match(ref, 'year = acs_base_year', fixed = TRUE)
  expect_match(ref, 'demand_only = TRUE', fixed = TRUE)

  main <- paste(readLines(test_path('..', '..', 'src', 'main.R')), collapse = '\n')
  expect_match(main, 'compute_reference_labor()', fixed = TRUE)
  expect_match(main, 'reference_labor_', fixed = TRUE)
})
