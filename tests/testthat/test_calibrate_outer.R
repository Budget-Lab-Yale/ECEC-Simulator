#------------------------------------------------------------------------------
# test_calibrate_outer.R
#
# calib_elasticities() and calibrate_outer() (memo Part 5) on the synthetic
# population of test_calibration_inner.R, with made-up out-of-pocket costs
# and work hours.
#------------------------------------------------------------------------------

# sim_calibration_population(): helper_calibration_sim.R



add_outer_extras <- function(data, seed = 1) {
  set.seed(seed)
  center <- c('High-Priced Center-Based', 'Low-Priced Center-Based')
  for (type in names(data)) {
    d <- data[[type]]
    cat <- get_choice_catalog(if (type == 'c1') 1 else 2)
    n <- nrow(d$NI)
    cost_k <- function(k) {
      ty <- cat[[paste0('child', k, '_ecec_type')]]
      hrs <- c(none = 0, pt = 1000, ft = 2000)[cat[[paste0('child', k, '_hours_choice')]]]
      price <- ifelse(ty %in% center, 6, ifelse(ty %in% c('Home-Based', 'Other Paid'), 4, 0))
      outer(runif(n, 0.6, 1.4), unname(price * hrs))
    }
    d$oop1 <- cost_k(1)
    d$oop2 <- if (type == 'c1') NULL else cost_k(2)
    d$C <- d$oop1 + (if (is.null(d$oop2)) 0 else d$oop2)
    d$work_hours <- outer(rep(1, n), c(none = 0, pt = 1000, ft = 2000)[cat$employment_choice])
    if (type != 'c1') d$w_child <- cbind(d$w_care, d$w_care) else d$w_child <- d$w_care
    data[[type]] <- d
  }
  data
}



test_that('elasticities have the expected signs and the outer loop runs', {
  sim <- sim_calibration_population(seed = 21, n1 = 400, n_m2 = 150, n_m3 = 20, n_m4 = 4)
  data <- add_outer_extras(sim$data)
  ctl <- list(max_rounds = 30, care_subsample = 1, care_colsample = 1, emp_max_rounds = 60,
              emp_early_stopping = 10, verbose = FALSE)
  fit <- fit_calibration_inner(data, sim$beta, sim$rho, sim$lambda, control = ctl)
  el <- calib_elasticities(fit, data, margins = fit$margins)
  expect_lt(el$center_participation, 0)
  expect_lt(el$employment_cost, 0)
  expect_true(is.finite(el$hours_income))

  tg <- c(center_participation = el$center_participation * 1.2,
          employment_cost = el$employment_cost, hours_income = el$hours_income)
  out <- calibrate_outer(data, tg, c(beta = sim$beta, rho = sim$rho, lambda = sim$lambda),
                         control = ctl, max_evals = 6)
  expect_true(all(c('beta', 'rho', 'lambda') %in% names(out$par)))
  expect_true(nrow(out$trace) >= 4)
  expect_lte(nrow(out$trace), 6)  # the cap counts evaluations
  expect_true(all(is.finite(out$trace$err)))
})



test_that('hours option of target (a) and fixed lambda', {
  sim <- sim_calibration_population(seed = 22, n1 = 300, n_m2 = 100, n_m3 = 10, n_m4 = 2)
  data <- add_outer_extras(sim$data)
  ctl <- list(max_rounds = 20, care_subsample = 1, care_colsample = 1, emp_max_rounds = 40,
              emp_early_stopping = 10, verbose = FALSE)
  fit <- fit_calibration_inner(data, sim$beta, sim$rho, sim$lambda, control = ctl)
  el <- calib_elasticities(fit, data, margins = fit$margins)
  expect_lt(el$center_hours, 0)

  tg <- build_redesign_targets(care_target = el$center_hours * 1.2, care_measure = 'hours',
                               emp_target = el$employment_cost, hours_target = el$hours_income)
  expect_equal(names(tg), c('center_hours', 'employment_cost', 'hours_income'))
  out <- calibrate_outer(data, tg, c(beta = sim$beta, rho = sim$rho, lambda = 0.9),
                         control = ctl, max_evals = 4, fixed_lambda = 0.7)
  expect_true(all(out$trace$lambda == 0.7))
  expect_equal(unname(out$par[['lambda']]), 0.7)
})



test_that('redesign targets: defaults and validation', {
  tg <- build_redesign_targets()
  expect_equal(unname(tg), c(DEFAULT_CARE_ELASTICITY_TARGET, DEFAULT_CARE_COST_ELASTICITY_TARGET,
                             DEFAULT_INCOME_ELASTICITY_TARGET))
  expect_error(build_redesign_targets(care_measure = 'slots'), 'participation or hours')
  expect_error(build_redesign_targets(emp_target = 0), 'nonzero')
})



test_that('outer loop stops early on tolerance and on stall', {
  sim <- sim_calibration_population(seed = 23, n1 = 200, n_m2 = 60, n_m3 = 6, n_m4 = 2)
  data <- add_outer_extras(sim$data)
  ctl <- list(max_rounds = 10, care_subsample = 1, care_colsample = 1, emp_max_rounds = 30,
              emp_early_stopping = 10, verbose = FALSE)
  tg <- build_redesign_targets()
  st <- c(beta = sim$beta, rho = sim$rho, lambda = sim$lambda)
  # Any error is below this tolerance: stops after the first evaluation
  out_tol <- calibrate_outer(data, tg, st, control = ctl, max_evals = 20, stop_tol = 1e9)
  expect_equal(nrow(out_tol$trace), 1)
  expect_match(out_tol$optim$message, 'tolerance')
  # Window of 2 and a 100% improvement requirement: stops at evaluation 3
  out_stall <- calibrate_outer(data, tg, st, control = ctl, max_evals = 20, stop_tol = 0,
                               stall_window = 2, stall_rel = 1)
  expect_equal(nrow(out_stall$trace), 3)
  expect_match(out_stall$optim$message, 'stalled')
  expect_equal(unname(out_stall$par[['beta']]),
               unname(out_stall$trace$beta[which.min(out_stall$trace$err)]))
})
