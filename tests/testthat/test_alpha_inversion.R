#------------------------------------------------------------------------------
# test_alpha_inversion.R
#
# Per-family alpha inversion (invert_calibration_alphas.R, Experiment 3):
# the inverted model reproduces its target probabilities at baseline budgets
# for any (beta, rho, lambda), incl. pair rows of 3+ child families and
# caregiver units; the production prediction, elasticity and export code
# reads the result. Synthetic population of helper_calibration_sim.R.
#------------------------------------------------------------------------------

sim_i <- sim_calibration_population(seed = 47, n1 = 500, n_m2 = 200, n_m3 = 40, n_m4 = 10)
data_i <- add_outer_extras(sim_i$data)
states_i <- c('none', 'pt', 'ft')



random_inversion_targets <- function(data, seed = 3, zero_share = 0) {

  #----------------------------------------------------------------------------
  # Made-up target probabilities: care within each nest (optionally with
  # exact zeros), employment constant within a real family.
  #
  # Params:
  #   - data (list): inner-loop input
  #   - seed (int): RNG seed
  #   - zero_share (dbl): share of care cells set to exactly 0
  #
  # Returns: (list) by type: q, p_emp
  #----------------------------------------------------------------------------

  set.seed(seed)
  out <- list()
  for (type in names(data)) {
    d <- data[[type]]
    n <- nrow(d$NI); K <- ncol(d$NI)
    emp_choice <- get_choice_catalog(if (K == 507) 2 else 1)$employment_choice
    q <- matrix(rexp(n * K)^2, n, K)
    if (zero_share > 0) {
      q[runif(n * K) < zero_share] <- 0
      q[, match(states_i, emp_choice)] <- 1
    }
    for (e in states_i) q[, emp_choice == e] <- q[, emp_choice == e] / rowSums(q[, emp_choice == e])
    fam <- as.character(d$family_id)
    pf <- matrix(rexp(3 * length(unique(fam))), ncol = 3, dimnames = list(unique(fam), NULL))
    pf <- pf / rowSums(pf)
    out[[type]] <- list(q = q, p_emp = unname(pf[fam, ]))
  }
  out
}

tg_i <- random_inversion_targets(data_i)
points_i <- list(c(2e-4, 0.1, 0.6), c(1e-3, 0.02, 1), c(5e-5, 0.45, 0.15))



test_that('inversion reproduces the targets to 1e-10 at several (beta, rho, lambda)', {
  for (pt in points_i) {
    fit <- invert_calibration_alphas(data_i, tg_i, pt[1], pt[2], pt[3])
    expect_lt(max(fit$exactness), 1e-10)
    pred <- predict_calibration_inner(fit, data_i)
    for (type in names(data_i)) {
      d <- data_i[[type]]
      pr <- pred[[type]]$probs
      expect_lt(max(abs(pr$p_care_given_emp - tg_i[[type]]$q)), 1e-10)
      free <- !d$caregiver
      expect_lt(max(abs(pr$p_emp[free, ] - tg_i[[type]]$p_emp[free, ])), 1e-10)
      # Joint probabilities = employment target x care target within nest
      emp_choice <- get_choice_catalog(if (type == 'c1') 1 else 2)$employment_choice
      joint <- tg_i[[type]]$q * tg_i[[type]]$p_emp[, match(emp_choice, states_i)]
      expect_lt(max(abs(pr$p[free, ] - joint[free, ])), 1e-10)
    }
  }
})



test_that('pair rows of 3+ child families and caregiver units are handled as in the model', {
  fit <- invert_calibration_alphas(data_i, tg_i, 3e-4, 0.07, 0.8)
  d <- data_i$c2plus
  pr <- predict_calibration_inner(fit, data_i)$c2plus$probs
  big <- d$m >= 3 & !d$caregiver
  expect_gt(sum(big), 50)
  expect_lt(max(abs(pr$p_emp[big, ] - tg_i$c2plus$p_emp[big, ])), 1e-10)
  expect_lt(max(abs(pr$p_care_given_emp[big, ] - tg_i$c2plus$q[big, ])), 1e-10)
  # Employment terms are shared by a family's pair rows
  a <- fit$types$c2plus$a_emp
  first <- match(d$family_id, d$family_id)
  expect_equal(a, a[first, ], tolerance = 1e-12)
  expect_true(all(a[, 'none'] == 0))

  # Caregiver units: pinned to the observed state, care targets reproduced
  for (type in names(data_i)) {
    dd <- data_i[[type]]
    cg <- which(dd$caregiver)
    expect_gt(length(cg), 0)
    p <- predict_calibration_inner(fit, data_i)[[type]]$probs
    expect_equal(unname(p$p_emp[cbind(cg, match(dd$e_obs[cg], states_i))]), rep(1, length(cg)))
    expect_lt(max(abs(p$p_care_given_emp[cg, ] - tg_i[[type]]$q[cg, ])), 1e-10)
    expect_identical(fit$types[[type]]$fixed_emp[cg], dd$e_obs[cg])
    expect_true(all(is.na(fit$types[[type]]$fixed_emp[-cg])))
  }
})



test_that('baseline probabilities do not move with the parameters; responses do', {
  f1 <- invert_calibration_alphas(data_i, tg_i, 1e-4, 0.1, 0.9)
  f2 <- invert_calibration_alphas(data_i, tg_i, 4e-4, 0.1, 0.9)
  p1 <- predict_calibration_inner(f1, data_i); p2 <- predict_calibration_inner(f2, data_i)
  expect_lt(max(abs(p1$c2plus$probs$p - p2$c2plus$probs$p)), 1e-10)
  e1 <- calib_elasticities(f1, data_i); e2 <- calib_elasticities(f2, data_i)
  expect_equal(e1$levels, e2$levels, tolerance = 1e-9)
  for (nm in c('center_participation', 'employment_cost', 'hours_income')) {
    expect_true(is.finite(e1[[nm]]))
  }
  expect_lt(e1$center_participation, 0)
  # A larger beta: larger price responses (about proportional; the sign of
  # the employment response depends on the made-up costs)
  expect_gt(e2$center_participation / e1$center_participation, 3)
  expect_gt(e2$employment_cost / e1$employment_cost, 3)
})



test_that('tiny target probabilities are floored and the floor is reported', {
  tg0 <- random_inversion_targets(data_i, seed = 5, zero_share = 0.2)
  expect_gt(sum(tg0$c1$q == 0), 100)
  fit <- invert_calibration_alphas(data_i, tg0, 2e-4, 0.1, 0.7)
  expect_true(all(is.finite(fit$types$c1$care_alpha)))
  expect_true(all(is.finite(fit$types$c2plus$care_alpha)))
  expect_equal(unname(fit$floored$c1['care_cells']), sum(tg0$c1$q < 1e-12))
  expect_lt(max(fit$exactness), 1e-10)
  pr <- predict_calibration_inner(fit, data_i)
  # Against the raw targets: off by at most floor x options
  expect_lt(max(abs(pr$c1$probs$p_care_given_emp - tg0$c1$q)), 13 * 1e-12)
  expect_lt(max(abs(pr$c2plus$probs$p_care_given_emp - tg0$c2plus$q)), 169 * 1e-12)
  expect_gte(min(pr$c1$probs$p_care_given_emp), 0.99e-12)
})



test_that('bad targets are refused', {
  bad <- tg_i
  d <- data_i$c2plus
  f <- d$family_id[which(d$m >= 3 & !d$caregiver)[1]]
  r <- which(d$family_id == f)[1:2]
  bad$c2plus$p_emp[r[1], ] <- c(0.2, 0.3, 0.5)
  bad$c2plus$p_emp[r[2], ] <- c(0.5, 0.3, 0.2)
  expect_error(invert_calibration_alphas(data_i, bad, 2e-4, 0.1, 0.7), 'vary within a real family')
  bad <- tg_i
  bad$c1$q[1, 1] <- bad$c1$q[1, 1] + 0.01
  expect_error(invert_calibration_alphas(data_i, bad, 2e-4, 0.1, 0.7), 'do not sum to 1')
  expect_error(invert_calibration_alphas(data_i, tg_i, 2e-4, 0.1, 1.2), 'lambda')
})



test_that('targets from a fitted model use the labels in the observed nest', {
  fit0 <- fit_calibration_inner(data_i, 1e-12, 0.07, 1,
                                control = list(max_rounds = 0, emp_max_rounds = 0, verbose = FALSE))
  tg <- calib_inversion_targets(fit0, data_i)
  pred0 <- predict_calibration_inner(fit0, data_i)
  for (type in names(data_i)) {
    d <- data_i[[type]]
    emp_choice <- get_choice_catalog(if (type == 'c1') 1 else 2)$employment_choice
    for (e in states_i) {
      r <- d$e_obs == e
      expect_equal(tg[[type]]$q[r, emp_choice == e], d$labels[r, ], tolerance = 1e-14)
      expect_equal(tg[[type]]$q[!r, emp_choice == e],
                   pred0[[type]]$probs$p_care_given_emp[!r, emp_choice == e], tolerance = 1e-14)
    }
    expect_equal(tg[[type]]$p_emp, pred0[[type]]$probs$p_emp)
  }
  # Inverted at these targets: the labels are reproduced within the observed
  # nest, and employment shares by targeting group stay exact
  fit <- invert_calibration_alphas(data_i, tg, 3e-4, 0.07, 0.9)
  diag <- calib_inner_diagnostics(predict_calibration_inner(fit, data_i), data_i)
  expect_lt(diag$max_residual$care_share, 1e-9)
  expect_lt(diag$max_residual$employment, 1e-9)
})



test_that('export_nested_demand() gives the per-row pieces of the inverted model', {
  fit <- invert_calibration_alphas(data_i, tg_i, 3e-4, 0.07, 0.8)
  d2 <- data_i
  for (type in names(d2)) d2[[type]]$units <- data.frame(row = seq_len(nrow(d2[[type]]$NI)))
  ex <- export_nested_demand(fit, d2)
  for (type in names(d2)) {
    d <- d2[[type]]
    x <- ex[[type]]
    expect_equal(x$care_alpha, unname(fit$types[[type]]$care_alpha), tolerance = 1e-12)
    expect_equal(x$a_emp, fit$types[[type]]$a_emp)
    expect_identical(x$fixed_emp, fit$types[[type]]$fixed_emp)
    expect_equal(x$p_care_ref, tg_i[[type]]$q[x$big_rows, , drop = FALSE], tolerance = 1e-10)
    # The simulation's probabilities from the exported pieces at baseline
    emp_choice <- get_choice_catalog(if (type == 'c1') 1 else 2)$employment_choice
    pr <- compute_nested_probs(x$care_alpha + calib_crra_V(d$NI, fit$beta, fit$rho), x$a_emp,
                               fit$lambda, emp_choice,
                               family_id = paste(type, d$family_id, sep = ':'), m = x$m,
                               fixed_emp = x$fixed_emp)
    expect_lt(max(abs(pr$p_care_given_emp - tg_i[[type]]$q)), 1e-10)
    expect_lt(max(abs(pr$p_emp[!d$caregiver, ] - tg_i[[type]]$p_emp[!d$caregiver, ])), 1e-10)
  }
})



test_that('the inversion outer loop recovers parameters from their elasticities', {
  truth <- c(beta = 3e-4, rho = 0.12, lambda = 0.7)
  f <- invert_calibration_alphas(data_i, tg_i, truth[['beta']], truth[['rho']], truth[['lambda']])
  el <- calib_elasticities(f, data_i)
  targets <- unlist(el[c('center_participation', 'employment_cost', 'hours_income')])
  res <- NULL
  out <- capture.output(
    res <- calibrate_outer_inversion(data_i, tg_i, targets, c(beta = 1.5e-4, rho = 0.05, lambda = 0.9),
                                     max_evals = 120, tol = 1e-12)
  )
  expect_lt(res$err, 1e-8)
  expect_equal(unname(res$par), unname(truth), tolerance = 1e-3)
  expect_length(res$binding, 0)
  expect_s3_class(res$fit, 'calib_inversion_fit')
})



test_that('the inversion outer loop handles a fixed lambda, a subset of targets and a binding bound', {
  truth <- c(beta = 3e-4, rho = 0.12, lambda = 1)
  f <- invert_calibration_alphas(data_i, tg_i, truth[['beta']], truth[['rho']], truth[['lambda']])
  el <- calib_elasticities(f, data_i)
  two <- unlist(el[c('center_participation', 'hours_income')])
  out <- capture.output(
    res <- calibrate_outer_inversion(data_i, tg_i, two, c(beta = 2e-4, rho = 0.08, lambda = 0.5),
                                     fixed_lambda = 1, tol = 1e-12)
  )
  expect_lt(res$err, 1e-8)
  expect_equal(unname(res$par), unname(truth), tolerance = 1e-3)
  expect_length(res$binding, 0)

  # Center response 15% larger than any lambda <= 1 allows at the other two
  # targets: the search ends at the bound and says so
  three <- unlist(el[c('center_participation', 'employment_cost', 'hours_income')])
  three[['employment_cost']] <- 1.15 * three[['employment_cost']]
  out <- capture.output(
    res <- calibrate_outer_inversion(data_i, tg_i, three, c(beta = 2e-4, rho = 0.08, lambda = 0.9),
                                     max_evals = 120)
  )
  if (res$par[['lambda']] > 0.999) expect_true('lambda at upper bound' %in% res$binding)
  expect_true(is.finite(res$err))
})



test_that('caregiver units are outside the center-care own-price elasticity, as outside the other two targets', {
  f <- invert_calibration_alphas(data_i, tg_i, 3e-4, 0.12, 0.7)
  el <- calib_elasticities(f, data_i)
  expect_true(any(data_i$c1$caregiver) && any(data_i$c2plus$caregiver))

  # Any weight on caregiver units' children leaves all three targets unchanged
  heavy <- data_i
  for (type in names(heavy)) {
    cg <- heavy[[type]]$caregiver
    if (is.matrix(heavy[[type]]$w_child)) heavy[[type]]$w_child[cg, ] <- heavy[[type]]$w_child[cg, ] * 50
    else heavy[[type]]$w_child[cg] <- heavy[[type]]$w_child[cg] * 50
  }
  el_heavy <- calib_elasticities(f, heavy)
  for (name in c('center_participation', 'center_hours', 'employment_cost', 'hours_income')) {
    expect_equal(el_heavy[[name]], el[[name]], tolerance = 1e-12)
  }

  # The center outcome is the children of the other families only
  center_types <- c('High-Priced Center-Based', 'Low-Priced Center-Based')
  base <- predict_calibration_inner(f, data_i)
  by_hand <- 0
  for (type in names(data_i)) {
    d <- data_i[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    wc <- if (is.matrix(d$w_child)) d$w_child else cbind(d$w_child)
    p <- base[[type]]$probs$p[!d$caregiver, , drop = FALSE]
    by_hand <- by_hand + sum(wc[!d$caregiver, 1] * rowSums(p[, catalog$child1_ecec_type %in% center_types, drop = FALSE]))
    if (!is.null(d$oop2)) {
      by_hand <- by_hand + sum(wc[!d$caregiver, 2] * rowSums(p[, catalog$child2_ecec_type %in% center_types, drop = FALSE]))
    }
  }
  expect_equal(el$levels[['center']], by_hand, tolerance = 1e-12)
})
