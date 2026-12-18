#------------------------------------------------------------------------------
# test_calibration_inner.R
#
# Calibration inner loop (fit_calibration_inner(), memo Part 3) on a
# synthetic population drawn from a known nested-logit model: one-child
# units, two-child families, 3+ child families (pair rows), and caregiver
# units. Soft care labels are the true model's within-nest probabilities at
# the observed (drawn) employment state.
#------------------------------------------------------------------------------



# sim_calibration_population() and employment_rate(): helper_calibration_sim.R

sim <- sim_calibration_population()
ctl <- list(max_rounds = 300, care_subsample = 1, care_colsample = 1, tv_target = 0.005,
            emp_grid = data.frame(max_depth = c(2, 3), min_child_weight = 20), emp_folds = 3,
            emp_max_rounds = 400, emp_early_stopping = 20, verbose = FALSE)
fit <- fit_calibration_inner(sim$data, sim$beta, sim$rho, sim$lambda, control = ctl)
fit0 <- fit_calibration_inner(sim$data, sim$beta, sim$rho, sim$lambda,
                              control = modifyList(ctl, list(max_rounds = 0)))



test_that('custom care objective: gradient and diagonal hessian match finite differences', {
  maps <- calib_cell_maps()
  prep <- calib_prepare_inner_data(sim$data, calib_inner_control(ctl))
  prep <- calib_set_V(prep, sim$beta, sim$rho, sim$lambda)
  set.seed(2)
  A <- matrix(rnorm(nrow(prep$x_obs) * 13, sd = 0.5), ncol = 13)
  A[, maps$po] <- 0
  const <- fit$constants
  gh <- calib_care_gradients(prep, A, const, maps, hess_factor = 1)
  # Rows: an only child, child 1 and child 2 of a pair
  rows <- c(prep$types$c1$b1[3], prep$types$c2plus$b1[5], prep$types$c2plus$b2[5])
  h <- 1e-5
  for (r in rows) for (k in c(1, 4, 9)) {
    Ap <- A; Ap[r, k] <- Ap[r, k] + h
    Am <- A; Am[r, k] <- Am[r, k] - h
    lp <- calib_care_loss(prep, Ap, const, maps)
    lm <- calib_care_loss(prep, Am, const, maps)
    expect_equal(gh$grad[r, k], (lp - lm) / (2 * h), tolerance = 1e-5)
    # Diagonal hessian: derivative of the analytic gradient
    gp <- calib_care_gradients(prep, Ap, const, maps, hess_factor = 1)$grad[r, k]
    gm <- calib_care_gradients(prep, Am, const, maps, hess_factor = 1)$grad[r, k]
    expect_equal(gh$hess[r, k], (gp - gm) / (2 * h), tolerance = 1e-6)
  }
  expect_true(all(gh$grad[, maps$po] == 0) && all(gh$hess[, maps$po] == 0))
})



test_that('compiled pair-gradient kernel matches the R code', {
  kernels <- calib_care_kernels()
  skip_if(is.null(kernels), 'calibration kernels could not be compiled')
  maps <- calib_cell_maps()
  prep <- calib_prepare_inner_data(sim$data, calib_inner_control(ctl))
  prep <- calib_care_gradient_cache(calib_set_V(prep, sim$beta, sim$rho, sim$lambda), maps)
  set.seed(3)
  A <- matrix(rnorm(nrow(prep$x_obs) * 13, sd = 0.5), ncol = 13)
  A[, maps$po] <- 0
  gh_r <- calib_care_gradients(prep, A, fit$constants, maps)
  gh_c <- calib_care_gradients(prep, A, fit$constants, maps, kernels = kernels)
  expect_lt(max(abs(gh_c$grad - gh_r$grad)), 1e-13)
  expect_lt(max(abs(gh_c$hess - gh_r$hess)), 1e-13)
  # Thread count does not change the row-wise kernels
  k4 <- kernels
  k4$threads <- 4L
  gh_4 <- calib_care_gradients(prep, A, fit$constants, maps, kernels = k4)
  expect_identical(gh_4$grad, gh_c$grad)
  expect_identical(calib_tree_margin(fit$care$structure, fit$care$leafval, prep$x_obs, kernels = k4),
                   calib_tree_margin(fit$care$structure, fit$care$leafval, prep$x_obs, kernels = kernels))
  # Leaf-value step: same sums in the same order
  st <- fit$care$structure
  lf <- calib_tree_leaves(st, prep$x_obs, 1:13)
  u_r <- calib_round_leaf_values(st, lf, gh_r$grad, gh_r$hess, 0.05, 1)
  u_c <- calib_round_leaf_values(st, lf, gh_r$grad, gh_r$hess, 0.05, 1, kernels)
  expect_identical(u_c$leafval, u_r$leafval)
  expect_identical(u_c$delta, u_r$delta)
  # Constants-solver block moments: with and without the precomputed
  # exponentials, against the R formulas
  Z <- matrix(rnorm(50 * 169, sd = 2), 50)
  Sm <- cbind(maps$M1 + maps$M2, maps$Tm, maps$Fv)
  W <- matrix(runif(50 * 2), 50)
  sh <- drop(Sm %*% rnorm(ncol(Sm)))
  P <- calib_softmax_rows(Z + rep(sh, each = 50))$P
  for (ez in c(TRUE, FALSE)) {
    km <- kernels$logit_block(t(Z), t(exp(Z - matrixStats::rowMaxs(Z))), sh, W, Sm, 2L, ez, 1L)
    expect_lt(max(abs(km$WP - crossprod(P, W))), 1e-12)
    E <- P %*% Sm
    expect_lt(max(abs(km$EE - crossprod(E, W[, 2] * E))), 1e-12)
    km3 <- kernels$logit_block(t(Z), t(exp(Z - matrixStats::rowMaxs(Z))), sh, W, Sm, 2L, ez, 3L)
    expect_identical(km3, km)
  }
  # Fits with either code agree to rounding
  fit_r <- fit_calibration_inner(sim$data, sim$beta * 1.3, 0.15, 0.8, structure = fit,
                                 control = list(compiled_kernels = FALSE))
  fit_c <- fit_calibration_inner(sim$data, sim$beta * 1.3, 0.15, 0.8, structure = fit,
                                 control = list(compiled_kernels = TRUE))
  expect_lt(max(abs(fit_c$care$leafval - fit_r$care$leafval)), 1e-10)
  expect_lt(max(abs(fit_c$delta_emp - fit_r$delta_emp)), 1e-9)
  for (k in c('delta', 'theta', 'phi', 'delta_cg', 'phi_cg')) {
    ok <- abs(fit_r$constants[[k]]) < 25
    expect_lt(max(abs(fit_c$constants[[k]] - fit_r$constants[[k]])[ok]), 1e-9)
  }
  expect_lt(max(unlist(fit_c$exactness)), 1e-6)
})



test_that('employment CV in worker processes gives the serial results', {
  ctl_w <- modifyList(ctl, list(max_rounds = 0))
  ctl_w$emp_grid <- ctl$emp_grid
  f1 <- fit_calibration_inner(sim$data, sim$beta, sim$rho, sim$lambda,
                              control = c(ctl_w[setdiff(names(ctl_w), 'emp_grid')],
                                          list(emp_grid = ctl$emp_grid, emp_cv_workers = 1)))
  f2 <- fit_calibration_inner(sim$data, sim$beta, sim$rho, sim$lambda,
                              control = c(ctl_w[setdiff(names(ctl_w), 'emp_grid')],
                                          list(emp_grid = ctl$emp_grid, emp_cv_workers = 2)))
  expect_identical(f2$emp$cv, f1$emp$cv)
  expect_identical(f2$emp$leafval, f1$emp$leafval)
})



test_that('Step 4 exactness: care, concordance, caregiver and employment shares match to 1e-6', {
  ex <- fit$exactness
  expect_lt(ex$care_share, 1e-6)
  expect_lt(ex$concordance, 1e-6)
  expect_lt(ex$caregiver, 1e-6)
  expect_lt(ex$employment, 1e-6)
  # Employment matches overall and in each of the 8 targeting groups
  emp <- fit$diagnostics$employment
  expect_setequal(setdiff(emp$group, 'all'), EMPLOYMENT_TARGETING_GROUPS)
  expect_equal(emp$model_pt + emp$model_ft, emp$obs_pt + emp$obs_ft, tolerance = 1e-8)
  # Constants-only fit is exact too
  expect_lt(max(unlist(fit0$exactness)), 1e-6)
})



test_that('boosted care fit improves the log-likelihood and TV over constants only', {
  expect_gt(fit$care$n_rounds, 0)
  expect_gt(fit$care$ll, fit0$care$ll + 0.01)
  expect_lt(fit$care$tv, fit0$care$tv)
  expect_true(fit$care$stop_reason %in% c('tv_target', 'plateau', 'max_rounds'))
  expect_equal(nrow(fit$care$history), 1 + fit$care$n_rounds / 10)
})



test_that('with lambda known, the employment response to costs is roughly recovered', {
  # True model predictions in the same layout as predict_calibration_inner()
  true_pred <- function(shift_work, cost_scale) {
    out <- list()
    for (nm in c('c1', 'c2plus')) {
      tp <- sim$truth[[nm]]
      d <- sim$data[[nm]]
      NI <- tp$NI - cost_scale * tp$C
      NI[, tp$emp_choice != 'none'] <- NI[, tp$emp_choice != 'none'] - shift_work
      U <- tp$U - calib_crra_V(tp$NI, sim$beta, sim$rho) + calib_crra_V(NI, sim$beta, sim$rho)
      fixed <- ifelse(d$caregiver, d$e_obs, NA)
      out[[nm]] <- list(probs = compute_nested_probs(U, tp$a, sim$lambda, tp$emp_choice,
                                                     family_id = d$family_id, m = d$m,
                                                     fixed_emp = fixed))
    }
    out
  }
  model_pred <- function(shift_work, cost_scale) {
    NI <- lapply(c(c1 = 'c1', c2plus = 'c2plus'), function(nm) {
      tp <- sim$truth[[nm]]
      x <- tp$NI - cost_scale * tp$C
      x[, tp$emp_choice != 'none'] <- x[, tp$emp_choice != 'none'] - shift_work
      x
    })
    predict_calibration_inner(fit, sim$data, NI = NI, margins = fit$margins)
  }
  base_true <- employment_rate(true_pred(0, 0), sim$data)
  base_model <- employment_rate(model_pred(0, 0), sim$data)
  # Work-related income loss of $4,000 and care costs + 50%
  for (sc in list(c(4000, 0), c(0, 0.5))) {
    d_true <- employment_rate(true_pred(sc[1], sc[2]), sim$data) - base_true
    d_model <- employment_rate(model_pred(sc[1], sc[2]), sim$data) - base_model
    expect_lt(d_true, 0)
    expect_lt(abs(d_model / d_true - 1), 0.35)
  }
})



test_that('frozen-structure refit runs, keeps exactness, and replays the original fit', {
  # Replay at the same (beta, rho, lambda): with subsample = 1 the refit
  # leaf values reproduce xgboost's up to float precision
  same <- fit_calibration_inner(sim$data, sim$beta, sim$rho, sim$lambda, structure = fit)
  expect_equal(same$care$n_rounds, fit$care$n_rounds)
  expect_lt(max(abs(same$care$leafval - fit$care$leafval)), 1e-3)
  expect_lt(abs(same$care$ll - fit$care$ll), 1e-4)
  # A different point: same splits, refit leaves and constants, still exact
  moved <- fit_calibration_inner(sim$data, sim$beta * 1.3, 0.15, 0.8, structure = fit)
  expect_identical(moved$care$structure, fit$care$structure)
  expect_identical(moved$emp$structure, fit$emp$structure)
  expect_false(isTRUE(all.equal(moved$care$leafval, fit$care$leafval)))
  expect_lt(max(unlist(moved$exactness)), 1e-6)
})



test_that('predictions are probabilities; caregiver units pinned; 3+ families share P(e)', {
  pred <- predict_calibration_inner(fit, sim$data, margins = fit$margins)
  # Recomputing the margins from the features gives the same predictions
  pred2 <- predict_calibration_inner(fit, sim$data)
  expect_equal(pred2$c2plus$probs$p, pred$c2plus$probs$p, tolerance = 1e-12)
  for (nm in c('c1', 'c2plus')) {
    pr <- pred[[nm]]$probs
    d <- sim$data[[nm]]
    expect_equal(rowSums(pr$p), rep(1, nrow(pr$p)), tolerance = 1e-10)
    expect_true(all(pr$p >= 0))
    cg <- which(d$caregiver)
    expect_gt(length(cg), 0)
    expect_equal(unname(pr$p_emp[cbind(cg, match(d$e_obs[cg], c('none', 'pt', 'ft')))]),
                 rep(1, length(cg)))
    expect_true(all(pred[[nm]]$a_emp[cg, ] == 0))
    expect_true(all(pred[[nm]]$a_emp[, 'none'] == 0))
  }
  d <- sim$data$c2plus
  big <- which(d$m >= 3 & !d$caregiver)
  pe <- pred$c2plus$probs$p_emp[big, ]
  spread <- apply(pe, 2, function(v) tapply(v, d$family_id[big], function(x) diff(range(x))))
  expect_lt(max(spread), 1e-12)
})



test_that('tree tables reproduce xgboost leaf assignment and margins', {
  st <- fit$care$structure
  prep <- calib_prepare_inner_data(sim$data, fit$control, care_design = fit$care$design)
  x <- prep$x_obs
  set.seed(7)
  x[, 'pc_age'] <- x[, 'pc_age'] + sample(c(0, 0.5, 1 / 3), nrow(x), TRUE)
  bst <- xgboost::xgb.load.raw(st$booster_raw, as_booster = TRUE)
  lf_xgb <- predict(bst, xgboost::xgb.DMatrix(x), predleaf = TRUE)
  expect_true(all(calib_tree_leaves(st, x, seq_len(st$n_trees)) == lf_xgb))
  # Margins: R traversal path, predleaf path, and xgboost's own prediction
  st_r <- st
  st_r$booster_raw <- NULL
  m_r <- calib_tree_margin(st_r, fit$care$leafval, x)
  expect_equal(calib_tree_margin(st, fit$care$leafval, x), m_r, tolerance = 1e-12)
  expect_lt(max(abs(m_r - predict(bst, xgboost::xgb.DMatrix(x), outputmargin = TRUE, reshape = TRUE))),
            1e-5)
  # Compiled traversal: same leaf ids, same margins as the predleaf path
  kernels <- calib_care_kernels()
  skip_if(is.null(kernels), 'calibration kernels could not be compiled')
  x[sample(nrow(x), 20), 'pc_age'] <- NA
  expect_identical(calib_tree_leaves(st, x, c(1, 5, 40), kernels = kernels),
                   calib_tree_leaves(st, x, c(1, 5, 40)))
  expect_lt(max(abs(calib_tree_margin(st, fit$care$leafval, x, kernels = kernels) -
                      calib_tree_margin(st, fit$care$leafval, x))), 1e-13)
  st_e <- fit$emp$structure
  xe <- calib_build_design(do.call(rbind, lapply(sim$data, function(d) d$Z)), fit$emp$design$features,
                           fit$emp$design)$x
  expect_lt(max(abs(calib_tree_margin(st_e, fit$emp$leafval, xe, kernels = kernels) -
                      calib_tree_margin(st_e, fit$emp$leafval, xe))), 1e-13)
})
