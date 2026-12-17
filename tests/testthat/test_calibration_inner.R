#------------------------------------------------------------------------------
# test_calibration_inner.R
#
# Calibration inner loop (fit_calibration_inner(), memo Part 3) on a
# synthetic population drawn from a known nested-logit model: one-child
# units, two-child families, 3+ child families (pair rows), and caregiver
# units. Soft care labels are the true model's within-nest probabilities at
# the observed (drawn) employment state.
#------------------------------------------------------------------------------



sim_calibration_population <- function(seed = 11, n1 = 1200, n_m2 = 450, n_m3 = 50, n_m4 = 12,
                                       cg_share = 0.05, beta = 2e-4, rho = 0.1, lambda = 0.6) {

  #----------------------------------------------------------------------------
  # Draw a synthetic calibration population from known parameters.
  #
  # Params:
  #   - seed (int): RNG seed
  #   - n1 (int): one-child families
  #   - n_m2, n_m3, n_m4 (int): families with 2, 3, 4 under-5 children
  #   - cg_share (dbl): share of families that are caregiver units
  #   - beta, rho, lambda (dbl): true outer parameters
  #
  # Returns: (list) data (inner-loop input by type), truth (list: U, a_emp,
  #   cost matrices, parameters), beta, rho, lambda
  #----------------------------------------------------------------------------

  set.seed(seed)
  maps <- calib_cell_maps()
  states <- c('none', 'pt', 'ft')
  cls <- CHILD_CARE_CHOICES
  is_ctr <- cls$ecec_type %in% c('High-Priced Center-Based', 'Low-Priced Center-Based',
                                 'Unpaid Center-Based')
  nonparent <- cls$ecec_type != 'Parent Only'
  ft_hours <- cls$hours_choice == 'ft'
  price <- c('High-Priced Center-Based' = 12000, 'Low-Priced Center-Based' = 7000,
             'Other Paid' = 6000, 'Other Unpaid' = 0, 'Home-Based' = 5000, 'Parent Only' = 0,
             'Unpaid Center-Based' = 0)[cls$ecec_type] * ifelse(cls$hours_choice == 'pt', 0.55, 1)
  base <- c(-1.5, -2, -1.2, -1.8, -2, -2, -1, -0.8, -1.2, -1.4, 0, -1.5, -1.3)

  # True care preferences (alpha scale): n x 13 at nest e
  alpha_c <- function(X, e) {
    A <- matrix(base, nrow(X), 13, byrow = TRUE)
    A <- A + outer(X$age, 0.4 * is_ctr) + outer(X$age, -0.1 * (cls$ecec_type == 'Home-Based'))
    A <- A + outer(X$region == '1', 0.5 * (cls$ecec_type == 'Other Unpaid'))
    A <- A - outer(X$has_partner, 0.3 * nonparent)
    if (e > 1) A <- A + matrix(1.5 * nonparent, nrow(X), 13, byrow = TRUE)
    if (e == 3) A <- A + matrix(0.8 * ft_hours, nrow(X), 13, byrow = TRUE)
    A[, maps$po] <- 0
    A
  }
  theta <- 0.7; phi <- 0.4
  kap <- drop(maps$Tm %*% rep(theta, 7)) + phi * maps$Fv

  # True employment preferences
  alpha_e <- function(Z) {
    cbind(0, -3.0 + 0.03 * (Z$pc_age - 30) - 0.4 * Z$pc_male - 0.6 * Z$has_partner,
          -3.2 + 0.04 * (Z$pc_age - 30) + 0.8 * Z$pc_male - 0.6 * Z$has_partner)
  }

  # Families
  m_fam <- c(rep(1, n1), rep(2, n_m2), rep(3, n_m3), rep(4, n_m4))
  nf <- length(m_fam)
  fams <- data.frame(
    fid = seq_len(nf), m = m_fam,
    pc_male = rbinom(nf, 1, 0.2), pc_age = sample(18:50, nf, TRUE),
    has_partner = rbinom(nf, 1, 0.6), region = as.character(sample(1:4, nf, TRUE)),
    W = runif(nf, 50, 300), caregiver = runif(nf) < cg_share,
    y0 = 15000 + 20000 * rbinom(nf, 1, 0.6) + rexp(nf, 1 / 8000),
    wage = runif(nf, 0.6, 1.6)
  )
  age_grp <- cut(fams$pc_age, c(-Inf, 25, 35, 45, Inf), right = FALSE,
                 labels = c('u25', '25_35', '35_45', '45plus'))
  fams$group <- ifelse(fams$caregiver, 'caregiver',
                       paste0(ifelse(fams$pc_male == 1, 'M', 'F'), '_', age_grp))
  earn <- cbind(0, 14000 * fams$wage, 32000 * fams$wage)

  # Children and pair rows
  kids <- lapply(seq_len(nf), function(f) {
    data.frame(age = sample(0:4, fams$m[f], TRUE), male = rbinom(fams$m[f], 1, 0.5))
  })
  child_frame <- function(f, k) {
    data.frame(age = kids[[f]]$age[k], male = kids[[f]]$male[k], region = fams$region[f],
               has_partner = fams$has_partner[f], pc_age = fams$pc_age[f], n_under5 = fams$m[f])
  }
  rows1 <- which(fams$m == 1)
  pairs <- do.call(rbind, lapply(which(fams$m >= 2), function(f) {
    cb <- t(combn(fams$m[f], 2))
    data.frame(fid = f, k1 = cb[, 1], k2 = cb[, 2])
  }))

  build_type <- function(pair) {
    if (!pair) {
      f <- rows1
      X1 <- do.call(rbind, lapply(f, child_frame, k = 1)); X2 <- NULL
    } else {
      f <- pairs$fid
      X1 <- do.call(rbind, Map(child_frame, f, pairs$k1))
      X2 <- do.call(rbind, Map(child_frame, f, pairs$k2))
    }
    n <- length(f)
    fm <- fams[f, ]
    Z <- data.frame(pc_male = fm$pc_male, pc_age = fm$pc_age, has_partner = fm$has_partner,
                    region = fm$region, n_under5 = fm$m)
    K <- if (pair) 507 else 39
    emp_choice <- get_choice_catalog(if (pair) 2 else 1)$employment_choice
    cost <- if (pair) price[maps$c1] + price[maps$c2] else price
    B <- if (pair) 2500 * (fm$m - 2) else 0
    NI <- matrix(0, n, K); U <- matrix(0, n, K); C <- matrix(0, n, K)
    for (e in 1:3) {
      cols <- which(emp_choice == states[e])
      Ce <- matrix(cost, n, length(cols), byrow = TRUE)
      C[, cols] <- Ce
      NI[, cols] <- fm$y0 + earn[f, e] - Ce - B
      A1 <- alpha_c(X1, e)
      care <- if (!pair) A1 else {
        A2 <- alpha_c(X2, e)
        A1[, maps$c1] + A2[, maps$c2] + matrix(kap, n, 169, byrow = TRUE)
      }
      U[, cols] <- care + calib_crra_V(NI[, cols], beta, rho)
    }
    list(f = f, n = n, X1 = X1, X2 = X2, Z = Z, NI = NI, U = U, C = C, a = alpha_e(Z),
         emp_choice = emp_choice, pair = pair, fm = fm)
  }
  t1 <- build_type(FALSE); t2 <- build_type(TRUE)

  # Employment drawn once per real family from the true model; caregiver
  # units: observed state drawn independently (pinned)
  pe <- list()
  for (tp in list(t1, t2)) {
    pr <- compute_nested_probs(tp$U, tp$a, lambda, tp$emp_choice, family_id = tp$f, m = tp$fm$m)
    pe[[length(pe) + 1]] <- data.frame(f = tp$f, pr$p_emp)
  }
  pe <- do.call(rbind, pe)
  pe <- pe[!duplicated(pe$f), ]
  e_fam <- integer(nf)
  e_fam[pe$f] <- apply(as.matrix(pe[, c('none', 'pt', 'ft')]), 1, function(p) sample(1:3, 1, prob = p))
  e_fam[fams$caregiver] <- sample(1:3, sum(fams$caregiver), TRUE, prob = c(0.5, 0.2, 0.3))

  # Caregiver-unit labels: fixed distributions by work status, pair joints
  # with a sibling tie rate
  cg_dist <- rbind(c(1, 1, 2, 1, 1, 1, 4, 3, 2, 2, 8, 1, 1), c(3, 1, 3, 1, 2, 1, 6, 2, 4, 2, 2, 1, 1))
  cg_dist <- cg_dist / rowSums(cg_dist)
  tie <- 0.3

  make_input <- function(tp) {
    e <- e_fam[tp$f]
    pr <- compute_nested_probs(tp$U, tp$a, lambda, tp$emp_choice)
    ncell <- if (tp$pair) 169 else 13
    lab <- matrix(0, tp$n, ncell)
    for (k in 1:3) {
      r <- which(e == k)
      lab[r, ] <- pr$p_care_given_emp[r, tp$emp_choice == states[k], drop = FALSE]
    }
    cgr <- which(tp$fm$caregiver)
    for (r in cgr) {
      p <- cg_dist[1 + (e[r] > 1), ]
      lab[r, ] <- if (tp$pair) (1 - tie) * as.vector(t(outer(p, p))) + tie * as.vector(t(diag(p))) else p
    }
    m <- tp$fm$m
    w_care <- tp$fm$W / pmax(m - 1, 1)
    out <- list(NI = tp$NI, labels = lab, e_obs = states[e], Z = tp$Z, w_care = w_care,
                w_emp = tp$fm$W / choose(pmax(m, 2), 2),
                family_id = tp$f, m = m, caregiver = tp$fm$caregiver, group = tp$fm$group,
                hh_id = tp$f)
    if (!tp$pair) {
      out$w_emp <- tp$fm$W
      out$X <- tp$X1
    } else {
      out$X1 <- tp$X1
      out$X2 <- tp$X2
    }
    out
  }

  list(data = list(c1 = make_input(t1), c2plus = make_input(t2)),
       truth = list(c1 = t1, c2plus = t2), beta = beta, rho = rho, lambda = lambda)
}



employment_rate <- function(pred, data) {

  #----------------------------------------------------------------------------
  # Weighted caregiver employment rate (pt + ft) over non-caregiver real
  # families from model predictions.
  #
  # Params:
  #   - pred (list): predict_calibration_inner() output (or same layout)
  #   - data (list): inner-loop input
  #
  # Returns: (dbl) employment rate
  #----------------------------------------------------------------------------

  num <- 0; den <- 0
  for (nm in c('c1', 'c2plus')) {
    d <- data[[nm]]
    nc <- !d$caregiver
    pe <- pred[[nm]]$probs$p_emp
    num <- num + sum(d$w_emp[nc] * (pe[nc, 'pt'] + pe[nc, 'ft']))
    den <- den + sum(d$w_emp[nc])
  }
  num / den
}



#--- Shared fixtures (fit once; each fit takes a few seconds)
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
})
