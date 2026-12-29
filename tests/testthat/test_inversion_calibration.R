#------------------------------------------------------------------------------
# test_inversion_calibration.R
#
# Tests for the inversion calibration (--calib-method inversion): care
# probabilities by work state with the income adjustment (1b), the
# employment model fit once (out-of-fold scores, scale, group constants,
# bins), the care targets from the per-state columns, the inversion on them,
# and the parameter file.
#------------------------------------------------------------------------------



make_state_chain_fixture <- function(seed = 5, n_pu = 220, c1_family = 'ranger', production_families = FALSE) {

  #----------------------------------------------------------------------------
  # A small fitted chain (all six stages) whose care outcomes depend on the
  # caregiver's work status and on household income, with the tables it was
  # fit on.
  #
  # Params:
  #   - seed (int): random seed
  #   - n_pu (int): parent units
  #   - c1_family (chr): model family of stage C1 ('ranger' or 'rfsrc')
  #   - production_families (logical): fit the other stages with the model
  #       families of the production chain (A, BR, C2R xgboost seed
  #       ensembles, B xgboost random forest, C2 glmnet), small
  #
  # Returns: (list) stages, cf (child features), pf (pair features),
  #   households, parent_units, cutpoints
  #----------------------------------------------------------------------------

  set.seed(seed)
  specs <- get_ecec_imputation_specs()
  m <- sample(1:3, n_pu, replace = TRUE, prob = c(0.5, 0.35, 0.15))
  children <- tibble(hh_id = rep(seq_len(n_pu), m)) %>%
    group_by(hh_id) %>%
    mutate(child_id = row_number() + 2L) %>%
    ungroup() %>%
    mutate(parent_unit_id = '1_2', child_weight = runif(n(), 50, 150),
           age = sample(0:4, n(), TRUE), male = rbinom(n(), 1, 0.5))
  two <- rbinom(n_pu, 1, 0.6) == 1
  parent_units <- tibble(
    hh_id = seq_len(n_pu), parent_unit_id = '1_2', hhm_id1 = 1L,
    hhm_id2 = if_else(two, 2L, NA_integer_), male1 = 0L, male2 = if_else(two, 1L, NA_integer_),
    hours1 = sample(c(0, 20, 40), n_pu, TRUE), hours2 = if_else(two, 40, NA_real_)
  )
  household_members <- bind_rows(
    tibble(hh_id = seq_len(n_pu), hhm_id = 1L, age = sample(20:45, n_pu, TRUE)),
    tibble(hh_id = seq_len(n_pu), hhm_id = 2L, age = sample(20:45, n_pu, TRUE))
  )
  households <- tibble(hh_id = seq_len(n_pu), income = runif(n_pu, 1e4, 2e5),
                       n_members = 4, region = sample(1:4, n_pu, TRUE))
  # Care depends on the caregiver's work (non-workers mostly Parent Only) and
  # on income (high incomes mostly the first class)
  works <- parent_units$hours1[match(children$hh_id, parent_units$hh_id)] > 0
  rich <- households$income[match(children$hh_id, households$hh_id)] > 1.2e5
  po <- which(specs$classes$ecec_type %in% specs$no_hours_types)[1]
  pick <- ifelse(!works & runif(nrow(children)) < 0.8, po,
                 ifelse(rich & runif(nrow(children)) < 0.7, 1L, sample(nrow(specs$classes), nrow(children), TRUE)))
  cls <- specs$classes[pick, ]
  enrollment <- tibble(hh_id = children$hh_id, child_id = children$child_id,
                       ecec_choice = cls$ecec_type, ecec_hours_choice = cls$hours_choice)

  cutpoints <- seq(2e3, 1.98e5, 2e3)
  cf <- build_ecec_features(children, parent_units, households, household_members, enrollment,
                            income_pctiles = cutpoints, source_label = 'test', is_nsece = TRUE)
  pf <- build_ecec_pairs(cf)
  tr <- prepare_ecec_training_data(cf, pf)
  sp <- list(family = 'ranger', num.trees = 30, min.node.size = 5, mtry = 4, lambda = 0.1)
  sp_c1 <- if (c1_family == 'rfsrc') {
    list(family = 'rfsrc', splitrule = 'gini', num.trees = 20, min.node.size = 5, mtry = 4, lambda = 0.1)
  } else {
    sp
  }
  stage_specs <- list(A = sp, C1 = sp_c1, B = sp, C2 = sp, BR = sp, C2R = sp)
  if (production_families) {
    sp_xgb <- list(family = 'xgboost', max_depth = 2, eta = 0.3, min_child_weight = 1, max_rounds = 60,
                   early_stopping_rounds = 10, n_seeds = 2, lambda = 0.1)
    stage_specs <- list(
      A = sp_xgb, C1 = sp_c1,
      B = list(family = 'xgboost_rf', num_parallel_tree = 20, max_depth = 3, min_child_weight = 1,
               colsample_bynode = 0.5, subsample = 0.632, nrounds = 1, lambda = 0.05),
      C2 = list(family = 'glmnet', alpha = 1, lambda = 0.1), BR = sp_xgb, C2R = sp_xgb
    )
  }
  stages <- fit_ecec_chain(tr, stage_specs)
  list(stages = stages, cf = cf, pf = pf, households = households, parent_units = parent_units,
       cutpoints = cutpoints)
}



state_earnings_of <- function(fx) {

  #----------------------------------------------------------------------------
  # Caregiver earnings by work state for the fixture's parent units:
  # observed earnings 15,000 x hours / 20, and 0 / 15,000 / 60,000 in the
  # three states (the observed state keeps the observed earnings).
  #
  # Params:
  #   - fx (list): make_state_chain_fixture() output
  #
  # Returns: (df) ecec_state_income_pctiles() input
  #----------------------------------------------------------------------------

  obs <- fx$cf %>%
    transmute(hh_id, parent_unit_id, employment_observed = as.character(employment_choice_pc)) %>%
    distinct()
  obs %>%
    mutate(earnings_observed = c(none = 0, pt = 15000, ft = 30000)[employment_observed]) %>%
    tidyr::expand_grid(state = c('none', 'pt', 'ft')) %>%
    mutate(observed = state == employment_observed,
           earnings_state = if_else(observed, earnings_observed, c(none = 0, pt = 15000, ft = 60000)[state]))
}



test_that('income by work state: formula, fixed cutpoints, observed state unchanged', {
  cut <- seq(1000, 99000, 1000)
  hh <- tibble(hh_id = c(1, 2, 3), income = c(50500, 20500, 80500))
  se <- tibble(
    hh_id = c(1, 1, 1, 2, 2, 2, 3, 3, 3, 3, 3, 3),
    parent_unit_id = c(rep('1', 6), rep('1', 3), rep('2', 3)),
    state = rep(c('none', 'pt', 'ft'), 4),
    observed = c(F, T, F,  T, F, F,  F, F, T,  T, F, F),
    earnings_observed = c(rep(10000, 3), rep(NA, 3), rep(40000, 3), rep(5000, 3)),
    earnings_state = c(0, 10000, 30000,  0, 8000, 25000,  0, 20000, 40000,  0, 9000, 20000)
  )
  out <- ecec_state_income_pctiles(se, hh, cut)
  expect_equal(nrow(out), 12)
  # Unit 1 (observed pt, earning 10,000): none 40,500, ft 70,500
  expect_equal(out$income_adjusted[1:3], c(40500, 50500, 70500))
  expect_equal(out$income_pctile[1:3], assign_income_pctile(c(40500, 50500, 70500), cut))
  # Missing observed earnings count as 0
  expect_equal(out$income_adjusted[4:6], c(20500, 28500, 45500))
  # Two parent units in household 3: each moves by its own caregiver only
  expect_equal(out$income_adjusted[7:9], c(40500, 60500, 80500))
  expect_equal(out$income_adjusted[10:12], c(80500, 84500, 95500))
  # Observed state: household income and its percentile as they are, even
  # when observed earnings and the state's earnings differ (a caregiver not
  # at work now with past-year earnings)
  expect_equal(out$income_adjusted[10], 80500)
  expect_true(all(out$income_pctile[out$observed] == out$income_pctile_observed[out$observed]))
  expect_equal(out$income_pctile_observed, assign_income_pctile(out$income, cut))
})



test_that('income by work state: zero and negative adjusted incomes are percentile 1; bad input refused', {
  cut <- seq(1000, 99000, 1000)
  hh <- tibble(hh_id = c(1, 2), income = c(12000, -3000))
  se <- tibble(hh_id = c(1, 1, 1, 2, 2, 2), parent_unit_id = '1', state = rep(c('none', 'pt', 'ft'), 2),
               observed = c(F, F, T, T, F, F), earnings_observed = c(rep(30000, 3), rep(0, 3)),
               earnings_state = c(0, 12000, 30000, 0, 3000, 40000))
  out <- ecec_state_income_pctiles(se, hh, cut)
  expect_equal(out$income_adjusted[1:2], c(-18000, -6000))
  expect_equal(out$income_pctile[1:2], c(1L, 1L))
  expect_equal(out$income_adjusted[4:5], c(-3000, 0))
  expect_equal(out$income_pctile[4:5], c(1L, 1L))
  expect_error(ecec_state_income_pctiles(se[-1, ], hh, cut), 'one row per work state')
  se2 <- se; se2$observed[1] <- TRUE
  expect_error(ecec_state_income_pctiles(se2, hh, cut), 'exactly one of them observed')
  expect_error(ecec_state_income_pctiles(se, hh[1, ], cut), 'no income percentile')
})



test_that('chain by state with the income adjustment: the observed state equals the chain\'s output', {
  fx <- make_state_chain_fixture()
  chain <- predict_ecec_chain(fx$stages, fx$cf, fx$pf, chunk_size = 23)
  pct <- ecec_state_income_pctiles(state_earnings_of(fx), fx$households, fx$cutpoints)
  expect_gt(mean(pct$income_pctile[!pct$observed] != pct$income_pctile_observed[!pct$observed]), 0.5)
  by_state <- predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 23)
  observed <- fx$cf %>%
    transmute(hh_id, parent_unit_id, employment_observed = as.character(employment_choice_pc)) %>%
    distinct()

  # Before anything is stored: the re-prediction at the observed state is
  # the chain's own output (same features)
  m <- tibble(by_state$marginals)
  obs_m <- observed$employment_observed[match(paste(m$hh_id, m$parent_unit_id),
                                              paste(observed$hh_id, observed$parent_unit_id))]
  at_obs <- ifelse(obs_m == 'none', m$p_enrollment.none, ifelse(obs_m == 'pt', m$p_enrollment.pt, m$p_enrollment.ft))
  expect_lt(max(abs(at_obs - chain$marginals$p_enrollment)), 1e-12)

  # Caregiver-unit rows are outside the chain: appended as 1b does
  cg_m <- tibble(hh_id = 9001, child_id = 3L, parent_unit_id = '1', child_weight = 80,
                 ecec_choice = get_ecec_imputation_specs()$classes$ecec_type,
                 ecec_hours_choice = get_ecec_imputation_specs()$classes$hours_choice,
                 p_enrollment = rep(1 / 13, 13))
  enr <- bind_rows(tibble(chain$marginals), cg_m)
  att <- attach_ecec_state_probabilities(enr, tibble(chain$joint), by_state, observed)
  expect_lt(max(att$max_diff), 1e-12)
  expect_equal(unname(att$n_outside), c(13, 0))

  # Original columns untouched; observed-state column identical to them
  expect_identical(att$enrollment$p_enrollment, enr$p_enrollment)
  expect_identical(att$enrollment_joint$p_joint, chain$joint$p_joint)
  expect_identical(names(att$enrollment)[seq_along(names(enr))], names(enr))
  obs_e <- observed$employment_observed[match(paste(att$enrollment$hh_id, att$enrollment$parent_unit_id),
                                              paste(observed$hh_id, observed$parent_unit_id))]
  obs_j <- observed$employment_observed[match(paste(att$enrollment_joint$hh_id, att$enrollment_joint$parent_unit_id),
                                              paste(observed$hh_id, observed$parent_unit_id))]
  for (s in c('none', 'pt', 'ft')) {
    r <- which(obs_e == s)
    expect_identical(att$enrollment[[paste0('p_enrollment.', s)]][r], att$enrollment$p_enrollment[r])
    rj <- which(obs_j == s)
    expect_identical(att$enrollment_joint[[paste0('p_joint.', s)]][rj], att$enrollment_joint$p_joint[rj])
    # Caregiver rows: the same probabilities in every state
    cg <- which(att$enrollment$hh_id == 9001)
    expect_identical(att$enrollment[[paste0('p_enrollment.', s)]][cg], att$enrollment$p_enrollment[cg])
    # Probabilities sum to 1 per child and per pair in every state
    sums <- att$enrollment %>% group_by(hh_id, child_id) %>%
      summarise(s = sum(.data[[paste0('p_enrollment.', s)]]), .groups = 'drop')
    expect_equal(sums$s, rep(1, nrow(sums)), tolerance = 1e-9)
    sums_j <- att$enrollment_joint %>% group_by(hh_id, parent_unit_id, child_id_1, child_id_2) %>%
      summarise(s = sum(.data[[paste0('p_joint.', s)]]), .groups = 'drop')
    expect_equal(sums_j$s, rep(1, nrow(sums_j)), tolerance = 1e-9)
  }

  # A row order different from the chain's is matched by key
  shuffled <- enr[sample(nrow(enr)), ]
  att2 <- attach_ecec_state_probabilities(shuffled, tibble(chain$joint), by_state, observed)
  back <- match(paste(enr$hh_id, enr$child_id, enr$ecec_choice, enr$ecec_hours_choice),
                paste(att2$enrollment$hh_id, att2$enrollment$child_id, att2$enrollment$ecec_choice,
                      att2$enrollment$ecec_hours_choice))
  expect_identical(att2$enrollment$p_enrollment.ft[back], att$enrollment$p_enrollment.ft)
})



test_that('chain by state: an unobserved state is the chain on a table with both features moved', {
  fx <- make_state_chain_fixture()
  pct <- ecec_state_income_pctiles(state_earnings_of(fx), fx$households, fx$cutpoints)
  by_state <- predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 50)
  no_income <- predict_ecec_chain_by_state(fx$stages, fx$cf, NULL, chunk_size = 50)

  cf_ft <- fx$cf
  cf_ft$employment_choice_pc <- factor('ft', levels = ECEC_EMPLOYMENT_LEVELS)
  at_ft <- pct[pct$state == 'ft', ]
  cf_ft$income_pctile <- at_ft$income_pctile[match(paste(cf_ft$hh_id, cf_ft$parent_unit_id),
                                                   paste(at_ft$hh_id, at_ft$parent_unit_id))]
  direct <- predict_ecec_chain(fx$stages, cf_ft, build_ecec_pairs(cf_ft), chunk_size = 50)
  expect_identical(by_state$marginals$p_enrollment.ft, direct$marginals$p_enrollment)
  expect_identical(by_state$joint$p_joint.ft, direct$joint$p_joint)

  # The income adjustment matters in the unobserved states (the fixture's
  # care depends on income) and the work status matters too
  expect_gt(max(abs(by_state$marginals$p_enrollment.ft - no_income$marginals$p_enrollment.ft)), 0.01)
  po <- by_state$marginals[ecec_choice == 'Parent Only']
  expect_gt(mean(po$p_enrollment.none), mean(po$p_enrollment.ft) + 0.1)

  # Wrong observed state, unknown state
  chain <- predict_ecec_chain(fx$stages, fx$cf, fx$pf)
  wrong <- fx$cf %>%
    transmute(hh_id, parent_unit_id,
              employment_observed = if_else(as.character(employment_choice_pc) == 'ft', 'none', 'ft')) %>%
    distinct()
  expect_error(attach_ecec_state_probabilities(tibble(chain$marginals), tibble(chain$joint), by_state, wrong),
               'differs from the chain')
  expect_error(predict_ecec_chain_by_state(fx$stages, fx$cf, pct, states = c('none', 'half')), 'unknown work state')
})



test_that('income-adjustment diagnostic: equal at the observed state, differs elsewhere', {
  fx <- make_state_chain_fixture(n_pu = 150)
  pct <- ecec_state_income_pctiles(state_earnings_of(fx), fx$households, fx$cutpoints)
  dg <- ecec_state_income_diagnostic(fx$stages, fx$cf, pct)
  expect_equal(nrow(dg), 9 * 13)
  same <- dg[dg$observed_state == dg$state, ]
  expect_equal(same$share_adjusted, same$share_unadjusted, tolerance = 1e-12)
  expect_equal(same$share_pctile_moved, rep(0, nrow(same)))
  other <- dg[dg$observed_state != dg$state, ]
  expect_gt(max(abs(other$share_adjusted - other$share_unadjusted)), 1e-3)
  sums <- dg %>% group_by(observed_state, state) %>% summarise(a = sum(share_adjusted), u = sum(share_unadjusted), .groups = 'drop')
  expect_equal(sums$a, rep(1, 9), tolerance = 1e-9)
  expect_equal(sums$u, rep(1, 9), tolerance = 1e-9)
})



test_that('the rfsrc stage predicts on one core, repeatably, and puts the option back', {
  skip_if_not_installed('randomForestSRC')
  fx <- make_state_chain_fixture(n_pu = 150, c1_family = 'rfsrc')
  old <- options(rf.cores = 2L)
  on.exit(options(old), add = TRUE)
  p1 <- predict_ecec_chain(fx$stages, fx$cf, fx$pf)
  expect_identical(getOption('rf.cores'), 2L)
  p2 <- predict_ecec_chain(fx$stages, fx$cf, fx$pf)
  expect_identical(p1$marginals$p_enrollment, p2$marginals$p_enrollment)
  expect_identical(p1$joint$p_joint, p2$joint$p_joint)
  options(rf.cores = NULL)
  p3 <- predict_ecec_chain(fx$stages, fx$cf, fx$pf)
  expect_null(getOption('rf.cores'))
  expect_identical(p1$marginals$p_enrollment, p3$marginals$p_enrollment)
})



#--- Employment model

make_employment_sample <- function(seed = 21, n = 3000) {

  #----------------------------------------------------------------------------
  # Families with the 13 employment features and a work state drawn from a
  # known model.
  #
  # Params:
  #   - seed (int): random seed
  #   - n (int): families
  #
  # Returns: (list) Z (df), y (1..3), w, hh, group
  #----------------------------------------------------------------------------

  set.seed(seed)
  has_partner <- rbinom(n, 1, 0.7)
  Z <- data.frame(
    pc_male = rbinom(n, 1, 0.15), pc_age = sample(18:50, n, TRUE), pc_educ = sample(c(2, 6, 7, 8, 10, 11), n, TRUE),
    pc_race = sample(1:4, n, TRUE), pc_hispanic = rbinom(n, 1, 0.2), pc_married = has_partner * rbinom(n, 1, 0.8),
    pc_hourly_earnings_pred = exp(rnorm(n, 3, 0.5)), has_partner = has_partner,
    partner_earnings = has_partner * runif(n, 0, 1.2e5), partner_hours = has_partner * sample(c(0, 40, 50), n, TRUE),
    n_under5 = factor(sample(c('1', '2', '3+'), n, TRUE, prob = c(0.6, 0.3, 0.1)), levels = c('1', '2', '3+')),
    youngest_age = sample(0:4, n, TRUE)
  )
  Z$oldest_age <- pmin(4L, Z$youngest_age + sample(0:2, n, TRUE))
  lin <- cbind(0, -0.6 + 0.03 * (Z$pc_hourly_earnings_pred - 20) - 4e-6 * Z$partner_earnings + 0.1 * Z$youngest_age,
               -0.2 + 0.06 * (Z$pc_hourly_earnings_pred - 20) - 8e-6 * Z$partner_earnings + 0.2 * Z$youngest_age +
                 0.5 * Z$pc_male)
  P <- exp(lin) / rowSums(exp(lin))
  y <- apply(P, 1, function(p) sample(1:3, 1, prob = p))
  age_grp <- cut(Z$pc_age, c(-Inf, 25, 35, 45, Inf), right = FALSE, labels = c('u25', '25_35', '35_45', '45plus'))
  list(Z = Z, y = y, w = runif(n, 50, 300), hh = as.character(sample(seq_len(n * 0.9), n, TRUE)),
       group = paste0(ifelse(Z$pc_male == 1, 'M', 'F'), '_', age_grp), P_true = P)
}

emp_ctl <- list(emp_grid = expand.grid(max_depth = c(2, 3), min_child_weight = 5), emp_max_rounds = 150,
                emp_early_stopping = 15, emp_cv_workers = 1, emp_folds = 4)
es <- make_employment_sample()
emp_fit <- fit_inversion_employment(es$Z, es$y, es$w, es$hh, CALIB_INVERSION_EMP_FEATURE_SETS$base, control = emp_ctl)



test_that('employment model: household-grouped folds, out-of-fold scores, CV choice', {
  expect_identical(emp_fit$features, CALIB_INVERSION_EMP_FEATURE_SETS$base)
  expect_equal(length(CALIB_INVERSION_EMP_FEATURE_SETS$base), 13)
  expect_equal(length(CALIB_INVERSION_EMP_FEATURES), 16)
  # Named sets: base has the predicted wage and not the stored one; plus adds three
  expect_identical(CALIB_INVERSION_EMP_FEATURES, CALIB_INVERSION_EMP_FEATURE_SETS$plus)
  expect_true('pc_hourly_earnings_pred' %in% CALIB_INVERSION_EMP_FEATURE_SETS$base)
  expect_false('pc_hourly_earnings' %in% CALIB_INVERSION_EMP_FEATURE_SETS$plus)
  expect_identical(setdiff(CALIB_INVERSION_EMP_FEATURE_SETS$plus, CALIB_INVERSION_EMP_FEATURE_SETS$base),
                   c('region', 'n_members', 'other_income'))
  expect_identical(setdiff(CALIB_INVERSION_EMP_FEATURE_SETS$stored_wage, CALIB_INVERSION_EMP_FEATURE_SETS$base),
                   'pc_hourly_earnings')
  expect_true(all(unlist(CALIB_INVERSION_EMP_FEATURE_SETS) %in% CALIB_INVERSION_EMP_KNOWN_FEATURES))
  # Folds keep a household's families together
  expect_true(all(tapply(emp_fit$fold, es$hh, function(f) length(unique(f))) == 1))
  expect_equal(sort(unique(emp_fit$fold)), 1:4)
  expect_identical(emp_fit$fold, calib_grouped_folds(es$hh, 4, 1))
  # Scores: none = 0, finite
  expect_equal(unname(emp_fit$F[, 1]), rep(0, length(es$y)))
  expect_true(all(is.finite(emp_fit$F)))
  # Chosen settings minimize the CV loss
  b <- which.min(emp_fit$cv$cv_mlogloss)
  expect_equal(emp_fit$params$max_depth, emp_fit$cv$max_depth[b])
  expect_equal(emp_fit$params$n_rounds, emp_fit$cv$n_rounds[b])

  # A fold's scores come from a model that did not see the fold: refit by
  # hand on the other folds
  k <- 2
  train <- which(emp_fit$fold != k); test <- which(emp_fit$fold == k)
  wn <- es$w / mean(es$w)
  RNGkind(RNGkind()[1], RNGkind()[2], RNGkind()[3]); set.seed(1 + k)
  bst <- xgboost::xgb.train(
    params = c(emp_fit$base_params, list(max_depth = emp_fit$params$max_depth,
                                         min_child_weight = emp_fit$params$min_child_weight)),
    data = xgboost::xgb.DMatrix(emp_fit$x[train, ], label = es$y[train] - 1L, weight = wn[train]),
    nrounds = emp_fit$params$n_rounds, verbose = 0
  )
  Fk <- matrix(predict(bst, xgboost::xgb.DMatrix(emp_fit$x[test, ]), outputmargin = TRUE, reshape = TRUE), ncol = 3)
  expect_equal(unname(emp_fit$F[test, ]), Fk - Fk[, 1], tolerance = 1e-6)

  # Held-out scores are less sharp than same-family scores, and informative
  ll_out <- calib_emp_loglik(calib_softmax_rows(emp_fit$F)$P, es$y, es$w)
  ll_in <- calib_emp_loglik(calib_softmax_rows(emp_fit$F_insample)$P, es$y, es$w)
  ll_flat <- calib_emp_loglik(matrix(1 / 3, length(es$y), 3), es$y, es$w)
  expect_gt(ll_in, ll_out)
  expect_gt(ll_out, ll_flat)
})



test_that('scale and group constants: group shares exact to 1e-10, s maximizes the profile likelihood', {
  groups <- sort(unique(es$group))
  sc <- calib_fit_employment_scale(emp_fit$F, es$y, es$w, es$group, groups)
  expect_lt(sc$max_resid, 1e-10)
  # Direct check of the shares
  for (g in groups) {
    r <- es$group == g
    for (k in 1:3) {
      expect_lt(abs(sum(es$w[r] * sc$P[r, k]) / sum(es$w[r]) - sum(es$w[r] * (es$y[r] == k)) / sum(es$w[r])), 1e-10)
    }
  }
  expect_equal(rowSums(sc$P), rep(1, nrow(sc$P)), tolerance = 1e-12)
  # P is the stated model
  gi <- match(es$group, groups)
  expect_equal(unname(sc$P), unname(calib_softmax_rows(sc$s * emp_fit$F + sc$delta[gi, ])$P), tolerance = 1e-12)
  expect_equal(unname(sc$delta[, 'none']), rep(0, length(groups)))
  # s is the maximizer: the likelihood is lower on both sides and at s = 1
  ll_at <- function(s) {
    ec <- calib_solve_employment_constants(s * emp_fit$F, es$y, es$w, es$group, groups)
    calib_emp_loglik(calib_softmax_rows(s * emp_fit$F + ec$delta[gi, ])$P, es$y, es$w)
  }
  expect_equal(sc$loglik, ll_at(sc$s), tolerance = 1e-12)
  expect_gte(sc$loglik, ll_at(sc$s * 1.05))
  expect_gte(sc$loglik, ll_at(sc$s * 0.95))
  expect_gte(sc$loglik, sc$loglik_s1 - 1e-12)
  expect_false(sc$at_bound)

  # Known scale: scores that are half the true log odds give s near 2
  set.seed(4)
  F_true <- log(es$P_true) - log(es$P_true[, 1])
  sc2 <- calib_fit_employment_scale(0.5 * F_true, es$y, rep(1, length(es$y)), rep('all', length(es$y)))
  expect_equal(sc2$s, 2, tolerance = 0.25)
  expect_lt(max(abs(sc2$delta)), 0.25)
})



test_that('scale with group and income-quintile constants: both sets of shares exact, s at the maximum', {
  groups <- sort(unique(es$group))
  set.seed(31)
  # A second classification that matters for the outcome and cuts across the groups
  q <- as.integer(cut(es$Z$partner_earnings + rnorm(length(es$y), 0, 2e4), c(-Inf, 1e4, 4e4, 7e4, 1e5, Inf)))
  expect_equal(sort(unique(q)), 1:5)
  qc <- calib_fit_employment_scale_cells(emp_fit$F, es$y, es$w, es$group, groups, q, 5)
  expect_lt(qc$max_resid, 1e-10)
  for (k in 1:3) {
    for (g in groups) {
      r <- es$group == g
      expect_lt(abs(sum(es$w[r] * qc$P[r, k]) / sum(es$w[r]) - sum(es$w[r] * (es$y[r] == k)) / sum(es$w[r])), 1e-10)
    }
    for (c5 in 1:5) {
      r <- q == c5
      expect_lt(abs(sum(es$w[r] * qc$P[r, k]) / sum(es$w[r]) - sum(es$w[r] * (es$y[r] == k)) / sum(es$w[r])), 1e-10)
    }
  }
  expect_equal(rowSums(qc$P), rep(1, nrow(qc$P)), tolerance = 1e-12)
  # P is the stated model; one reference quintile has zero constants; no shrinkage
  gi <- match(es$group, groups)
  expect_equal(unname(qc$P), unname(calib_softmax_rows(qc$s * emp_fit$F + qc$delta[gi, ] + qc$delta_cell[q, ])$P),
               tolerance = 1e-12)
  expect_equal(sum(qc$cells$reference), 1)
  expect_equal(unname(qc$delta_cell[qc$cells$reference, ]), c(0, 0, 0))
  expect_false(any(qc$cells$thin))
  # s maximizes the profile likelihood (constants re-solved at each s)
  ll_at <- function(s) {
    ec <- calib_solve_employment_cell_constants(s * emp_fit$F, es$y, es$w, es$group, groups, q, 5, min_n = 0, pseudo_n = 0)
    calib_emp_loglik(calib_softmax_rows(s * emp_fit$F + ec$delta[gi, ] + ec$delta_cell[q, ])$P, es$y, es$w)
  }
  expect_equal(qc$loglik, ll_at(qc$s), tolerance = 1e-12)
  expect_gte(qc$loglik, ll_at(qc$s * 1.05))
  expect_gte(qc$loglik, ll_at(qc$s * 0.95))
  expect_false(qc$at_bound)
  # More constants cannot lower the likelihood below the groups-only model's
  sc <- calib_fit_employment_scale(emp_fit$F, es$y, es$w, es$group, groups)
  expect_gte(qc$loglik, sc$loglik - 1e-10)
  # Reproducible
  qc2 <- calib_fit_employment_scale_cells(emp_fit$F, es$y, es$w, es$group, groups, q, 5)
  expect_identical(qc2$P, qc$P)
  expect_identical(qc2$s, qc$s)
  # The calibration table by the cells shows no gap, part time and full time
  tab <- calib_emp_calibration_table(qc$P, es$y, es$w, es$hh, q)
  expect_lt(max(abs(tab$gap), abs(tab$pt_pred - tab$pt_obs), abs(tab$ft_pred - tab$ft_obs)), 1e-10)
})



test_that('bins of predicted employment: groups stay exact, bins match, additive with the groups', {
  groups <- sort(unique(es$group))
  sc <- calib_fit_employment_scale(emp_fit$F, es$y, es$w, es$group, groups)
  pw <- sc$P[, 2] + sc$P[, 3]
  bin <- calib_weighted_bins(pw, es$w, 10)
  expect_equal(sort(unique(as.integer(bin))), 1:10)
  share <- tapply(es$w, bin, sum) / sum(es$w)
  expect_lt(max(abs(share - 0.1)), 0.01)
  expect_true(all(diff(tapply(pw, bin, mean)) > 0))

  bn <- calib_fit_employment_bins(emp_fit$F, sc$s, es$y, es$w, es$group, groups, pw)
  expect_lt(bn$max_resid, 1e-10)
  expect_lt(max(abs(bn$resid_bin)), 1e-8)
  gi <- match(es$group, groups)
  expect_equal(unname(bn$P), unname(calib_softmax_rows(sc$s * emp_fit$F + bn$delta[gi, ] + bn$delta_bin[bn$bin, ])$P),
               tolerance = 1e-12)
  expect_gte(bn$loglik, sc$loglik - 1e-12)

  # Calibration table: within the bins the bins model has no gap
  tab <- calib_emp_calibration_table(bn$P, es$y, es$w, es$hh, bn$bin)
  expect_lt(max(abs(tab$gap)), 1e-8)
  tab0 <- calib_emp_calibration_table(sc$P, es$y, es$w, es$hh, es$group, 'groups')
  expect_lt(max(abs(tab0$gap)), 1e-10)
  expect_lt(max(abs(tab0$pt_pred - tab0$pt_obs)), 1e-10)
  expect_equal(tab0$table[1], 'groups')
  expect_equal(sum(tab0$families), length(es$y))
})



test_that('calibration table: gap, household-clustered standard error', {
  set.seed(2)
  n <- 400
  P <- cbind(0.4, 0.2, 0.4)[rep(1, n), ]
  y <- sample(1:3, n, TRUE, prob = c(0.5, 0.2, 0.3))
  w <- runif(n, 1, 3)
  hh <- as.character(rep(1:200, each = 2))
  tab <- calib_emp_calibration_table(P, y, w, hh, rep('a', n))
  gap <- sum(w * ((y > 1) - 0.6)) / sum(w)
  expect_equal(tab$gap, gap, tolerance = 1e-12)
  D <- as.numeric(rowsum(w * ((y > 1) - 0.6 - gap), hh))
  expect_equal(tab$se, sqrt(200 / 199 * sum(D^2)) / sum(w), tolerance = 1e-12)
  expect_equal(tab$z, tab$gap / tab$se)
  expect_equal(tab$ft_pred, 0.4)
})



test_that('paired log-likelihood difference: household and Nadeau-Bengio standard errors', {
  set.seed(9)
  n <- 300
  hh <- as.character(sample(1:120, n, TRUE))
  w <- runif(n, 1, 4)
  folds <- list(sample(rep_len(1:5, n)), sample(rep_len(1:5, n)))
  a <- matrix(rnorm(2 * n, -1, 0.3), n, 2); b <- matrix(rnorm(2 * n, -1.05, 0.3), n, 2)
  d <- calib_paired_ll_diff(a, b, hh, w, folds)
  D <- as.numeric(rowsum(w * rowMeans(a - b), hh)); W <- as.numeric(rowsum(w, hh))
  delta <- sum(D) / sum(W)
  expect_equal(d$diff, delta, tolerance = 1e-12)
  expect_equal(d$se_household, sqrt(length(D) / (length(D) - 1) * sum((D - delta * W)^2)) / sum(W), tolerance = 1e-12)
  fd <- c(sapply(1:2, function(r) sapply(1:5, function(k) {
    i <- folds[[r]] == k
    sum(w[i] * (a[i, r] - b[i, r])) / sum(w[i])
  })))
  expect_equal(d$se_nb, sqrt((1 / 10 + 1 / 4) * var(fd)), tolerance = 1e-12)
  expect_equal(d$ll_a - d$ll_b, d$diff, tolerance = 1e-12)
  expect_equal(d$n_households, length(unique(hh)))
})



test_that('model check: learners and challengers on the same folds', {
  skip_if_not_installed('ranger')
  skip_if_not_installed('nnet')
  set.seed(6)
  fam <- es
  fam$Z$region <- factor(sample(1:4, nrow(fam$Z), TRUE))
  # A challenger that carries real information, and one that does not
  fam$Z$other_income <- 2e4 * (es$y - 2) + rnorm(nrow(fam$Z), 0, 1e4)
  groups <- sort(unique(es$group))
  sc <- calib_fit_employment_scale(emp_fit$F, es$y, es$w, es$group, groups)
  chk <- calib_employment_model_check(fam, emp_fit, sc, control = emp_ctl, repeats = 2,
                                      challengers = list(region = 'region', other_income = 'other_income'),
                                      retune = TRUE, removals = list(no_wage = 'pc_hourly_earnings_pred'),
                                      more_rounds = 30L)
  expect_equal(chk$learners$learner, c('mlogit', 'ranger'))
  expect_true(all(is.finite(as.matrix(chk$learners[, c('loglik', 'diff_vs_xgboost', 'se_household', 'se_nb')]))))
  expect_equal(chk$learners$loglik - chk$learners$loglik_xgboost, chk$learners$diff_vs_xgboost, tolerance = 1e-10)
  expect_equal(nrow(chk$challengers), 6)
  # Removing a feature the outcome depends on lowers the held-out fit
  gone <- chk$challengers[chk$challengers$challenger == 'no_wage', ]
  expect_equal(gone$change, c('removed', 'removed'))
  expect_true(all(gone$gain < 0))
  expect_false(any(gone$meets_rule))
  expect_equal(chk$more_rounds$n_rounds, 30)
  expect_equal(chk$more_rounds$loglik - chk$more_rounds$loglik_base, chk$more_rounds$gain, tolerance = 1e-10)
  expect_setequal(chk$challengers$settings, c('base settings', 're-tuned'))
  info <- chk$challengers[chk$challengers$challenger == 'other_income', ]
  noise <- chk$challengers[chk$challengers$challenger == 'region', ]
  expect_true(all(info$meets_rule))
  expect_true(all(info$gain > 0.05))
  expect_false(any(noise$meets_rule))
  expect_equal(chk$challengers$meets_rule,
               chk$challengers$gain > 2 * chk$challengers$se_household & chk$challengers$gain > chk$challengers$se_nb)
  # Sharper predictions with the informative challenger: lower uncertainty
  expect_true(all(info$uncertainty < info$uncertainty_base))
  expect_equal(chk$uncertainty_base, sum(es$w * (sc$P[, 2] + sc$P[, 3]) * sc$P[, 1]) / sum(es$w), tolerance = 1e-12)
  # Settings given in advance skip the re-tuning; settings equal to the
  # base's reuse the base-settings fits (identical rows)
  pre <- list(region = emp_fit$params, other_income = emp_fit$params)
  chk2 <- calib_employment_model_check(fam, emp_fit, sc, control = emp_ctl, repeats = 2,
                                       challengers = list(region = 'region', other_income = 'other_income'),
                                       retune = TRUE, retuned_settings = pre)
  expect_equal(length(chk2$cv_retuned), 0)
  b2 <- chk2$challengers[chk2$challengers$settings == 'base settings', ]
  r2 <- chk2$challengers[chk2$challengers$settings == 're-tuned', ]
  expect_equal(r2$gain, b2$gain)
  expect_equal(r2$uncertainty, b2$uncertainty)
  base1 <- chk$challengers[chk$challengers$settings == 'base settings' & chk$challengers$change == 'added', ]
  expect_equal(b2$gain, base1$gain, tolerance = 1e-12)
  # The multinomial logit design: race and education as dummies, no constant columns
  xm <- calib_mlogit_design(emp_fit$x)
  expect_true(all(c('pc_race_2', 'pc_educ_11', 'log_pc_hourly_earnings_pred', 'pc_age_sq') %in% colnames(xm)))
  expect_false(any(c('pc_race', 'pc_educ') %in% colnames(xm)))
})



#--- Features, care targets, inversion on them

test_that('employment features: v1 caregiver and partner definitions, other income, caregiver units', {
  pu <- tibble(
    hh_id = c(1, 2, 3), parent_unit_id = c('1_2', '1', '1_2'), n_parents = c(2L, 1L, 2L),
    n_children_original = c(1L, 2L, 1L), primary_caregiver = c(2L, 1L, 1L),
    age1 = c(40, 30, 50), age2 = c(35, NA, 52), educ1 = c(10, 6, 7), educ2 = c(11, NA, 6),
    married1 = c(1L, 0L, 1L), married2 = c(1L, NA, 1L), race1 = c(1, 2, 1), race2 = c(4, NA, 1),
    hispanic1 = c(0, 1, 0), hispanic2 = c(1, NA, 0), male1 = c(1, 0, 0), male2 = c(0, NA, 1),
    hourly_earnings1 = c(50, 18, 20), hourly_earnings2 = c(30, NA, 25),
    hourly_earnings_pred1 = c(41, 17, 22), hourly_earnings_pred2 = c(28, NA, 26),
    baseline_earnings1 = c(90000, 12000, NA), baseline_earnings2 = c(20000, NA, 40000),
    hours1 = c(45, 20, 0), hours2 = c(15, NA, 40), employment_observed = c('pt', 'pt', 'none')
  ) %>%
    tidyr::expand_grid(employment_choice = c('none', 'pt', 'ft'))
  hh <- tibble(hh_id = c(1, 2, 3), income = c(130000, 9000, 35000))
  z_old <- data.frame(n_under5 = factor(c('1', '2', '1'), levels = c('1', '2', '3+')), youngest_age = c(1, 0, 3),
                      oldest_age = c(1, 4, 3), region = factor(c('1', '2', '3')), n_members = c(3, 3, 5),
                      partner_employment = factor(c('ft', 'no_partner', 'ft')), pc_male = c(0, 0, 0), pc_age = c(35, 30, 50))
  data <- list(c1 = list(units = tibble(hh_id = c(1, 2, 3), parent_unit_id = c('1_2', '1', '1_2')),
                         Z = z_old, caregiver = c(FALSE, FALSE, TRUE)))
  out <- calib_inversion_employment_features(data, pu, hh)$c1$Z
  expect_true(all(CALIB_INVERSION_EMP_KNOWN_FEATURES %in% names(out)))
  # Predicted hourly earnings: the caregiver's (parent 2 in unit 1, parent 1 in unit 2)
  expect_equal(out$pc_hourly_earnings_pred[1:2], c(28, 17))
  # Parent units without the prediction columns: the feature is absent, the others are there
  out_old <- calib_inversion_employment_features(data, pu %>% select(-hourly_earnings_pred1, -hourly_earnings_pred2), hh)$c1$Z
  expect_false('pc_hourly_earnings_pred' %in% names(out_old))
  expect_true(all(CALIB_INVERSION_EMP_FEATURE_SETS$stored_wage %in% names(out_old)))
  # Unit 1: caregiver is parent 2; partner is parent 1
  expect_equal(unlist(out[1, c('pc_male', 'pc_age', 'pc_educ', 'pc_race', 'pc_hispanic', 'pc_married',
                               'pc_hourly_earnings', 'has_partner', 'partner_earnings', 'partner_hours')],
                      use.names = FALSE),
               c(0, 35, 11, 4, 1, 1, 30, 1, 90000, 45))
  # Other income = household income - caregiver's earnings - partner's earnings (may be negative)
  expect_equal(out$other_income[1], 130000 - 20000 - 90000)
  # Single parent: no partner earnings or hours
  expect_equal(unlist(out[2, c('has_partner', 'partner_earnings', 'partner_hours', 'pc_married')], use.names = FALSE),
               c(0, 0, 0, 0))
  expect_equal(out$other_income[2], 9000 - 12000)
  expect_equal(as.character(out$n_under5), c('1', '2', '1'))
  expect_equal(out$oldest_age, c(1, 4, 3))
  expect_false(anyNA(out))
  # A non-caregiver row without features is refused
  pu_bad <- pu; pu_bad$hourly_earnings2[pu_bad$hh_id == 1] <- NA
  expect_error(calib_inversion_employment_features(data, pu_bad, hh), 'lack employment features')
})



sim_v <- sim_calibration_population(seed = 53, n1 = 400, n_m2 = 150, n_m3 = 30, n_m4 = 8)
data_v <- add_outer_extras(sim_v$data)



enrollment_tables_of <- function(data, seed = 8) {

  #----------------------------------------------------------------------------
  # Enrollment tables with per-state columns for the synthetic population:
  # the labels at the observed state, made-up probabilities elsewhere (the
  # labels in every state for caregiver units).
  #
  # Params:
  #   - data (list): inner-loop input with labels
  #   - seed (int): random seed
  #
  # Returns: (list) data (with units ids), enrollment, enrollment_joint, q
  #   (by type, n x K in catalog order)
  #----------------------------------------------------------------------------

  set.seed(seed)
  states <- c('none', 'pt', 'ft')
  cls <- CHILD_CARE_CHOICES
  q <- list()
  for (type in names(data)) {
    d <- data[[type]]
    n <- nrow(d$NI)
    emp_choice <- get_choice_catalog(if (type == 'c1') 1 else 2)$employment_choice
    Q <- matrix(0, n, ncol(d$NI))
    for (e in states) {
      blk <- matrix(rexp(n * ncol(d$labels)), n)
      blk <- blk / rowSums(blk)
      keep <- d$e_obs == e | d$caregiver
      blk[keep, ] <- d$labels[keep, ]
      Q[, emp_choice == e] <- blk
    }
    q[[type]] <- Q
    data[[type]]$units <- if (type == 'c1') {
      tibble(hh_id = d$family_id, parent_unit_id = '1', pseudofamily_id = 1L, child_id.1 = 10L)
    } else {
      tibble(hh_id = d$family_id, parent_unit_id = '1', pseudofamily_id = ave(seq_len(n), d$family_id, FUN = seq_along),
             child_id.1 = 100L + ave(seq_len(n), d$family_id, FUN = seq_along),
             child_id.2 = 200L + ave(seq_len(n), d$family_id, FUN = seq_along))
    }
  }
  emp1 <- get_choice_catalog(1)$employment_choice; emp2 <- get_choice_catalog(2)$employment_choice
  u1 <- data$c1$units; u2 <- data$c2plus$units
  enrollment <- tibble(
    hh_id = rep(u1$hh_id, 13), child_id = rep(u1$child_id.1, 13), parent_unit_id = '1', child_weight = 1,
    ecec_choice = rep(cls$ecec_type, each = nrow(u1)), ecec_hours_choice = rep(cls$hours_choice, each = nrow(u1)),
    p_enrollment = as.vector(data$c1$labels),
    p_enrollment.none = as.vector(q$c1[, emp1 == 'none']), p_enrollment.pt = as.vector(q$c1[, emp1 == 'pt']),
    p_enrollment.ft = as.vector(q$c1[, emp1 == 'ft'])
  )
  # Pair cells: column (c1 - 1) * 13 + c2
  c1 <- rep(seq_len(13), each = 13); c2 <- rep(seq_len(13), times = 13)
  enrollment_joint <- tibble(
    hh_id = rep(u2$hh_id, 169), parent_unit_id = '1', child_id_1 = rep(u2$child_id.1, 169),
    child_id_2 = rep(u2$child_id.2, 169),
    ecec_choice_1 = rep(cls$ecec_type[c1], each = nrow(u2)), ecec_hours_choice_1 = rep(cls$hours_choice[c1], each = nrow(u2)),
    ecec_choice_2 = rep(cls$ecec_type[c2], each = nrow(u2)), ecec_hours_choice_2 = rep(cls$hours_choice[c2], each = nrow(u2)),
    p_joint = as.vector(data$c2plus$labels),
    p_joint.none = as.vector(q$c2plus[, emp2 == 'none']), p_joint.pt = as.vector(q$c2plus[, emp2 == 'pt']),
    p_joint.ft = as.vector(q$c2plus[, emp2 == 'ft'])
  )
  list(data = data, enrollment = enrollment, enrollment_joint = enrollment_joint, q = q)
}

et <- enrollment_tables_of(data_v)



test_that('care targets from the per-state columns: catalog order, observed state = labels', {
  tg <- calib_inversion_care_targets(et$data, et$enrollment, et$enrollment_joint)
  for (type in names(et$data)) {
    expect_identical(dim(tg[[type]]$q), dim(et$data[[type]]$NI))
    expect_equal(tg[[type]]$q, et$q[[type]], tolerance = 1e-15)
  }
  # A shuffled table gives the same targets
  tg2 <- calib_inversion_care_targets(et$data, et$enrollment[sample(nrow(et$enrollment)), ],
                                      et$enrollment_joint[sample(nrow(et$enrollment_joint)), ])
  expect_identical(tg2$c2plus$q, tg$c2plus$q)
  # Tables without the per-state columns, or whose observed-state column
  # is not the chain's output, are refused
  expect_error(calib_inversion_care_targets(et$data, et$enrollment[, 1:7], et$enrollment_joint),
               'processed with --calib-method inversion')
  bad <- et$enrollment
  r <- which(bad$hh_id == et$data$c1$units$hh_id[which(et$data$c1$e_obs == 'pt' & !et$data$c1$caregiver)[1]])
  bad$p_enrollment.pt[r] <- rev(bad$p_enrollment.pt[r])
  expect_error(calib_inversion_care_targets(et$data, bad, et$enrollment_joint), 'differ from the chain')
  bad2 <- et$enrollment_joint; bad2$p_joint.ft[1] <- bad2$p_joint.ft[1] + 0.01
  expect_error(calib_inversion_care_targets(et$data, et$enrollment, bad2), 'do not sum to 1|differ from the chain')
})



test_that('inversion on chain care targets and model employment targets reproduces both to 1e-10', {
  tg <- calib_inversion_care_targets(et$data, et$enrollment, et$enrollment_joint)
  d0 <- apply_budget_term(et$data, budget_term_B(et$data, expected_child_oop(et$data, lapply(tg, `[[`, 'q'))))
  # Employment probabilities: one row per family, spread to the family's rows
  set.seed(12)
  fams <- unique(unlist(lapply(names(d0), function(t) calib_inversion_rows(d0[[t]], t)$family)))
  Pf <- matrix(rexp(3 * length(fams)), ncol = 3, dimnames = list(fams, NULL)); Pf <- Pf / rowSums(Pf)
  for (type in names(tg)) tg[[type]]$p_emp <- unname(Pf[calib_inversion_rows(d0[[type]], type)$family, ])

  for (pt in list(c(2e-4, 0.1, 0.6), c(1e-3, 0.02, 1), c(5e-5, 0.45, 0.15), c(3e-4, 0.07, 0.98))) {
    fit <- invert_calibration_alphas(d0, tg, pt[1], pt[2], pt[3])
    expect_lt(max(fit$exactness), 1e-10)
    pred <- predict_calibration_inversion(fit, d0)
    for (type in names(d0)) {
      d <- d0[[type]]
      free <- !d$caregiver
      emp_choice <- get_choice_catalog(if (type == 'c1') 1 else 2)$employment_choice
      # Care: the per-state targets (non-caregiver rows have no zeros, so no floor)
      expect_lt(max(abs(pred[[type]]$probs$p_care_given_emp[free, ] - tg[[type]]$q[free, ])), 1e-10)
      expect_lt(max(abs(pred[[type]]$probs$p_care_given_emp - fit$types[[type]]$q)), 1e-10)
      expect_lt(max(abs(pred[[type]]$probs$p_emp[free, ] - tg[[type]]$p_emp[free, ])), 1e-10)
      # The employment term is the target log odds: the inclusive values are
      # equal across states at baseline
      expect_equal(unname(pred[[type]]$a_emp[free, ]),
                   unname(log(tg[[type]]$p_emp[free, ]) - log(tg[[type]]$p_emp[free, 1])), tolerance = 1e-9)
      # Caregiver units stay pinned
      cg <- which(d$caregiver)
      expect_equal(unname(pred[[type]]$probs$p_emp[cbind(cg, match(d$e_obs[cg], c('none', 'pt', 'ft')))]),
                   rep(1, length(cg)))
    }
  }
  # 3+ child families: pair rows share the family's employment probabilities
  fit <- invert_calibration_alphas(d0, tg, 3e-4, 0.07, 0.9)
  pe <- predict_calibration_inversion(fit, d0)$c2plus$probs$p_emp
  big <- which(d0$c2plus$m >= 3 & !d0$c2plus$caregiver)
  first <- match(d0$c2plus$family_id[big], d0$c2plus$family_id)
  expect_lt(max(abs(pe[big, ] - pe[first, ])), 1e-12)
})



test_that('family table: one row per non-caregiver family, family weights, ids match the inversion rows', {
  dz <- et$data
  for (type in names(dz)) {
    n <- nrow(dz[[type]]$NI)
    dz[[type]]$Z <- data.frame(pc_age = dz[[type]]$Z$pc_age, pc_male = dz[[type]]$Z$pc_male)
  }
  fam <- calib_inversion_family_table(dz, c('pc_age', 'pc_male'))
  n_fam <- sum(sapply(dz, function(d) length(unique(d$family_id[!d$caregiver]))))
  expect_equal(length(fam$y), n_fam)
  expect_equal(nrow(fam$Z), n_fam)
  expect_false(any(fam$group == 'caregiver'))
  expect_equal(sum(fam$w), sum(sapply(dz, function(d) sum(d$w_emp[!d$caregiver]))), tolerance = 1e-9)
  expect_true(all(fam$family[fam$type == 'c2plus'] %in% calib_inversion_rows(dz$c2plus, 'c2plus')$family))
  expect_equal(anyDuplicated(fam$family), 0)
})



test_that('parameter file: 17 significant digits read back exactly', {
  p <- list(year = 2024, model = 'nested_logit', per_family_preferences = TRUE,
            beta = 1.6581234567890123e-4, rho = 0.038412345678901234, lambda = 0.99999905,
            targets = list(center_participation = -1, employment_cost = -0.15),
            achieved = list(a = -1.0312345678901234), n = 3L, label = 'x')
  f <- tempfile(fileext = '.yaml')
  write_demand_params_full_precision(p, f)
  back <- yaml::read_yaml(f)
  expect_identical(back$beta, p$beta)
  expect_identical(back$rho, p$rho)
  expect_identical(back$lambda, p$lambda)
  expect_identical(back$achieved$a, p$achieved$a)
  expect_identical(back$targets$center_participation, -1)
  expect_true(is.double(back$year))
  expect_identical(back$model, 'nested_logit')
  expect_true(back$per_family_preferences)
  expect_identical(back$n, 3L)
  # The default calibration's writer (15 digits) does not read back exactly
  f2 <- tempfile(fileext = '.yaml')
  yaml::write_yaml(p, f2, precision = 15)
  expect_false(identical(yaml::read_yaml(f2)$beta, p$beta))
})



test_that('summary measures: uncertainty, cost gap, paid care by state', {
  tg <- calib_inversion_care_targets(et$data, et$enrollment, et$enrollment_joint)
  d0 <- apply_budget_term(et$data, budget_term_B(et$data, expected_child_oop(et$data, lapply(tg, `[[`, 'q'))))
  for (type in names(tg)) tg[[type]]$p_emp <- matrix(c(0.4, 0.2, 0.4), nrow(d0[[type]]$NI), 3, byrow = TRUE)
  fit <- invert_calibration_alphas(d0, tg, 2e-4, 0.1, 0.8)
  s <- calib_inversion_summary(predict_calibration_inversion(fit, d0), d0)
  expect_equal(s$uncertainty, 0.6 * 0.4, tolerance = 1e-9)
  expect_equal(s$employment, 0.6, tolerance = 1e-9)
  expect_equal(nrow(s$by_income), 5)
  expect_equal(s$by_income$emp_model, rep(0.6, 5), tolerance = 1e-9)
  # Cost gap of one-child families by hand
  d <- d0$c1; cat1 <- get_choice_catalog(1); free <- !d$caregiver
  gap <- rowSums(tg$c1$q[, cat1$employment_choice == 'ft'] * d$C[, cat1$employment_choice == 'ft']) -
    rowSums(tg$c1$q[, cat1$employment_choice == 'none'] * d$C[, cat1$employment_choice == 'none'])
  expect_equal(s$cost_gap[['c1']], weighted.mean(gap[free], d$w_emp[free]), tolerance = 1e-8)
  expect_equal(nrow(s$paid_care_by_state), 3)
  expect_true(all(s$paid_care_by_state$paid_ft >= 0 & s$paid_care_by_state$paid_ft <= 1))
})



test_that('wage elasticity: budgets at wages +1% raise employment; zero change gives zero', {
  tg <- calib_inversion_care_targets(et$data, et$enrollment, et$enrollment_joint)
  d0 <- apply_budget_term(et$data, budget_term_B(et$data, expected_child_oop(et$data, lapply(tg, `[[`, 'q'))))
  for (type in names(tg)) tg[[type]]$p_emp <- matrix(c(0.4, 0.2, 0.4), nrow(d0[[type]]$NI), 3, byrow = TRUE)
  for (type in names(d0)) {
    cat1 <- get_choice_catalog(if (type == 'c1') 1 else 2)
    bump <- c(none = 0, pt = 150, ft = 400)[cat1$employment_choice]
    d0[[type]]$NI_wage_raw <- d0[[type]]$NI_raw + matrix(bump, nrow(d0[[type]]$NI), length(bump), byrow = TRUE)
    d0[[type]]$Z$pc_male <- rep(c(0, 1), length.out = nrow(d0[[type]]$NI))
  }
  fit <- invert_calibration_alphas(d0, tg, 2e-4, 0.1, 0.8)
  w <- calib_wage_elasticity(fit, d0)
  expect_gt(w[['employment']], 0)
  expect_gt(w[['hours']], 0)
  expect_gt(w[['employment_female']], 0)
  expect_equal(w[['dni_pt']], 150, tolerance = 1e-8)
  expect_equal(w[['dni_ft']], 400, tolerance = 1e-8)
  for (type in names(d0)) d0[[type]]$NI_wage_raw <- d0[[type]]$NI_raw
  w0 <- calib_wage_elasticity(fit, d0)
  expect_equal(unname(w0[c('employment', 'hours')]), c(0, 0), tolerance = 1e-10)
  # The +1% states of the tax shells replace the base states
  pu <- tibble(agi.pt = 1, agi.ft = 2, agi.pt_101 = 3, agi.ft_101 = 4, agi.none = 0, x = 9)
  r <- raise_caregiver_wages(pu)
  expect_equal(c(r$agi.pt, r$agi.ft, r$agi.none, r$x), c(3, 4, 0, 9))
  expect_error(raise_caregiver_wages(tibble(agi.pt = 1)), 'no pt_101 state')
})



#------------------------------------------------------------------------------
# Per-state prediction without repeated work (runtime audit 3): child
# marginals already known are reused, with results identical to predicting
# every row every time
#------------------------------------------------------------------------------

old_ecec_state_income_diagnostic <- function(stages, child_features, income_pctile_by_state,
                                             states = ECEC_EMPLOYMENT_LEVELS) {

  #----------------------------------------------------------------------------
  # ecec_state_income_diagnostic() as it was at 9ca1db5 (every marginal
  # predicted in full, six predictions), verbatim.
  #
  # Params: as ecec_state_income_diagnostic()
  #
  # Returns: (df) as ecec_state_income_diagnostic()
  #----------------------------------------------------------------------------

  specs <- get_ecec_imputation_specs()
  classes <- specs$classes
  obs <- as.character(child_features$employment_choice_pc)
  w <- child_features$child_weight
  rows <- list()
  for (state in states) {
    f_adj <- ecec_features_at_state(child_features, state, income_pctile_by_state)
    f_raw <- ecec_features_at_state(child_features, state, NULL)
    m_adj <- predict_ecec_marginals(stages, f_adj, specs)
    m_raw <- predict_ecec_marginals(stages, f_raw, specs)
    for (o in states) {
      r <- which(obs == o)
      if (length(r) == 0) next
      rows[[length(rows) + 1]] <- tibble(
        observed_state = o, state = state,
        ecec_choice = as.character(classes$ecec_type), ecec_hours_choice = as.character(classes$hours_choice),
        children = sum(w[r]),
        share_adjusted = colSums(w[r] * m_adj[r, , drop = FALSE]) / sum(w[r]),
        share_unadjusted = colSums(w[r] * m_raw[r, , drop = FALSE]) / sum(w[r]),
        mean_pctile_observed = weighted.mean(f_raw$income_pctile[r], w[r]),
        mean_pctile_adjusted = weighted.mean(f_adj$income_pctile[r], w[r]),
        share_pctile_moved = weighted.mean(f_adj$income_pctile[r] != f_raw$income_pctile[r], w[r])
      )
    }
  }
  bind_rows(rows)
}



for (c1_family in c('ranger', 'rfsrc', 'rfsrc with the production families')) {
  test_that(paste0('per-state chain and diagnostic reuse known marginals with identical results (C1 = ',
                   c1_family, ')'), {
    if (c1_family != 'ranger') skip_if_not_installed('randomForestSRC')
    if (c1_family == 'rfsrc with the production families') {
      skip_if_not_installed('xgboost')
      skip_if_not_installed('glmnet')
      # More than one prediction thread, as in a processing run
      withr::local_options(ecec_num_threads = NULL, ecec_predict_threads = 2)
    }
    fx <- make_state_chain_fixture(n_pu = 180, c1_family = sub(' .*', '', c1_family),
                                   production_families = c1_family == 'rfsrc with the production families')
    specs <- get_ecec_imputation_specs()
    pct <- ecec_state_income_pctiles(state_earnings_of(fx), fx$households, fx$cutpoints)
    chain <- predict_ecec_chain(fx$stages, fx$cf, fx$pf, chunk_size = 40)

    # The chain with its marginals handed in is the chain
    again <- predict_ecec_chain(fx$stages, fx$cf, fx$pf, chunk_size = 40, marginal_matrix = chain$marginal_matrix)
    expect_identical(again, chain)
    expect_error(predict_ecec_chain(fx$stages, fx$cf, fx$pf, marginal_matrix = chain$marginal_matrix[-1, ]),
                 'one row per child')

    # Every row predicted at every state (as before) against reuse at the observed state
    full <- predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 40)
    reuse <- predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 40,
                                         observed_marginals = chain$marginal_matrix)
    expect_identical(reuse$marginals, full$marginals)
    expect_identical(reuse$joint, full$joint)
    expect_identical(reuse$marginal_matrices, full$marginal_matrices)
    for (s in ECEC_EMPLOYMENT_LEVELS) {
      f_s <- ecec_features_at_state(fx$cf, s, pct)
      expect_identical(full$marginal_matrices[[s]], predict_ecec_marginals(fx$stages, f_s, specs))
      # Rows at their observed state are the chain's own rows, bit for bit
      r <- which(as.character(fx$cf$employment_choice_pc) == s)
      expect_gt(length(r), 5)
      expect_identical(reuse$marginal_matrices[[s]][r, ], chain$marginal_matrix[r, ])
    }

    # Diagnostic: replaced code, new code predicting the adjusted marginals
    # itself, new code given them
    old <- old_ecec_state_income_diagnostic(fx$stages, fx$cf, pct)
    expect_identical(ecec_state_income_diagnostic(fx$stages, fx$cf, pct), old)
    expect_identical(ecec_state_income_diagnostic(fx$stages, fx$cf, pct,
                                                  adjusted_marginals = reuse$marginal_matrices), old)
  })
}



test_that('known marginals are reused only for rows whose features are all equal', {
  fx <- make_state_chain_fixture(n_pu = 120)
  specs <- get_ecec_imputation_specs()
  known <- predict_ecec_marginals(fx$stages, fx$cf, specs)

  # Nothing known: plain prediction
  expect_identical(predict_ecec_marginals_reusing(fx$stages, fx$cf, specs), known)

  # Some rows changed in one feature each (a different feature per block)
  changed <- fx$cf
  n <- nrow(changed)
  r1 <- seq(1, n, by = 3)
  r2 <- seq(2, n, by = 7)
  changed$income_pctile[r1] <- pmin(changed$income_pctile[r1] + 17L, 99L)
  changed$n_members[r2] <- changed$n_members[r2] + 1L
  direct <- predict_ecec_marginals(fx$stages, changed, specs)
  expect_identical(predict_ecec_marginals_reusing(fx$stages, changed, specs, fx$cf, known), direct)
  expect_gt(max(abs(direct - known)), 1e-6)

  # Wrong values planted in the known matrix survive only where no feature changed
  planted <- known
  planted[] <- -1
  out <- predict_ecec_marginals_reusing(fx$stages, changed, specs, fx$cf, planted)
  moved <- changed$income_pctile != fx$cf$income_pctile | changed$n_members != fx$cf$n_members
  expect_true(all(out[!moved, ] == -1))
  expect_identical(out[moved, ], direct[moved, ])

  # All rows equal: nothing predicted; row counts must agree
  expect_identical(predict_ecec_marginals_reusing(fx$stages, fx$cf, specs, fx$cf, planted), planted)
  expect_error(predict_ecec_marginals_reusing(fx$stages, fx$cf, specs, fx$cf[-1, ], known), 'one row per row')
})



test_that('xgboost threads held for a whole chain prediction: same predictions, boosters left as they were', {
  skip_if_not_installed('xgboost')
  skip_if_not_installed('glmnet')
  skip_if_not_installed('randomForestSRC')
  fx <- make_state_chain_fixture(n_pu = 150, c1_family = 'rfsrc', production_families = TRUE)
  pct <- ecec_state_income_pctiles(state_earnings_of(fx), fx$households, fx$cutpoints)
  # Two seed members in each of A, BR, C2R and the forest-mode booster of B
  boosters <- collect_xgb_boosters(fx$stages)
  expect_length(boosters, 7)
  raw_before <- lapply(boosters, function(b) b$raw)
  saved_before <- lapply(boosters, xgboost::xgb.save.raw)
  nthread_of <- function(b) {
    cfg <- xgboost::xgb.config(b)
    if (is.character(cfg)) cfg <- jsonlite::fromJSON(cfg)
    as.integer(cfg$learner$generic_param$nthread)
  }

  # One thread throughout: no setting is ever changed
  withr::local_options(ecec_num_threads = NULL, ecec_predict_threads = 1)
  chain_1 <- predict_ecec_chain(fx$stages, fx$cf, fx$pf, chunk_size = 40)
  by_state_1 <- predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 40)
  diag_1 <- ecec_state_income_diagnostic(fx$stages, fx$cf, pct)
  expect_length(hold_ecec_xgb_threads(fx$stages)$boosters, 0)

  # Two prediction threads: held once per chain prediction
  withr::local_options(ecec_predict_threads = 2)
  expect_identical(predict_ecec_chain(fx$stages, fx$cf, fx$pf, chunk_size = 40), chain_1)
  expect_identical(predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 40), by_state_1)
  expect_identical(ecec_state_income_diagnostic(fx$stages, fx$cf, pct), diag_1)
  expect_length(.ecec_xgb_held$handles, 0)
  expect_true(all(vapply(boosters, nthread_of, integer(1)) == 1L))

  # While held: every booster is at the prediction threads and is not
  # touched per call; an inner hold takes nothing; release puts all back
  held <- hold_ecec_xgb_threads(fx$stages)
  expect_length(held$boosters, length(boosters))
  expect_true(all(vapply(boosters, ecec_xgb_threads_held, logical(1))))
  expect_true(all(vapply(boosters, nthread_of, integer(1)) == 2L))
  inner <- hold_ecec_xgb_threads(fx$stages)
  expect_length(inner$boosters, 0)
  release_ecec_xgb_threads(inner)
  expect_true(all(vapply(boosters, ecec_xgb_threads_held, logical(1))))
  m_held <- predict_ecec_marginals(fx$stages, fx$cf, get_ecec_imputation_specs())
  release_ecec_xgb_threads(held)
  expect_false(any(vapply(boosters, ecec_xgb_threads_held, logical(1))))
  expect_true(all(vapply(boosters, nthread_of, integer(1)) == 1L))
  expect_identical(m_held, chain_1$marginal_matrix)

  # The stored boosters are unchanged
  expect_identical(lapply(collect_xgb_boosters(fx$stages), function(b) b$raw), raw_before)
  expect_identical(lapply(collect_xgb_boosters(fx$stages), xgboost::xgb.save.raw), saved_before)
})



test_that('forest rows predicted on worker processes equal the in-process prediction', {
  skip_if_not_installed('randomForestSRC')
  fx <- make_state_chain_fixture(n_pu = 200, c1_family = 'rfsrc')
  specs <- get_ecec_imputation_specs()
  pct <- ecec_state_income_pctiles(state_earnings_of(fx), fx$households, fx$cutpoints)
  seed_before <- get0('.Random.seed', envir = globalenv())

  # In this process (no option): as before
  withr::local_options(ecec_num_threads = NULL, ecec_rfsrc_workers = NULL, ecec_rfsrc_min_rows = NULL)
  expect_identical(rfsrc_predict_workers(), 1L)
  one <- predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 40)
  m_one <- predict_ecec_marginals(fx$stages, fx$cf, specs)

  # Two workers, every call large enough to be split
  withr::local_options(ecec_rfsrc_workers = 2, ecec_rfsrc_min_rows = 10)
  on.exit(stop_rfsrc_cluster(), add = TRUE)
  expect_identical(rfsrc_predict_workers(), 2L)
  m_two <- predict_ecec_marginals(fx$stages, fx$cf, specs)
  skip_if(isTRUE(.rfsrc_pool$failed), 'worker processes cannot be started here')
  expect_false(is.null(.rfsrc_pool$cl))
  expect_identical(m_two, m_one)
  expect_identical(predict_ecec_chain_by_state(fx$stages, fx$cf, pct, chunk_size = 40), one)

  # The forest itself, rows in order, with a block boundary inside a family
  nd <- fx$cf
  nd$ecec_type <- factor(specs$hours_types[1], levels = specs$hours_types)
  x <- nd[, fx$stages$C1$features, drop = FALSE] %>%
    mutate(across(all_of(fx$stages$C1$fit$char_features), factor))
  x <- data.frame(x, check.names = FALSE)
  old_opt <- options(rf.cores = 1L)
  direct <- predict(fx$stages$C1$fit$model, newdata = x)$predicted
  options(old_opt)
  # Starting workers and predicting on them leaves R's random number stream
  # alone (an in-process forest prediction draws from it)
  stop_rfsrc_cluster()
  set.seed(99)
  seed_mid <- get('.Random.seed', envir = globalenv())
  expect_identical(unname(predict_rfsrc_rows(fx$stages$C1$fit$model, x)), unname(direct))
  expect_false(is.null(.rfsrc_pool$cl))
  expect_identical(get('.Random.seed', envir = globalenv()), seed_mid)
  expect_identical(unname(predict_rfsrc_rows(fx$stages$C1$fit$model, x[1:7, ])),
                   unname(direct[1:7, , drop = FALSE]))

  # ecec_num_threads = 1 (the harness inside forked workers): never workers
  withr::local_options(ecec_num_threads = 1)
  expect_identical(rfsrc_predict_workers(), 1L)
  stop_rfsrc_cluster()
  expect_null(.rfsrc_pool$cl)
})
