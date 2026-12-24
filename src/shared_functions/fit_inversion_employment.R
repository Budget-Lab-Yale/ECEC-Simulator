#------------------------------------------------------------------------------
# fit_inversion_employment.R
#
# Employment probabilities of the inversion calibration (--calib-method
# inversion). Fit ONCE, before the search for (beta, rho, lambda), with no
# money term:
#
#   1. A three-class model (none / pt / ft) of the caregiver's observed work
#      state on CALIB_INVERSION_EMP_FEATURES, one row per real non-caregiver
#      family, family weights. Boosted trees (xgboost multi:softprob); depth,
#      min_child_weight and rounds by household-grouped K-fold CV, as the
#      default calibration's employment step.
#   2. Each family's scores F_f(e) are OUT-OF-FOLD: predicted by the model
#      fit on the other folds (same household-grouped folds), normalized so
#      F_f(none) = 0.
#   3. On those held-out scores, weighted maximum likelihood of
#        P_f(e) = exp(s F_f(e) + delta_{g(f),e}) / sum_e' exp(...)
#      over one scale s and a part-time and a full-time constant per
#      employment-targeting group. For given s the likelihood equations of
#      the constants are exactly "model share = observed share" in every
#      group, so s is profiled: the constants are solved exactly for each s
#      (calib_solve_employment_constants()) and s maximizes the profile
#      likelihood.
#   4. Constants by income quintile (family income after taxes if the
#      caregiver does not work), additive with the group constants and
#      estimated jointly with them and with s
#      (calib_fit_employment_scale_cells()): shares exact by group AND by
#      quintile. (Constants for 10 bins of the predicted probability of
#      working, calib_fit_employment_bins(), were tried in the first builds
#      and dropped Dec 23, 2026; the function remains, unused.)
#
# Also here: the model check (other learners on the same folds, and feature
# challengers for any of region, household size and other household income
# that the feature list leaves out: none with the default list; calibration
# tables).
#
# Called from: run_calibration_inversion()
#------------------------------------------------------------------------------



# Named feature sets (--calib-emp-features <name>). Caregiver and partner
# features as v1's extract_pc_features(); children features as
# CALIB_EMP_FEATURES.
#   plus (the default, 16 features; adopted Dec 23, 2026): base + region,
#     household size, other household income
#   base (13): the caregiver's hourly earnings enter as the wage model's
#     noiseless prediction (pc_hourly_earnings_pred, 1b's
#     hourly_earnings_pred1/2), available for workers and non-workers alike
#   stored_wage (13): the first build's list, with hourly earnings as stored
#     (reported for workers, imputed for non-workers). Kept to reproduce
#     that build only: the stored value reveals who works
CALIB_INVERSION_EMP_FEATURE_SETS <- local({
  base <- c('pc_male', 'pc_age', 'pc_educ', 'pc_race', 'pc_hispanic', 'pc_married',
            'pc_hourly_earnings_pred', 'has_partner', 'partner_earnings', 'partner_hours',
            'n_under5', 'youngest_age', 'oldest_age')
  list(base = base,
       plus = c(base, 'region', 'n_members', 'other_income'),
       stored_wage = sub('^pc_hourly_earnings_pred$', 'pc_hourly_earnings', base))
})
CALIB_INVERSION_EMP_FEATURES <- CALIB_INVERSION_EMP_FEATURE_SETS$plus

# Every feature the employment model can be given
CALIB_INVERSION_EMP_KNOWN_FEATURES <- c(CALIB_INVERSION_EMP_FEATURE_SETS$plus, 'pc_hourly_earnings',
                                        'partner_employment')

# Feature challengers of the model check (not used by the calibration)
CALIB_INVERSION_EMP_CHALLENGERS <- list(
  region       = 'region',
  n_members    = 'n_members',
  other_income = 'other_income',
  all_three    = c('region', 'n_members', 'other_income')
)



calib_inversion_employment_features <- function(data, parent_units, households) {

  #----------------------------------------------------------------------------
  # Replaces each type's employment feature frame Z by the inversion
  # calibration's: every feature of CALIB_INVERSION_EMP_KNOWN_FEATURES
  # (pc_hourly_earnings_pred only when the parent units carry
  # hourly_earnings_pred1/2, i.e. were processed with the switch after the
  # noiseless wage prediction was added).
  #
  # other_income = household income (households$income, ACS
  # HHINCOME) - the caregiver's observed annual earnings - the partner's
  # annual earnings (0 without a partner; missing earnings count as 0). It
  # is not floored: negative values (business losses, or household income
  # below the couple's earnings because of other members' losses) stay as
  # they are, as trees only use their order.
  #
  # Params:
  #   - data (list): build_calibration_inner_data() output
  #   - parent_units (df): ACS parent units, one row per unit and work state
  #       (employment_choice, employment_observed, parent 1/2 columns)
  #   - households (df): hh_id, income
  #
  # Returns: (list) data with Z replaced (caregiver units, which the
  #   employment model does not use, get a complete row's values)
  #----------------------------------------------------------------------------

  pu <- tibble(parent_units) %>%
    filter(employment_choice == employment_observed) %>%
    extract_pc_features() %>%
    mutate(pc_earnings_observed = coalesce(if_else(primary_caregiver == 1, baseline_earnings1, baseline_earnings2), 0),
           pc_hourly_earnings_pred = if (all(c('hourly_earnings_pred1', 'hourly_earnings_pred2') %in% names(.))) {
             if_else(primary_caregiver == 1, hourly_earnings_pred1, hourly_earnings_pred2)
           } else {
             NULL
           }) %>%
    left_join(tibble(households) %>% select(hh_id, income), by = 'hh_id') %>%
    mutate(other_income = income - pc_earnings_observed - partner_earnings)
  if (anyDuplicated(pu[, c('hh_id', 'parent_unit_id')]) > 0) {
    stop('calib_inversion_employment_features: more than one observed-state row for a parent unit.')
  }
  from_pu <- intersect(c('pc_male', 'pc_age', 'pc_educ', 'pc_race', 'pc_hispanic', 'pc_married', 'pc_hourly_earnings',
                         'pc_hourly_earnings_pred', 'has_partner', 'partner_earnings', 'partner_hours', 'other_income'),
                       names(pu))
  from_z <- c('n_under5', 'youngest_age', 'oldest_age', 'region', 'n_members', 'partner_employment')

  for (type in names(data)) {
    d <- data[[type]]
    idx <- match(paste(d$units$hh_id, d$units$parent_unit_id), paste(pu$hh_id, pu$parent_unit_id))
    if (anyNA(idx)) stop('calib_inversion_employment_features: ', sum(is.na(idx)), ' ', type, ' rows have no parent unit.')
    missing_z <- setdiff(from_z, names(d$Z))
    if (length(missing_z) > 0) {
      stop('calib_inversion_employment_features: ', type, '$Z lacks ', paste(missing_z, collapse = ', '), '.')
    }
    Z <- cbind(as.data.frame(pu[idx, from_pu]), as.data.frame(d$Z)[, from_z, drop = FALSE])
    Z$pc_married <- coalesce(as.integer(Z$pc_married), 0L)
    bad <- !complete.cases(Z)
    if (any(bad & !d$caregiver)) {
      stop('calib_inversion_employment_features: ', sum(bad & !d$caregiver), ' ', type,
           ' non-caregiver rows lack employment features (e.g. hh_id ', d$units$hh_id[which(bad & !d$caregiver)[1]], ').')
    }
    if (any(bad)) Z[bad, ] <- Z[which(!bad)[1], ]
    rownames(Z) <- NULL
    d$Z <- Z
    data[[type]] <- d
  }
  data
}



calib_inversion_family_table <- function(data, features) {

  #----------------------------------------------------------------------------
  # One row per real non-caregiver family: what the employment model is fit
  # on, and where each family's rows sit in the inner-loop data.
  #
  # Params:
  #   - data (list): inner-loop data (Z = the employment features)
  #   - features (chr vec): columns of Z to keep
  #
  # Returns: (list) Z (df, families x features), y (int: 1 none, 2 pt, 3 ft),
  #   w (family weight W_f, the sum of the family's rows' w_emp: the weights
  #   of compute_base_employment_rates()), group, hh, type, family (id as
  #   calib_inversion_rows() builds it)
  #----------------------------------------------------------------------------

  prep <- calib_prepare_inner_data(data, calib_inner_control(list(emp_features = features)),
                                   require_labels = FALSE, build_care_design = FALSE)
  fam <- calib_family_rows(prep)
  type <- rep(names(fam), vapply(fam, function(f) length(f$row), integer(1)))
  list(
    Z      = do.call(rbind, lapply(names(prep$types), function(nm) {
      prep$types[[nm]]$Z[fam[[nm]]$row, features, drop = FALSE]
    })),
    y      = unlist(lapply(fam, `[[`, 'e_obs'), use.names = FALSE),
    w      = unlist(lapply(fam, `[[`, 'W'), use.names = FALSE),
    group  = unlist(lapply(fam, `[[`, 'group'), use.names = FALSE),
    hh     = unlist(lapply(fam, `[[`, 'hh'), use.names = FALSE),
    type   = type,
    family = unlist(lapply(names(fam), function(nm) prep$types[[nm]]$fam[fam[[nm]]$row]), use.names = FALSE)
  )
}



calib_grouped_folds <- function(hh, n_folds, seed) {

  #----------------------------------------------------------------------------
  # Household-grouped folds, drawn as calib_fit_employment() draws them.
  #
  # Params:
  #   - hh (chr vec): household id per row
  #   - n_folds (int): folds
  #   - seed (int): RNG seed
  #
  # Returns: (int vec) fold of each row
  #----------------------------------------------------------------------------

  ug <- unique(hh)
  n_cv <- min(n_folds, length(ug))
  set.seed(seed)
  fold_of_group <- sample(rep_len(seq_len(n_cv), length(ug)))
  fold_of_group[match(hh, ug)]
}



calib_emp_oof_task <- function(task, a) {

  #----------------------------------------------------------------------------
  # One out-of-fold fit of a three-class learner (self-contained, so it can
  # run in a worker process): train on the rows outside the fold, return the
  # held-out rows' class probabilities.
  #
  # Params:
  #   - task (list): learner ('xgboost', 'mlogit', 'ranger'), x (design
  #       matrix name in a$x), fold_id (name in a$folds), k (fold), params
  #       (xgboost: max_depth, min_child_weight, n_rounds)
  #   - a (list): x (named list of design matrices), y (1-based class), w
  #       (normalized weights), folds (named list of fold vectors),
  #       base_params (xgboost), seed (int), rng_kind, threads (int; ranger)
  #
  # Returns: (list) rows (int: held-out rows), p (rows x 3 probabilities),
  #   margin (rows x 3 xgboost margins, none = 0; NULL for other learners)
  #----------------------------------------------------------------------------

  x <- a$x[[task$x]]
  fold <- a$folds[[task$fold_id]]
  test <- which(fold == task$k)
  train <- which(fold != task$k)
  if (!is.null(a$rng_kind)) RNGkind(a$rng_kind[1], a$rng_kind[2], a$rng_kind[3])
  set.seed(a$seed + task$k)

  if (task$learner == 'xgboost') {
    params <- c(a$base_params, list(max_depth = task$params$max_depth,
                                    min_child_weight = task$params$min_child_weight))
    dtrain <- xgboost::xgb.DMatrix(x[train, , drop = FALSE], label = a$y[train] - 1L, weight = a$w[train])
    bst <- xgboost::xgb.train(params = params, data = dtrain, nrounds = task$params$n_rounds, verbose = 0)
    F <- predict(bst, xgboost::xgb.DMatrix(x[test, , drop = FALSE]), outputmargin = TRUE, reshape = TRUE)
    F <- matrix(F, ncol = 3)
    F <- F - F[, 1]
    p <- exp(F - apply(F, 1, max)); p <- p / rowSums(p)
    return(list(rows = test, p = p, margin = F))
  }
  if (task$learner == 'mlogit') {
    df <- data.frame(y = factor(a$y, levels = 1:3), x, check.names = FALSE)
    names(df) <- make.names(names(df))
    fit <- nnet::multinom(y ~ ., data = df[train, ], weights = a$w[train], trace = FALSE, maxit = 500)
    p <- predict(fit, newdata = df[test, ], type = 'probs')
    return(list(rows = test, p = matrix(p, ncol = 3), margin = NULL))
  }
  if (task$learner == 'ranger') {
    df <- data.frame(y = factor(a$y, levels = 1:3), x, check.names = FALSE)
    names(df) <- make.names(names(df))
    fit <- ranger::ranger(y ~ ., data = df[train, ], probability = TRUE, num.trees = 500,
                          case.weights = a$w[train], seed = a$seed + task$k, num.threads = a$threads)
    p <- predict(fit, data = df[test, ], num.threads = a$threads)$predictions
    return(list(rows = test, p = matrix(p, ncol = 3), margin = NULL))
  }
  stop('calib_emp_oof_task: unknown learner ', task$learner)
}



calib_emp_cv_task <- function(task, a) {

  #----------------------------------------------------------------------------
  # One grid point of the household-grouped CV for one of several designs
  # (self-contained for worker processes: the CV function travels in `a`).
  #
  # Params:
  #   - task (list): x (name of the design in a$x), g (int: grid row)
  #   - a (list): calib_emp_cv_point() arguments with x a named list of
  #       designs, plus cv_point (calib_emp_cv_point)
  #
  # Returns: (df) calib_emp_cv_point() output
  #----------------------------------------------------------------------------

  a$x <- a$x[[task$x]]
  a$cv_point(task$g, a)
}



calib_run_emp_tasks <- function(tasks, a, workers, fn = calib_emp_oof_task) {

  #----------------------------------------------------------------------------
  # Runs employment-model tasks, in `workers` R worker processes when more
  # than one (each task seeds itself: same results as in turn). Not forked:
  # xgboost's OpenMP runtime deadlocks in forked children.
  #
  # Params:
  #   - tasks (list): task definitions
  #   - a (list): shared arguments
  #   - workers (int): worker processes
  #   - fn (function): function(task, a)
  #
  # Returns: (list) results, in task order
  #----------------------------------------------------------------------------

  workers <- max(1L, min(as.integer(workers), length(tasks)))
  if (workers > 1) {
    cl <- parallel::makePSOCKcluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    return(parallel::clusterApplyLB(cl, tasks, fn, a))
  }
  lapply(tasks, fn, a)
}



calib_assemble_oof <- function(results, n, what = 'p') {

  #----------------------------------------------------------------------------
  # Stacks the folds' held-out predictions into one n x 3 matrix.
  #
  # Params:
  #   - results (list): calib_emp_oof_task() outputs of one repeat's folds
  #   - n (int): rows
  #   - what (chr): 'p' or 'margin'
  #
  # Returns: (dbl matrix) n x 3
  #----------------------------------------------------------------------------

  out <- matrix(NA_real_, n, 3, dimnames = list(NULL, c('none', 'pt', 'ft')))
  for (r in results) out[r$rows, ] <- r[[what]]
  if (anyNA(out)) stop('calib_assemble_oof: some rows have no held-out prediction.')
  out
}



fit_inversion_employment <- function(Z, y, w, hh, features = CALIB_INVERSION_EMP_FEATURES,
                                     control = list()) {

  #----------------------------------------------------------------------------
  # Steps 1 and 2 of the file header: CV choice of the booster's settings
  # and out-of-fold scores.
  #
  # Params:
  #   - Z (df): family features
  #   - y (int vec): observed state (1 none, 2 pt, 3 ft)
  #   - w (dbl vec): family weights
  #   - hh (chr vec): household id (fold grouping)
  #   - features (chr vec): columns of Z used
  #   - control (list): calib_inner_control() settings (emp_grid, emp_eta,
  #       emp_subsample, emp_colsample, emp_reg_lambda, emp_folds,
  #       emp_max_rounds, emp_early_stopping, emp_cv_workers, seed, nthread)
  #
  # Returns: (list) F (n x 3 out-of-fold scores, none = 0), F_insample (n x
  #   3 scores of the model fit on all rows), fold (int vec), cv (df: grid
  #   results), params (max_depth, min_child_weight, n_rounds), design,
  #   base_params, x (design matrix), features
  #----------------------------------------------------------------------------

  control <- calib_inner_control(control)
  bd <- calib_build_design(Z, features)
  x <- bd$x
  n <- nrow(x)
  wn <- w / mean(w)
  fold <- calib_grouped_folds(hh, control$emp_folds, control$seed)
  n_cv <- max(fold)
  cv_folds <- lapply(seq_len(n_cv), function(k) which(fold == k))

  base_params <- list(objective = 'multi:softprob', num_class = 3, eval_metric = 'mlogloss',
                      eta = control$emp_eta, subsample = control$emp_subsample,
                      colsample_bytree = control$emp_colsample, lambda = control$emp_reg_lambda,
                      nthread = control$nthread)
  grid <- control$emp_grid
  cv_args <- list(x = x, y = y, w = wn, offset = matrix(0, n, 3), folds = cv_folds,
                  base_params = base_params, grid = grid, seed = control$seed, rng_kind = RNGkind(),
                  max_rounds = control$emp_max_rounds, early_stopping = control$emp_early_stopping)
  cv_res <- do.call(rbind, calib_run_emp_tasks(as.list(seq_len(nrow(grid))), cv_args,
                                               control$emp_cv_workers, calib_emp_cv_point))
  b <- which.min(cv_res$cv_mlogloss)
  params <- list(max_depth = cv_res$max_depth[b], min_child_weight = cv_res$min_child_weight[b],
                 n_rounds = cv_res$n_rounds[b])

  # Out-of-fold scores at the chosen settings
  a <- list(x = list(base = x), y = y, w = wn, folds = list(f1 = fold), base_params = base_params,
            seed = control$seed, rng_kind = RNGkind(), threads = 1L)
  tasks <- lapply(seq_len(n_cv), function(k) list(learner = 'xgboost', x = 'base', fold_id = 'f1', k = k,
                                                  params = params))
  F <- calib_assemble_oof(calib_run_emp_tasks(tasks, a, control$emp_cv_workers), n, 'margin')

  # The model on all rows (how much sharper the same-family scores are)
  set.seed(control$seed)
  bst <- xgboost::xgb.train(
    params = c(base_params, list(max_depth = params$max_depth, min_child_weight = params$min_child_weight)),
    data = xgboost::xgb.DMatrix(x, label = y - 1L, weight = wn), nrounds = params$n_rounds, verbose = 0
  )
  F_in <- matrix(predict(bst, xgboost::xgb.DMatrix(x), outputmargin = TRUE, reshape = TRUE), ncol = 3)
  F_in <- F_in - F_in[, 1]
  colnames(F_in) <- c('none', 'pt', 'ft')

  list(F = F, F_insample = F_in, fold = fold, cv = cv_res, params = params, design = bd$design,
       base_params = base_params, x = x, features = features)
}



calib_emp_loglik <- function(P, y, w) {

  #----------------------------------------------------------------------------
  # Weighted mean log probability of the observed state.
  #
  # Params:
  #   - P (dbl matrix): n x 3 probabilities
  #   - y (int vec): observed state (1..3)
  #   - w (dbl vec): weights
  #
  # Returns: (dbl) sum w log P_obs / sum w (probabilities floored at 1e-300)
  #----------------------------------------------------------------------------

  sum(w * log(pmax(P[cbind(seq_along(y), y)], 1e-300))) / sum(w)
}



calib_fit_employment_scale <- function(F, y, w, group, groups = sort(unique(group)),
                                       s_range = c(0.02, 5), tol = 1e-12, share_tol = 1e-10) {

  #----------------------------------------------------------------------------
  # Step 3 of the file header: the scale s on the scores and the group
  # constants, by weighted maximum likelihood (s profiled, constants exact).
  #
  # Params:
  #   - F (dbl matrix): n x 3 scores, none = 0
  #   - y (int vec): observed state (1..3)
  #   - w (dbl vec): family weights
  #   - group (chr vec): targeting group of each family
  #   - groups (chr vec): groups (row names of delta)
  #   - s_range (num vec): search interval of s
  #   - tol (dbl): tolerance of the constants' solver
  #   - share_tol (dbl): largest allowed gap between model and observed
  #       group shares
  #
  # Returns: (list) s, delta (groups x 3; none = 0), P (n x 3), resid (groups
  #   x 3: model minus observed share), max_resid, loglik (at s), loglik_s1
  #   (s = 1 with its own exact constants), loglik_raw (softmax of F, no
  #   constants), at_bound (lgl: s at an end of s_range), profile (df: s,
  #   loglik on a grid)
  #----------------------------------------------------------------------------

  at <- function(s) {
    ec <- calib_solve_employment_constants(s * F, y, w, group, groups, tol)
    gi <- match(group, groups)
    P <- calib_softmax_rows(s * F + ec$delta[gi, , drop = FALSE])$P
    list(ec = ec, P = P, ll = calib_emp_loglik(P, y, w))
  }
  opt <- optimize(function(s) at(s)$ll, s_range, maximum = TRUE, tol = 1e-8)
  s <- opt$maximum
  best <- at(s)
  max_resid <- max(abs(best$ec$resid))
  if (!is.finite(max_resid) || max_resid > share_tol) {
    stop('calib_fit_employment_scale: group employment shares are off by ', signif(max_resid, 3),
         ' (tolerance ', share_tol, '). Check for targeting groups in which a work state is never observed.')
  }
  grid <- sort(unique(c(seq(0.5, 1.5, by = 0.1), 1, s)))
  grid <- grid[grid >= s_range[1] & grid <= s_range[2]]
  colnames(best$P) <- c('none', 'pt', 'ft')
  list(s = s, delta = best$ec$delta, P = best$P, resid = best$ec$resid, max_resid = max_resid,
       loglik = best$ll, loglik_s1 = at(1)$ll, loglik_raw = calib_emp_loglik(calib_softmax_rows(F)$P, y, w),
       at_bound = min(abs(s - s_range)) < 1e-4 * diff(s_range),
       profile = data.frame(s = grid, loglik = vapply(grid, function(v) at(v)$ll, numeric(1))))
}



calib_fit_employment_scale_cells <- function(F, y, w, group, groups = sort(unique(group)), cell, n_cells,
                                             s_range = c(0.02, 5), tol = 1e-12, share_tol = 1e-10) {

  #----------------------------------------------------------------------------
  # The scale s on the scores together with constants that are additive in
  # the targeting group and in a second classification of families (cells;
  # the inversion calibration uses income quintiles):
  #   P_f(e) = exp(s F_f(e) + delta_{g(f),e} + gamma_{k(f),e}) / sum_e' exp(...)
  # by weighted maximum likelihood. For given s the likelihood equations of
  # the constants are "model share = observed share" in every group AND in
  # every cell, part time and full time (solved exactly by
  # calib_solve_employment_cell_constants(), no shrinkage; one cell per
  # connected set is the reference, gamma = 0, its equations being implied
  # by the others). s is profiled as in calib_fit_employment_scale().
  #
  # Params:
  #   - F (dbl matrix): n x 3 scores, none = 0
  #   - y (int vec): observed state (1..3)
  #   - w (dbl vec): family weights
  #   - group (chr vec): targeting group of each family
  #   - groups (chr vec): groups (row names of delta)
  #   - cell (int vec): cell of each family, in 1..n_cells
  #   - n_cells (int): number of cells
  #   - s_range (num vec): search interval of s
  #   - tol (dbl): tolerance of the constants' solver
  #   - share_tol (dbl): largest allowed gap between model and observed
  #       shares, groups and cells
  #
  # Returns: (list) s, delta (groups x 3), delta_cell (n_cells x 3), P (n x
  #   3), resid (groups x 3), resid_cell (n_cells x 3; model minus observed
  #   share), max_resid (groups and cells), loglik, loglik_s1 (s = 1 with its
  #   own exact constants), at_bound, cells (df: sizes, reference)
  #----------------------------------------------------------------------------

  cell <- as.integer(cell)
  gi <- match(group, groups)
  at <- function(s) {
    ec <- calib_solve_employment_cell_constants(s * F, y, w, group, groups, cell, n_cells,
                                                min_n = 0, pseudo_n = 0, tol = tol)
    P <- calib_softmax_rows(s * F + ec$delta[gi, , drop = FALSE] + ec$delta_cell[cell, , drop = FALSE])$P
    list(ec = ec, P = P, ll = calib_emp_loglik(P, y, w))
  }
  opt <- optimize(function(s) at(s)$ll, s_range, maximum = TRUE, tol = 1e-8)
  s <- opt$maximum
  best <- at(s)
  max_resid <- max(abs(best$ec$resid), abs(best$ec$resid_cell))
  if (!is.finite(max_resid) || max_resid > share_tol || any(best$ec$cells$thin)) {
    stop('calib_fit_employment_scale_cells: employment shares by group or cell are off by ', signif(max_resid, 3),
         ' (tolerance ', share_tol, '). Check for groups or cells in which a work state is never observed.')
  }
  colnames(best$P) <- c('none', 'pt', 'ft')
  list(s = s, delta = best$ec$delta, delta_cell = best$ec$delta_cell, P = best$P, resid = best$ec$resid,
       resid_cell = best$ec$resid_cell, max_resid = max_resid, loglik = best$ll, loglik_s1 = at(1)$ll,
       at_bound = min(abs(s - s_range)) < 1e-4 * diff(s_range), cells = best$ec$cells)
}



calib_weighted_bins <- function(v, w, n_bins = 10) {

  #----------------------------------------------------------------------------
  # Bins of equal weight on a score (deciles by default); ties share a bin.
  #
  # Params:
  #   - v (dbl vec): score
  #   - w (dbl vec): weights
  #   - n_bins (int): bins
  #
  # Returns: (int vec) bin 1..n_bins (lowest scores = 1); attribute 'breaks'
  #----------------------------------------------------------------------------

  o <- order(v)
  cw <- cumsum(w[o]) / sum(w)
  breaks <- vapply(seq_len(n_bins - 1) / n_bins, function(q) v[o][which(cw >= q)[1]], numeric(1))
  structure(findInterval(v, breaks, left.open = TRUE) + 1L, breaks = breaks)
}



calib_fit_employment_bins <- function(F, s, y, w, group, groups, P_work, n_bins = 10,
                                      min_n = 30, pseudo_n = 10, tol = 1e-12) {

  #----------------------------------------------------------------------------
  # Step 4 of the file header (reserve option): part-time and full-time
  # constants for n_bins bins of the predicted probability of working,
  # additive with the group constants; s is held at its estimate. Group
  # shares stay exact; bin shares are exact too except in the reference bin
  # of calib_solve_employment_cell_constants() when a thin bin is shrunk.
  #
  # Params:
  #   - F (dbl matrix): n x 3 scores, none = 0
  #   - s (dbl): scale
  #   - y, w, group, groups: as calib_fit_employment_scale()
  #   - P_work (dbl vec): predicted probability of working that defines the
  #       bins (after the scale and group constants)
  #   - n_bins (int): bins
  #   - min_n (int), pseudo_n (dbl): shrinkage rule for thin bins
  #   - tol (dbl): solver tolerance
  #
  # Returns: (list) bin (int vec), breaks, delta (groups x 3), delta_bin
  #   (n_bins x 3), P (n x 3), resid (groups x 3), max_resid (groups),
  #   resid_bin, loglik
  #----------------------------------------------------------------------------

  bin <- calib_weighted_bins(P_work, w, n_bins)
  ec <- calib_solve_employment_cell_constants(s * F, y, w, group, groups, as.integer(bin), n_bins,
                                              min_n, pseudo_n, tol)
  gi <- match(group, groups)
  P <- calib_softmax_rows(s * F + ec$delta[gi, , drop = FALSE] + ec$delta_cell[as.integer(bin), , drop = FALSE])$P
  colnames(P) <- c('none', 'pt', 'ft')
  list(bin = as.integer(bin), breaks = attr(bin, 'breaks'), delta = ec$delta, delta_bin = ec$delta_cell,
       P = P, resid = ec$resid, max_resid = max(abs(ec$resid)), resid_bin = ec$resid_cell,
       loglik = calib_emp_loglik(P, y, w))
}



calib_emp_calibration_table <- function(P, y, w, hh, by, label = NULL) {

  #----------------------------------------------------------------------------
  # Predicted against actual employment within the levels of `by`.
  #
  # The sampling standard error is that of the weighted mean of (actual -
  # predicted) for any work within the level, households as clusters, the
  # predictions taken as given: D_h = sum of w_i (y_i - p_i - mean gap) over
  # the household's families in the level, SE = sqrt(n_h / (n_h - 1) sum
  # D_h^2) / sum w.
  #
  # Params:
  #   - P (dbl matrix): n x 3 probabilities (none, pt, ft)
  #   - y (int vec): observed state (1..3)
  #   - w (dbl vec): family weights
  #   - hh (chr vec): household id
  #   - by (vec): level of each family
  #   - label (chr): optional value of a leading 'table' column
  #
  # Returns: (df) level, families (unweighted), weight, work_pred, work_obs,
  #   gap (obs - pred), se, z, pt_pred, pt_obs, ft_pred, ft_obs
  #----------------------------------------------------------------------------

  rows <- lapply(sort(unique(by)), function(lv) {
    r <- which(by == lv)
    ww <- w[r]
    work_obs <- as.numeric(y[r] > 1)
    work_pred <- P[r, 2] + P[r, 3]
    gap <- sum(ww * (work_obs - work_pred)) / sum(ww)
    D <- as.numeric(rowsum(ww * (work_obs - work_pred - gap), hh[r]))
    n_h <- length(D)
    se <- if (n_h > 1) sqrt(n_h / (n_h - 1) * sum(D^2)) / sum(ww) else NA_real_
    data.frame(level = as.character(lv), families = length(r), weight = sum(ww),
               work_pred = sum(ww * work_pred) / sum(ww), work_obs = sum(ww * work_obs) / sum(ww),
               gap = gap, se = se, z = gap / se,
               pt_pred = sum(ww * P[r, 2]) / sum(ww), pt_obs = sum(ww * (y[r] == 2)) / sum(ww),
               ft_pred = sum(ww * P[r, 3]) / sum(ww), ft_obs = sum(ww * (y[r] == 3)) / sum(ww))
  })
  out <- do.call(rbind, rows)
  if (!is.null(label)) out <- cbind(table = label, out)
  out
}



calib_paired_ll_diff <- function(ll_a, ll_b, hh, w, folds) {

  #----------------------------------------------------------------------------
  # Paired difference a - b in weighted held-out log-likelihood with the two
  # standard errors of the imputation harness
  # (tests/analyze_ecec_imputation_cv.R):
  #   household: pooled weighted mean difference Delta = sum D_h / sum W_h,
  #     D_h = (1/R) sum_r sum_{i in h} w_i (ll_a - ll_b), with the linearized
  #     ratio SE sqrt(n_h / (n_h - 1) sum (D_h - Delta W_h)^2) / sum W_h
  #   NB: Nadeau-Bengio corrected resampled t on the R x K fold-level
  #     differences d, sqrt((1 / (R K) + 1 / (K - 1)) var(d))
  #
  # Params:
  #   - ll_a, ll_b (dbl matrix): per-row held-out log-likelihood, rows x
  #       repeats
  #   - hh (chr vec): household id per row
  #   - w (dbl vec): row weights
  #   - folds (list): fold vector of each repeat
  #
  # Returns: (list) ll_a, ll_b (pooled weighted means), diff, se_household,
  #   se_nb, n_households
  #----------------------------------------------------------------------------

  ll_a <- as.matrix(ll_a); ll_b <- as.matrix(ll_b)
  d_row <- w * rowMeans(ll_a - ll_b)
  D <- as.numeric(rowsum(d_row, hh))
  W <- as.numeric(rowsum(w, hh))
  n_h <- length(D)
  delta <- sum(D) / sum(W)
  se_hh <- sqrt(n_h / (n_h - 1) * sum((D - delta * W)^2)) / sum(W)
  d <- unlist(lapply(seq_along(folds), function(r) {
    k <- folds[[r]]
    as.numeric(rowsum(w * (ll_a[, r] - ll_b[, r]), k) / rowsum(w, k))
  }))
  K <- length(unique(folds[[1]]))
  se_nb <- sqrt((1 / length(d) + 1 / (K - 1)) * var(d))
  list(ll_a = sum(w * rowMeans(ll_a)) / sum(w), ll_b = sum(w * rowMeans(ll_b)) / sum(w),
       diff = delta, se_household = se_hh, se_nb = se_nb, n_households = n_h)
}



calib_mlogit_design <- function(x) {

  #----------------------------------------------------------------------------
  # Design matrix of the multinomial logit of the model check, from the
  # boosters' numeric design: caregiver race and education codes as dummies
  # (their codes are categories, not amounts), log(1 + x) of the three
  # dollar and hourly-earnings columns (negative values at 0) beside the
  # level, and age squared. Columns are scaled to unit standard deviation.
  #
  # Params:
  #   - x (dbl matrix): design of calib_build_design()
  #
  # Returns: (dbl matrix) logit design (no intercept column)
  #----------------------------------------------------------------------------

  df <- as.data.frame(x)
  out <- df[, setdiff(names(df), c('pc_race', 'pc_educ')), drop = FALSE]
  for (v in intersect(c('pc_race', 'pc_educ'), names(df))) {
    lv <- sort(unique(df[[v]]))
    for (l in lv[-1]) out[[paste0(v, '_', l)]] <- as.numeric(df[[v]] == l)
  }
  for (v in intersect(c('pc_hourly_earnings', 'pc_hourly_earnings_pred', 'partner_earnings', 'other_income'), names(df))) {
    out[[paste0('log_', v)]] <- log1p(pmax(df[[v]], 0))
  }
  if ('pc_age' %in% names(df)) out$pc_age_sq <- df$pc_age^2
  m <- as.matrix(out)
  sds <- apply(m, 2, sd)
  m <- m[, sds > 0, drop = FALSE]
  scale(m, center = TRUE, scale = TRUE)[, , drop = FALSE]
}



calib_employment_model_check <- function(fam, emp, scale_fit, control = list(), repeats = 3,
                                         challengers = CALIB_INVERSION_EMP_CHALLENGERS, retune = TRUE,
                                         removals = list(), more_rounds = NULL, retuned_settings = NULL) {

  #----------------------------------------------------------------------------
  # Model check of the employment model (run on request; changes nothing in
  # the calibration).
  #   (i) Learners on the base features: boosted trees at the CV-chosen
  #       settings against a multinomial logit (nnet::multinom on
  #       calib_mlogit_design()) and a random forest (ranger, probability,
  #       500 trees, defaults), same household-grouped folds, `repeats`
  #       repeats of K folds (repeat 1 = the calibration's folds).
  #   (ii) Feature challengers: each added to the base features, boosted
  #       trees at the base's settings and (retune) at settings re-chosen by
  #       the same CV for the challenger.
  # Differences in weighted held-out log-likelihood with the household and
  # Nadeau-Bengio standard errors (calib_paired_ll_diff()).
  #
  # Params:
  #   - fam (list): calib_inversion_family_table() output whose Z holds the
  #       base and challenger features
  #   - emp (list): fit_inversion_employment() output (base)
  #   - scale_fit (list): calib_fit_employment_scale() output (base)
  #   - control (list): calib_inner_control() settings
  #   - repeats (int): repeats of the K folds
  #   - challengers (list): named feature sets added to the base
  #   - retune (lgl): also re-choose the booster's settings per challenger
  #   - removals (list): named feature sets REMOVED from the base, scored
  #       like the challengers (a negative gain = the features help);
  #       diagnostics, e.g. of a feature suspected of leaking the outcome
  #   - more_rounds (int): also score the base features at this many
  #       boosting rounds (NULL = skip), to see whether the CV's cap on
  #       rounds binds
  #   - retuned_settings (list): settings already chosen for the feature
  #       sets (named by challenger / removal; each max_depth,
  #       min_child_weight, n_rounds), e.g. from an earlier run's log; the
  #       CV is then skipped for those sets
  #
  # A feature set whose re-tuned settings equal the base's is fit once: its
  # 're-tuned' row repeats the 'base settings' row.
  #
  # Returns: (list) learners (df), challengers (df: gain, both SEs, rule,
  #   settings, s, employment uncertainty on repeat-1 scores; change =
  #   'added' or 'removed'), more_rounds (df or NULL), folds
  #----------------------------------------------------------------------------

  control <- calib_inner_control(control)
  y <- fam$y; w <- fam$w; hh <- fam$hh
  n <- length(y)
  wn <- w / mean(w)
  K <- max(emp$fold)
  folds <- c(list(f1 = emp$fold),
             setNames(lapply(seq_len(repeats - 1), function(r) {
               calib_grouped_folds(hh, control$emp_folds, control$seed + 100L * r)
             }), paste0('f', seq_len(repeats - 1) + 1L)))
  groups <- sort(unique(fam$group))
  uncertainty <- function(P) sum(w * (P[, 2] + P[, 3]) * P[, 1]) / sum(w)

  # Designs
  x <- list(base = emp$x, mlogit = calib_mlogit_design(emp$x))
  for (nm in names(challengers)) {
    x[[nm]] <- calib_build_design(fam$Z, c(emp$features, challengers[[nm]]))$x
  }
  for (nm in names(removals)) {
    x[[nm]] <- calib_build_design(fam$Z, setdiff(emp$features, removals[[nm]]))$x
  }
  if (anyDuplicated(c(names(challengers), names(removals), 'base', 'mlogit')) > 0) {
    stop('calib_employment_model_check: challenger and removal names must be distinct.')
  }
  variants <- c(challengers, removals)
  a <- list(x = x, y = y, w = wn, folds = folds, base_params = emp$base_params, seed = control$seed,
            rng_kind = RNGkind(), threads = 1L)
  workers <- control$emp_cv_workers

  # Re-tuned settings per challenger (the calibration's CV on the repeat-1
  # folds); every (challenger, grid point) is one task of a single pool
  settings <- list(base = emp$params)
  cv_tabs <- list()
  if (retune) {
    cv_shared <- list(x = x, y = y, w = wn, offset = matrix(0, n, 3),
                      folds = lapply(seq_len(K), function(k) which(emp$fold == k)),
                      base_params = emp$base_params, grid = control$emp_grid, seed = control$seed,
                      rng_kind = RNGkind(), max_rounds = control$emp_max_rounds,
                      early_stopping = control$emp_early_stopping, cv_point = calib_emp_cv_point)
    cv_tasks <- list()
    for (nm in intersect(names(variants), names(retuned_settings))) {
      settings[[nm]] <- retuned_settings[[nm]][c('max_depth', 'min_child_weight', 'n_rounds')]
    }
    to_tune <- setdiff(names(variants), names(retuned_settings))
    for (nm in to_tune) for (g in seq_len(nrow(control$emp_grid))) {
      cv_tasks[[length(cv_tasks) + 1]] <- list(x = nm, g = g)
    }
    cat('  employment check: re-tuning', length(to_tune), 'feature sets (', length(cv_tasks), 'CV runs )\n')
    cv_out <- if (length(cv_tasks) > 0) calib_run_emp_tasks(cv_tasks, cv_shared, workers, calib_emp_cv_task) else list()
    cv_name <- vapply(cv_tasks, `[[`, '', 'x')
    for (nm in to_tune) {
      cv <- do.call(rbind, cv_out[cv_name == nm])
      b <- which.min(cv$cv_mlogloss)
      settings[[nm]] <- list(max_depth = cv$max_depth[b], min_child_weight = cv$min_child_weight[b],
                             n_rounds = cv$n_rounds[b])
      cv_tabs[[nm]] <- cv
      cat(sprintf('  employment check: feature set %s re-tuned to depth %d, min child weight %g, %d rounds\n',
                  nm, settings[[nm]]$max_depth, settings[[nm]]$min_child_weight, settings[[nm]]$n_rounds))
    }
  }

  # Tasks: every (model, repeat, fold)
  models <- list(xgboost = list(learner = 'xgboost', x = 'base', params = emp$params),
                 mlogit  = list(learner = 'mlogit', x = 'mlogit', params = NULL),
                 ranger  = list(learner = 'ranger', x = 'base', params = NULL))
  for (nm in names(variants)) {
    models[[paste0(nm, '|base settings')]] <- list(learner = 'xgboost', x = nm, params = emp$params)
    if (retune) models[[paste0(nm, '|re-tuned')]] <- list(learner = 'xgboost', x = nm, params = settings[[nm]])
  }
  if (!is.null(more_rounds)) {
    models$more_rounds <- list(learner = 'xgboost', x = 'base', params = modifyList(emp$params, list(n_rounds = more_rounds)))
  }
  # Re-tuned settings equal to the base's: the same fits, not run twice
  same_as_base <- function(mn) {
    grepl('\\|re-tuned$', mn) && isTRUE(all.equal(unlist(models[[mn]]$params[c('max_depth', 'min_child_weight', 'n_rounds')]),
                                                   unlist(emp$params[c('max_depth', 'min_child_weight', 'n_rounds')])))
  }
  alias <- setNames(names(models), names(models))
  for (mn in names(models)) if (same_as_base(mn)) alias[[mn]] <- sub('\\|re-tuned$', '|base settings', mn)
  tasks <- list()
  for (mn in unique(unname(alias))) for (fid in names(folds)) for (k in seq_len(K)) {
    tasks[[length(tasks) + 1]] <- c(models[[mn]], list(model = mn, fold_id = fid, k = k))
  }
  cat('  employment check:', length(tasks), 'held-out fits (', length(unique(unname(alias))), 'models x', length(folds),
      'repeats x', K, 'folds)\n')
  res <- calib_run_emp_tasks(tasks, a, workers)
  t_model <- vapply(tasks, `[[`, '', 'model'); t_fold <- vapply(tasks, `[[`, '', 'fold_id')

  oof <- function(mn, fid, what = 'p') calib_assemble_oof(res[t_model == alias[[mn]] & t_fold == fid], n, what)
  ll_of <- function(mn) {
    sapply(names(folds), function(fid) {
      P <- oof(mn, fid)
      log(pmax(P[cbind(seq_len(n), y)], 1e-12))
    })
  }
  ll <- setNames(lapply(names(models), ll_of), names(models))
  fold_list <- unname(folds)

  learners <- do.call(rbind, lapply(c('mlogit', 'ranger'), function(mn) {
    d <- calib_paired_ll_diff(ll[[mn]], ll$xgboost, hh, w, fold_list)
    data.frame(learner = mn, loglik = d$ll_a, loglik_xgboost = d$ll_b, diff_vs_xgboost = d$diff,
               se_household = d$se_household, se_nb = d$se_nb,
               beats_xgboost_by_1se = d$diff > d$se_household)
  }))

  base_unc <- uncertainty(scale_fit$P)
  rounds_tab <- NULL
  if (!is.null(more_rounds)) {
    d <- calib_paired_ll_diff(ll$more_rounds, ll$xgboost, hh, w, fold_list)
    sf <- calib_fit_employment_scale(oof('more_rounds', 'f1', 'margin'), y, w, fam$group, groups)
    rounds_tab <- data.frame(n_rounds = more_rounds, n_rounds_base = emp$params$n_rounds, loglik = d$ll_a,
                             loglik_base = d$ll_b, gain = d$diff, se_household = d$se_household, se_nb = d$se_nb,
                             s = sf$s, uncertainty = uncertainty(sf$P))
  }
  chall <- do.call(rbind, lapply(setdiff(names(models), c('xgboost', 'mlogit', 'ranger', 'more_rounds')), function(mn) {
    d <- calib_paired_ll_diff(ll[[mn]], ll$xgboost, hh, w, fold_list)
    # Employment uncertainty with the challenger: scale and group constants
    # on its repeat-1 held-out scores, as the calibration does for the base
    sf <- calib_fit_employment_scale(oof(mn, 'f1', 'margin'), y, w, fam$group, groups)
    nm <- sub('\\|.*', '', mn)
    st <- if (grepl('re-tuned', mn)) settings[[nm]] else emp$params
    data.frame(challenger = nm, settings = sub('.*\\|', '', mn),
               change = if (nm %in% names(removals)) 'removed' else 'added',
               features_added = paste(variants[[nm]], collapse = ' + '),
               max_depth = st$max_depth, min_child_weight = st$min_child_weight, n_rounds = st$n_rounds,
               loglik = d$ll_a, loglik_base = d$ll_b, gain = d$diff, se_household = d$se_household,
               se_nb = d$se_nb, gain_over_se_household = d$diff / d$se_household,
               gain_over_se_nb = d$diff / d$se_nb,
               meets_rule = d$diff > 2 * d$se_household & d$diff > d$se_nb,
               s = sf$s, uncertainty = uncertainty(sf$P), uncertainty_base = base_unc,
               loglik_scaled_repeat1 = sf$loglik)
  }))

  list(learners = learners, challengers = chall, more_rounds = rounds_tab, cv_retuned = cv_tabs,
       repeats = repeats, folds_per_repeat = K,
       loglik_xgboost = sum(w * rowMeans(ll$xgboost)) / sum(w), uncertainty_base = base_unc)
}
