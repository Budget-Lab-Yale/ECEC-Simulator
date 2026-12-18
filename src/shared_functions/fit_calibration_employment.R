#------------------------------------------------------------------------------
# fit_calibration_employment.R
#
# Employment side of the calibration inner loop
# (docs/calibration_redesign_memo.md, Part 3 Step 3 and the employment half
# of Step 4).
#
# One row per REAL family (caregiver units excluded), weight W_f, label the
# observed employment state. The margin of nest e is
#   alpha^E_e(Z_f) + delta^E_{g(f),e} + lambda I_{f,e},
# with lambda I_{f,e} (pair-averaged for 3+ families, compute_nested_probs())
# as a fixed offset (xgboost base_margin). alpha^E is a 3-class xgboost
# (multi:softprob) whose depth, min_child_weight and rounds are chosen by
# household-grouped CV (valid here: the outcome is real 0/1 data). The 'none'
# class is normalized after fitting: alpha^E_e = f_e - f_none (the softmax
# is unchanged). delta^E are unpenalized constants per targeting group on pt
# and ft, solved exactly (Step 4) so that weighted employment shares match by
# group (and so overall).
#
# Called from: fit_calibration_inner()
#------------------------------------------------------------------------------



calib_family_rows <- function(prep) {

  #----------------------------------------------------------------------------
  # Index of the first row of every non-caregiver real family, by type, with
  # the family weight W_f (sum of the rows' w_emp) and the observed state.
  #
  # Params:
  #   - prep (list): prepared data (calib_prepare_inner_data())
  #
  # Returns: (list) by type: row (int, first row of each family), W (dbl),
  #   e_obs (int), group (chr), hh (chr)
  #----------------------------------------------------------------------------

  lapply(prep$types, function(tp) {
    keep <- which(!tp$cg)
    if (length(keep) == 0) {
      return(list(row = integer(0), W = numeric(0), e_obs = integer(0), group = character(0),
                  hh = character(0)))
    }
    fam <- tp$fam[keep]
    first <- keep[!duplicated(fam)]
    W <- rowsum(tp$w_emp[keep], fam, reorder = FALSE)[, 1]
    list(row = first, W = unname(W[tp$fam[first]]), e_obs = tp$e_obs[first],
         group = tp$group[first], hh = tp$hh[first])
  })
}



calib_softprob_gradients <- function(margin, y, w) {

  #----------------------------------------------------------------------------
  # Gradient and hessian of xgboost's multi:softprob loss (weighted).
  #
  # Params:
  #   - margin (dbl matrix): n x G total margins
  #   - y (int vec): 1-based observed class
  #   - w (dbl vec): weights
  #
  # Returns: (list) grad, hess (n x G)
  #----------------------------------------------------------------------------

  P <- calib_softmax_rows(margin)$P
  Y <- matrix(0, nrow(P), ncol(P))
  Y[cbind(seq_along(y), y)] <- 1
  list(grad = w * (P - Y), hess = pmax(2 * w * P * (1 - P), 1e-16))
}



calib_emp_cv_point <- function(g, a) {

  #----------------------------------------------------------------------------
  # Household-grouped xgb.cv of the employment booster at one grid point
  # (self-contained, so it can run in a worker process).
  #
  # Params:
  #   - g (int): grid row
  #   - a (list): x (family design), y (1-based state), w (normalized
  #       weights), offset (n_fam x 3), folds (list of row indices),
  #       base_params (xgboost params), grid (df: max_depth,
  #       min_child_weight), seed (int), rng_kind (chr, RNGkind() of the
  #       calling session), max_rounds (int), early_stopping (int)
  #
  # Returns: (df) one row: max_depth, min_child_weight, n_rounds (best
  #   iteration), cv_mlogloss
  #----------------------------------------------------------------------------

  dall <- xgboost::xgb.DMatrix(a$x, label = a$y - 1L, weight = a$w,
                               base_margin = as.vector(t(a$offset)))
  params <- c(a$base_params, list(max_depth = a$grid$max_depth[g],
                                  min_child_weight = a$grid$min_child_weight[g]))
  if (!is.null(a$rng_kind)) RNGkind(a$rng_kind[1], a$rng_kind[2], a$rng_kind[3])
  set.seed(a$seed + g)
  cv <- xgboost::xgb.cv(params = params, data = dall, nrounds = a$max_rounds, folds = a$folds,
                        early_stopping_rounds = a$early_stopping, verbose = 0)
  best <- max(1, cv$best_iteration)
  data.frame(max_depth = a$grid$max_depth[g], min_child_weight = a$grid$min_child_weight[g],
             n_rounds = best, cv_mlogloss = cv$evaluation_log$test_mlogloss_mean[best])
}



calib_fit_employment <- function(x_fam, offset, y, w, hh, control, structure = NULL) {

  #----------------------------------------------------------------------------
  # Step 3: alpha^E by maximum likelihood on observed employment, offset
  # lambda I_f.
  #
  # New structure: household-grouped K-fold xgb.cv over control$emp_grid
  # (max_depth x min_child_weight), rounds by early stopping on the weighted
  # held-out log-loss; refit on all rows with the best settings. The grid
  # points run in control$emp_cv_workers R worker processes (same results).
  # Frozen structure: replay the stored rounds, refitting leaf values by
  # xgboost's Newton step at the new offset.
  #
  # Params:
  #   - x_fam (dbl matrix): family design matrix (Z)
  #   - offset (dbl matrix): n_fam x 3 lambda I_{f,e}
  #   - y (int vec): observed state, 1 = none, 2 = pt, 3 = ft
  #   - w (dbl vec): W_f
  #   - hh (chr vec): household id (CV grouping)
  #   - control (list): inner-loop control
  #   - structure (list): NULL, or a previous fit's $emp
  #
  # Returns: (list) structure, leafval, params (chosen settings), cv (data
  #   frame of CV results), n_rounds, margin (n_fam x 3 booster margins)
  #----------------------------------------------------------------------------

  wn <- w / mean(w)
  n <- nrow(x_fam)

  if (!is.null(structure)) {
    tree_struct <- structure$structure
    if (is.null(tree_struct)) {
      return(list(structure = NULL, leafval = NULL, params = structure$params, cv = structure$cv,
                  n_rounds = 0, margin = matrix(0, n, 3)))
    }
    G <- tree_struct$n_class
    leafval <- matrix(0, nrow(tree_struct$feature), tree_struct$n_trees)
    F <- matrix(0, n, G)
    x32 <- calib_float32(x_fam)
    kernels <- calib_kernels_for(control)
    x32_t <- if (!is.null(kernels)) t(x32) else NULL
    for (r in seq_len(tree_struct$n_rounds)) {
      trees <- (r - 1L) * G + seq_len(G)
      lf <- calib_tree_leaves(tree_struct, x32, trees, x_float32 = TRUE, kernels = kernels, x_t = x32_t)
      gh <- calib_softprob_gradients(F + offset, y, wn)
      upd <- calib_round_leaf_values(tree_struct, lf, gh$grad, gh$hess,
                                     structure$params$eta, structure$params$reg_lambda, kernels)
      leafval[, trees] <- upd$leafval
      F <- F + upd$delta
    }
    return(list(structure = tree_struct, leafval = leafval, params = structure$params,
                cv = structure$cv, n_rounds = tree_struct$n_rounds, margin = F))
  }

  if (control$emp_max_rounds <= 0) {
    return(list(structure = NULL, leafval = NULL,
                params = list(eta = control$emp_eta, reg_lambda = control$emp_reg_lambda),
                cv = NULL, n_rounds = 0, margin = matrix(0, n, 3)))
  }

  ug <- unique(hh)
  n_cv <- min(control$emp_folds, length(ug))
  set.seed(control$seed)
  fold_of_group <- sample(rep_len(seq_len(n_cv), length(ug)))
  row_fold <- fold_of_group[match(hh, ug)]
  cv_folds <- lapply(seq_len(n_cv), function(k) which(row_fold == k))

  base_params <- list(objective = 'multi:softprob', num_class = 3, eval_metric = 'mlogloss',
                      eta = control$emp_eta, subsample = control$emp_subsample,
                      colsample_bytree = control$emp_colsample, lambda = control$emp_reg_lambda,
                      nthread = control$nthread)
  grid <- control$emp_grid
  cv_args <- list(x = x_fam, y = y, w = wn, offset = offset, folds = cv_folds,
                  base_params = base_params, grid = grid, seed = control$seed, rng_kind = RNGkind(),
                  max_rounds = control$emp_max_rounds, early_stopping = control$emp_early_stopping)
  # Grid points in separate R processes (each seeded on its own: same
  # results as in turn). Not forked: xgboost's OpenMP runtime deadlocks in
  # forked children
  workers <- max(1L, min(as.integer(control$emp_cv_workers), nrow(grid)))
  if (workers > 1) {
    cl <- parallel::makePSOCKcluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    cv_res <- parallel::clusterApplyLB(cl, seq_len(nrow(grid)), calib_emp_cv_point, cv_args)
  } else {
    cv_res <- lapply(seq_len(nrow(grid)), calib_emp_cv_point, cv_args)
  }
  cv_res <- do.call(rbind, cv_res)
  b <- which.min(cv_res$cv_mlogloss)
  params <- c(base_params, list(max_depth = cv_res$max_depth[b],
                                min_child_weight = cv_res$min_child_weight[b]))
  dall <- xgboost::xgb.DMatrix(x_fam, label = y - 1L, weight = wn,
                               base_margin = as.vector(t(offset)))
  set.seed(control$seed)
  bst <- xgboost::xgb.train(params = params, data = dall, nrounds = cv_res$n_rounds[b], verbose = 0)
  tr <- calib_extract_trees(bst, colnames(x_fam), 3)
  F <- calib_tree_margin(tr$structure, tr$leafval, x_fam, kernels = calib_kernels_for(control))
  gap <- max(abs(F + offset - predict(bst, dall, outputmargin = TRUE, reshape = TRUE)))
  if (gap > 1e-3) {
    warning('calib_fit_employment: tree-table margins differ from xgboost predictions by ',
            signif(gap, 3), '; the tables are used.')
  }

  list(structure = tr$structure, leafval = tr$leafval,
       params = list(eta = control$emp_eta, reg_lambda = control$emp_reg_lambda,
                     max_depth = cv_res$max_depth[b], min_child_weight = cv_res$min_child_weight[b]),
       cv = cv_res, n_rounds = cv_res$n_rounds[b], margin = F)
}



calib_solve_employment_constants <- function(offset, y, w, group, groups, tol = 1e-12,
                                             max_iter = 200) {

  #----------------------------------------------------------------------------
  # Step 4, employment: constants delta^E_{g,pt}, delta^E_{g,ft} per
  # targeting group so that weighted employment shares match exactly within
  # every group (and so overall). Families in different groups do not share
  # constants, so the groups are solved separately.
  #
  # Params:
  #   - offset (dbl matrix): n_fam x 3 alpha^E (normalized) + lambda I_f
  #   - y (int vec): observed state (1..3)
  #   - w (dbl vec): W_f
  #   - group (chr vec): targeting group of each family
  #   - groups (chr vec): groups to solve (row names of the result)
  #   - tol, max_iter: solver settings
  #
  # Returns: (list) delta (groups x 3 matrix; none = 0), resid (groups x 3
  #   share residuals, model minus observed), info
  #----------------------------------------------------------------------------

  st <- c('none', 'pt', 'ft')
  delta <- matrix(0, length(groups), 3, dimnames = list(groups, st))
  resid <- delta
  S <- rbind(c(0, 0), c(1, 0), c(0, 1))
  iters <- integer(length(groups))
  for (gi in seq_along(groups)) {
    sel <- which(group == groups[gi])
    if (length(sel) == 0) next
    Y <- matrix(0, length(sel), 3)
    Y[cbind(seq_along(sel), y[sel])] <- 1
    blk <- list(list(Zbase = offset[sel, , drop = FALSE], Phat = Y, S = S, wh = w[sel],
                     moments = list(list(w = w[sel], S = S))))
    fx <- calib_fixed_constants(blk, c(0, 0), c(FALSE, FALSE))
    sol <- calib_solve_constants(blk, fx$par, fx$fixed, tol, max_iter)
    delta[gi, 2:3] <- sol$par
    P <- calib_softmax_rows(offset[sel, , drop = FALSE] + rep(drop(S %*% sol$par), each = length(sel)))$P
    resid[gi, ] <- colSums(w[sel] * (P - Y)) / sum(w[sel])
    iters[gi] <- sol$iter
  }
  list(delta = delta, resid = resid, info = data.frame(group = groups, iter = iters))
}
