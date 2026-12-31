#------------------------------------------------------------------------------
# calib_solve_employment_constants.R
#
# Employment-model helpers of the calibration (docs/calibration_memo.md):
#   - calib_family_rows(): one row per REAL family (caregiver units
#     excluded), weight W_f, the observed employment state;
#   - calib_emp_cv_point(): household-grouped cross-validation of the
#     three-class boosted trees (xgboost multi:softprob) at one grid point of
#     depth x min_child_weight, rounds by early stopping;
#   - calib_solve_employment_constants(): unpenalized part-time and full-time
#     constants per targeting group, solved exactly so that weighted
#     employment shares match by group (and so overall);
#   - calib_solve_employment_cell_constants(): the same with constants that
#     are additive in the targeting group and a second classification of
#     families (income quintiles), shares exact by both.
#
# Called from: fit_inversion_employment.R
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



calib_solve_employment_constants <- function(offset, y, w, group, groups, tol = 1e-12,
                                             max_iter = 200) {

  #----------------------------------------------------------------------------
  # Employment constants delta^E_{g,pt}, delta^E_{g,ft} per
  # targeting group so that weighted employment shares match exactly within
  # every group (and so overall). Families in different groups do not share
  # constants, so the groups are solved separately.
  #
  # Params:
  #   - offset (dbl matrix): n_fam x 3 utilities before the constants (the
  #       scaled scores s F_f; none = 0)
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



calib_solve_employment_cell_constants <- function(offset, y, w, group, groups, cell, n_cells,
                                                  min_n = 30, pseudo_n = 10, tol = 1e-12,
                                                  max_iter = 200) {

  #----------------------------------------------------------------------------
  # Employment constants that are additive in the targeting group and the
  # family's cell: the margin of state e (pt, ft; none = 0) is
  #   offset_{f,e} + delta^E_{g(f),e} + gamma_{k(f),e}.
  # Solved so that weighted employment shares are exact by targeting group
  # AND by cell (the score equations of the weighted likelihood of this
  # intercept-only model, i.e. its maximum likelihood estimate).
  #
  # Normalization. Adding a constant to every group and subtracting it from
  # every cell leaves the model unchanged, so within each connected set of
  # groups and cells (linked when a family is in both) the cell with the
  # largest weight is the reference: gamma = 0, and its share equation is
  # implied by the others (group and cell totals both add up to the set's).
  #
  # Thin cells (fewer than min_n unweighted families): targets blended with
  # the pooled shares (calib_cell_shrink_offset()). The groups stay exact;
  # the difference is absorbed by the reference cell, whose shares are then
  # off by the (small) weight the shrinkage moved.
  #
  # Params:
  #   - offset (dbl matrix): n_fam x 3 utilities before the constants (the
  #       scaled scores s F_f; none = 0)
  #   - y (int vec): observed state (1..3)
  #   - w (dbl vec): W_f
  #   - group (chr vec): targeting group of each family
  #   - groups (chr vec): groups to solve (row names of delta)
  #   - cell (int vec): cell of each family, in 1..n_cells
  #   - n_cells (int): number of cells
  #   - min_n (int), pseudo_n (dbl): shrinkage rule
  #   - tol, max_iter: solver settings
  #
  # Returns: (list) delta (groups x 3; none = 0), delta_cell (n_cells x 3),
  #   resid (groups x 3 share residuals, model minus observed), resid_cell
  #   (n_cells x 3, against the observed shares), cells (df: cell, n_fam,
  #   weight, thin, empty, reference), max_resid (largest residual of the
  #   solved equations), info
  #----------------------------------------------------------------------------

  st <- c('none', 'pt', 'ft')
  nG <- length(groups)
  gi <- match(group, groups)
  if (anyNA(gi)) stop('calib_solve_employment_cell_constants: families outside the given groups.')
  if (anyNA(cell) || any(cell < 1 | cell > n_cells)) {
    stop('calib_solve_employment_cell_constants: cells must be in 1..', n_cells, '.')
  }
  p <- 2 * (nG + n_cells)
  gcols <- function(g) 2L * (g - 1L) + 1:2
  ccols <- function(k) 2L * nG + 2L * (k - 1L) + 1:2
  S <- cbind(rbind(c(0, 0), c(1, 0), c(0, 1)), rbind(c(0, 0), c(1, 0), c(0, 1)))

  Y <- matrix(0, length(y), 3)
  Y[cbind(seq_along(y), y)] <- 1
  n_fam <- tabulate(cell, n_cells)
  weight <- vapply(seq_len(n_cells), function(k) sum(w[cell == k]), numeric(1))
  weight_g <- vapply(seq_len(nG), function(g) sum(w[gi == g]), numeric(1))

  # Connected sets of groups and cells (smallest cell index of the set,
  # propagated over the (group, cell) pairs with families); reference =
  # heaviest cell of each set
  pairs <- unique(cbind(gi, cell))
  comp <- seq_len(n_cells)
  repeat {
    g_min <- tapply(comp[pairs[, 2]], pairs[, 1], min)
    c_min <- tapply(g_min[as.character(pairs[, 1])], pairs[, 2], min)
    new <- comp
    new[as.integer(names(c_min))] <- pmin(comp[as.integer(names(c_min))], as.vector(c_min))
    if (all(new == comp)) break
    comp <- new
  }
  reference <- rep(FALSE, n_cells)
  for (cid in unique(comp[n_fam > 0])) {
    members <- which(comp == cid & n_fam > 0)
    reference[members[which.max(weight[members])]] <- TRUE
  }

  # One block per (group, cell) with families
  key <- (gi - 1L) * n_cells + cell
  blocks <- lapply(sort(unique(key)), function(k) {
    sel <- which(key == k)
    g <- (k - 1L) %/% n_cells + 1L; kc <- (k - 1L) %% n_cells + 1L
    list(Zbase = offset[sel, , drop = FALSE], Phat = Y[sel, , drop = FALSE], S = S, wh = w[sel],
         idx = c(gcols(g), ccols(kc)), moments = list(list(w = w[sel], S = S)))
  })

  # Shrinkage of thin cells (targets on pt, ft)
  target <- matrix(0, n_cells, 2)
  tc <- rowsum(w * Y[, 2:3, drop = FALSE], cell)
  target[as.integer(rownames(tc)), ] <- tc
  pooled <- colSums(w * Y[, 2:3, drop = FALSE]) / sum(w)
  sh <- calib_cell_shrink_offset(target, weight, n_fam, pooled, min_n, pseudo_n)
  r_off <- c(rep(0, 2 * nG), as.vector(t(sh$offset)))

  always_fixed <- rep(FALSE, p)
  for (k in which(reference)) always_fixed[ccols(k)] <- TRUE
  fx <- calib_fixed_constants(blocks, numeric(p), always_fixed, target_offset = r_off)
  sol <- calib_solve_constants(blocks, fx$par, fx$fixed, tol, max_iter, r_offset = r_off)

  delta <- matrix(0, nG, 3, dimnames = list(groups, st))
  delta[, 2:3] <- matrix(sol$par[seq_len(2 * nG)], nG, 2, byrow = TRUE)
  delta_cell <- matrix(0, n_cells, 3, dimnames = list(NULL, st))
  delta_cell[, 2:3] <- matrix(sol$par[2 * nG + seq_len(2 * n_cells)], n_cells, 2, byrow = TRUE)

  P <- calib_softmax_rows(offset + delta[gi, , drop = FALSE] + delta_cell[cell, , drop = FALSE])$P
  D <- w * (P - Y)
  resid <- matrix(0, nG, 3, dimnames = list(groups, st))
  rg <- rowsum(D, gi)
  resid[as.integer(rownames(rg)), ] <- rg / weight_g[as.integer(rownames(rg))]
  resid_cell <- matrix(0, n_cells, 3, dimnames = list(NULL, st))
  rc <- rowsum(D, cell)
  resid_cell[as.integer(rownames(rc)), ] <- rc / weight[as.integer(rownames(rc))]

  free <- !fx$fixed
  den <- c(rep(pmax(weight_g, 1e-300), each = 2), rep(pmax(weight, 1e-300), each = 2))
  list(delta = delta, delta_cell = delta_cell, resid = resid, resid_cell = resid_cell,
       cells = data.frame(cell = seq_len(n_cells), n_fam = n_fam, weight = weight, thin = sh$thin,
                          empty = n_fam == 0, reference = reference),
       max_resid = if (any(free)) max(abs(sol$resid[free] / den[free])) else 0,
       info = data.frame(iter = sol$iter, converged = sol$converged, n_floor = fx$n_floor,
                         n_unidentified = fx$n_unidentified))
}
