#------------------------------------------------------------------------------
# fit_calibration_care.R
#
# Care side of the calibration inner loop (docs/calibration_redesign_memo.md,
# Part 3 Step 1 and the care half of Step 4; caregiver units, Part 2.8).
#
# Scale. Everything here is on the lambda-scaled margin of the memo:
#   a_{e,c}(X) = alpha^C_{e,c}(X) / lambda,   kappa~ = kappa / lambda,
# and the within-nest utility of a cell in the observed nest is
#   one child: z_c        = a_c(X) + delta_{e,c} + V_{e,c} / lambda
#   pair:      z_{c1,c2}  = a_{c1}(X_1) + a_{c2}(X_2) + delta_{e,c1} + delta_{e,c2}
#                           + theta_{e,t} 1[t1 = t2 = t] + phi_e 1[c1 = c2]
#                           + V_{e,c1,c2} / lambda
# with P(cell | e) = softmax(z). a(X) is a boosted tree ensemble (xgboost,
# Stage A complexity) with the employment state as an input feature; delta
# (per nest and class, Parent Only = 0), theta and phi are unpenalized
# constants (the 'constants layer'). The structural alpha^C is
# lambda * (a + delta) and kappa = lambda * (theta, phi).
#
# Fitting (Step 1) alternates between
#   - boosting rounds for a(X) with a CUSTOM multiclass objective: one
#     booster row per child-in-unit, gradients from the unit's within-nest
#     softmax with the full (non-separable) V as offset;
#   - an exact Newton solve of the constants layer (delta, theta, phi) given
#     a(X). Its score equations are the Step 4 exactness conditions, so the
#     constants are exact after every block and Step 4 is the final solve.
# Caregiver units (Part 2.8) are not in the booster: their care utility is
# delta^cg_{w(e),c} (+ phi^cg_{w(e)} 1[c1 = c2] for pairs) + V / lambda,
# w(e) = 1[e != none], solved exactly to their labels by the same Newton
# solver.
#
# Called from: fit_calibration_inner()
#------------------------------------------------------------------------------



calib_cell_maps <- function() {

  #----------------------------------------------------------------------------
  # Index maps between child care classes, care types, and the 169 pair cells
  # of one nest (catalog order: child 1 slowest, child 2 fastest).
  #
  # Params: none
  #
  # Returns: (list) n_class (13), po (Parent Only class index), types (chr
  #   vec of 7 types), class_type (int vec, type of each class), c1, c2
  #   (int vec, class of child 1 / 2 in each of the 169 cells), M1, M2
  #   (169 x 13 indicator matrices), Tm (169 x 7 same-type indicators), Fv
  #   (169 same-cell indicator)
  #----------------------------------------------------------------------------

  classes <- CHILD_CARE_CHOICES
  nC <- nrow(classes)
  types <- unique(classes$ecec_type)
  class_type <- match(classes$ecec_type, types)
  c1 <- rep(seq_len(nC), each = nC)
  c2 <- rep(seq_len(nC), times = nC)

  # Check the cell order against the catalog
  cat2 <- get_choice_catalog(2)
  nest_rows <- cat2[cat2$employment_choice == 'none', ]
  if (!all(nest_rows$child1_choice_id == c1) || !all(nest_rows$child2_choice_id == c2)) {
    stop('calib_cell_maps: pair cells do not follow the catalog order (child 1 slowest).')
  }

  I13 <- diag(nC)
  same_type <- class_type[c1] == class_type[c2]
  Tm <- matrix(0, nC^2, length(types))
  Tm[cbind(which(same_type), class_type[c1][same_type])] <- 1

  list(n_class = nC, po = which(classes$ecec_type == 'Parent Only'), types = types,
       class_type = class_type, c1 = c1, c2 = c2, M1 = I13[c1, ], M2 = I13[c2, ],
       Tm = Tm, Fv = as.numeric(c1 == c2))
}



calib_softmax_rows <- function(Z) {

  #----------------------------------------------------------------------------
  # Row-wise softmax and log-softmax (stabilized).
  #
  # Params:
  #   - Z (dbl matrix): n x J utilities
  #
  # Returns: (list) P (n x J probabilities), logP (n x J), lse (n vector
  #   log-sum-exp)
  #----------------------------------------------------------------------------

  zmax <- matrixStats::rowMaxs(Z)
  ez <- exp(Z - zmax)
  s <- rowSums(ez)
  lse <- zmax + log(s)
  list(P = ez / s, logP = Z - lse, lse = lse)
}



calib_kappa_matrix <- function(theta, phi, maps) {

  #----------------------------------------------------------------------------
  # Concordance utilities of the 169 pair cells, by nest.
  #
  # Params:
  #   - theta (dbl matrix): n_nest x 7 same-type constants
  #   - phi (dbl vec): n_nest same-cell constants
  #   - maps (list): calib_cell_maps()
  #
  # Returns: (dbl matrix) n_nest x 169
  #----------------------------------------------------------------------------

  theta %*% t(maps$Tm) + outer(phi, maps$Fv)
}



calib_empty_constants <- function(maps) {

  #----------------------------------------------------------------------------
  # Zero constants layer (a-scale).
  #
  # Params:
  #   - maps (list): calib_cell_maps()
  #
  # Returns: (list) delta (3 x 13), theta (3 x 7), phi (3), delta_cg (2 x 13;
  #   rows: caregiver not working, working), phi_cg (2)
  #----------------------------------------------------------------------------

  st <- c('none', 'pt', 'ft')
  list(
    delta    = matrix(0, 3, maps$n_class, dimnames = list(st, NULL)),
    theta    = matrix(0, 3, length(maps$types), dimnames = list(st, maps$types)),
    phi      = setNames(numeric(3), st),
    delta_cg = matrix(0, 2, maps$n_class, dimnames = list(c('not_working', 'working'), NULL)),
    phi_cg   = setNames(numeric(2), c('not_working', 'working'))
  )
}



calib_care_obs_z <- function(tp, A, const, maps) {

  #----------------------------------------------------------------------------
  # Within-nest utilities (a-scale, including V / lambda) of the non-caregiver
  # units of one type at their observed nest.
  #
  # Params:
  #   - tp (list): prepared type (calib_prepare_inner_data()) with V parts
  #   - A (dbl matrix): n_booster_rows x 13 booster margins at the observed
  #     nest
  #   - const (list): constants layer
  #   - maps (list): calib_cell_maps()
  #
  # Returns: (dbl matrix) n_nc x n_cells utilities
  #----------------------------------------------------------------------------

  D <- const$delta[tp$e_nc, , drop = FALSE]
  if (!tp$pair) {
    return(A[tp$b1, , drop = FALSE] + D + tp$Vobs_nc)
  }
  A1 <- A[tp$b1, , drop = FALSE] + D
  A2 <- A[tp$b2, , drop = FALSE] + D
  kap <- calib_kappa_matrix(const$theta, const$phi, maps)
  A1[, maps$c1, drop = FALSE] + A2[, maps$c2, drop = FALSE] +
    kap[tp$e_nc, , drop = FALSE] + tp$Vobs_nc
}



calib_care_gradients <- function(prep, A, const, maps, hess_factor = 2, kernels = NULL) {

  #----------------------------------------------------------------------------
  # Custom multiclass objective of Step 1: gradient and diagonal hessian of
  # the weighted soft-label negative log-likelihood with respect to the
  # booster margin of every child row. For child i of a unit,
  #   grad_{i,c} = w (P_i(c | e) - phat_i(c)),
  #   hess_{i,c} = hess_factor * w P_i(c | e) (1 - P_i(c | e)),
  # where P_i is the model's marginal for the child in the unit's softmax
  # (13 classes for an only child, 169 cells for a pair) and phat_i the
  # label marginal. The diagonal hessian is exact up to hess_factor; the
  # default 2 is xgboost's multi:softprob convention, so for only children
  # the objective equals multi:softprob with soft labels and base margin
  # V / lambda (same min_child_weight semantics as Stage A). Parent Only is
  # the reference class: gradient and hessian 0.
  #
  # Params:
  #   - prep (list): prepared data (calib_prepare_inner_data()) with V parts;
  #     the pair label marginals and transposed V of
  #     calib_care_gradient_cache() are used when present
  #   - A (dbl matrix): n_booster_rows x 13 booster margins
  #   - const (list): constants layer
  #   - maps (list): calib_cell_maps()
  #   - hess_factor (dbl): hessian multiplier
  #   - kernels (list): calib_care_kernels() for the compiled kernels (the
  #     pair kernel needs calib_care_gradient_cache()), or NULL for the R
  #     code
  #
  # Returns: (list) grad, hess (n_booster_rows x 13)
  #----------------------------------------------------------------------------

  grad <- matrix(0, nrow(A), maps$n_class)
  hess <- grad
  for (tp in prep$types) {
    if (length(tp$nc) == 0) next
    if (!tp$pair && !is.null(kernels)) {
      gk <- kernels$child_gradients(A[tp$b1, , drop = FALSE], const$delta, as.integer(tp$e_nc),
                                    tp$Vobs_nc, tp$wb_nc, tp$lab_nc, hess_factor,
                                    kernels$threads %||% 1L)
      grad[tp$b1, ] <- gk$g
      hess[tp$b1, ] <- gk$h
      next
    }
    if (tp$pair && !is.null(kernels) && !is.null(tp$Vobs_nc_t)) {
      kap <- calib_kappa_matrix(const$theta, const$phi, maps)
      gk <- kernels$pair_gradients(A[tp$b1, , drop = FALSE], A[tp$b2, , drop = FALSE], const$delta,
                                   kap, as.integer(tp$e_nc), tp$Vobs_nc_t, tp$wb_nc,
                                   tp$lab_m1, tp$lab_m2, hess_factor, kernels$threads %||% 1L)
      grad[tp$b1, ] <- gk$g1
      hess[tp$b1, ] <- gk$h1
      grad[tp$b2, ] <- gk$g2
      hess[tp$b2, ] <- gk$h2
      next
    }
    sm <- calib_softmax_rows(calib_care_obs_z(tp, A, const, maps))
    if (!tp$pair) {
      grad[tp$b1, ] <- tp$wb_nc * (sm$P - tp$lab_nc)
      hess[tp$b1, ] <- hess_factor * tp$wb_nc * sm$P * (1 - sm$P)
    } else {
      for (k in 1:2) {
        M <- if (k == 1) maps$M1 else maps$M2
        rows <- if (k == 1) tp$b1 else tp$b2
        Lk <- (if (k == 1) tp$lab_m1 else tp$lab_m2) %||% (tp$lab_nc %*% M)
        Pk <- sm$P %*% M
        grad[rows, ] <- tp$wb_nc * (Pk - Lk)
        hess[rows, ] <- hess_factor * tp$wb_nc * Pk * (1 - Pk)
      }
    }
  }
  grad[, maps$po] <- 0
  hess[, maps$po] <- 0
  list(grad = grad, hess = hess)
}



calib_care_gradient_cache <- function(prep, maps) {

  #----------------------------------------------------------------------------
  # Quantities of the care gradient that are fixed within one inner fit:
  # the pair units' label marginals by child (lab_nc %*% M1, M2) and V /
  # lambda at the observed nest transposed (rows contiguous, for the
  # compiled kernel).
  #
  # Params:
  #   - prep (list): prepared data with V parts (calib_set_V())
  #   - maps (list): calib_cell_maps()
  #
  # Returns: (list) prep with lab_m1, lab_m2, Vobs_nc_t on every pair type
  #----------------------------------------------------------------------------

  for (nm in names(prep$types)) {
    tp <- prep$types[[nm]]
    if (!tp$pair || length(tp$nc) == 0 || is.null(tp$lab_nc)) next
    tp$lab_m1 <- tp$lab_nc %*% maps$M1
    tp$lab_m2 <- tp$lab_nc %*% maps$M2
    tp$Vobs_nc_t <- t(tp$Vobs_nc)
    prep$types[[nm]] <- tp
  }
  prep
}



calib_care_loss <- function(prep, A, const, maps) {

  #----------------------------------------------------------------------------
  # Weighted soft-label negative log-likelihood of Step 1 at the observed
  # nests (booster weights), the objective whose gradient is
  # calib_care_gradients().
  #
  # Params:
  #   - prep (list): prepared data with V parts
  #   - A (dbl matrix): booster margins
  #   - const (list): constants layer
  #   - maps (list): calib_cell_maps()
  #
  # Returns: (dbl) loss
  #----------------------------------------------------------------------------

  loss <- 0
  for (tp in prep$types) {
    if (length(tp$nc) == 0) next
    sm <- calib_softmax_rows(calib_care_obs_z(tp, A, const, maps))
    loss <- loss - sum(tp$wb_nc * rowSums(tp$lab_nc * sm$logP))
  }
  loss
}



calib_care_fit_stats <- function(prep, A, const, maps) {

  #----------------------------------------------------------------------------
  # Fit of the care model to the labels at the observed nest (non-caregiver
  # units): weighted mean per-child total variation between the model's and
  # the labels' child marginals (child weights), and the weighted mean
  # soft-label log-likelihood per unit (care weights; joint cells for pairs).
  #
  # Params:
  #   - prep (list): prepared data with V parts
  #   - A (dbl matrix): booster margins
  #   - const (list): constants layer
  #   - maps (list): calib_cell_maps()
  #
  # Returns: (list) tv (dbl), ll (dbl), tv_by_type (named dbl)
  #----------------------------------------------------------------------------

  tv_num <- 0; tv_den <- 0; ll_num <- 0; ll_den <- 0
  tv_by_type <- c()
  for (nm in names(prep$types)) {
    tp <- prep$types[[nm]]
    if (length(tp$nc) == 0) next
    sm <- calib_softmax_rows(calib_care_obs_z(tp, A, const, maps))
    ll_num <- ll_num + sum(tp$w_care[tp$nc] * rowSums(tp$lab_nc * sm$logP))
    ll_den <- ll_den + sum(tp$w_care[tp$nc])
    n_num <- 0; n_den <- 0
    if (!tp$pair) {
      tv <- 0.5 * rowSums(abs(sm$P - tp$lab_nc))
      w <- tp$w_child[tp$nc, 1]
      n_num <- sum(w * tv); n_den <- sum(w)
    } else {
      for (k in 1:2) {
        M <- if (k == 1) maps$M1 else maps$M2
        tv <- 0.5 * rowSums(abs(sm$P %*% M - tp$lab_nc %*% M))
        w <- tp$w_child[tp$nc, k]
        n_num <- n_num + sum(w * tv); n_den <- n_den + sum(w)
      }
    }
    tv_by_type[nm] <- n_num / n_den
    tv_num <- tv_num + n_num; tv_den <- tv_den + n_den
  }
  list(tv = tv_num / tv_den, ll = ll_num / ll_den, tv_by_type = tv_by_type)
}



calib_solve_constants <- function(blocks, par, fixed, tol = 1e-12, max_iter = 200, max_step = 2,
                                  kernels = NULL, r_offset = NULL) {

  #----------------------------------------------------------------------------
  # Exact solve of the score equations of a set of unpenalized constants in
  # row-wise logits (the Step 4 contraction, solved by damped Newton rather
  # than the BLP fixed point; same solution, quadratic convergence).
  #
  # Each block holds rows with utility z = Zbase + S %*% par (cell-wise), soft
  # labels Phat, and moment terms (w, S_k): the residual of the score
  # equations is sum over blocks and terms of t(S_k) colSums(w (Phat - P)).
  # The Jacobian uses the hessian weight wh (exact when every term's weight
  # equals wh; a close quasi-Newton approximation otherwise, e.g. child
  # weights that differ within a pair). The residual itself is exact, so the
  # solution is exact either way.
  #
  # Params:
  #   - blocks (list): each with Zbase (n x J), Phat (n x J), S (J x p),
  #     wh (n), moments (list of list(w = n vec, S = J x p)). A block may
  #     carry idx (int vec): the positions in par of the parameters its S
  #     columns refer to (S is then J x length(idx)); default all of par.
  #     Used by the cell-intercept solvers, where each block touches only a
  #     few of many constants
  #   - par (dbl vec): starting values (length p); fixed entries kept
  #   - fixed (lgl vec): parameters held at their starting values
  #   - tol (dbl): convergence tolerance on max |residual| / total weight
  #   - max_iter (int): Newton iterations
  #   - max_step (dbl): largest change of any constant in one iteration
  #   - kernels (list): calib_care_kernels() for the compiled block moments
  #     (calib_logit_block_cpp(); same residuals and Jacobian up to
  #     rounding), or NULL (R code)
  #   - r_offset (dbl vec): constant added to the residual (length p), or
  #     NULL. Moves the targets of the score equations (pseudo-count
  #     shrinkage of thin cells: target share times weight, minus the data's)
  #
  # Returns: (list) par, resid (residual vector at par), iter, converged
  #----------------------------------------------------------------------------

  p <- length(par)
  free <- which(!fixed)
  wtot <- sum(vapply(blocks, function(b) sum(b$wh), numeric(1)))
  if (wtot <= 0) wtot <- 1

  # Compiled path: per block, the transposed utilities and their
  # exponentials, the weight columns (moment weights, then the hessian
  # weight) and the label sums, fixed across iterations
  if (!is.null(kernels)) {
    blocks <- lapply(blocks, function(b) {
      if (nrow(b$Zbase) == 0) return(b)
      b$W <- do.call(cbind, c(lapply(b$moments, function(mm) mm$w), list(b$wh)))
      b$WPhat <- crossprod(b$Phat, b$W)
      b$Zt <- t(b$Zbase)
      zmax <- matrixStats::rowMaxs(b$Zbase)
      b$EZt <- t(exp(b$Zbase - zmax))
      b$zspread <- max(zmax - matrixStats::rowMins(b$Zbase))
      b
    })
  }

  evaluate <- function(par, need_hess = TRUE) {
    r <- if (is.null(r_offset)) numeric(p) else r_offset
    H <- matrix(0, p, p)
    for (b in blocks) {
      n <- nrow(b$Zbase)
      if (n == 0) next
      # Parameters this block's S refers to (all of them unless idx is given)
      idx <- b$idx %||% seq_len(p)
      if (!is.null(kernels)) {
        q <- ncol(b$W)
        shift <- drop(b$S %*% par[idx])
        use_ez <- is.finite(b$zspread) && b$zspread + diff(range(shift)) < 600
        km <- kernels$logit_block(b$Zt, b$EZt, shift, b$W, b$S, q, use_ez, kernels$threads %||% 1L)
        for (m in seq_along(b$moments)) {
          r[idx] <- r[idx] + drop(crossprod(b$moments[[m]]$S, b$WPhat[, m] - km$WP[, m]))
        }
        if (need_hess) H[idx, idx] <- H[idx, idx] + crossprod(b$S, km$WP[, q] * b$S) - km$EE
        next
      }
      P <- calib_softmax_rows(b$Zbase + rep(drop(b$S %*% par[idx]), each = n))$P
      D <- b$Phat - P
      for (mm in b$moments) {
        r[idx] <- r[idx] + drop(crossprod(mm$S, colSums(mm$w * D)))
      }
      if (need_hess) {
        E <- P %*% b$S
        H[idx, idx] <- H[idx, idx] + crossprod(b$S, colSums(b$wh * P) * b$S) - crossprod(E, b$wh * E)
      }
    }
    list(r = r, H = H)
  }

  ev <- evaluate(par)
  iter <- 0
  converged <- length(free) == 0 || max(abs(ev$r[free])) / wtot < tol
  while (!converged && iter < max_iter) {
    iter <- iter + 1
    Hf <- ev$H[free, free, drop = FALSE]
    step <- tryCatch(solve(Hf + diag(1e-12 * max(1, max(abs(diag(Hf)))), length(free)), ev$r[free]),
                     error = function(e) ev$r[free] / pmax(diag(Hf), 1e-8))
    # Trust region: no constant moves by more than max_step per iteration
    # (keeps near-singular Jacobians in thin cells from jumping to +-Inf)
    big <- max(abs(step))
    if (big > max_step) step <- step * max_step / big
    # Damping: halve the step until the residual norm falls
    s <- 1
    r0 <- sqrt(sum(ev$r[free]^2))
    repeat {
      cand <- par
      cand[free] <- par[free] + s * step
      ev_c <- evaluate(cand)
      if (sqrt(sum(ev_c$r[free]^2)) < r0 || s < 1e-6) break
      s <- s / 2
    }
    par <- cand
    ev <- ev_c
    converged <- max(abs(ev$r[free])) / wtot < tol
  }

  list(par = par, resid = ev$r, iter = iter, converged = converged)
}



calib_fixed_constants <- function(blocks, par, always_fixed, floor_value = -30,
                                  target_offset = NULL) {

  #----------------------------------------------------------------------------
  # Decide which constants are free. A constant is unidentified (held at 0)
  # when no row in the blocks has the corresponding statistic; it is pushed
  # to floor_value (probability ~ exp(-30)) when rows exist but the labels
  # put no mass on it.
  #
  # Params:
  #   - blocks (list): solver blocks (see calib_solve_constants())
  #   - par (dbl vec): starting values
  #   - always_fixed (lgl vec): normalizations (e.g. Parent Only)
  #   - floor_value (dbl): value for constants with zero label mass
  #   - target_offset (dbl vec): added to the label mass of every constant
  #     (calib_solve_constants()'s r_offset), or NULL
  #
  # Returns: (list) par (adjusted start), fixed (lgl vec), n_floor (int),
  #   n_unidentified (int), unident, floored (lgl vecs)
  #----------------------------------------------------------------------------

  p <- length(par)
  support <- numeric(p)
  target <- if (is.null(target_offset)) numeric(p) else target_offset
  for (b in blocks) {
    if (nrow(b$Zbase) == 0) next
    idx <- b$idx %||% seq_len(p)
    support[idx] <- support[idx] + colSums(abs(b$S)) * nrow(b$Zbase)
    for (mm in b$moments) {
      target[idx] <- target[idx] + drop(crossprod(mm$S, colSums(mm$w * b$Phat)))
    }
  }
  wtot <- sum(vapply(blocks, function(b) sum(b$wh), numeric(1)))
  unident <- support == 0 & !always_fixed
  floored <- !unident & !always_fixed & target <= 1e-12 * max(wtot, 1)
  par[unident] <- 0
  par[floored] <- floor_value
  list(par = par, fixed = always_fixed | unident | floored,
       n_floor = sum(floored), n_unidentified = sum(unident),
       unident = unident, floored = floored)
}



calib_solve_care_constants <- function(prep, A, const, maps, tol = 1e-12, max_iter = 100,
                                       kernels = NULL) {

  #----------------------------------------------------------------------------
  # Exact constants layer of the non-caregiver care model, nest by nest:
  # delta_{e,c} (Parent Only = 0) matches the child-level care shares of the
  # children whose caregiver is observed in e (child weights); theta_{e,t} and
  # phi_e match the pairs' same-type shares by type and same-cell share in e
  # (care weights). Nests are independent because each unit enters only at
  # its observed nest.
  #
  # Params:
  #   - prep (list): prepared data with V parts
  #   - A (dbl matrix): booster margins at the observed nest
  #   - const (list): constants layer (starting values; caregiver part kept)
  #   - maps (list): calib_cell_maps()
  #   - tol, max_iter: solver settings
  #   - kernels (list): calib_care_kernels() or NULL (R code)
  #
  # Returns: (list) const (updated), resid (list by nest: share residuals
  #   of delta and of theta/phi), info (data frame of iterations, floors)
  #----------------------------------------------------------------------------

  nC <- maps$n_class; nT <- length(maps$types)
  p <- nC + nT + 1
  zero <- calib_empty_constants(maps)
  S1 <- cbind(diag(nC), matrix(0, nC, nT + 1))
  S2 <- cbind(maps$M1 + maps$M2, maps$Tm, maps$Fv)
  S2_c1 <- cbind(maps$M1, matrix(0, nC^2, nT + 1))
  S2_c2 <- cbind(maps$M2, matrix(0, nC^2, nT + 1))
  S2_cc <- cbind(matrix(0, nC^2, nC), maps$Tm, maps$Fv)
  always_fixed <- seq_len(p) == maps$po

  zbase <- lapply(prep$types, function(tp) {
    if (length(tp$nc) == 0) return(NULL)
    calib_care_obs_z(tp, A, zero, maps)
  })

  resid <- list()
  info <- list()
  for (e in 1:3) {
    blocks <- list()
    den_child <- 0; den_pair <- 0
    for (nm in names(prep$types)) {
      tp <- prep$types[[nm]]
      if (length(tp$nc) == 0) next
      sel <- which(tp$e_nc == e)
      if (length(sel) == 0) next
      rows <- tp$nc[sel]
      if (!tp$pair) {
        w <- tp$w_child[rows, 1]
        blocks[[nm]] <- list(Zbase = zbase[[nm]][sel, , drop = FALSE],
                             Phat = tp$lab_nc[sel, , drop = FALSE], S = S1, wh = w,
                             moments = list(list(w = w, S = S1)))
        den_child <- den_child + sum(w)
      } else {
        wc1 <- tp$w_child[rows, 1]; wc2 <- tp$w_child[rows, 2]; wp <- tp$w_care[rows]
        blocks[[nm]] <- list(Zbase = zbase[[nm]][sel, , drop = FALSE],
                             Phat = tp$lab_nc[sel, , drop = FALSE], S = S2, wh = (wc1 + wc2) / 2,
                             moments = list(list(w = wc1, S = S2_c1), list(w = wc2, S = S2_c2),
                                            list(w = wp, S = S2_cc)))
        den_child <- den_child + sum(wc1) + sum(wc2)
        den_pair <- den_pair + sum(wp)
      }
    }
    par0 <- c(const$delta[e, ], const$theta[e, ], const$phi[e])
    fx <- calib_fixed_constants(blocks, par0, always_fixed)
    sol <- calib_solve_constants(blocks, fx$par, fx$fixed, tol, max_iter, kernels = kernels)
    const$delta[e, ] <- sol$par[1:nC]
    const$theta[e, ] <- sol$par[nC + 1:nT]
    const$phi[e] <- sol$par[p]
    resid[[e]] <- list(
      share = if (den_child > 0) sol$resid[1:nC] / den_child else rep(0, nC),
      concordance = if (den_pair > 0) sol$resid[nC + 1:(nT + 1)] / den_pair else rep(0, nT + 1)
    )
    info[[e]] <- data.frame(nest = c('none', 'pt', 'ft')[e], iter = sol$iter,
                            converged = sol$converged, n_floor = fx$n_floor,
                            n_unidentified = fx$n_unidentified)
  }
  names(resid) <- c('none', 'pt', 'ft')
  list(const = const, resid = resid, info = do.call(rbind, info))
}



calib_cell_shrink_offset <- function(target, weight, n_fam, pooled, min_n, pseudo_n) {

  #----------------------------------------------------------------------------
  # Pseudo-count shrinkage of thin cells, as a shift of the score-equation
  # targets. A cell with 0 < n_fam < min_n families (unweighted) is fit to
  # the blended shares
  #   s* = (n_fam s_cell + pseudo_n s_pooled) / (n_fam + pseudo_n)
  # instead of its own shares s_cell: as if pseudo_n families with the pooled
  # shares had been added to it. The blend is strictly positive wherever the
  # pooled share is, so a thin cell's intercepts stay finite.
  #
  # Params:
  #   - target (dbl matrix): cells x statistics weighted label mass
  #       (weight x share) of every cell
  #   - weight (dbl vec): total weight of every cell
  #   - n_fam (int vec): unweighted families in every cell
  #   - pooled (dbl vec): pooled shares of the statistics
  #   - min_n (int): cells with fewer families are shrunk
  #   - pseudo_n (dbl): pseudo-count, in families
  #
  # Returns: (list) offset (cells x statistics change of the target mass; 0
  #   for cells that are not thin), thin (lgl vec)
  #----------------------------------------------------------------------------

  thin <- n_fam > 0 & n_fam < min_n
  offset <- matrix(0, nrow(target), ncol(target))
  for (g in which(thin)) {
    share <- target[g, ] / weight[g]
    blend <- (n_fam[g] * share + pseudo_n * pooled) / (n_fam[g] + pseudo_n)
    offset[g, ] <- weight[g] * (blend - share)
  }
  list(offset = offset, thin = thin)
}



calib_solve_care_cell_constants <- function(prep, const, maps, n_cells, min_n = 30, pseudo_n = 10,
                                            tol = 1e-12, max_iter = 100, kernels = NULL) {

  #----------------------------------------------------------------------------
  # Care intercepts by cell (maximum likelihood without trees): within each
  # nest, delta_{e,g,c} for every cell g of the CHILD (Parent Only = 0)
  # matches the child-level care shares of the children in that cell whose
  # caregiver is observed in e (child weights); the concordance constants
  # theta_{e,t} and phi_e stay pooled over cells and match the pairs'
  # same-type and same-cell shares in e (care weights). These are the score
  # equations of the weighted soft-label likelihood of an intercept-only
  # model, so the solution is its maximum likelihood estimate. The two
  # children of a pair row each use their own cell.
  #
  # Thin cells (fewer than min_n unweighted families with a child in the
  # cell and nest): targets blended with the nest's pooled shares
  # (calib_cell_shrink_offset()). Cells with no child in a nest keep the
  # nest's pooled intercepts (const$delta, the starting values).
  #
  # Params:
  #   - prep (list): prepared data with V parts and the children's cells
  #       (cc1, cc2 per type)
  #   - const (list): constants layer with the pooled solution (delta,
  #       theta, phi: starting values and fallback for empty cells)
  #   - maps (list): calib_cell_maps()
  #   - n_cells (int): number of cells
  #   - min_n (int), pseudo_n (dbl): shrinkage rule
  #   - tol, max_iter: solver settings
  #   - kernels (list): calib_care_kernels() or NULL (R code)
  #
  # Returns: (list) delta_cell (3 x n_cells x 13 array), theta, phi, info
  #   (df by nest and cell: n_fam, weight, thin, empty, n_floor), solver (df
  #   by nest: iter, converged), max_resid (largest share residual of the
  #   solved equations, relative to the cell's or the nest's weight)
  #----------------------------------------------------------------------------

  nC <- maps$n_class; nT <- length(maps$types); nK <- nT + 1
  G <- n_cells
  p <- nC * G + nK
  cols_of <- function(g) (g - 1L) * nC + seq_len(nC)
  kcols <- nC * G + seq_len(nK)
  zK1 <- matrix(0, nC, nK); zK2 <- matrix(0, nC^2, nK); zC2 <- matrix(0, nC^2, nC)
  KP <- cbind(maps$Tm, maps$Fv)
  always_fixed <- rep(FALSE, p)
  always_fixed[(seq_len(G) - 1L) * nC + maps$po] <- TRUE

  delta_cell <- array(0, c(3, G, nC), dimnames = list(c('none', 'pt', 'ft'), NULL, NULL))
  theta <- const$theta; phi <- const$phi
  info <- list(); solver <- list(); max_resid <- 0

  for (e in 1:3) {
    blocks <- list()
    target <- matrix(0, G, nC); weight <- numeric(G); fams <- vector('list', G)
    w_pair <- 0
    for (nm in names(prep$types)) {
      tp <- prep$types[[nm]]
      if (length(tp$nc) == 0) next
      sel_e <- which(tp$e_nc == e)
      if (length(sel_e) == 0) next
      g1 <- tp$cc1[tp$nc[sel_e]]
      g2 <- if (tp$pair) tp$cc2[tp$nc[sel_e]] else NULL
      key <- if (tp$pair) (g1 - 1L) * G + g2 else g1
      for (k in sort(unique(key))) {
        sel <- sel_e[key == k]
        rows <- tp$nc[sel]
        Phat <- tp$lab_nc[sel, , drop = FALSE]
        Zb <- tp$Vobs_nc[sel, , drop = FALSE]
        if (!tp$pair) {
          g <- k
          w <- tp$w_child[rows, 1]
          S <- cbind(diag(nC), zK1)
          blocks[[length(blocks) + 1]] <- list(Zbase = Zb, Phat = Phat, S = S, wh = w,
                                               idx = c(cols_of(g), kcols),
                                               moments = list(list(w = w, S = S)))
          target[g, ] <- target[g, ] + colSums(w * Phat)
          weight[g] <- weight[g] + sum(w)
          fams[[g]] <- c(fams[[g]], tp$fam[rows])
        } else {
          ga <- (k - 1L) %/% G + 1L; gb <- (k - 1L) %% G + 1L
          wc1 <- tp$w_child[rows, 1]; wc2 <- tp$w_child[rows, 2]; wp <- tp$w_care[rows]
          if (ga == gb) {
            blk <- list(S = cbind(maps$M1 + maps$M2, KP), idx = c(cols_of(ga), kcols),
                        moments = list(list(w = wc1, S = cbind(maps$M1, zK2)),
                                       list(w = wc2, S = cbind(maps$M2, zK2)),
                                       list(w = wp, S = cbind(zC2, KP))))
          } else {
            blk <- list(S = cbind(maps$M1, maps$M2, KP), idx = c(cols_of(ga), cols_of(gb), kcols),
                        moments = list(list(w = wc1, S = cbind(maps$M1, zC2, zK2)),
                                       list(w = wc2, S = cbind(zC2, maps$M2, zK2)),
                                       list(w = wp, S = cbind(zC2, zC2, KP))))
          }
          blocks[[length(blocks) + 1]] <- c(list(Zbase = Zb, Phat = Phat, wh = (wc1 + wc2) / 2), blk)
          target[ga, ] <- target[ga, ] + colSums(wc1 * (Phat %*% maps$M1))
          target[gb, ] <- target[gb, ] + colSums(wc2 * (Phat %*% maps$M2))
          weight[ga] <- weight[ga] + sum(wc1); weight[gb] <- weight[gb] + sum(wc2)
          fams[[ga]] <- c(fams[[ga]], tp$fam[rows]); fams[[gb]] <- c(fams[[gb]], tp$fam[rows])
          w_pair <- w_pair + sum(wp)
        }
      }
    }
    n_fam <- vapply(fams, function(f) length(unique(f)), integer(1))
    pooled <- if (sum(weight) > 0) colSums(target) / sum(weight) else rep(0, nC)
    sh <- calib_cell_shrink_offset(target, weight, n_fam, pooled, min_n, pseudo_n)
    r_off <- c(as.vector(t(sh$offset)), rep(0, nK))

    # Start (and value of cells without children in this nest): pooled
    par0 <- c(rep(const$delta[e, ], G), const$theta[e, ], const$phi[e])
    fx <- calib_fixed_constants(blocks, par0, always_fixed, target_offset = r_off)
    fx$par[fx$unident] <- par0[fx$unident]
    sol <- calib_solve_constants(blocks, fx$par, fx$fixed, tol, max_iter, kernels = kernels,
                                 r_offset = r_off)
    delta_cell[e, , ] <- matrix(sol$par[seq_len(nC * G)], G, nC, byrow = TRUE)
    theta[e, ] <- sol$par[kcols[seq_len(nT)]]
    phi[e] <- sol$par[p]

    free <- !fx$fixed
    den <- c(rep(pmax(weight, 1e-300), each = nC), rep(max(w_pair, 1e-300), nK))
    if (any(free)) max_resid <- max(max_resid, abs(sol$resid[free] / den[free]))
    floor_m <- matrix(fx$floored[seq_len(nC * G)], G, nC, byrow = TRUE)
    info[[e]] <- data.frame(nest = c('none', 'pt', 'ft')[e], cell = seq_len(G), n_fam = n_fam,
                            weight = weight, thin = sh$thin, empty = n_fam == 0,
                            n_floor = rowSums(floor_m))
    solver[[e]] <- data.frame(nest = c('none', 'pt', 'ft')[e], iter = sol$iter,
                              converged = sol$converged, n_floor = fx$n_floor,
                              n_unidentified = fx$n_unidentified)
  }
  list(delta_cell = delta_cell, theta = theta, phi = phi, info = do.call(rbind, info),
       solver = do.call(rbind, solver), max_resid = max_resid)
}



calib_care_cell_margin <- function(delta_cell, e, cell) {

  #----------------------------------------------------------------------------
  # Cell intercepts delta_{e,g,.} of a set of children.
  #
  # Params:
  #   - delta_cell (dbl array): 3 x n_cells x 13
  #   - e (int vec or int): nest of each child (1 none, 2 pt, 3 ft)
  #   - cell (int vec): cell of each child
  #
  # Returns: (dbl matrix) length(cell) x 13
  #----------------------------------------------------------------------------

  d <- dim(delta_cell)
  if (anyNA(cell) || any(cell < 1 | cell > d[2])) {
    stop('calib_care_cell_margin: child cells must be in 1..', d[2], ' (the cells of the fit).')
  }
  flat <- matrix(delta_cell, d[1] * d[2], d[3])
  flat[(cell - 1L) * d[1] + rep_len(e, length(cell)), , drop = FALSE]
}



calib_solve_caregiver_constants <- function(prep, const, maps, tol = 1e-12, max_iter = 100,
                                            kernels = NULL) {

  #----------------------------------------------------------------------------
  # Constants-only care model of caregiver units (memo Part 2.8): delta^cg by
  # class and by whether the caregiver works (Parent Only = 0) matches their
  # child-level care shares; phi^cg (pairs) matches their same-cell share.
  # V / lambda is the offset.
  #
  # Params:
  #   - prep (list): prepared data with V parts
  #   - const (list): constants layer (caregiver part updated)
  #   - maps (list): calib_cell_maps()
  #   - tol, max_iter: solver settings
  #   - kernels (list): calib_care_kernels() or NULL (R code)
  #
  # Returns: (list) const, resid (list by w: share and tie residuals), info
  #----------------------------------------------------------------------------

  nC <- maps$n_class
  p <- nC + 1
  S1 <- cbind(diag(nC), 0)
  S2 <- cbind(maps$M1 + maps$M2, maps$Fv)
  S2_c1 <- cbind(maps$M1, 0)
  S2_c2 <- cbind(maps$M2, 0)
  S2_cc <- cbind(matrix(0, nC^2, nC), maps$Fv)
  always_fixed <- seq_len(p) == maps$po

  resid <- list(); info <- list()
  for (g in 1:2) {
    blocks <- list()
    den_child <- 0; den_pair <- 0
    for (nm in names(prep$types)) {
      tp <- prep$types[[nm]]
      if (length(tp$cg_rows) == 0) next
      sel <- which(tp$w_work_cg == g - 1)
      if (length(sel) == 0) next
      rows <- tp$cg_rows[sel]
      if (!tp$pair) {
        w <- tp$w_child[rows, 1]
        blocks[[nm]] <- list(Zbase = tp$Vobs_cg[sel, , drop = FALSE],
                             Phat = tp$lab_cg[sel, , drop = FALSE], S = S1, wh = w,
                             moments = list(list(w = w, S = S1)))
        den_child <- den_child + sum(w)
      } else {
        wc1 <- tp$w_child[rows, 1]; wc2 <- tp$w_child[rows, 2]; wp <- tp$w_care[rows]
        blocks[[nm]] <- list(Zbase = tp$Vobs_cg[sel, , drop = FALSE],
                             Phat = tp$lab_cg[sel, , drop = FALSE], S = S2, wh = (wc1 + wc2) / 2,
                             moments = list(list(w = wc1, S = S2_c1), list(w = wc2, S = S2_c2),
                                            list(w = wp, S = S2_cc)))
        den_child <- den_child + sum(wc1) + sum(wc2)
        den_pair <- den_pair + sum(wp)
      }
    }
    par0 <- c(const$delta_cg[g, ], const$phi_cg[g])
    fx <- calib_fixed_constants(blocks, par0, always_fixed)
    sol <- calib_solve_constants(blocks, fx$par, fx$fixed, tol, max_iter, kernels = kernels)
    const$delta_cg[g, ] <- sol$par[1:nC]
    const$phi_cg[g] <- sol$par[p]
    resid[[g]] <- list(share = if (den_child > 0) sol$resid[1:nC] / den_child else rep(0, nC),
                       tie = if (den_pair > 0) sol$resid[p] / den_pair else 0)
    info[[g]] <- data.frame(w = c('not_working', 'working')[g], iter = sol$iter,
                            converged = sol$converged, n_floor = fx$n_floor,
                            n_unidentified = fx$n_unidentified)
  }
  names(resid) <- c('not_working', 'working')
  list(const = const, resid = resid, info = do.call(rbind, info))
}



calib_care_xgb_params <- function(control) {

  #----------------------------------------------------------------------------
  # xgboost parameters of the care booster (custom objective, 13 outputs).
  #
  # Params:
  #   - control (list): inner-loop control
  #
  # Returns: (list) xgboost params
  #----------------------------------------------------------------------------

  list(max_depth = control$care_max_depth, eta = control$care_eta,
       min_child_weight = control$care_min_child_weight, subsample = control$care_subsample,
       colsample_bytree = control$care_colsample, lambda = control$care_reg_lambda,
       num_class = 13, base_score = 0, disable_default_eval_metric = 1,
       nthread = control$nthread)
}



calib_fit_care <- function(prep, maps, control, structure = NULL) {

  #----------------------------------------------------------------------------
  # Step 1: fit a(X) and the constants layer to the labels at the observed
  # nests, plus the caregiver-unit constants.
  #
  # New structure (structure = NULL): grow the booster in blocks of
  # control$block_rounds rounds with the custom objective, re-solving the
  # constants exactly after each block. Stop when the weighted mean TV to the
  # labels reaches control$tv_target, when it improves by less than
  # control$tv_plateau over the last control$plateau_rounds rounds, or at
  # control$max_rounds.
  #
  # Frozen structure (structure = care part of a previous fit): replay the
  # same number of rounds on the stored splits, recomputing every tree's leaf
  # values by xgboost's Newton step on the current objective (current V,
  # lambda), with the constants re-solved at the same block points. A
  # constants-only reference (no trees) is refit as constants only.
  #
  # Cell intercepts (control$care_cells): no booster; intercepts by nest,
  # care option and the child's cell (calib_solve_care_cell_constants()),
  # returned as the margin A, with pooled concordance constants.
  #
  # Params:
  #   - prep (list): prepared data with V parts
  #   - maps (list): calib_cell_maps()
  #   - control (list): inner-loop control
  #   - structure (list): NULL, or list(structure, block_rounds) from a
  #     previous fit's $care
  #
  # Returns: (list) structure (tree table or NULL), leafval, A (booster
  #   margins at the observed nest), const, n_rounds, stop_reason, history
  #   (data frame: rounds, tv, ll), resid, info, cells (NULL, or the cell
  #   table and largest residual of the cell solve)
  #----------------------------------------------------------------------------

  nB <- nrow(prep$x_obs)
  A <- matrix(0, nB, maps$n_class)
  const <- calib_empty_constants(maps)
  prep <- calib_care_gradient_cache(prep, maps)
  kernels <- calib_kernels_for(control)
  solve_const <- function(A, const) {
    calib_solve_care_constants(prep, A, const, maps, control$const_tol, control$const_max_iter,
                               kernels)
  }
  sc <- solve_const(A, const)
  const <- sc$const
  st0 <- calib_care_fit_stats(prep, A, const, maps)
  history <- data.frame(rounds = 0, tv = st0$tv, ll = st0$ll)
  if (control$verbose) {
    cat(sprintf('  care: constants only: TV %.4f, LL %.5f\n', st0$tv, st0$ll))
  }

  tree_struct <- NULL
  leafval <- NULL
  n_rounds <- 0
  stop_reason <- 'constants only'
  block <- control$block_rounds

  cells <- NULL
  if (isTRUE(control$care_cells)) {

    #--- Intercepts by the child's cell instead of the booster (maximum
    # likelihood without trees). The cell intercepts are carried as the
    # per-child margin A (the booster's place in the utility); the pooled
    # delta is then 0 and theta / phi stay pooled
    if (!is.null(structure$structure)) {
      stop('calib_fit_care: care_cells = TRUE cannot be combined with a tree structure; ',
           'use a constants-only reference fit.')
    }
    cells <- calib_solve_care_cell_constants(prep, const, maps, prep$n_care_cells,
                                             control$cell_min_n, control$cell_pseudo_n,
                                             control$const_tol, control$const_max_iter, kernels)
    const$delta_pooled <- const$delta
    const$delta[] <- 0
    const$delta_cell <- cells$delta_cell
    const$theta <- cells$theta
    const$phi <- cells$phi
    for (tp in prep$types) {
      if (length(tp$nc) == 0) next
      A[tp$b1, ] <- calib_care_cell_margin(cells$delta_cell, tp$e_nc, tp$cc1[tp$nc])
      if (tp$pair) A[tp$b2, ] <- calib_care_cell_margin(cells$delta_cell, tp$e_nc, tp$cc2[tp$nc])
    }
    stop_reason <- 'cell intercepts'

  } else if (is.null(structure) && control$max_rounds > 0) {

    #--- Grow a new booster (custom objective). One xgb.train() call; a
    # post-iteration callback re-solves the constants every block_rounds
    # rounds and applies the stopping rules
    params <- calib_care_xgb_params(control)
    dtrain <- xgboost::xgb.DMatrix(prep$x_obs, label = rep(0, nB))
    env <- new.env()
    env$const <- const
    env$history <- history
    env$stop_reason <- 'max_rounds'
    env$A <- A
    obj <- function(preds, dtrain) {
      Am <- matrix(preds, ncol = maps$n_class, byrow = TRUE)
      gh <- calib_care_gradients(prep, Am, env$const, maps, control$care_hess_factor, kernels)
      list(grad = as.vector(t(gh$grad)), hess = as.vector(t(gh$hess)))
    }
    block_cb <- function(env_xgb = parent.frame(), finalize = FALSE) {
      it <- env_xgb$iteration
      if (finalize || (it %% block != 0 && it < control$max_rounds)) return(invisible(NULL))
      A <- predict(env_xgb$bst, dtrain, outputmargin = TRUE, reshape = TRUE)
      env$const <- solve_const(A, env$const)$const
      st <- calib_care_fit_stats(prep, A, env$const, maps)
      env$history <- rbind(env$history, data.frame(rounds = it, tv = st$tv, ll = st$ll))
      env$A <- A
      if (control$verbose && (it %% (5 * block) == 0)) {
        cat(sprintf('  care: %4d rounds: TV %.4f, LL %.5f\n', it, st$tv, st$ll))
      }
      h <- env$history
      back <- which(h$rounds <= it - control$plateau_rounds)
      if (st$tv <= control$tv_target) {
        env$stop_reason <- 'tv_target'
        env_xgb$stop_condition <- TRUE
      } else if (length(back) > 0 && h$tv[max(back)] - st$tv < control$tv_plateau) {
        env$stop_reason <- 'plateau'
        env_xgb$stop_condition <- TRUE
      }
      invisible(NULL)
    }
    attr(block_cb, 'call') <- quote(calib_care_block_callback())
    attr(block_cb, 'name') <- 'cb.calib_care_block'
    set.seed(control$seed)
    bst <- xgboost::xgb.train(params = params, data = dtrain, nrounds = control$max_rounds,
                              obj = obj, callbacks = list(block_cb), verbose = 0)
    n_rounds <- max(env$history$rounds)
    stop_reason <- env$stop_reason
    history <- env$history
    A <- env$A
    const <- env$const

    # Convert to tree tables; all later margins come from the tables
    tr <- calib_extract_trees(bst, colnames(prep$x_obs), maps$n_class)
    tree_struct <- tr$structure
    leafval <- tr$leafval
    A_tab <- calib_tree_margin(tree_struct, leafval, prep$x_obs, kernels = kernels)
    gap <- max(abs(A_tab - A))
    if (gap > 1e-3) {
      warning('calib_fit_care: tree-table margins differ from xgboost predictions by ', signif(gap, 3),
              ' (split ties at float precision?); the tables are used.')
    }
    A <- A_tab

  } else if (!is.null(structure$structure)) {

    #--- Frozen structure: replay the rounds, refitting leaf values
    tree_struct <- structure$structure
    block <- structure$block_rounds
    n_rounds <- tree_struct$n_rounds
    G <- tree_struct$n_class
    leafval <- matrix(0, nrow(tree_struct$feature), tree_struct$n_trees)
    # Features rounded to float32 once (calib_tree_leaves() would round them
    # in every round)
    x32 <- calib_float32(prep$x_obs)
    x32_t <- if (!is.null(kernels)) t(x32) else NULL
    for (r in seq_len(n_rounds)) {
      trees <- (r - 1L) * G + seq_len(G)
      lf <- calib_tree_leaves(tree_struct, x32, trees, x_float32 = TRUE, kernels = kernels, x_t = x32_t)
      gh <- calib_care_gradients(prep, A, const, maps, control$care_hess_factor, kernels)
      upd <- calib_round_leaf_values(tree_struct, lf, gh$grad, gh$hess, control$care_eta,
                                     control$care_reg_lambda, kernels)
      leafval[, trees] <- upd$leafval
      A <- A + upd$delta
      if (r %% block == 0 || r == n_rounds) {
        const <- solve_const(A, const)$const
      }
    }
    st <- calib_care_fit_stats(prep, A, const, maps)
    history <- rbind(history, data.frame(rounds = n_rounds, tv = st$tv, ll = st$ll))
    stop_reason <- 'frozen structure'
  }

  # Final exact constants (Step 4, care part) and caregiver-unit constants.
  # With cell intercepts the cell solve above is final (a pooled re-solve
  # would undo the shrinkage of thin cells)
  if (is.null(cells)) {
    sc <- solve_const(A, const)
    const <- sc$const
  } else {
    sc$info <- cells$solver
  }
  cg <- calib_solve_caregiver_constants(prep, const, maps, control$const_tol, control$const_max_iter,
                                        kernels)
  const <- cg$const
  if (!all(sc$info$converged) || !all(cg$info$converged)) {
    warning('calib_fit_care: constants solver did not converge (see $care$solver and ',
            '$care$solver_cg); exactness residuals are reported in $exactness.')
  }
  st <- calib_care_fit_stats(prep, A, const, maps)
  if (control$verbose) {
    cat(sprintf('  care: %d rounds (%s): TV %.4f (target %.4f), LL %.5f\n',
                n_rounds, stop_reason, st$tv, control$tv_target, st$ll))
  }

  list(structure = tree_struct, leafval = leafval, block_rounds = block, A = A, const = const,
       n_rounds = n_rounds, stop_reason = stop_reason, history = history, tv = st$tv, ll = st$ll,
       tv_by_type = st$tv_by_type, resid = sc$resid, resid_cg = cg$resid,
       info = sc$info, info_cg = cg$info,
       cells = if (is.null(cells)) NULL else list(info = cells$info, max_resid = cells$max_resid))
}
