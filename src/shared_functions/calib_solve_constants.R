#------------------------------------------------------------------------------
# calib_solve_constants.R
#
# Exact solver for unpenalized constants in row-wise logits, used for the
# employment model's constants by targeting group and by income quintile
# (calib_solve_employment_constants.R): the constants solve "model share =
# observed share" (the score equations of the weighted likelihood) by damped
# Newton steps. With it: the stabilized row-wise softmax, the rule for which
# constants are free, and the pseudo-count shrinkage of thin cells.
#
# Called from: calib_solve_employment_constants.R, fit_inversion_employment.R,
#   run_calibration_inversion()
#------------------------------------------------------------------------------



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



calib_solve_constants <- function(blocks, par, fixed, tol = 1e-12, max_iter = 200, max_step = 2,
                                  r_offset = NULL) {

  #----------------------------------------------------------------------------
  # Exact solve of the score equations of a set of unpenalized constants in
  # row-wise logits, by damped Newton steps.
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

  evaluate <- function(par, need_hess = TRUE) {
    r <- if (is.null(r_offset)) numeric(p) else r_offset
    H <- matrix(0, p, p)
    for (b in blocks) {
      n <- nrow(b$Zbase)
      if (n == 0) next
      # Parameters this block's S refers to (all of them unless idx is given)
      idx <- b$idx %||% seq_len(p)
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
