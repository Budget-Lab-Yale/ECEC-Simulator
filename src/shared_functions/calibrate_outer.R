#------------------------------------------------------------------------------
# calibrate_outer.R
#
# The three target elasticities of a fitted or inverted model
# (calib_elasticities(), used by both calibration methods), and the outer
# loop of the older method (--calib-method redesign; calibrate_outer()): the
# search for (beta, rho, lambda) that hits the targets with the care and
# employment tree structures frozen at a reference fit. The default
# inversion calibration searches with calibrate_outer_inversion()
# (invert_calibration_alphas.R) and calls calib_elasticities() here.
#
#   (a) own-price participation elasticity of paid center care: out-of-pocket
#       cost of High- and Low-Priced Center-Based care +1% (each child's
#       share of the pair's cost), outcome = children in those options, child
#       weights, caregiver units (children with no parent in the household)
#       excluded, as in (b) and (c)
#       (or, as center_hours, outcome = center child-hours, the hours option
#       of target (a))
#   (b) employment w.r.t. care cost: all out-of-pocket costs +1% (incl. the
#       3+ family budget term), outcome = caregiver employment share,
#       family weights, caregiver units excluded
#   (c) hours w.r.t. income: lump sum of 1% of expected income added to every
#       choice, outcome = expected caregiver annual work hours, family
#       weights, caregiver units excluded
#
# Called from: run_calibration_redesign() (calibrate_outer()); run_calibration_inversion()
# and calibrate_outer_inversion() (calib_elasticities())
#------------------------------------------------------------------------------



calib_elasticities <- function(fit, data, pert = 0.01, margins = NULL) {

  #----------------------------------------------------------------------------
  # The three target elasticities of a fitted inner loop.
  #
  # Params:
  #   - fit (calib_inner_fit): fit_calibration_inner() result
  #   - data (list): build_calibration_inner_data() output (NI incl. budget
  #       term B; NI_raw without it when apply_budget_term() was used)
  #   - pert (dbl): proportional perturbation
  #   - margins (list): care margins of fit on data (fit$margins), or NULL
  #
  # Returns: (list) center_participation, center_hours, employment_cost,
  #   hours_income, plus the baseline levels
  #----------------------------------------------------------------------------

  center_types <- c('High-Priced Center-Based', 'Low-Priced Center-Based')
  base <- predict_calibration_inner(fit, data, margins = margins)
  margins <- base$margins

  ni_a <- list(); ni_b <- list(); ni_c <- list()
  for (type in setdiff(names(base), 'margins')) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    emp <- match(catalog$employment_choice, c('none', 'pt', 'ft'))
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI

    # (a) center out-of-pocket cost of each child
    cc <- d$oop1 * outer(rep(1, nrow(d$NI)), as.numeric(catalog$child1_ecec_type %in% center_types))
    if (!is.null(d$oop2)) {
      cc <- cc + d$oop2 * outer(rep(1, nrow(d$NI)), as.numeric(catalog$child2_ecec_type %in% center_types))
    }
    ni_a[[type]] <- d$NI - pert * cc

    # (b) every out-of-pocket cost, incl. the other children's (B)
    ni_b[[type]] <- d$NI - pert * (d$C + B)

    # (c) lump sum of pert x expected income (Y = NI + C + B)
    Y <- d$NI + d$C + B
    EY <- rowSums(base[[type]]$probs$p * Y)
    ni_c[[type]] <- d$NI + pert * EY
  }
  pa <- predict_calibration_inner(fit, data, NI = ni_a, margins = margins)
  pb <- predict_calibration_inner(fit, data, NI = ni_b, margins = margins)
  pcx <- predict_calibration_inner(fit, data, NI = ni_c, margins = margins)

  # Annual care hours of each child in each choice (0 outside center care)
  center_hours_of <- function(catalog, slot) {
    type_col <- if (slot == 1) catalog$child1_ecec_type else catalog$child2_ecec_type
    hours_col <- if (slot == 1) catalog$child1_hours_choice else catalog$child2_hours_choice
    h <- unname(HOURS_ANNUAL[as.character(hours_col)])
    ifelse(type_col %in% center_types & !is.na(h), h, 0)
  }

  agg <- function(pred) {
    center <- 0; center_h <- 0; emp <- 0; hours <- 0; w_emp_tot <- 0
    for (type in setdiff(names(pred), 'margins')) {
      d <- data[[type]]
      p <- pred[[type]]$probs$p
      catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
      wc <- if (is.matrix(d$w_child)) d$w_child else cbind(d$w_child)
      # Caregiver units are outside all three targets (children's weights set
      # to 0 here for (a); rows dropped below for (b) and (c))
      keep <- !d$caregiver
      wc <- wc * as.numeric(keep)
      center <- center + sum(wc[, 1] * rowSums(p[, catalog$child1_ecec_type %in% center_types, drop = FALSE]))
      center_h <- center_h + sum(wc[, 1] * (p %*% center_hours_of(catalog, 1)))
      if (!is.null(d$oop2)) {
        center <- center + sum(wc[, 2] * rowSums(p[, catalog$child2_ecec_type %in% center_types, drop = FALSE]))
        center_h <- center_h + sum(wc[, 2] * (p %*% center_hours_of(catalog, 2)))
      }
      working <- catalog$employment_choice != 'none'
      emp <- emp + sum(d$w_emp[keep] * rowSums(p[keep, working, drop = FALSE]))
      hours <- hours + sum(d$w_emp[keep] * rowSums(p[keep, , drop = FALSE] * d$work_hours[keep, , drop = FALSE]))
      w_emp_tot <- w_emp_tot + sum(d$w_emp[keep])
    }
    c(center = center, center_h = center_h, emp = emp / w_emp_tot, hours = hours)
  }
  a0 <- agg(base); aa <- agg(pa); ab <- agg(pb); ac <- agg(pcx)

  list(
    center_participation = log(aa[['center']] / a0[['center']]) / log(1 + pert),
    center_hours         = log(aa[['center_h']] / a0[['center_h']]) / log(1 + pert),
    employment_cost      = log(ab[['emp']] / a0[['emp']]) / log(1 + pert),
    hours_income         = (ac[['hours']] / a0[['hours']] - 1) / pert,
    levels               = a0,
    margins              = margins
  )
}



calibrate_outer <- function(data, targets, start, control = list(), max_evals = 60,
                            fixed_lambda = NULL, stop_tol = CALIB_OUTER_STOP_TOL,
                            stall_window = CALIB_OUTER_STALL_WINDOW,
                            stall_rel = CALIB_OUTER_STALL_REL) {

  #----------------------------------------------------------------------------
  # Finds (beta, rho, lambda) whose inner-loop fit hits the three targets.
  # The reference fit at `start` selects the tree structures; candidates are
  # frozen-structure refits (leaf values and constants refit). The structure
  # is then re-selected at the solution and the elasticities reported.
  #
  # Params:
  #   - data (list): build_calibration_inner_data() output
  #   - targets (num vec): named center_participation (or center_hours),
  #       employment_cost, hours_income
  #   - start (num vec): named beta, rho, lambda (reference point)
  #   - control (list): fit_calibration_inner() control
  #   - max_evals (int): cap on objective evaluations (inner-loop refits);
  #       at the cap the best point so far is used
  #   - fixed_lambda (dbl): hold lambda at this value and search beta and rho
  #       only (NULL = search lambda too)
  #   - stop_tol (dbl): stop once the squared relative target error is below
  #       this (3e-4: every target within about 1%)
  #   - stall_window (int), stall_rel (dbl): stop when the best error has
  #       improved by less than stall_rel (relative) over the last
  #       stall_window evaluations (targets not jointly reachable)
  #
  # Returns: (list) par (beta, rho, lambda), fit (re-selected at par),
  #   elasticities (at par), reference (fit at start), trace (df)
  #----------------------------------------------------------------------------

  if (!is.null(fixed_lambda)) start[['lambda']] <- fixed_lambda
  cat('Outer loop: reference fit at beta =', start[['beta']], 'rho =', start[['rho']],
      'lambda =', start[['lambda']], '\n')
  ref <- fit_calibration_inner(data, start[['beta']], start[['rho']], start[['lambda']], control = control)

  # Unconstrained parameters: log beta, rho in (0, 0.5), lambda in (0.05, 1)
  # (lambda dropped from the search when fixed)
  to_par <- function(x) c(beta = exp(x[1]), rho = 0.5 * plogis(x[2]),
                          lambda = if (is.null(fixed_lambda)) 0.05 + 0.95 * plogis(x[3]) else fixed_lambda)
  from_par <- function(p) {
    x <- c(log(p[['beta']]), qlogis(p[['rho']] / 0.5))
    if (is.null(fixed_lambda)) x <- c(x, qlogis((p[['lambda']] - 0.05) / 0.95))
    x
  }

  trace <- list()
  best <- list(err = Inf, x = from_par(start))
  best_hist <- numeric(0)   # best error after each evaluation
  stop_search <- function(reason) {
    stop(structure(class = c('calib_outer_stop', 'error', 'condition'),
                   list(message = reason, call = NULL)))
  }
  objective <- function(x) {
    # Stop at the evaluation cap (optim's maxit counts Nelder-Mead
    # iterations, each of which can take several evaluations)
    if (length(trace) >= max_evals) {
      stop_search(paste('cap of', max_evals, 'evaluations'))
    }
    p <- to_par(x)
    f <- fit_calibration_inner(data, p[['beta']], p[['rho']], p[['lambda']], structure = ref, control = control)
    el <- calib_elasticities(f, data, margins = f$margins)
    got <- unlist(el[names(targets)])
    err <- sum(((got - targets) / targets)^2)
    trace[[length(trace) + 1]] <<- c(p, got, err = err)
    cat(sprintf('  eval %d: beta %.4g rho %.4f lambda %.3f | (a) %.3f (b) %.3f (c) %.3f | err %.2e\n',
                length(trace), p[['beta']], p[['rho']], p[['lambda']],
                got[1], got[2], got[3], err))
    if (is.finite(err) && err < best$err) best <<- list(err = err, x = x)
    best_hist <<- c(best_hist, best$err)

    # Early stops: targets hit, or no real progress over the last window
    n <- length(best_hist)
    if (best$err < stop_tol) {
      stop_search(sprintf('targets within tolerance (err %.2e < %.1e)', best$err, stop_tol))
    }
    if (n > stall_window && is.finite(best_hist[n - stall_window]) &&
        (best_hist[n - stall_window] - best_hist[n]) < stall_rel * best_hist[n - stall_window]) {
      stop_search(sprintf('stalled (best err improved < %.1f%% over %d evaluations)',
                          100 * stall_rel, stall_window))
    }
    if (!is.finite(err)) 1e6 else err
  }
  opt <- tryCatch(
    optim(from_par(start), objective, method = 'Nelder-Mead',
          control = list(maxit = 10 * max_evals, reltol = 1e-6)),
    calib_outer_stop = function(e) {
      cat('Outer loop: stopped,', conditionMessage(e), '; using the best point (err',
          signif(best$err, 3), ')\n')
      list(par = best$x, value = best$err, convergence = 1L, message = conditionMessage(e))
    }
  )
  par <- to_par(opt$par)

  cat('Outer loop: re-selecting tree structures at the solution\n')
  fit <- fit_calibration_inner(data, par[['beta']], par[['rho']], par[['lambda']], control = control)
  el <- calib_elasticities(fit, data, margins = fit$margins)

  list(par = par, fit = fit, elasticities = el, reference = ref,
       trace = as_tibble(do.call(rbind, trace)), optim = opt)
}
