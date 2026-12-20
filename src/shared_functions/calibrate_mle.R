#------------------------------------------------------------------------------
# calibrate_mle.R
#
# Maximum likelihood counterpart of the outer loop (calibrate_outer.R), for
# the intercept-only calibration experiments: instead of choosing (beta, rho,
# lambda) to hit elasticity targets, choose them to maximize the model's
# log-likelihood, with the intercepts profiled out by the inner loop at every
# candidate (fit_calibration_inner(): care within the observed nest, then
# employment given the inclusive values).
#
# Log-likelihood (weights as in the inner-loop fits):
#   care        sum over unit rows of w_care x sum_c label_c log P(c | e_obs)
#               (soft labels; joint cells for pair rows; caregiver units
#               included, they have their own care constants)
#   employment  sum over real non-caregiver families of W_f log P_f(e_obs)
#
# Called from: tests/analyze_calib_mle_experiments.R, tests
#------------------------------------------------------------------------------



calib_loglik <- function(fit, data, pred = NULL) {

  #----------------------------------------------------------------------------
  # Log-likelihood of a fitted inner loop on its data.
  #
  # Params:
  #   - fit (calib_inner_fit): fit_calibration_inner() result
  #   - data (list): inner-loop data with labels and weights
  #   - pred (list): predict_calibration_inner(fit, data), or NULL
  #
  # Returns: (list) care, care_caregiver, employment (weighted sums; care
  #   excludes caregiver units), total (their sum), w_care, w_care_caregiver,
  #   w_emp (weight totals, for per-unit means)
  #----------------------------------------------------------------------------

  if (is.null(pred)) pred <- predict_calibration_inner(fit, data, margins = fit$margins)
  states <- c('none', 'pt', 'ft')
  out <- c(care = 0, care_caregiver = 0, employment = 0, w_care = 0, w_care_caregiver = 0, w_emp = 0)
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    pr <- pred[[type]]$probs
    catalog <- get_choice_catalog(if (ncol(pr$p) == 507) 2 else 1)
    e_obs <- match(as.character(d$e_obs), states)
    cg <- rep_len(as.logical(d$caregiver %||% FALSE), nrow(pr$p))

    # Care: cross-entropy of the labels and the model within the observed nest
    ll_row <- numeric(nrow(pr$p))
    for (e in 1:3) {
      r <- which(e_obs == e)
      if (length(r) == 0) next
      P <- pr$p_care_given_emp[r, catalog$employment_choice == states[e], drop = FALSE]
      L <- d$labels[r, , drop = FALSE]
      term <- L * log(pmax(P, 1e-300))
      term[L == 0] <- 0
      ll_row[r] <- rowSums(term)
    }
    out['care'] <- out['care'] + sum((d$w_care * ll_row)[!cg])
    out['care_caregiver'] <- out['care_caregiver'] + sum((d$w_care * ll_row)[cg])
    out['w_care'] <- out['w_care'] + sum(d$w_care[!cg])
    out['w_care_caregiver'] <- out['w_care_caregiver'] + sum(d$w_care[cg])

    # Employment: a family's rows share P_f(e) and their w_emp sum to W_f
    pe <- pr$p_emp[cbind(seq_along(e_obs), e_obs)]
    out['employment'] <- out['employment'] + sum((d$w_emp * log(pmax(pe, 1e-300)))[!cg])
    out['w_emp'] <- out['w_emp'] + sum(d$w_emp[!cg])
  }
  c(as.list(out), list(total = out[['care']] + out[['care_caregiver']] + out[['employment']]))
}



calibrate_mle <- function(data, start, control = list(), max_evals = 200,
                          bounds = list(rho = c(1e-4, 0.5 - 1e-4), lambda = c(0.05, 1)),
                          bound_tol = 1e-3) {

  #----------------------------------------------------------------------------
  # Maximum likelihood estimate of (beta, rho, lambda), intercepts profiled
  # out. Meant for inner loops without trees (control max_rounds = 0 or
  # care_cells, emp_max_rounds = 0), whose profile likelihood is smooth.
  # L-BFGS-B on (log beta, rho, lambda) with box bounds on rho and lambda
  # (those of calibrate_outer()) and numerical gradients.
  #
  # Params:
  #   - data (list): inner-loop data
  #   - start (num vec): named beta, rho, lambda
  #   - control (list): fit_calibration_inner() control
  #   - max_evals (int): cap on likelihood evaluations (inner-loop fits); at
  #       the cap the best point so far is used
  #   - bounds (list): rho and lambda ranges
  #   - bound_tol (dbl): a parameter within this distance of a bound is
  #       reported as binding
  #
  # Returns: (list) par (beta, rho, lambda), fit, loglik (calib_loglik()),
  #   elasticities (untargeted), binding (chr vec of bounds that bind),
  #   trace (df), optim
  #----------------------------------------------------------------------------

  control$verbose <- control$verbose %||% FALSE
  to_par <- function(x) c(beta = exp(x[[1]]), rho = x[[2]], lambda = x[[3]])
  lower <- c(-Inf, bounds$rho[1], bounds$lambda[1])
  upper <- c(Inf, bounds$rho[2], bounds$lambda[2])
  x0 <- pmin(pmax(c(log(start[['beta']]), start[['rho']], start[['lambda']]), lower), upper)

  trace <- list()
  best <- list(ll = -Inf, x = x0)
  scale <- NULL
  objective <- function(x) {
    if (length(trace) >= max_evals) {
      stop(structure(class = c('calib_outer_stop', 'error', 'condition'),
                     list(message = paste('cap of', max_evals, 'evaluations'), call = NULL)))
    }
    p <- to_par(x)
    f <- fit_calibration_inner(data, p[['beta']], p[['rho']], p[['lambda']], control = control)
    ll <- calib_loglik(f, data)
    # Mean log-likelihood per unit of weight (keeps the optimizer's
    # tolerances meaningful)
    if (is.null(scale)) scale <<- ll$w_care + ll$w_care_caregiver + ll$w_emp
    val <- ll$total / scale
    trace[[length(trace) + 1]] <<- c(p, care = ll$care, care_caregiver = ll$care_caregiver,
                                     employment = ll$employment, total = ll$total)
    cat(sprintf('  MLE eval %d: beta %.5g rho %.4f lambda %.4f | LL care %.6g emp %.6g total %.8g\n',
                length(trace), p[['beta']], p[['rho']], p[['lambda']], ll$care + ll$care_caregiver,
                ll$employment, ll$total))
    if (is.finite(val) && val > best$ll) best <<- list(ll = val, x = x)
    if (!is.finite(val)) 1e6 else -val
  }
  opt <- tryCatch(
    optim(x0, objective, method = 'L-BFGS-B', lower = lower, upper = upper,
          control = list(parscale = c(1, 0.1, 0.1), ndeps = rep(1e-3, 3), factr = 1e8,
                         maxit = max_evals)),
    calib_outer_stop = function(e) {
      cat('MLE: stopped,', conditionMessage(e), '; using the best point\n')
      list(par = best$x, value = -best$ll, convergence = 1L, message = conditionMessage(e))
    }
  )
  # Finite-difference evaluations can be marginally better than the
  # optimizer's last iterate; keep the best point seen
  x <- if (best$ll > -opt$value) best$x else opt$par
  par <- to_par(x)
  fit <- fit_calibration_inner(data, par[['beta']], par[['rho']], par[['lambda']], control = control)
  el <- calib_elasticities(fit, data, margins = fit$margins)
  binding <- c(
    if (par[['rho']] <= bounds$rho[1] + bound_tol) 'rho at lower bound',
    if (par[['rho']] >= bounds$rho[2] - bound_tol) 'rho at upper bound',
    if (par[['lambda']] <= bounds$lambda[1] + bound_tol) 'lambda at lower bound',
    if (par[['lambda']] >= bounds$lambda[2] - bound_tol) 'lambda at upper bound'
  )
  list(par = par, fit = fit, loglik = calib_loglik(fit, data), elasticities = el,
       binding = binding %||% character(0), trace = as_tibble(do.call(rbind, trace)), optim = opt)
}
