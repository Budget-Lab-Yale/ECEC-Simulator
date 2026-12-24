#------------------------------------------------------------------------------
# invert_calibration_alphas.R
#
# Per-family alpha inversion for the nested-logit demand model: the core of
# the inversion calibration, the default method (run_calibration_inversion()).
# Instead of fitting preference
# terms as functions of features, every calibration row gets its own
# preference terms, solved in closed form so that the model reproduces given
# target probabilities exactly at baseline budgets, for any (beta, rho,
# lambda):
#
#   care:        alpha^C_f(e, c) = lambda log q_f(c | e) - V_f(e, c)
#   employment:  a_f(e) = log P_f(e) - log P_f(none)
#                         - lambda (I_f(e) - I_f(none)),      a_f(none) = 0
#
# q_f(c | e): target care distribution within work state e; P_f(e): target
# employment probability; V = beta u_rho(net income at baseline); I: the
# inclusive values at the inverted care terms (family-averaged over pair rows
# for 3+ child families, as in compute_nested_probs()). With q normalized
# within each nest, U = lambda log q at baseline and I = 0, so a_f(e) is the
# target log odds. Caregiver units keep their pinned employment state.
#
# The result (class 'calib_inversion_fit') is read by
# predict_calibration_inner(), so calib_elasticities() and
# export_nested_demand() run unchanged on it.
#
# Also here: calibrate_outer_inversion(), the damped Gauss-Newton search for
# (beta, rho, lambda) with nothing refit.
#
# Called from: run_calibration_inversion() (2a), tests/analyze_calib_alpha_inversion.R, tests
#------------------------------------------------------------------------------



CALIB_INVERSION_FLOOR <- 1e-12



calib_inversion_targets <- function(fit, data) {

  #----------------------------------------------------------------------------
  # Target probabilities for the inversion from a fitted inner loop (meant
  # for a fit with the money term off, beta ~ 0): care within each nest from
  # the model's prediction, replaced by the imputed labels in the row's
  # observed nest; employment from the model's probabilities (caregiver
  # units pinned).
  #
  # Params:
  #   - fit (calib_inner_fit): fit_calibration_inner() result
  #   - data (list): inner-loop data the fit was made on (with labels)
  #
  # Returns: (list) by type: q (n x K care probabilities within nest, catalog
  #   order), p_emp (n x 3 employment probabilities, columns none, pt, ft)
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  pred <- predict_calibration_inner(fit, data, margins = fit$margins)
  out <- list()
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    q <- pred[[type]]$probs$p_care_given_emp
    emp_choice <- get_choice_catalog(if (ncol(q) == 507) 2 else 1)$employment_choice
    for (e in states) {
      r <- which(as.character(d$e_obs) == e)
      if (length(r) > 0) q[r, emp_choice == e] <- d$labels[r, , drop = FALSE]
    }
    out[[type]] <- list(q = q, p_emp = pred[[type]]$probs$p_emp)
  }
  out
}



invert_calibration_alphas <- function(data, targets, beta, rho, lambda,
                                      floor = CALIB_INVERSION_FLOOR) {

  #----------------------------------------------------------------------------
  # Per-row preference terms that reproduce the target probabilities at
  # baseline budgets (data[[type]]$NI) for the given (beta, rho, lambda).
  #
  # Target probabilities below 'floor' are raised to it and the distribution
  # renormalized (within nest for care, over the three states for
  # employment): a zero target would need an infinite preference term. The
  # model then reproduces the floored targets exactly; they differ from the
  # raw ones by at most about floor x (number of options).
  #
  # Params:
  #   - data (list): inner-loop data by type (NI; optional family_id, m,
  #       caregiver, e_obs for caregiver units)
  #   - targets (list): by type: q (n x K care probabilities within nest,
  #       catalog order; each nest sums to 1), p_emp (n x 3; rows of a real
  #       family must agree; ignored for caregiver units)
  #   - beta, rho, lambda (dbl): outer parameters, lambda in (0, 1]
  #   - floor (dbl): smallest target probability
  #
  # Returns: (list, class 'calib_inversion_fit') beta, rho, lambda, types
  #   (by type: care_alpha n x K, a_emp n x 3, fixed_emp, family, m,
  #   q and p_emp as reproduced, i.e. after the floor), floored (by type:
  #   counts and probability mass moved by the floor), exactness (largest
  #   gap between the model's baseline probabilities and the floored targets)
  #----------------------------------------------------------------------------

  if (!(lambda > 0 && lambda <= 1)) stop('invert_calibration_alphas: lambda must be in (0, 1].')
  if (!(floor > 0 && floor < 1e-3)) stop('invert_calibration_alphas: floor must be in (0, 1e-3).')
  states <- c('none', 'pt', 'ft')
  types <- list(); floored <- list(); exact <- c(care = 0, employment = 0)

  for (type in names(data)) {
    d <- data[[type]]
    tg <- targets[[type]]
    if (is.null(tg)) stop('invert_calibration_alphas: no targets for type ', type, '.')
    n <- nrow(d$NI); K <- ncol(d$NI)
    if (!identical(dim(tg$q), c(n, K)) || !identical(dim(tg$p_emp), c(n, 3L))) {
      stop('invert_calibration_alphas: targets for ', type, ' must be q ', n, ' x ', K,
           ' and p_emp ', n, ' x 3.')
    }
    pair <- K == 507
    emp_choice <- get_choice_catalog(if (pair) 2 else 1)$employment_choice
    info <- calib_inversion_rows(d, type)

    # Care targets: floor and renormalize within each nest
    q <- tg$q
    if (anyNA(q) || any(q < 0)) stop('invert_calibration_alphas: care targets for ', type, ' must be >= 0.')
    n_floor <- 0; mass <- 0
    for (e in states) {
      cols <- which(emp_choice == e)
      qe <- q[, cols, drop = FALSE]
      if (any(abs(rowSums(qe) - 1) > 1e-6)) {
        stop('invert_calibration_alphas: care targets for ', type, ' do not sum to 1 within nest ', e, '.')
      }
      low <- qe < floor
      n_floor <- n_floor + sum(low)
      mass <- max(mass, max(rowSums((floor - qe) * low)))
      qe[low] <- floor
      q[, cols] <- qe / rowSums(qe)
    }

    # Employment targets: floor and renormalize (free rows only)
    P <- tg$p_emp
    free <- which(is.na(info$fixed))
    Pf <- P[free, , drop = FALSE]
    if (anyNA(Pf) || any(Pf < 0) || any(abs(rowSums(Pf) - 1) > 1e-6)) {
      stop('invert_calibration_alphas: employment targets for ', type, ' must be probabilities.')
    }
    n_floor_emp <- sum(Pf < floor)
    Pf <- pmax(Pf, floor)
    Pf <- Pf / rowSums(Pf)
    # Rows of a real family share one employment choice
    fam_first <- match(info$family[free], info$family[free])
    if (any(abs(Pf - Pf[fam_first, , drop = FALSE]) > 1e-12)) {
      stop('invert_calibration_alphas: employment targets for ', type, ' vary within a real family.')
    }
    Pf <- Pf[fam_first, , drop = FALSE]
    P[free, ] <- Pf
    pinned <- which(!is.na(info$fixed))
    if (length(pinned) > 0) {
      P[pinned, ] <- 0
      P[cbind(pinned, match(info$fixed[pinned], states))] <- 1
    }
    colnames(P) <- states

    # Care terms, and employment terms from the inclusive values at them
    V <- calib_crra_V(d$NI, beta, rho)
    U <- lambda * log(q)
    care_alpha <- U - V
    pr0 <- compute_nested_probs(U, matrix(0, n, 3), lambda, emp_choice,
                                family_id = info$family, m = info$m)
    a_emp <- matrix(0, n, 3, dimnames = list(NULL, states))
    If <- pr0$I_family[free, , drop = FALSE]
    a_emp[free, ] <- (log(Pf) - log(Pf[, 1])) - lambda * (If - If[, 1])

    # Check: the model at baseline budgets against the floored targets
    pr <- compute_nested_probs(care_alpha + V, a_emp, lambda, emp_choice, family_id = info$family,
                               m = info$m, fixed_emp = info$fixed)
    exact['care'] <- max(exact['care'], max(abs(pr$p_care_given_emp - q)))
    exact['employment'] <- max(exact['employment'], max(abs(pr$p_emp - P)))

    types[[type]] <- list(care_alpha = care_alpha, a_emp = a_emp, fixed_emp = info$fixed,
                          family = info$family, m = info$m, q = q, p_emp = P)
    floored[[type]] <- c(care_cells = n_floor, care_cells_total = length(q),
                         care_rows = sum(rowSums(tg$q < floor) > 0),
                         care_max_mass_moved = mass, employment_cells = n_floor_emp)
  }

  structure(list(beta = beta, rho = rho, lambda = lambda, floor = floor, types = types,
                 floored = floored, exactness = exact, margins = NULL),
            class = 'calib_inversion_fit')
}



calib_inversion_rows <- function(d, type) {

  #----------------------------------------------------------------------------
  # Row structure of one type as predict_calibration_inner() builds it: real
  # family id, under-5 children m, pinned employment state of caregiver
  # units.
  #
  # Params:
  #   - d (list): inner-loop data of one type
  #   - type (chr): type name
  #
  # Returns: (list) family (chr), m (int), fixed (chr; NA = free choice)
  #----------------------------------------------------------------------------

  n <- nrow(d$NI)
  pair <- ncol(d$NI) == 507
  m <- rep_len(as.integer(d$m %||% (if (pair) 2L else 1L)), n)
  if (any(m >= 3) && is.null(d$family_id)) {
    stop('calib_inversion_rows: ', type, ' has 3+ child families (m >= 3) but no family_id.')
  }
  cg <- rep_len(as.logical(d$caregiver %||% FALSE), n)
  fixed <- rep(NA_character_, n)
  if (any(cg)) {
    fixed[cg] <- as.character(d$e_obs)[cg]
    if (anyNA(fixed[cg]) || !all(fixed[cg] %in% c('none', 'pt', 'ft'))) {
      stop('calib_inversion_rows: ', type, ' caregiver units need e_obs (none / pt / ft).')
    }
  }
  list(family = paste(type, as.character(d$family_id %||% seq_len(n)), sep = ':'), m = m, fixed = fixed)
}



predict_calibration_inversion <- function(fit, data, NI = NULL) {

  #----------------------------------------------------------------------------
  # predict_calibration_inner() for an inversion fit: utilities and nested
  # probabilities at (possibly perturbed) budgets, U = care_alpha + V(NI).
  #
  # Params:
  #   - fit (calib_inversion_fit): invert_calibration_alphas() result
  #   - data (list): the inner-loop data the inversion was made on
  #   - NI (list): optional NI matrices by type replacing data[[type]]$NI
  #
  # Returns: (list) by type: U (n x K), a_emp (n x 3), probs
  #   (compute_nested_probs() output)
  #----------------------------------------------------------------------------

  out <- list()
  for (type in names(fit$types)) {
    tp <- fit$types[[type]]
    d <- data[[type]]
    if (is.null(d)) stop('predict_calibration_inversion: data have no type ', type, '.')
    ni <- if (!is.null(NI) && !is.null(NI[[type]])) NI[[type]] else d$NI
    if (!identical(dim(ni), dim(tp$care_alpha))) {
      stop('predict_calibration_inversion: NI for ', type, ' must be ', nrow(tp$care_alpha), ' x ',
           ncol(tp$care_alpha), ' (the data the inversion was made on).')
    }
    U <- tp$care_alpha + calib_crra_V(ni, fit$beta, fit$rho)
    emp_choice <- get_choice_catalog(if (ncol(U) == 507) 2 else 1)$employment_choice
    probs <- compute_nested_probs(U, tp$a_emp, fit$lambda, emp_choice, family_id = tp$family,
                                  m = tp$m, fixed_emp = tp$fixed_emp)
    out[[type]] <- list(U = U, a_emp = tp$a_emp, probs = probs)
  }
  out
}



calibrate_outer_inversion <- function(data, inv_targets, targets, start, max_iter = 25,
                                      max_evals = 150, tol = 1e-10, floor = CALIB_INVERSION_FLOOR,
                                      bounds = list(rho = c(0, 0.5), lambda = c(0.05, 1)),
                                      bound_tol = 1e-3, fixed_lambda = NULL) {

  #----------------------------------------------------------------------------
  # Finds (beta, rho, lambda) at which the inverted model hits the three
  # elasticity targets. Nothing is fit inside the loop: the baseline
  # probabilities are the inversion targets at every candidate. Three
  # equations in three unknowns (fewer with fixed_lambda or a subset of the
  # targets): Gauss-Newton steps with a finite-difference
  # Jacobian on the unconstrained scale of calibrate_outer() (log beta, rho
  # in (0, 0.5), lambda in (0.05, 1)), damped (Levenberg-Marquardt) so the
  # search ends at the least-squares point when a bound binds.
  #
  # Params:
  #   - data (list): inner-loop data (with the outer-loop extras)
  #   - inv_targets (list): target probabilities by type
  #       (invert_calibration_alphas())
  #   - targets (num vec): named elasticity targets (calib_elasticities()
  #       names); any subset of the three
  #   - start (num vec): named beta, rho, lambda
  #   - max_iter (int): Gauss-Newton iterations
  #   - max_evals (int): cap on elasticity evaluations in total
  #   - tol (dbl): stop once the sum of squared relative misses is below this
  #   - floor (dbl): probability floor of the inversion
  #   - bounds (list): rho and lambda ranges (open intervals of the search)
  #   - bound_tol (dbl): a parameter within this distance of a bound is
  #       reported as binding
  #   - fixed_lambda (dbl): hold lambda at this value and search beta and rho
  #       only (NULL = search lambda too)
  #
  # Returns: (list) par, fit (inversion at par), elasticities, err, binding
  #   (chr vec), trace (df), method (chr: how the search ended)
  #----------------------------------------------------------------------------

  rl <- bounds$rho; ll <- bounds$lambda
  if (!is.null(fixed_lambda)) start[['lambda']] <- fixed_lambda
  to_par <- function(x) c(beta = exp(x[[1]]), rho = rl[1] + diff(rl) * plogis(x[[2]]),
                          lambda = if (is.null(fixed_lambda)) ll[1] + diff(ll) * plogis(x[[3]]) else fixed_lambda)
  clip <- function(p, lo, hi) pmin(pmax(p, lo + 1e-6 * (hi - lo)), hi - 1e-6 * (hi - lo))
  from_par <- function(p) {
    x <- c(log(p[['beta']]), qlogis((clip(p[['rho']], rl[1], rl[2]) - rl[1]) / diff(rl)))
    if (is.null(fixed_lambda)) x <- c(x, qlogis((clip(p[['lambda']], ll[1], ll[2]) - ll[1]) / diff(ll)))
    x
  }
  trace <- list()
  best <- list(err = Inf, x = from_par(start))
  resid <- function(x) {
    if (length(trace) >= max_evals) {
      stop(structure(class = c('calib_outer_stop', 'error', 'condition'),
                     list(message = paste('cap of', max_evals, 'evaluations'), call = NULL)))
    }
    p <- to_par(x)
    f <- invert_calibration_alphas(data, inv_targets, p[['beta']], p[['rho']], p[['lambda']], floor)
    got <- unlist(calib_elasticities(f, data)[names(targets)])
    r <- (got - targets) / targets
    err <- sum(r^2)
    trace[[length(trace) + 1]] <<- c(p, got, err = err)
    cat(sprintf('  eval %d: beta %.5g rho %.5f lambda %.4f | (a) %.4f (b) %.4f (c) %.4f | err %.2e\n',
                length(trace), p[['beta']], p[['rho']], p[['lambda']], got[1], got[2], got[3], err))
    if (is.finite(err) && err < best$err) best <<- list(err = err, x = x)
    r
  }

  # Damped Gauss-Newton (Levenberg-Marquardt): the damping keeps the step
  # well defined when a parameter sits at a bound and its column of the
  # Jacobian vanishes (the three targets are then not jointly reachable and
  # the search ends at the least-squares point)
  method <- 'gauss-newton'
  tryCatch({
    x <- from_par(start)
    r <- resid(x)
    mu <- 1e-3
    for (it in seq_len(max_iter)) {
      if (sum(r^2) < tol) break
      h <- 0.02
      J <- sapply(seq_along(x), function(j) { xx <- x; xx[j] <- xx[j] + h; (resid(xx) - r) / h })
      J <- matrix(J, nrow = length(r))
      if (any(!is.finite(J))) { method <- 'gauss-newton failed (non-finite Jacobian)'; break }
      # A parameter pressed against a bound has a vanishing column (the
      # logistic transform is flat there): leave it where it is
      live <- sqrt(colSums(J^2)) > 1e-4 * max(sqrt(colSums(J^2)))
      J[, !live] <- 0
      JtJ <- crossprod(J); g <- drop(crossprod(J, r))
      improved <- FALSE
      for (k in 1:8) {
        step <- tryCatch(-solve(JtJ + diag(mu * diag(JtJ) + as.numeric(!live), length(x)), g),
                         error = function(e) NULL)
        if (!is.null(step) && all(is.finite(step))) {
          # Keep steps inside the region where the transforms are well behaved
          step <- pmin(pmax(step, -3), 3)
          xn <- pmin(pmax(x + step, c(-Inf, -14, -14)[seq_along(x)]), c(Inf, 14, 14)[seq_along(x)])
          rn <- resid(xn)
          if (all(is.finite(rn)) && sum(rn^2) < sum(r^2)) {
            gain <- 1 - sum(rn^2) / sum(r^2)
            x <- xn; r <- rn; improved <- TRUE
            mu <- max(mu / 10, 1e-9)
            break
          }
        }
        mu <- mu * 10
      }
      if (!improved) { method <- 'gauss-newton (no further descent)'; break }
      if (gain < 1e-6) { method <- 'gauss-newton (converged to a least-squares point)'; break }
    }
  }, calib_outer_stop = function(e) {
    cat('Inversion outer loop: stopped,', conditionMessage(e), '\n')
    method <<- paste(method, '(evaluation cap)')
  })

  par <- to_par(best$x)
  fit <- invert_calibration_alphas(data, inv_targets, par[['beta']], par[['rho']], par[['lambda']], floor)
  el <- calib_elasticities(fit, data)
  got <- unlist(el[names(targets)])
  binding <- c(
    if (par[['rho']] <= rl[1] + bound_tol) 'rho at lower bound',
    if (par[['rho']] >= rl[2] - bound_tol) 'rho at upper bound',
    if (is.null(fixed_lambda) && par[['lambda']] <= ll[1] + bound_tol) 'lambda at lower bound',
    if (is.null(fixed_lambda) && par[['lambda']] >= ll[2] - bound_tol) 'lambda at upper bound'
  )
  list(par = par, fit = fit, elasticities = el, err = sum(((got - targets) / targets)^2),
       binding = binding %||% character(0), trace = as_tibble(do.call(rbind, trace)), method = method)
}
