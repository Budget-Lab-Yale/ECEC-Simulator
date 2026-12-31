#------------------------------------------------------------------------------
# solve_prices_newton.R
#
# Optional equilibrium price solver (--price-solver newton; the default stays
# L-BFGS-B). The equilibrium is three equations in three prices: the gap
# between each paid sector's per-hour residual revenue and its target is zero.
# The default minimizes the sum of squared gaps with L-BFGS-B, whose
# finite-difference gradient costs six demand evaluations per iteration
# (35 to 49 evaluations per solve). This solver treats the gaps as a system of
# equations: one finite-difference Jacobian at the start (three evaluations),
# then Newton steps with Broyden's rank-one update of the Jacobian, one
# evaluation each.
#
# Prices agree with L-BFGS-B's to within L-BFGS-B's own stopping error (its
# solutions leave gaps up to about 1e-4 $/hour; this solver stops at
# PRICE_NEWTON_TOLERANCE), not bit for bit.
#
# Called from: run_scenario() (3c)
#------------------------------------------------------------------------------

# Largest |gap| ($/hour) at which the Newton solver stops
PRICE_NEWTON_TOLERANCE <- 1e-7

# Evaluations after which the Newton solver gives up (run_scenario() then
# solves with L-BFGS-B from the best prices found)
PRICE_NEWTON_MAX_EVALS <- 40L



get_price_solver <- function() {

  #----------------------------------------------------------------------------
  # The equilibrium price solver of this run: the --price-solver flag (global
  # price_solver), else 'lbfgsb'.
  #
  # Params: none
  #
  # Returns: (chr) 'lbfgsb' or 'newton'
  #----------------------------------------------------------------------------

  solver <- get0('price_solver', envir = globalenv(), ifnotfound = NULL)
  # Not set: code sourced outside main.R (unit tests, diagnostics). main.R
  # and config.R always set it, to 'newton' unless --price-solver says otherwise
  if (is.null(solver)) return('lbfgsb')
  if (!solver %in% c('lbfgsb', 'newton')) {
    stop('Unknown price solver \'', solver, '\'. Use --price-solver newton (default) or lbfgsb.')
  }
  solver
}



solve_prices_newton <- function(gap_fn, start, lower, upper, tolerance = PRICE_NEWTON_TOLERANCE,
                                max_evals = PRICE_NEWTON_MAX_EVALS, fd_step = 1e-3, jacobian = NULL) {

  #----------------------------------------------------------------------------
  # Solves gap_fn(x) = 0 within [lower, upper] by Newton steps with Broyden
  # updates and step halving.
  #
  # Params:
  #   - gap_fn (fn): x (num vec) -> gaps (num vec of the same length)
  #   - start (num vec): starting point
  #   - lower (num vec): lower bounds
  #   - upper (num vec): upper bounds
  #   - tolerance (dbl): stop when max |gap| is at or below this
  #   - max_evals (int): give up after this many evaluations of gap_fn
  #   - fd_step (dbl): step of the forward-difference Jacobian
  #   - jacobian (matrix): starting Jacobian (NULL = forward differences at
  #       the start)
  #
  # Returns: (list) par, gap (gaps at par), value (sum of squared gaps),
  #   convergence (0 = max |gap| <= tolerance, 1 = not), counts (named int:
  #   function = evaluations, gradient = Jacobians by finite differences),
  #   message, jacobian (last Jacobian estimate)
  #----------------------------------------------------------------------------

  n <- length(start)
  clamp <- function(x) pmin(pmax(x, lower), upper)
  n_evals <- 0L
  n_jacobians <- 0L
  evaluate <- function(x) {
    n_evals <<- n_evals + 1L
    g <- gap_fn(x)
    if (length(g) != n || any(!is.finite(g))) {
      stop('solve_prices_newton: gap_fn returned ', length(g), ' values (', sum(!is.finite(g)),
           ' not finite) at x = [', paste(signif(x, 8), collapse = ', '), ']; expected ', n, ' finite gaps.')
    }
    g
  }

  fd_jacobian <- function(x, g) {
    n_jacobians <<- n_jacobians + 1L
    J <- matrix(0, n, n)
    for (j in seq_len(n)) {
      # Step inside the bounds
      h <- if (x[j] + fd_step <= upper[j]) fd_step else -fd_step
      xj <- x
      xj[j] <- x[j] + h
      J[, j] <- (evaluate(xj) - g) / h
    }
    J
  }

  finish <- function(x, g, J, convergence, message) {
    list(par = x, gap = g, value = sum(g^2), convergence = convergence,
         counts = c('function' = n_evals, 'gradient' = n_jacobians), message = message, jacobian = J)
  }

  x <- clamp(start)
  g <- evaluate(x)
  if (max(abs(g)) <= tolerance) {
    return(finish(x, g, jacobian, 0L, 'Newton-Broyden: start is a solution'))
  }
  J <- if (is.null(jacobian)) fd_jacobian(x, g) else jacobian
  fresh_jacobian <- is.null(jacobian)

  while (n_evals < max_evals) {
    step <- tryCatch(solve(J, -g), error = function(e) NULL)
    if (is.null(step) || any(!is.finite(step))) {
      if (fresh_jacobian) return(finish(x, g, J, 1L, 'Newton-Broyden: singular Jacobian'))
      J <- fd_jacobian(x, g)
      fresh_jacobian <- TRUE
      next
    }

    # Step halving until the largest gap falls
    t <- 1
    accepted <- FALSE
    while (t >= 1 / 16 && n_evals < max_evals) {
      x_new <- clamp(x + t * step)
      g_new <- evaluate(x_new)
      if (max(abs(g_new)) < max(abs(g))) {
        accepted <- TRUE
        break
      }
      t <- t / 2
    }

    if (!accepted) {
      # A Jacobian carried by updates may have drifted: rebuild it once here
      if (fresh_jacobian) return(finish(x, g, J, 1L, 'Newton-Broyden: no step reduces the gaps'))
      J <- fd_jacobian(x, g)
      fresh_jacobian <- TRUE
      next
    }

    # Broyden's update with the step actually taken
    s <- x_new - x
    y <- g_new - g
    if (sum(s^2) > 0) J <- J + ((y - as.vector(J %*% s)) %o% s) / sum(s^2)
    fresh_jacobian <- FALSE
    x <- x_new
    g <- g_new
    if (max(abs(g)) <= tolerance) {
      return(finish(x, g, J, 0L, 'Newton-Broyden: converged'))
    }
  }

  finish(x, g, J, 1L, paste0('Newton-Broyden: no solution within ', max_evals, ' evaluations'))
}
