#------------------------------------------------------------------------------
# test_solve_prices_newton.R
#
# The optional Newton-Broyden price solver (--price-solver newton): it finds
# the root of smooth systems inside the bounds, counts its evaluations, and
# reports failure instead of returning a point that is not a solution.
#------------------------------------------------------------------------------



test_that('Newton solver finds the root of a linear system in one step', {
  A <- matrix(c(2, 0.3, 0.1, 0.2, 1.5, 0.4, 0.1, 0.2, 1.8), 3, 3)
  x_star <- c(4, 9, 6)
  res <- solve_prices_newton(function(x) as.vector(A %*% (x - x_star)), start = c(1, 1, 1),
                             lower = rep(0.01, 3), upper = rep(100, 3))
  expect_equal(res$convergence, 0L)
  expect_lt(max(abs(res$par - x_star)), 1e-7)
  expect_lte(max(abs(res$gap)), PRICE_NEWTON_TOLERANCE)
  expect_equal(res$value, sum(res$gap^2))
  # Start, three Jacobian columns, one Newton step (a second if rounding in
  # the finite differences leaves the first just above the tolerance)
  expect_lte(res$counts[['function']], 6L)
  expect_equal(res$counts[['gradient']], 1L)
})



test_that('Newton solver solves a nonlinear market-style system', {
  # Price minus a unit cost that rises with demand, demand falling in price
  gap <- function(p) {
    q <- 100 * exp(-0.15 * p) * c(1, 0.8, 1.2) + 5 * sum(p) / (1 + p)
    cost <- c(3, 8, 5) + 0.02 * q^1.2
    p - cost
  }
  res <- solve_prices_newton(gap, start = c(1, 1, 1), lower = rep(0.01, 3), upper = rep(100, 3))
  expect_equal(res$convergence, 0L)
  expect_lte(max(abs(gap(res$par))), PRICE_NEWTON_TOLERANCE)
  expect_lt(res$counts[['function']], 25L)

  # Same root as minimizing the sum of squares, within that method's error
  opt <- optim(c(1, 1, 1), function(p) sum(gap(p)^2), method = 'L-BFGS-B', lower = rep(0.01, 3),
               upper = rep(100, 3), control = list(factr = 1e7))
  expect_lt(max(abs(res$par - opt$par)), 1e-3)
  expect_gt(opt$counts[['function']] + 6 * opt$counts[['gradient']], 2 * res$counts[['function']])

  # A start at the solution costs one evaluation
  again <- solve_prices_newton(gap, start = res$par, lower = rep(0.01, 3), upper = rep(100, 3))
  expect_equal(again$convergence, 0L)
  expect_equal(again$counts[['function']], 1L)
  expect_identical(again$par, res$par)
})



test_that('Newton solver stays inside the bounds and reports failure', {
  # Root outside the upper bound: no solution in the box
  gap <- function(p) p - c(4, 150, 6)
  seen <- list()
  res <- solve_prices_newton(function(p) { seen[[length(seen) + 1]] <<- p; gap(p) }, start = c(1, 1, 1),
                             lower = rep(0.01, 3), upper = rep(100, 3))
  expect_equal(res$convergence, 1L)
  expect_true(all(vapply(seen, function(p) all(p >= 0.01 & p <= 100), logical(1))))
  expect_lte(res$counts[['function']], PRICE_NEWTON_MAX_EVALS + 3L)
  expect_equal(res$par[c(1, 3)], c(4, 6), tolerance = 1e-6)
  expect_equal(res$par[2], 100)

  # A gap function that returns a non-finite value is an error with the point
  expect_error(solve_prices_newton(function(p) c(NaN, 0, 0), start = c(1, 1, 1), lower = rep(0.01, 3),
                                   upper = rep(100, 3)), 'not finite')
})



test_that('price solver switch is L-BFGS-B when unset (outside main.R) and rejects unknown names', {
  had <- exists('price_solver', envir = globalenv())
  old <- if (had) get('price_solver', envir = globalenv())
  on.exit(if (had) assign('price_solver', old, envir = globalenv()) else
            suppressWarnings(rm('price_solver', envir = globalenv())), add = TRUE)
  suppressWarnings(rm('price_solver', envir = globalenv()))
  expect_identical(get_price_solver(), 'lbfgsb')
  assign('price_solver', 'newton', envir = globalenv())
  expect_identical(get_price_solver(), 'newton')
  assign('price_solver', 'simplex', envir = globalenv())
  expect_error(get_price_solver(), 'Unknown price solver')
})
