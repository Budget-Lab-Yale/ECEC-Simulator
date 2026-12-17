#------------------------------------------------------------------------------
# test_nested_logit.R
#
# compute_nested_probs(): nested-logit probabilities of the calibration
# redesign (memo Part 2).
#------------------------------------------------------------------------------



test_that('lambda = 1 reduces to the flat logit with employment constants', {
  set.seed(3)
  cat2 <- get_choice_catalog(2, cache = FALSE)
  K <- nrow(cat2); n <- 5
  U <- matrix(rnorm(n * K), n, K)
  a <- cbind(0, rnorm(n), rnorm(n))
  out <- compute_nested_probs(U, a, 1, cat2$employment_choice)
  flat <- exp(U + a[, match(cat2$employment_choice, c('none', 'pt', 'ft'))])
  flat <- flat / rowSums(flat)
  expect_equal(out$p, flat, tolerance = 1e-12)
  expect_equal(rowSums(out$p), rep(1, n))
})



test_that('nested probabilities factor into P(e) P(c | e); pinned nests', {
  set.seed(4)
  cat1 <- get_choice_catalog(1, cache = FALSE)
  K <- nrow(cat1); n <- 4
  U <- matrix(rnorm(n * K, sd = 2), n, K)
  a <- cbind(0, c(0.5, -1, 0, 2), c(1, 0, -0.5, 0))
  lam <- 0.4
  out <- compute_nested_probs(U, a, lam, cat1$employment_choice, fixed_emp = c(NA, 'ft', NA, NA))
  ft <- cat1$employment_choice == 'ft'
  # Within-nest logit at scale lambda
  w <- exp(U[1, ft] / lam); expect_equal(out$p_care_given_emp[1, ft], w / sum(w))
  # Employment logit on a + lambda I
  I1 <- sapply(c('none', 'pt', 'ft'), function(e) log(sum(exp(U[1, cat1$employment_choice == e] / lam))))
  pe <- exp(a[1, ] + lam * I1); expect_equal(unname(out$p_emp[1, ]), unname(pe / sum(pe)))
  # Pinned row: all mass in ft
  expect_equal(sum(out$p[2, ft]), 1)
  expect_equal(rowSums(out$p), rep(1, n))
})



test_that('3+ child families choose employment on the pair-averaged inclusive value', {
  set.seed(5)
  cat2 <- get_choice_catalog(2, cache = FALSE)
  K <- nrow(cat2)
  U <- matrix(rnorm(4 * K), 4, K)   # rows 1-3: one family's 3 pairs (m = 3); row 4 alone
  a <- matrix(c(0, 0.2, 0.1), 4, 3, byrow = TRUE)
  out <- compute_nested_probs(U, a, 0.6, cat2$employment_choice,
                              family_id = c(1, 1, 1, 2), m = c(3, 3, 3, 2))
  Ifam <- colSums(out$I[1:3, ]) / 2
  for (r in 1:3) expect_equal(unname(out$I_family[r, ]), unname(Ifam))
  expect_equal(out$p_emp[1, ], out$p_emp[3, ])
  expect_equal(out$I_family[4, ], out$I[4, ])
})
