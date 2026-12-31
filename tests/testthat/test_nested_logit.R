#------------------------------------------------------------------------------
# test_nested_logit.R
#
# compute_nested_probs(): nested-logit probabilities of the demand model
# (docs/calibration_memo.md, Part 2).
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



test_that('Cardell draws at lambda = 1 reproduce the flat-logit draw loop', {
  cat1 <- get_choice_catalog(1, cache = FALSE)
  K <- nrow(cat1); n <- 50; nd <- 4
  set.seed(11)
  U <- matrix(rnorm(n * K), n, K); a <- cbind(0, rnorm(n), rnorm(n))
  np <- compute_nested_probs(U, a, 1, cat1$employment_choice)
  unit_row <- rep(seq_len(n), each = nd)
  set.seed(99)
  ours <- draw_nested_choices(U, a, 1, np$I, cat1$employment_choice, unit_row, eta_seed = 7)
  # v2-dev's loop: running argmax of log p + Gumbel, columns in catalog order
  set.seed(99)
  V_log <- log(np$p); best <- rep(-Inf, n * nd); ch <- integer(n * nd)
  for (j in seq_len(K)) {
    u <- V_log[unit_row, j] - log(-log(runif(n * nd)))
    b <- which(u > best); best[b] <- u[b]; ch[b] <- j
  }
  expect_identical(ours, ch)
})



test_that('Cardell draws match nested-logit probabilities (lambda < 1, 3+ families, pins)', {
  cat2 <- get_choice_catalog(2, cache = FALSE)
  K <- nrow(cat2); lam <- 0.5
  set.seed(12)
  # unit 1: two-child family; units 2-4: one 3-child family (3 pairs); unit 5 pinned to pt
  U <- matrix(rnorm(5 * K, sd = 0.7), 5, K)
  a <- matrix(c(0, 0.3, -0.2), 5, 3, byrow = TRUE)
  fam <- c(1, 2, 2, 2, 3); m <- c(2, 3, 3, 3, 2); pin <- c(NA, NA, NA, NA, 'pt')
  np <- compute_nested_probs(U, a, lam, cat2$employment_choice, family_id = fam, m = m, fixed_emp = pin)
  nd <- 40000
  unit_row <- rep(1:5, times = nd)
  draw_id <- rep(seq_len(nd), each = 5)
  set.seed(5)
  ch <- draw_nested_choices(U, a, lam, np$I, cat2$employment_choice, unit_row,
                            family_draw = paste(fam[unit_row], draw_id), m = m, fixed_emp = pin,
                            eta_seed = 8)
  emp <- cat2$employment_choice[ch]
  # Employment frequencies vs P(e) (family-averaged inclusive value for 3+)
  for (u in c(1, 2, 5)) {
    f <- table(factor(emp[unit_row == u], levels = c('none', 'pt', 'ft'))) / nd
    expect_equal(as.numeric(f), unname(np$p_emp[u, ]), tolerance = 0.012)
  }
  # One employment draw per 3-child family and draw
  e3 <- matrix(emp[unit_row %in% 2:4], nrow = 3)
  expect_true(all(e3[1, ] == e3[2, ] & e3[2, ] == e3[3, ]))
  # Joint frequency of the most likely option for unit 1
  j <- which.max(np$p[1, ])
  expect_equal(mean(ch[unit_row == 1] == j), np$p[1, j], tolerance = 0.01)
  expect_true(all(emp[unit_row == 5] == 'pt'))
})



test_that('positive stable draws have Laplace transform exp(-t^lambda)', {
  set.seed(13); lam <- 0.6
  s <- exp(draw_stable_eta(200000, lam) / lam)
  for (t in c(0.5, 1, 2)) expect_equal(mean(exp(-t * s)), exp(-t^lam), tolerance = 0.005)
})
