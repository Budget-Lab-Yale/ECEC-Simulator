#------------------------------------------------------------------------------
# test_avg_over_pairs.R
#
# Average-over-pairs family shock for families with m >= 3 under-5 children
# (draw_nested_choices(), pair_rule = 'average'; memo section 4.4): the
# tabulated F_K, the standard-Gumbel family term, Monte Carlo agreement with
# compute_nested_probs(), and unchanged draws for m <= 2.
#------------------------------------------------------------------------------



rgumbel_std <- function(n) -log(-log(runif(n)))



test_that('tabulated F_K matches the simulated CDF of the mean of K Gumbels', {
  set.seed(21)
  n <- 400000
  for (K in c(3, 6, 10, 45)) {
    xbar <- rowMeans(matrix(rgumbel_std(n * K), n, K))
    q <- quantile(xbar, c(0.001, 0.01, 0.1, 0.3, 0.5, 0.7, 0.9, 0.99, 0.999), names = FALSE)
    F_tab <- exp(-exp(-gumbel_mean_to_gumbel(q, K)))
    F_sim <- sapply(q, function(v) mean(xbar <= v))
    # Sampling SE of an ECDF value is at most 0.5 / sqrt(n) = 8e-4
    expect_lt(max(abs(F_tab - F_sim)), 0.003)
  }
})



test_that('F_K lookup: K = 1 is the identity, monotone, tails extrapolate, unknown K errors', {
  x <- c(-50, -5, -1, 0, 0.5, 3, 20, 200)
  expect_identical(gumbel_mean_to_gumbel(x, 1), x)
  z <- gumbel_mean_to_gumbel(seq(-5, 15, by = 0.001), 10)
  expect_true(all(diff(z) > 0))
  expect_true(all(is.finite(gumbel_mean_to_gumbel(x, 3))))
  # Upper tail: P(mean > x) ~ exp(-z) has slope about K in x
  expect_equal(diff(gumbel_mean_to_gumbel(c(20, 21), 6)), 6, tolerance = 0.5)
  expect_error(gumbel_mean_to_gumbel(0, 4), 'F_K table has no K = 4')
})



test_that('average-over-pairs family term is standard Gumbel', {
  set.seed(22)
  n_fam <- 30000
  for (K in c(3, 6)) {
    key <- rep(sprintf('f%05d', seq_len(n_fam)), each = K)
    G <- matrix(rgumbel_std(n_fam * K * 3), ncol = 3)
    Gf <- combine_pair_excess(G, key, rep(K, length(key)), 'average')
    # One value per family and nest, shared by its pair rows
    first <- !duplicated(key)
    expect_equal(Gf[which(first) + 1, ], Gf[first, ])
    z <- as.vector(Gf[first, ])
    ks <- suppressWarnings(ks.test(z, function(q) exp(-exp(-q))))
    expect_gt(ks$p.value, 0.001)
    expect_equal(mean(z), 0.5772157, tolerance = 0.02)
    expect_equal(var(z), pi^2 / 6, tolerance = 0.04)
    # Correlation with the max rule is high but below 1: a different coupling
    Gm <- combine_pair_excess(G, key, rep(K, length(key)), 'max')
    expect_lt(cor(as.vector(Gf[first, ]), as.vector(Gm[first, ])), 0.99)
  }
  expect_error(combine_pair_excess(matrix(0, 2, 3), c('a', 'a'), c(3, 3)), 'choose\\(m, 2\\) pair rows')
})



draw_family_fixture <- function(m, lam, n_draws, seed) {

  #----------------------------------------------------------------------------
  # Synthetic m-child family (choose(m, 2) pair rows) plus a 2-child unit,
  # with Monte Carlo draws under the average rule.
  #
  # Params:
  #   - m (int): under-5 children of the large family
  #   - lam (dbl): nest dissimilarity
  #   - n_draws (int): draws per unit
  #   - seed (int): RNG seed
  #
  # Returns: (list) cat, np (compute_nested_probs()), unit_row, ch
  #----------------------------------------------------------------------------

  cat2 <- get_choice_catalog(2, cache = FALSE)
  K <- choose(m, 2); n_u <- K + 1
  set.seed(seed)
  U <- matrix(rnorm(n_u * nrow(cat2), sd = 0.7), n_u, nrow(cat2))
  a <- matrix(c(0, 0.3, -0.2), n_u, 3, byrow = TRUE)
  fam <- c(rep(1, K), 2); mm <- c(rep(m, K), 2)
  np <- compute_nested_probs(U, a, lam, cat2$employment_choice, family_id = fam, m = mm)
  unit_row <- rep(seq_len(n_u), times = n_draws)
  draw_id <- rep(seq_len(n_draws), each = n_u)
  ch <- draw_nested_choices(U, a, lam, np$I, cat2$employment_choice, unit_row,
                            family_draw = paste(fam[unit_row], draw_id), m = mm,
                            eta_seed = seed + 1)
  list(cat = cat2, np = np, unit_row = unit_row, ch = ch, K = K, n_draws = n_draws)
}



test_that('average-rule draws match nested-logit probabilities for 3- and 4-child families', {
  for (m in 3:4) {
    fx <- draw_family_fixture(m, lam = 0.5, n_draws = 30000, seed = 30 + m)
    emp <- fx$cat$employment_choice[fx$ch]
    states <- c('none', 'pt', 'ft')
    # One employment draw per family and draw
    e_fam <- matrix(emp[fx$unit_row <= fx$K], nrow = fx$K)
    expect_true(all(apply(e_fam, 2, function(v) all(v == v[1]))))
    for (u in c(1, fx$K + 1)) {
      # Employment: P(e) from the family-averaged inclusive value
      f <- table(factor(emp[fx$unit_row == u], levels = states)) / fx$n_draws
      expect_equal(as.numeric(f), unname(fx$np$p_emp[u, ]), tolerance = 0.012)
    }
    for (u in seq_len(fx$K)) {
      # Care: each pair's joint frequency of its 3 most likely options, and
      # the most likely option within each nest given that nest
      ch_u <- fx$ch[fx$unit_row == u]
      for (j in order(-fx$np$p[u, ])[1:3]) {
        expect_equal(mean(ch_u == j), fx$np$p[u, j], tolerance = 0.006)
      }
      for (e in states) {
        in_e <- fx$cat$employment_choice[ch_u] == e
        cols <- which(fx$cat$employment_choice == e)
        j <- cols[which.max(fx$np$p_care_given_emp[u, cols])]
        expect_equal(mean(ch_u[in_e] == j), fx$np$p_care_given_emp[u, j],
                     tolerance = 4 * sqrt(0.25 / sum(in_e)))
      }
    }
  }
})



test_that('families with m <= 2 draw identically under both pair rules', {
  cat2 <- get_choice_catalog(2, cache = FALSE)
  set.seed(41)
  # units 1-2: two-child families; units 3-5: one 3-child family; unit 6 pinned
  n_u <- 6
  U <- matrix(rnorm(n_u * nrow(cat2)), n_u, nrow(cat2))
  a <- matrix(c(0, 0.1, 0.4), n_u, 3, byrow = TRUE)
  fam <- c(1, 2, 3, 3, 3, 4); mm <- c(2, 1, 3, 3, 3, 2); pin <- c(NA, NA, NA, NA, NA, 'ft')
  np <- compute_nested_probs(U, a, 0.6, cat2$employment_choice, family_id = fam, m = mm, fixed_emp = pin)
  nd <- 2000
  unit_row <- rep(seq_len(n_u), times = nd)
  fd <- paste(fam[unit_row], rep(seq_len(nd), each = n_u))
  run <- function(rule) {
    set.seed(9)
    draw_nested_choices(U, a, 0.6, np$I, cat2$employment_choice, unit_row,
                        family_draw = fd, m = mm, fixed_emp = pin, eta_seed = 3, pair_rule = rule)
  }
  ch_avg <- run('average'); ch_max <- run('max')
  small <- mm[unit_row] <= 2
  expect_identical(ch_avg[small], ch_max[small])
  # the 3-child family's draws do differ between the rules
  expect_false(identical(ch_avg[!small], ch_max[!small]))
})
