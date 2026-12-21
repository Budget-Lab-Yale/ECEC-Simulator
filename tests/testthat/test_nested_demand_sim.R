# Tests for the nested-logit demand path of the simulation (3c): row matching,
# probabilities with employment shifts, budget term of 3+ child families, and
# draws

source(test_path('..', '..', 'src', '3_simulation', '3c_run_scenario.R'), local = TRUE)



make_nested_fixture <- function(lambda = 0.6) {
  set.seed(11)
  catalog <- get_choice_catalog(2)
  K <- nrow(catalog)
  emp <- catalog$employment_choice
  # Rows 1-3: pairs of one 3-child family (children a, b, c); row 4: 2 children
  row_ids <- tibble(hh_id = c(1, 1, 1, 2), parent_unit_id = 1, pseudofamily_id = c(1L, 2L, 3L, 1L),
                    child_id.1 = c('a', 'a', 'b', 'x'), child_id.2 = c('b', 'c', 'c', 'y'))
  p_ref <- matrix(runif(3 * K), 3, K)
  for (e in c('none', 'pt', 'ft')) p_ref[, emp == e] <- p_ref[, emp == e] / rowSums(p_ref[, emp == e])
  nested <- list(model = 'nested_logit', care_alpha = matrix(rnorm(4 * K), 4, K),
                 a_emp = cbind(none = 0, pt = rnorm(2)[c(1, 1, 1, 2)], ft = rnorm(2)[c(1, 1, 1, 2)]),  # family-level
                 row_ids = row_ids, m = c(3L, 3L, 3L, 2L), fixed_emp = rep(NA_character_, 4),
                 big_rows = 1:3, p_care_ref = p_ref)
  list(type_params = list(model = 'nested_logit', beta = 1e-4, rho = 0.1, lambda = lambda, nested = nested,
                          row_ids = row_ids),
       row_ids = row_ids, K = K, emp = emp)
}



test_that('nested rows match parent units in any order', {
  fx <- make_nested_fixture()
  pu <- fx$row_ids[c(4, 2, 1, 3), ]
  af <- match_alpha_to_parent_units(pu, fx$type_params)
  expect_true(is_nested_demand(af))
  expect_equal(af$care_alpha, fx$type_params$nested$care_alpha[c(4, 2, 1, 3), ])
  expect_equal(af$big, 2:4)
  expect_equal(af$p_care_ref, fx$type_params$nested$p_care_ref[c(2, 1, 3), ])
})



test_that('nested probabilities: rows sum to 1, family shares employment, shift scales work odds', {
  fx <- make_nested_fixture()
  af <- match_alpha_to_parent_units(fx$row_ids, fx$type_params)
  V <- matrix(rnorm(4 * fx$K, sd = 0.1), 4, fx$K)
  p0 <- probs_from_base_utility(V, af, 2)
  expect_equal(rowSums(p0), rep(1, 4), tolerance = 1e-12)
  work0 <- rowSums(p0[, fx$emp != 'none'])
  expect_equal(work0[1], work0[2], tolerance = 1e-12)
  p1 <- probs_from_base_utility(V, af, 2, employment_shifts = c(g = 0.5), group_rows = list(g = 1:4))
  work1 <- rowSums(p1[, fx$emp != 'none'])
  expect_equal(work1 / (1 - work1), exp(0.5) * work0 / (1 - work0), tolerance = 1e-10)
})



test_that('budget term: other children\'s expected cost, averaged over their pairs', {
  fx <- make_nested_fixture()
  af <- match_alpha_to_parent_units(fx$row_ids, fx$type_params)
  K <- fx$K
  g1 <- matrix(runif(4 * K, 0, 100), 4, K); g2 <- matrix(runif(4 * K, 0, 100), 4, K)
  pc <- list(C_matrix = g1 + g2, net_income_matrix = matrix(5e4, 4, K),
             base = list(child1_cost_matrix = g1, child2_cost_matrix = g2))
  B <- nested_budget_term(pc, 2, af)
  # Row 1 is pair (a, b): B = expected cost of c, the mean over pairs (a, c) and (b, c)
  p_ref <- fx$type_params$nested$p_care_ref
  col <- which(fx$emp == 'ft')
  e_c <- mean(c(sum(p_ref[2, col] * g2[2, col]), sum(p_ref[3, col] * g2[3, col])))
  expect_equal(unname(B[1, col[1]]), e_c, tolerance = 1e-10)
  expect_equal(dim(B), c(3L, K))
})



test_that('budget term is identical to the calibration functions (with and without subsidies)', {
  # Families with 3, 4 and 5 under-5 children (all pairs), rows shuffled, plus
  # two-child rows in between
  set.seed(21)
  catalog <- get_choice_catalog(2)
  K <- nrow(catalog)
  emp <- catalog$employment_choice
  fams <- tibble(hh_id = c(10, 10, 11, 12, 13), parent_unit_id = c(1, 2, 1, 1, 1), m = c(3L, 4L, 5L, 2L, 3L))
  units <- bind_rows(lapply(seq_len(nrow(fams)), function(i) {
    pairs <- combn(fams$m[i], 2)
    tibble(hh_id = fams$hh_id[i], parent_unit_id = fams$parent_unit_id[i],
           pseudofamily_id = seq_len(ncol(pairs)), m = fams$m[i],
           child_id.1 = pairs[1, ] + 100 * i, child_id.2 = pairs[2, ] + 100 * i)
  }))
  units <- units[sample(nrow(units)), ]
  n <- nrow(units)
  big_rows <- which(units$m >= 3)
  p_ref <- matrix(runif(length(big_rows) * K), length(big_rows), K)
  for (e in c('none', 'pt', 'ft')) p_ref[, emp == e] <- p_ref[, emp == e] / rowSums(p_ref[, emp == e])
  nested <- list(model = 'nested_logit', care_alpha = matrix(0, n, K), a_emp = matrix(0, n, 3),
                 row_ids = units, m = units$m, fixed_emp = rep(NA_character_, n),
                 big_rows = big_rows, p_care_ref = p_ref)
  type_params <- list(model = 'nested_logit', beta = 1e-4, rho = 0.1, lambda = 0.6, nested = nested,
                      row_ids = units)
  pu <- units[sample(n), ]
  af <- match_alpha_to_parent_units(pu, type_params)

  g1 <- matrix(runif(n * K, 0, 9000), n, K); g2 <- matrix(runif(n * K, 0, 9000), n, K)
  s1 <- g1 * matrix(runif(n * K, 0, 1.2), n, K); s2 <- g2 * matrix(runif(n * K), n, K)
  cdctc <- matrix(runif(n * K, 0, 600), n, K)
  for (with_subsidy in c(FALSE, TRUE)) {
    pc <- list(net_income_matrix = matrix(5e4, n, K),
               base = list(child1_cost_matrix = g1, child2_cost_matrix = g2))
    if (with_subsidy) {
      pc$subsidy_child1_matrix <- s1; pc$subsidy_child2_matrix <- s2
      pc$C_matrix <- g1 + g2 - s1 - s2 - cdctc
    } else {
      pc$C_matrix <- g1 + g2 - cdctc
    }

    # The calibration's functions on the 3+ child rows (the code the
    # simulation called before the solver-speed rewrite)
    big <- af$big
    oop <- child_oop_matrices(pc, 2)
    mini <- list(pairs = list(NI = pc$net_income_matrix[big, , drop = FALSE],
                              oop1 = oop$child1[big, , drop = FALSE], oop2 = oop$child2[big, , drop = FALSE],
                              m = af$m[big], units = af$big_units))
    B_ref <- budget_term_B(mini, expected_child_oop(mini, list(pairs = af$p_care_ref)))$pairs
    B_ref <- B_ref[, match(emp, c('none', 'pt', 'ft')), drop = FALSE]

    expect_identical(nested_budget_term(pc, 2, af), B_ref)
  }

  # Without the prepared index (older callers), same result
  af_no_index <- af; af_no_index$budget_index <- NULL
  expect_identical(nested_budget_term(pc, 2, af_no_index), nested_budget_term(pc, 2, af))
})



test_that('nested draws reproduce the probabilities', {
  fx <- make_nested_fixture(lambda = 0.5)
  af <- match_alpha_to_parent_units(fx$row_ids[4, ], fx$type_params)
  V <- matrix(0, 1, fx$K)
  parts <- probs_from_base_utility(V, af, 2, return_parts = TRUE)
  n <- 40000
  set.seed(3)
  ch <- draw_nested_choices(parts$U, parts$a_emp, 0.5, parts$I, fx$emp, rep(1L, n),
                            family_draw = paste(af$family_id, seq_len(n)), m = af$m,
                            fixed_emp = af$fixed_emp, eta_seed = 5)
  sim <- prop.table(table(factor(fx$emp[ch], levels = c('none', 'pt', 'ft'))))
  model <- c(sum(parts$p[1, fx$emp == 'none']), sum(parts$p[1, fx$emp == 'pt']), sum(parts$p[1, fx$emp == 'ft']))
  expect_equal(as.numeric(sim), model, tolerance = 0.015)
})
