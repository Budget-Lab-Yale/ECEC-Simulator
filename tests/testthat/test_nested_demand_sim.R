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
