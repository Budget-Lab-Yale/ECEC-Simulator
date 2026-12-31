#------------------------------------------------------------------------------
# test_per_child_subsidies.R
#
# Per-child demand subsidies (approach B, Dec 2026): the demand policies'
# subsidy by child, the reading of either policy interface, the CDCTC's
# expense split for a return claiming one child, and the per-child
# out-of-pocket split (child_oop_matrices()).
#------------------------------------------------------------------------------



# Infant $10,000 with an 80% subsidy, 4-year-old $5,000 with none; 20%
# refundable credit on expenses up to $6,000
infant_example <- function() {
  g1 <- matrix(10000, 1, 1)
  g2 <- matrix(5000, 1, 1)
  s1 <- matrix(8000, 1, 1)
  s2 <- matrix(0, 1, 1)
  cdctc <- 0.2 * min(10000 + 5000 - 8000, 6000)
  list(g1 = g1, g2 = g2, s1 = s1, s2 = s2, cdctc = cdctc,
       pc = list(C_matrix = g1 + g2 - s1 - s2 - cdctc,
                 subsidy_child1_matrix = s1, subsidy_child2_matrix = s2,
                 base = list(child1_cost_matrix = g1, child2_cost_matrix = g2)))
}



# do_demand_policy() of a policy file (tests run in tests/testthat, so not
# through load_policy()'s path from the repo root)
demand_policy_fn <- function(policy) {
  env <- new.env()
  source(test_path('..', '..', 'config', 'policy_demand', paste0(policy, '.R')), local = env)
  env$do_demand_policy
}



# Synthetic inputs for do_demand_policy(): random incomes around the median,
# care costs by child that are zero for unpaid care and Parent Only
demand_policy_inputs <- function(n_children, n = 300, seed = 1) {
  set.seed(seed)
  catalog <- get_choice_catalog(n_children)
  K <- nrow(catalog)
  pu <- tibble(median_income = runif(n, 6e4, 1.2e5),
               secondary_works = runif(n) > 0.2)
  agi_unit <- pu$median_income * exp(rnorm(n, 0, 0.8))
  agi <- outer(agi_unit, c(none = 0.3, pt = 0.7, ft = 1)[catalog$employment_choice])
  cost_k <- function(k) {
    hrs <- c(none = 0, pt = 1000, ft = 2000)[catalog[[paste0('child', k, '_hours_choice')]]]
    unpaid <- catalog[[paste0('child', k, '_ecec_type')]] %in% c('Parent Only', 'Unpaid Center-Based', 'Other Unpaid')
    outer(runif(n, 4, 15), unname(hrs * !unpaid))
  }
  g1 <- cost_k(1)
  g2 <- if (n_children == 2) cost_k(2) else matrix(0, n, K)
  list(parent_units_df = pu, catalog = catalog, P = rep(1, 4), n_children = n_children,
       agi_matrix = agi, taxes_matrix = matrix(0, n, K),
       gross_ecec_cost_matrix = g1 + g2, child1_cost_matrix = g1, child2_cost_matrix = g2)
}



# The pair-total subsidy before per-child subsidies, written out from the
# copay schedules: max(0, cost - min(cost, cap)) on subsidizable cost for
# eligible working families
reference_total <- function(policy, x) {
  cat_ <- x$catalog
  paid <- function(k) {
    id <- cat_[[paste0('child', k, '_market_sector_id')]]
    !is.na(id) & id %in% 2:4
  }
  sub <- x$child1_cost_matrix * outer(rep(1, nrow(x$agi_matrix)), paid(1))
  if (x$n_children == 2) sub <- sub + x$child2_cost_matrix * outer(rep(1, nrow(x$agi_matrix)), paid(2))
  m <- x$parent_units_df$median_income
  total <- matrix(0, nrow(sub), ncol(sub))
  for (emp in c('pt', 'ft')) {
    cols <- which(cat_$employment_choice == emp)
    agi <- x$agi_matrix[, cols[1]]
    r <- agi / m
    tiers <- ifelse(r <= 0.75, 0, ifelse(r <= 1, 0.02, ifelse(r <= 1.25, 0.04, 0.07)))
    cap <- switch(policy,
      universal       = tiers * pmax(0, agi),
      means_tested    = ifelse(r > 2.5, Inf, tiers * pmax(0, agi)),
      smooth_phaseout = 0.1157 * pmax(0, agi - 0.75 * m)
    )
    elig <- x$parent_units_df$secondary_works & is.finite(cap)
    cost <- sub[, cols, drop = FALSE]
    total[elig, cols] <- pmax(0, cost[elig, , drop = FALSE] - pmin(cost[elig, , drop = FALSE], cap[elig]))
  }
  list(total = total, sub = sub)
}



test_that('split_subsidy_by_cost: parts add up to the total bit for bit', {
  set.seed(3)
  t <- matrix(runif(2e5, 0, 3e4) * exp(rnorm(2e5)), 1000)
  c1 <- matrix(runif(2e5, 0, 2e4), 1000)
  c2 <- matrix(runif(2e5, 0, 2e4), 1000)
  c2[1:10, ] <- 0
  c1[1:5, ] <- 0
  out <- split_subsidy_by_cost(t, c1, c2)
  expect_identical(out$child1 + out$child2, t)
  expect_equal(out$child1[-(1:5), ], (t * c1 / (c1 + c2))[-(1:5), ], tolerance = 1e-12)
  expect_equal(out$child1[1:5, ], t[1:5, ] / 2)
})



test_that('demand policies: per-child subsidies add up to the old pair total', {
  for (policy in c('universal', 'means_tested', 'smooth_phaseout')) {
    fn <- demand_policy_fn(policy)
    for (nc in 1:2) {
      x <- demand_policy_inputs(nc)
      out <- do.call(fn, x)
      ref <- reference_total(policy, x)
      expect_true(is.list(out))
      if (nc == 1) {
        expect_null(out$child2)
        expect_identical(out$child1, ref$total)
        next
      }
      expect_identical(out$child1 + out$child2, ref$total)
      expect_gt(sum(ref$total > 0), 100)
      # Each child's subsidy within [0, its subsidizable cost]; the family
      # copay split by shares of subsidizable cost
      paid1 <- outer(rep(1, nrow(ref$sub)), x$catalog$child1_market_sector_id %in% 2:4)
      expect_true(all(out$child1 >= 0 & out$child2 >= 0))
      expect_true(all(out$child1 <= x$child1_cost_matrix * paid1 + 1e-9))
      share <- ifelse(ref$sub > 0, x$child1_cost_matrix * paid1 / ref$sub, 0.5)
      expect_equal(out$child1, ref$total * share, tolerance = 1e-12)
    }
  }
  # Baseline: zeros by child
  fn <- demand_policy_fn('baseline')
  x <- demand_policy_inputs(2, n = 5)
  out <- do.call(fn, x)
  expect_true(all(out$child1 == 0) && all(out$child2 == 0))
  expect_identical(dim(out$child2), dim(x$agi_matrix))
})



test_that('demand_subsidy_by_child reads both interfaces', {
  ex <- infant_example()
  base <- list(child1_cost_matrix = ex$g1, child2_cost_matrix = ex$g2)
  # By child
  out <- demand_subsidy_by_child(list(child1 = ex$s1, child2 = ex$s2), base, 2)
  expect_equal(out$total, ex$s1 + ex$s2)
  expect_identical(out$child1, ex$s1)
  # Pair total only: split by gross cost (2/3, 1/3), with a one-time note
  .demand_subsidy_notes$matrix_shown <- NULL
  expect_output(out <- demand_subsidy_by_child(ex$s1 + ex$s2, base, 2), 'pair-total')
  expect_equal(c(out$child1, out$child2), c(16000, 8000) / 3)
  expect_identical(out$total, ex$s1 + ex$s2)
  expect_silent(demand_subsidy_by_child(ex$s1 + ex$s2, base, 2))
  # One child
  one <- demand_subsidy_by_child(list(child1 = ex$s1, child2 = NULL), base, 1)
  expect_identical(one$total, ex$s1)
  expect_null(one$child2)
  # Malformed
  expect_error(demand_subsidy_by_child(list(child1 = ex$s1), base, 2), 'child2')
  expect_error(demand_subsidy_by_child(list(child1 = ex$s1, child2 = ex$s1), base, 1), 'one-child')
  expect_error(demand_subsidy_by_child(list(a = 1), base, 2), 'child1')
})



test_that('child_oop_matrices: infant / 4-year-old example gives the true split', {
  ex <- infant_example()
  out <- child_oop_matrices(ex$pc, 2)
  # Each child: gross - own subsidy - credit share by net-of-subsidy expenses
  expect_equal(out$child1[1, 1], 2000 - 1200 * 2 / 7)
  expect_equal(out$child2[1, 1], 5000 - 1200 * 5 / 7)
  expect_equal(round(c(out$child1, out$child2)), c(1657, 4143))
  expect_equal(out$child1 + out$child2, ex$pc$C_matrix)
  # Approach A (gross-cost shares) would give 3,867 / 1,933
  a <- child_oop_matrices(within(ex$pc, rm(subsidy_child1_matrix, subsidy_child2_matrix)), 2)
  expect_equal(round(c(a$child1, a$child2)), c(3867, 1933))
})



test_that('child_oop_matrices: zero subsidies give exactly the gross-share split (A)', {
  set.seed(7)
  n <- 50; K <- 20
  g1 <- matrix(runif(n * K, 0, 1e4), n); g2 <- matrix(runif(n * K, 0, 1e4), n)
  g1[1:3, ] <- 0; g2[1:2, ] <- 0
  cdctc <- matrix(runif(n * K, 0, 1200), n)
  C <- g1 + g2 - cdctc
  zero <- matrix(0, n, K)
  pc <- list(C_matrix = C, subsidy_matrix = zero, subsidy_child1_matrix = zero,
             subsidy_child2_matrix = zero,
             base = list(child1_cost_matrix = g1, child2_cost_matrix = g2))
  out <- child_oop_matrices(pc, 2)
  # Approach A, written out
  g <- g1 + g2
  s1 <- ifelse(g > 0, g1 / pmax(g, 1e-9), 0.5)
  expect_identical(out$child1, s1 * C)
  expect_identical(out$child2, (1 - s1) * C)
  # No subsidy fields at all: same
  pc0 <- pc[c('C_matrix', 'base')]
  expect_identical(child_oop_matrices(pc0, 2), out)
})



test_that('compute_tax_matrices: a return claiming one child counts its net-of-subsidy expenses', {
  ex <- infant_example()
  base <- list(gross_ecec_cost_matrix = ex$g1 + ex$g2,
               child1_cost_matrix = ex$g1, child2_cost_matrix = ex$g2)
  pre_care <- list(taxes_matrix = matrix(0, 2, 1), ctc_matrix = matrix(0, 2, 1))
  base <- lapply(base, function(m) rbind(m, m))
  # Row 1: one return claiming both children; row 2: two returns, one per child
  slot <- function(rows, parts) list(rows = rows, cols = 1, parts = parts, state = list(), tax_room = 0)
  tax_slots <- list(slot(1:2, list(NULL, 2L)), slot(2L, list(1L)))
  # Refundable 20% credit, expenses capped at $6,000 per return
  cdctc <- function(expenses, state, tax_room) list(nonref = 0, ref = 0.2 * pmin(expenses, 6000))
  subsidy <- demand_subsidy_by_child(list(child1 = rbind(ex$s1, ex$s1), child2 = rbind(ex$s2, ex$s2)),
                                     base, 2)
  out <- compute_tax_matrices(base, subsidy, cdctc, pre_care, tax_slots)
  # Row 1: 20% of min(7,000, 6,000). Row 2: 20% of 2,000 (infant) + 20% of 5,000
  expect_equal(out$cdctc_matrix[, 1], c(1200, 1400))
  # Zero subsidies: gross-cost shares, unchanged
  zero <- demand_subsidy_by_child(list(child1 = 0 * subsidy$child1, child2 = 0 * subsidy$child2), base, 2)
  out0 <- compute_tax_matrices(base, zero, cdctc, pre_care, tax_slots)
  expect_equal(out0$cdctc_matrix[, 1], c(1200, 2200))
})
