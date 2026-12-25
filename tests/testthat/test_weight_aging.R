#------------------------------------------------------------------------------
# test_weight_aging.R
#
# Weights of families with young children (Dec 25, 2026):
#   - aging: a parent unit with a child under 5 is aged with its children's
#     growth factor, so family and child counts move together
#   - budget totals: child-level dollars on children's weights, family-level
#     dollars on family weights
#   - -b refuses a baseline solved under another rule
#------------------------------------------------------------------------------

source(test_path('..', '..', 'src', '3_simulation', '3b_run_simulation_year.R'), local = TRUE)
source(test_path('..', '..', 'src', '3_simulation', '3d_accumulate_results.R'), local = TRUE)
source(test_path('..', '..', 'src', '3_simulation', '3e_expected_only.R'), local = TRUE)

# The mechanical effect loads the scenario's supply policy by file name; here it is always this one
# (3d was sourced into this file's environment, so its functions find this definition first)
TEST_SUPPLY_RATES <- c(0, 1, 2, 3)
load_supply_policy <- function(...) list(supply_subsidy = TEST_SUPPLY_RATES)


make_aging_tables <- function() {

  # Three households.
  #   hh 1: married parents (30, 33), children aged 1 and 3 (and one aged 8)
  #   hh 2: unit 'a' = single mother (40) with a child aged 0; unit 'b' = a caregiver unit, the mother's own
  #         mother (62) caring for a grandchild aged 4 with no parent present; plus an unrelated adult (50)
  #   hh 3: married parents (45, 47) whose only child is 9: no child under 5
  household_members <- tribble(
    ~hh_id, ~hhm_id, ~child_id, ~tax_unit_id, ~per_weight, ~age, ~married,
    1L, 1L, NA, 11L, 100, 30L, 1L,
    1L, 2L, NA, 11L, 110, 33L, 1L,
    1L, NA, 1L, 11L, 120, 1L,  0L,
    1L, NA, 2L, 11L, 90,  3L,  0L,
    1L, NA, 3L, 11L, 95,  8L,  0L,
    2L, 1L, NA, 21L, 80,  40L, 0L,
    2L, 2L, NA, 22L, 70,  62L, 0L,
    2L, 3L, NA, 23L, 60,  50L, 0L,
    2L, NA, 1L, 21L, 85,  0L,  0L,
    2L, NA, 2L, 22L, 75,  4L,  0L,
    3L, 1L, NA, 31L, 200, 45L, 1L,
    3L, 2L, NA, 31L, 210, 47L, 1L,
    3L, NA, 1L, 31L, 190, 9L,  0L
  )
  units <- tribble(
    ~hh_id, ~parent_unit_id, ~hhm_id1, ~hhm_id2, ~per_weight1, ~per_weight2, ~caregiver_unit,
    1L, '1_2', 1L, 2L, 100, 110, 0L,
    2L, 'a',   1L, NA, 80,  NA,  0L,
    2L, 'b',   2L, NA, 70,  NA,  1L,
    3L, '1_2', 1L, 2L, 200, 210, 0L
  )
  parent_units <- units %>%
    expand_grid(employment_choice = c('none', 'pt', 'ft')) %>%
    mutate(earnings1 = 1, earnings2 = 1, hourly_earnings1 = 1, hourly_earnings2 = 1)
  children <- tribble(
    ~hh_id, ~child_id, ~parent_unit_id, ~child_weight, ~age,
    1L, 1L, '1_2', 120, 1L,
    1L, 2L, '1_2', 90,  3L,
    1L, 3L, '1_2', 95,  8L,
    2L, 1L, 'a',   85,  0L,
    2L, 2L, 'b',   75,  4L,
    3L, 1L, '1_2', 190, 9L
  )
  list(
    household_members = household_members, parent_units = parent_units, children = children,
    households = tibble(hh_id = 1:3, hh_weight = c(100, 80, 200)),
    tax_units = tibble(tax_unit_id = c(11L, 21L, 22L, 23L, 31L), tax_unit_weight = c(100, 80, 70, 60, 200))
  )
}

make_projections <- function() {

  # Population by single year of age and marital status, base year 2024 and target 2030: children shrink (more
  # the younger they are), adults grow (more the older and if unmarried)
  ages <- 0:70
  row <- function(year, married) {
    n <- if (year == 2024) rep(1000, length(ages)) else
      1000 * if_else(ages < 16, 0.85 + 0.01 * ages, 1.00 + 0.004 * ages + if (married) 0 else 0.10)
    setNames(as.list(n), paste0(if (married) 'married_' else 'unmarried_', ages))
  }
  bind_rows(
    c(list(year = 2024), row(2024, TRUE), row(2024, FALSE)),
    c(list(year = 2030), row(2030, TRUE), row(2030, FALSE))
  ) %>% as_tibble()
}

family_weight <- function(pu) (pu$per_weight1 + coalesce(pu$per_weight2, pu$per_weight1)) / 2

unit_table <- function(tabs) {
  # One row per parent unit: family weight, and the summed weight of its children under 5
  tabs$parent_units %>%
    filter(employment_choice == 'none') %>%
    mutate(family = family_weight(.)) %>%
    left_join(tabs$children %>% filter(age < 5) %>% group_by(hh_id, parent_unit_id) %>%
                summarise(children = sum(child_weight), n_under5 = n(), .groups = 'drop'),
              by = c('hh_id', 'parent_unit_id'))
}


test_that('a family with a child under 5 is aged with its children: family and child counts move together', {
  base <- make_aging_tables()
  macro <- make_projections()
  aged <- age_demographics(base, macro, 2030, 2024)

  u0 <- unit_table(base)
  u1 <- unit_table(aged)
  young <- !is.na(u0$children)
  expect_equal(sum(young), 3)

  # Every such family's weight grew by exactly the growth of its under-5 children's summed weight, so the ratio
  # of the family's weight to its children's is the same after aging as in the base year, for every family
  expect_equal(u1$family[young] / u1$children[young], u0$family[young] / u0$children[young], tolerance = 1e-12)
  expect_equal(u1$family[young] / u0$family[young], u1$children[young] / u0$children[young], tolerance = 1e-12)
  # ... and so is the weighted child count by family weights, family by family
  expect_equal(u1$family[young] * u1$n_under5[young] / (u0$family[young] * u0$n_under5[young]),
               u1$children[young] / u0$children[young], tolerance = 1e-12)

  # Both parents of a unit get the same factor; the family factor is the weighted mean of the children's
  # (hh 1: children aged 1 and 3 with weights 120 and 90; factors 0.86 and 0.88)
  p1 <- aged$parent_units %>% filter(hh_id == 1L, employment_choice == 'pt')
  expect_equal(p1$per_weight1 / 100, (120 * 0.86 + 90 * 0.88) / 210, tolerance = 1e-12)
  expect_equal(p1$per_weight2 / 110, p1$per_weight1 / 100, tolerance = 1e-12)
  # The caregiver unit (no parent present) follows its child (aged 4: 0.89), as does the single mother (aged 0: 0.85)
  expect_equal(aged$parent_units %>% filter(hh_id == 2L, parent_unit_id == 'b') %>% pull(per_weight1), rep(70 * 0.89, 3))
  expect_equal(aged$parent_units %>% filter(hh_id == 2L, parent_unit_id == 'a') %>% pull(per_weight1), rep(80 * 0.85, 3))

  # A unit with no child under 5 keeps each parent's own factor (married, 45 and 47)
  p3 <- aged$parent_units %>% filter(hh_id == 3L, employment_choice == 'none')
  expect_equal(c(p3$per_weight1 / 200, p3$per_weight2 / 210), c(1 + 0.004 * 45, 1 + 0.004 * 47), tolerance = 1e-12)

  # Children's weights follow the child projections, with either rule
  old <- age_demographics(base, macro, 2030, 2024, family_weights_follow_children = FALSE)
  expect_equal(aged$children$child_weight, base$children$child_weight * (0.85 + 0.01 * base$children$age))
  expect_identical(aged$children, old$children)

  # The same factor reaches the parents in the person table, hence household and tax-unit weights
  hm <- aged$household_members
  expect_equal(hm$per_weight[hm$hh_id == 1L & hm$hhm_id %in% 1:2] / c(100, 110), rep(p1$per_weight1 / 100, 2), tolerance = 1e-12)
  expect_equal(hm$per_weight[hm$hh_id == 2L & hm$hhm_id %in% 3L], 60 * (1 + 0.004 * 50 + 0.10))   # adult with no child: own rule
  expect_false(isTRUE(all.equal(aged$households$hh_weight[1], old$households$hh_weight[1])))
  expect_equal(aged$households$hh_weight[3], old$households$hh_weight[3])
  expect_equal(aged$tax_units$tax_unit_weight[5], old$tax_units$tax_unit_weight[5])

  # Aggregate counts of children under 5 by family weights and by children's weights now grow at nearly the same
  # rate (not exactly: families differ in their base-year ratio); under the old rule they move apart
  growth <- function(tabs) {
    u <- unit_table(tabs)[young, ]
    c(family = sum(u$family * u$n_under5), children = sum(u$children))
  }
  g_new <- growth(aged) / growth(base)
  g_old <- growth(old) / growth(base)
  expect_lt(abs(g_new[['family']] - g_new[['children']]), 0.005)
  expect_gt(g_old[['family']] - g_old[['children']], 0.20)
})


test_that('the rule before Dec 25, 2026 stays reachable and the base year is untouched', {
  base <- make_aging_tables()
  macro <- make_projections()
  old <- age_demographics(base, macro, 2030, 2024, family_weights_follow_children = FALSE)
  # Old rule: each parent by own age and marital status (married 30 and 33; unmarried 40)
  p1 <- old$parent_units %>% filter(hh_id == 1L, employment_choice == 'none')
  expect_equal(c(p1$per_weight1 / 100, p1$per_weight2 / 110), c(1.12, 1.132), tolerance = 1e-12)
  expect_equal(old$parent_units %>% filter(hh_id == 2L, parent_unit_id == 'a') %>% pull(per_weight1), rep(80 * 1.26, 3))
  expect_identical(age_demographics(base, macro, 2024, 2024), base)
  expect_identical(age_microdata_to_year(base, macro, 2024, 2024), base)
})


make_budget_rows <- function(credit = 0) {

  # Two-child rows: rows 1-3 are the pairs of ONE family with three children under 5 (family weight 300, children's
  # weights 330, 360, 390), row 4 an ordinary two-child family. One-child rows: two families.
  # Pair rows hold a third of the family weight and half of each child's weight (the child is in two pairs).
  child_w <- c(a = 330, b = 360, c = 390)
  child_subsidy <- c(a = 1000, b = 2000, c = 4000)       # each child's demand subsidy
  pairs <- list(c('a', 'b'), c('a', 'c'), c('b', 'c'))
  two <- tibble(
    hh_id = c(1L, 1L, 1L, 2L), parent_unit_id = 1L, pseudofamily_id = c(1L, 2L, 3L, 1L),
    pair_factor = c(1.5, 1.5, 1.5, 1), n_children_original = c(3L, 3L, 3L, 2L), n_children = 2L,   # as in the records
    per_weight1 = c(100, 100, 100, 500), per_weight2 = c(100, 100, 100, 400),
    child_weight.1 = c(child_w[c('a', 'a', 'b')] / 2, 520), child_weight.2 = c(child_w[c('b', 'c', 'c')] / 2, 480),
    child_age.1 = c(0L, 0L, 2L, 1L), child_age.2 = c(2L, 4L, 4L, 3L),
    subsidy.1 = c(child_subsidy[c('a', 'a', 'b')], 700), subsidy.2 = c(child_subsidy[c('b', 'c', 'c')], 300),
    ecec_type.1 = 'High-Priced Center-Based', ecec_hours.1 = 'ft',
    ecec_type.2 = c('Home-Based', 'Parent Only', 'Parent Only', 'Low-Priced Center-Based'), ecec_hours.2 = c('pt', 'none', 'none', 'ft'),
    employment_choice = 'ft', cdctc = c(60, 90, 30, 200), ctc = 10, eitc = 5, transfer = c(40, 40, 40, 70),
    employer_payroll_tax.none = 0, employer_payroll_tax.pt = 50, employer_payroll_tax.ft = 100,
    policy_child_credit.1 = credit, policy_child_credit.2 = credit
  ) %>% mutate(subsidy = subsidy.1 + subsidy.2,
               taxes = 3000 - credit * n_children_original)   # the policy pays the family's whole credit in taxes
  one <- tibble(
    hh_id = c(3L, 4L), parent_unit_id = 1L, pseudofamily_id = 1L, pair_factor = 1, n_children_original = 1L, n_children = 1L,
    per_weight1 = c(250, 150), per_weight2 = c(NA, 170),
    child_weight.1 = c(300, 140), child_weight.2 = NA_real_, child_age.1 = c(4L, 0L), child_age.2 = NA_integer_,
    subsidy.1 = c(900, 0), subsidy.2 = 0,
    ecec_type.1 = c('Home-Based', 'Parent Only'), ecec_hours.1 = c('ft', 'none'),
    employment_choice = c('pt', 'none'), cdctc = c(80, 0), ctc = 10, eitc = 5, transfer = 0,
    employer_payroll_tax.none = 0, employer_payroll_tax.pt = 50, employer_payroll_tax.ft = 100,
    policy_child_credit.1 = credit, policy_child_credit.2 = 0
  ) %>% mutate(subsidy = subsidy.1, taxes = 1000 - credit * n_children_original)
  list(c1 = one, c2plus = two, child_w = child_w, child_subsidy = child_subsidy)
}

budget_totals <- function(rows, rates = c(0, 0, 0, 0)) {
  bind_rows(aggregate_fiscal_cost(rows$c1, 1, rates, rates), aggregate_fiscal_cost(rows$c2plus, 2, rates, rates)) %>%
    summarise(across(where(is.numeric), sum))
}


test_that('child-level dollars are summed with children\'s weights, family-level dollars with family weights', {
  rows <- make_budget_rows()
  tot <- budget_totals(rows)

  # Demand subsidy: each child's own subsidy times the child's own weight; the three-child family counts each of
  # its children once
  big <- sum(rows$child_subsidy * rows$child_w)
  expect_equal(tot$demand_subsidy, big + 700 * 520 + 300 * 480 + 900 * 300 + 0 * 140)
  # (with family weights it was a different number)
  family_weights_total <- sum(rows$c2plus$subsidy * 100 * 1.5 * c(1, 1, 1, 0)) + 1000 * 450 + 900 * 250
  expect_false(isTRUE(all.equal(tot$demand_subsidy, family_weights_total)))

  # Taxes, child tax and earned income credits and transfers: family weights (pair rows a third each)
  fam2 <- c(100, 100, 100, 450); fam1 <- c(250, 160)
  expect_equal(tot$tax_revenue, sum((3000 + 100) * fam2) + (1000 + 50) * 250 + (1000 + 0) * 160)
  expect_equal(tot$ctc_cost, 10 * (sum(fam2) + sum(fam1)))
  expect_equal(tot$transfer_cost, sum(c(40, 40, 40, 70) * fam2))
  # The child care credit: family weight with the pair factor, as before
  expect_equal(tot$cdctc_cost, sum(c(60, 90, 30) * 100 * 1.5) + 200 * 450 + 80 * 250)
  expect_equal(tot$n_children_weighted, sum(rows$child_w) + 520 + 480 + 300 + 140)

  # Supply and employer subsidies: each child's hours times the rate times the child's weight
  rates <- c(0, 1, 2, 3)
  tot_r <- budget_totals(rows, rates)
  h <- HOURS_ANNUAL
  expected_supply <-
    2 * h[['ft']] * sum(rows$child_w[c('a', 'a', 'b')] / 2) + 3 * h[['pt']] * rows$child_w[['b']] / 2 +   # big family
    2 * h[['ft']] * 520 + 1 * h[['ft']] * 480 +                                                             # two-child family
    3 * h[['ft']] * 300                                                                                     # one-child family
  expect_equal(tot_r$supply_subsidy, expected_supply)
  expect_equal(tot_r$employer_subsidy, expected_supply)
})


test_that('a child allowance costs amount x children by children\'s weights', {
  amount <- 1000
  without <- budget_totals(make_budget_rows(0))
  with <- budget_totals(make_budget_rows(amount))
  rows <- make_budget_rows(amount)

  children <- sum(rows$child_w) + 520 + 480 + 300 + 140
  expect_equal(without$tax_revenue - with$tax_revenue, amount * children)
  expect_equal(with$n_children_weighted, children)
  # With family weights it would have been amount x children by family weights: not the same number
  family_children <- 3 * 300 + 2 * 450 + 250 + 160
  expect_false(isTRUE(all.equal(without$tax_revenue - with$tax_revenue, amount * family_children)))

  # Nothing else moves
  for (col in c('demand_subsidy', 'cdctc_cost', 'ctc_cost', 'eitc_cost', 'transfer_cost', 'n_parent_units_weighted')) {
    expect_equal(with[[col]], without[[col]])
  }

  # The shipped allowance policies declare, per row, credits that add up to what they take off taxes
  for (policy in c('child_ubi_1k', 'child_ubi_10k', 'child_ubi_20k', 'child_ubi_age_dep')) {
    env <- new.env()
    source(test_path('..', '..', 'config', 'policy_tax', paste0(policy, '.R')), local = env)
    for (n_children in 1:2) {
      df <- (if (n_children == 1) rows$c1 else rows$c2plus) %>%
        mutate(policy_tax_adj.none = 0, policy_tax_adj.pt = 0, policy_tax_adj.ft = 0,
               policy_child_credit.1 = 0, policy_child_credit.2 = 0)
      out <- env$do_tax_policy(df, n_children = n_children, year = 2026)
      declared <- (out$policy_child_credit.1 + out$policy_child_credit.2) * out$n_children_original / n_children
      expect_true(all(declared > 0))
      for (emp in c('none', 'pt', 'ft')) expect_equal(-out[[paste0('policy_tax_adj.', emp)]], declared)
    }
  }
})


test_that('budget identities hold: by-age totals equal the year totals, and unchanged rules have no mechanical effect', {
  rows <- make_budget_rows(1000)
  rates <- c(0, 1, 2, 3)
  result <- list(converged = TRUE, parent_units = rows[c('c1', 'c2plus')], supply_subsidy = rates,
                 employer_subsidy = c(0, 0), L_req = matrix(0, 4, 2), employer_subsidy_sectors = integer(0))
  year_level <- budget_totals(rows, rates)
  by_age <- aggregate_year_fiscal_cost_by_age(result, 2026)
  for (col in c('demand_subsidy', 'supply_subsidy', 'cdctc_cost', 'transfer_cost', 'tax_revenue')) {
    expect_equal(sum(by_age[[col]]), year_level[[col]])
  }
  # Each child's subsidy goes to that child's own age: age 4 holds child c of the big family and the one-child family
  expect_equal(by_age$demand_subsidy[by_age$child_age == 4], 4000 * 390 + 900 * 300)

  # Net = direct + tax effects in the year totals of the output (billions), built from these same sums
  out <- aggregate_year_fiscal_cost(result, 2026)
  expect_equal(out$total_demand_subsidy * 1e9, year_level$demand_subsidy)
  expect_equal(out$total_tax_revenue * 1e9, year_level$tax_revenue)
  expect_equal(out$demand_subsidy_per_child, year_level$demand_subsidy / year_level$n_children_weighted)

  # Mechanical effect with the scenario's rules equal to the baseline's: the subsidies equal the levels and the
  # tax change is zero (also for the declared per-child credits)
  K <- 3
  mech <- lapply(c(c1 = 'c1', c2plus = 'c2plus'), function(pu) {
    df <- rows[[pu]] %>% mutate(choice = 2L)
    n <- nrow(df)
    at_choice <- function(x) { m <- matrix(0, n, K); m[, 2] <- x; m }
    list(df = df,
         mech = list(pc = list(subsidy_matrix = at_choice(df$subsidy), subsidy_child1_matrix = at_choice(df$subsidy.1),
                               subsidy_child2_matrix = if (pu == 'c2plus') at_choice(df$subsidy.2) else NULL,
                               cdctc_matrix = at_choice(df$cdctc), transfer_matrix = at_choice(df$transfer),
                               taxes_matrix = at_choice(df$taxes)),
                     unit_map = list(first_rows = seq_len(n), unit_idx = seq_len(n)),
                     child_credit = list(df$policy_child_credit.1, df$policy_child_credit.2)))
  })
  baseline <- list(converged = TRUE, parent_units = lapply(mech, `[[`, 'df'), prices = rep(1, 4))
  m <- compute_mechanical_fiscal_effect(baseline, lapply(mech, `[[`, 'mech'), 'any', 2026)
  expect_equal(m$mechanical_demand_subsidy * 1e9, year_level$demand_subsidy)
  expect_equal(m$mechanical_supply_subsidy * 1e9, year_level$supply_subsidy)
  expect_equal(m$mechanical_cdctc_cost * 1e9, year_level$cdctc_cost)
  expect_equal(m$mechanical_tax_change, 0)

  # A scenario that adds a 1,000 allowance to a baseline without one: the mechanical tax change is
  # minus amount x children by children's weights
  rows0 <- make_budget_rows(0)
  baseline0 <- list(converged = TRUE, parent_units = lapply(rows0[c('c1', 'c2plus')], function(d) mutate(d, choice = 2L)),
                    prices = rep(1, 4))
  m1 <- compute_mechanical_fiscal_effect(baseline0, lapply(mech, `[[`, 'mech'), 'any', 2026)
  expect_equal(m1$mechanical_tax_change * 1e9, -1000 * year_level$n_children_weighted)
})


test_that('records without the subsidy by child are refused, and -b refuses a baseline under another weight rule', {
  rows <- make_budget_rows()
  expect_error(aggregate_fiscal_cost(select(rows$c2plus, -subsidy.2), 2), 'demand subsidy by child')

  expect_silent(check_baseline_weight_rule(SIM_WEIGHT_RULE, '202612250000', 2026))
  expect_error(check_baseline_weight_rule(NULL, '202612242228', 2026), 'another rule for weights')
  expect_error(check_baseline_weight_rule(NULL, '202612242228', 2026), 'before Dec 25, 2026')
  expect_error(check_baseline_weight_rule('some_other_rule', '202612242228', 2030), 'Rerun the baseline')

  # The baseline writes the rule and the loader checks it
  writer <- paste(readLines(test_path('..', '..', 'src', '3_simulation', '3c_run_scenario.R')), collapse = '\n')
  expect_match(writer, 'weight_rule = SIM_WEIGHT_RULE', fixed = TRUE)
  expect_match(paste(deparse(load_baseline_year_result), collapse = '\n'), 'check_baseline_weight_rule(', fixed = TRUE)
})
