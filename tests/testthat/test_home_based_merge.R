#------------------------------------------------------------------------------
# test_home_based_merge.R
#
# Tests for the merged Home-Based market sector (paid and unpaid home-based
# care in one sector; unpaid users carry a price wedge of exactly 0).
#------------------------------------------------------------------------------

source(test_path('..', '..', 'src', '3_simulation', '3c_run_scenario.R'), local = TRUE)



test_that('choice catalog has 13 care choices, 39 and 507 total choices', {
  expect_equal(N_CHILD_CHOICES, 13)
  expect_equal(nrow(get_choice_catalog(1, cache = FALSE)), 39)
  expect_equal(nrow(get_choice_catalog(2, cache = FALSE)), 507)
  expect_equal(N_CHOICES_1_CHILD, 39)
  expect_equal(N_CHOICES_2_CHILD, 507)
  expect_false(any(grepl('Paid Home-Based|Unpaid Home-Based', CHILD_CARE_CHOICES$ecec_type)))
  expect_equal(sum(CHILD_CARE_CHOICES$ecec_type == 'Home-Based'), 2)
})



test_that('Home-Based is market sector 4 in the catalog and sector mapping', {
  cat1 <- get_choice_catalog(1, cache = FALSE)
  hb <- cat1 %>% filter(child1_ecec_type == 'Home-Based')
  expect_true(all(hb$child1_market_sector_id == 4))
  expect_equal(MARKET_SECTORS[4], 'Home-Based')
  expect_equal(SECTOR_MAPPING$sector_id[SECTOR_MAPPING$ecec_type == 'Home-Based'], 4)

  # Every Home-Based choice has positive hours, so it adds sector-4 hours to
  # labor demand regardless of the family's price wedge (zero-wedge users count)
  expect_true(all(HOURS_ANNUAL[hb$child1_hours_choice] > 0))
})



test_that('zero Home-Based wedge gives zero care cost (hence zero subsidy)', {
  cat1 <- get_choice_catalog(1, cache = FALSE)
  pu <- tibble(hh_id = 1:2, parent_unit_id = '1')
  for (pref in c('agi', 'magi')) {
    # Values must differ by employment (compute_base_matrices checks AGI varies)
    for (emp in c('none', 'pt', 'ft')) {
      pu[[paste0(pref, '.', emp)]] <- c(none = 2e4, pt = 3.5e4, ft = 5e4)[[emp]]
    }
  }
  base <- compute_base_matrices(
    parent_units_df         = pu,
    catalog                 = cat1,
    P                       = c(0, 5, 10, 6),
    n_children              = 1,
    price_wedge.center_low  = c(1, 1),
    price_wedge.center_high = c(1, 1),
    price_wedge.home        = c(0, 1),
    agi_matrix              = build_employment_matrix(pu, cat1$employment_choice, 'agi'),
    magi_matrix             = build_employment_matrix(pu, cat1$employment_choice, 'magi'),
    other_paid_cost         = list()
  )
  hb_cols <- which(cat1$child1_ecec_type == 'Home-Based')
  expect_true(all(base$child1_cost_matrix[1, hb_cols] == 0))
  expect_true(all(base$child1_cost_matrix[2, hb_cols] > 0))
})



test_that('Home-Based wedge clip keeps exact zeros; center clips stay at 0.1', {
  skip_if_not_installed('ranger')
  skip_if_not_installed('Hmisc')
  # compute_price_wedge_cache() calls Hmisc::wtd.quantile unqualified
  suppressPackageStartupMessages(library(Hmisc))
  set.seed(1)
  n <- 400
  train <- tibble(
    income_pctile = sample(1:100, n, TRUE),
    region        = factor(sample(c('1', '2', '3', '4'), n, TRUE)),
    n_parents     = sample(1:2, n, TRUE),
    child_age     = sample(0:4, n, TRUE)
  )
  fit_qrf <- function(target) {
    m <- ranger::ranger(target ~ income_pctile + region + n_parents + child_age,
                        data = mutate(train, target = target), quantreg = TRUE,
                        num.trees = 50, min.node.size = 20)
    m$region_levels <- levels(train$region)
    m
  }
  qrf_models <- list(
    center_low_price  = fit_qrf(runif(n, 0, 2)),
    center_high_price = fit_qrf(runif(n, 0, 2)),
    home_price        = fit_qrf(if_else(runif(n) < 0.4, 0, runif(n, 0.5, 2))),
    other_paid_price  = fit_qrf(runif(n, 0.5, 2))
  )
  # Tag mocks with the current specs (the cache refuses stale models)
  for (key in names(qrf_models)) qrf_models[[key]]$wedge_spec <- PRICE_WEDGE_SPECS[[key]]
  m <- 300
  parent_units <- tibble(hh_id = 1:m, parent_unit_id = '1', n_parents = sample(1:2, m, TRUE),
                         baseline_agi1 = runif(m, 1e4, 2e5), baseline_agi2 = NA_real_,
                         per_weight1 = 1, per_weight2 = NA_real_)
  children <- tibble(hh_id = 1:m, parent_unit_id = '1', age = sample(0:4, m, TRUE), child_weight = 1)
  households <- tibble(hh_id = 1:m, region = sample(c('1', '2', '3', '4'), m, TRUE),
                       income = runif(m, 1e4, 2e5))
  if (!exists('random_seed_base')) random_seed_base <<- 0
  cache <- suppressWarnings(compute_price_wedge_cache(parent_units, children, households, qrf_models))
  expect_true(any(cache$price_wedge.home == 0))
  expect_true(all(cache$price_wedge.home >= 0))
  expect_true(all(cache$price_wedge.center_low >= 0.1))
})
