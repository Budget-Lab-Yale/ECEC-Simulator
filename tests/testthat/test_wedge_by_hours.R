#------------------------------------------------------------------------------
# test_wedge_by_hours.R
#
# Tests for the hours-specific price wedges (--wedge-by-hours scaled |
# separate): the part-time and full-time factors, the wedge cache columns,
# and the cost matrices that read the wedge for the hours of each child's care.
#------------------------------------------------------------------------------

source(test_path('..', '..', 'src', '3_simulation', '3c_run_scenario.R'), local = TRUE)



make_wedge_test_inputs <- function() {

  #----------------------------------------------------------------------------
  # Mock wedge models (income-tercile cell models), hours-specific factors and
  # models, and ACS-like tables for compute_price_wedge_cache().
  #
  # Returns: (list) qrf_models, by_hours, parent_units, children, households
  #----------------------------------------------------------------------------

  quantile_levels <- seq(0.01, 0.99, 0.01)
  cell_model <- function(lo, hi, zero_share = 0) {
    q <- seq(lo, hi, length.out = 99)
    q[seq_len(round(99 * zero_share))] <- 0
    structure(
      list(breaks = PRICE_WEDGE_INCOME_BREAKS, quantile_levels = quantile_levels,
           cell_quantiles = matrix(q, 3, 99, byrow = TRUE), region_levels = c('1', '2', '3', '4')),
      class = 'wedge_cell_quantiles'
    )
  }
  qrf_models <- list(
    center_low_price  = cell_model(0.5, 1.5),
    center_high_price = cell_model(0.5, 6),
    home_price        = cell_model(0.2, 2, zero_share = 0.4),
    other_paid_price  = cell_model(0.05, 2)
  )
  for (key in names(qrf_models)) qrf_models[[key]]$wedge_spec <- PRICE_WEDGE_SPECS[[key]]

  stats <- function(factor_pt, factor_ft, n_pt = 500, n_ft = 500) {
    list(hours_cut = WEDGE_HOURS_CUT, n = n_pt + n_ft, n_pt = n_pt, n_ft = n_ft, ess_pt = n_pt / 2,
         ess_ft = n_ft / 2, factor_pt = factor_pt, factor_ft = factor_ft)
  }
  by_hours <- list(
    hours_cut         = WEDGE_HOURS_CUT,
    center_low_price  = list(stats = stats(1.2, 0.9),
                             models = list(pt = cell_model(1, 2), ft = cell_model(0.4, 1.2))),
    # Part-time group too thin for its own model
    center_high_price = list(stats = stats(1.3, 0.9, n_pt = 30),
                             models = list(pt = cell_model(3, 4), ft = cell_model(0.5, 4))),
    home_price        = list(stats = stats(1.5, 0.8),
                             models = list(pt = cell_model(0.2, 3, zero_share = 0.6),
                                           ft = cell_model(0.2, 2, zero_share = 0.2))),
    # No full-time model at all
    other_paid_price  = list(stats = stats(1.1, 0.7), models = list(pt = cell_model(0.5, 3), ft = NULL))
  )

  set.seed(3)
  m <- 400
  list(
    qrf_models   = qrf_models,
    by_hours     = by_hours,
    parent_units = tibble(hh_id = 1:m, parent_unit_id = '1', n_parents = sample(1:2, m, TRUE)),
    children     = tibble(hh_id = 1:m, parent_unit_id = '1', age = sample(0:4, m, TRUE), child_weight = 1),
    households   = tibble(hh_id = 1:m, region = sample(c('1', '2', '3', '4'), m, TRUE),
                          income = runif(m, 1e4, 2e5))
  )
}



test_that('factors are hours-group means over the pooled mean, and average back to 1', {
  df <- tibble(
    price_wedge = c(2, 2, 1, 1, 0),
    weight      = c(1, 1, 2, 1, 1),
    hours       = c(5, 19.9, 20, 40, 45)
  )
  st <- summarise_wedge_by_hours(df)
  expect_equal(c(st$n_pt, st$n_ft), c(2, 3))
  expect_equal(st$mean, 7 / 6)
  expect_equal(st$mean_pt, 2)
  expect_equal(st$mean_ft, 3 / 4)
  expect_equal(st$factor_pt, 2 / (7 / 6))
  expect_equal(st$factor_ft, (3 / 4) / (7 / 6))
  # Weighted by the hours groups' weight shares the factors average to 1
  expect_equal(st$weight_share_pt * st$factor_pt + (1 - st$weight_share_pt) * st$factor_ft, 1)
  expect_equal(st$ess_pt, 2)
  expect_equal(st$ess_ft, 16 / 6)
  expect_equal(st$zero_share_ft, 1 / 4)
  expect_equal(st$zero_share_pt, 0)
})



test_that('an empty hours group gives a factor of 1, missing hours stop', {
  df <- tibble(price_wedge = c(1, 2), weight = c(1, 1), hours = c(30, 40))
  st <- summarise_wedge_by_hours(df)
  expect_equal(st$n_pt, 0)
  expect_equal(st$factor_pt, 1)
  expect_equal(st$factor_ft, 1)
  expect_error(summarise_wedge_by_hours(mutate(df, hours = c(NA, 40))), 'missing hours')
})



test_that('option off returns the pooled columns only; on leaves them unchanged', {
  suppressPackageStartupMessages(library(Hmisc))
  x <- make_wedge_test_inputs()
  if (!exists('random_seed_base')) random_seed_base <<- 0
  off <- compute_price_wedge_cache(x$parent_units, x$children, x$households, x$qrf_models)
  expect_equal(names(off), c('hh_id', 'parent_unit_id', 'price_wedge.center_low', 'price_wedge.center_high',
                             'price_wedge.home', 'price_wedge.other_paid'))
  for (mode in c('scaled', 'separate')) {
    on <- suppressMessages(compute_price_wedge_cache(x$parent_units, x$children, x$households, x$qrf_models,
                                                     wedge_by_hours = mode, by_hours = x$by_hours))
    expect_identical(on[names(off)], off)
    expect_equal(ncol(on), 14)
  }
  expect_error(compute_price_wedge_cache(x$parent_units, x$children, x$households, x$qrf_models,
                                         wedge_by_hours = 'scaled'), 'hours-specific')
})



test_that('scaled wedges are the pooled wedge times the factor, clipped, zeros kept', {
  suppressPackageStartupMessages(library(Hmisc))
  x <- make_wedge_test_inputs()
  if (!exists('random_seed_base')) random_seed_base <<- 0
  on <- compute_price_wedge_cache(x$parent_units, x$children, x$households, x$qrf_models,
                                  wedge_by_hours = 'scaled', by_hours = x$by_hours)
  expect_equal(on$price_wedge_pt.center_low, pmin(5, on$price_wedge.center_low * 1.2))
  expect_equal(on$price_wedge_ft.center_low, pmax(0.1, on$price_wedge.center_low * 0.9))
  # Upper bound binds for part-time high-priced centers (pooled wedges reach 5)
  expect_true(any(on$price_wedge.center_high == 5))
  expect_equal(on$price_wedge_pt.center_high, pmin(5, on$price_wedge.center_high * 1.3))
  expect_true(max(on$price_wedge_pt.center_high) == 5)
  # Lower bound binds for full-time Other Paid (pooled wedges reach 0.1)
  expect_true(any(on$price_wedge.other_paid == 0.1))
  expect_true(min(on$price_wedge_ft.other_paid) == 0.1)
  # Home-Based: unpaid families stay unpaid at both hours, paid stay paid
  zero <- on$price_wedge.home == 0
  expect_true(any(zero) && any(!zero))
  expect_true(all(on$price_wedge_pt.home[zero] == 0) && all(on$price_wedge_ft.home[zero] == 0))
  expect_true(all(on$price_wedge_pt.home[!zero] > 0) && all(on$price_wedge_ft.home[!zero] > 0))
  expect_equal(on$price_wedge_ft.home, on$price_wedge.home * 0.8)
})



test_that('separate wedges read the same percentile off the hours models; thin groups are scaled', {
  suppressPackageStartupMessages(library(Hmisc))
  x <- make_wedge_test_inputs()
  if (!exists('random_seed_base')) random_seed_base <<- 0
  out <- capture.output(
    on <- compute_price_wedge_cache(x$parent_units, x$children, x$households, x$qrf_models,
                                    wedge_by_hours = 'separate', by_hours = x$by_hours)
  )
  # The drawn percentile, recovered from the pooled low-priced-center wedge
  # (its mock quantiles are strictly increasing and inside the bounds)
  grid <- x$qrf_models$center_low_price$cell_quantiles[1, ]
  idx  <- match(round(on$price_wedge.center_low, 10), round(grid, 10))
  expect_false(any(is.na(idx)))
  expect_equal(on$price_wedge_pt.center_low, seq(1, 2, length.out = 99)[idx])
  expect_equal(on$price_wedge_ft.center_low, seq(0.4, 1.2, length.out = 99)[idx])
  # Home-Based keeps exact zeros from each hours model
  q_pt <- seq(0.2, 3, length.out = 99); q_pt[1:59] <- 0
  expect_equal(on$price_wedge_pt.home, q_pt[idx])
  # Thin part-time group (30 arrangements) and missing full-time model: scaled
  expect_equal(on$price_wedge_pt.center_high, pmin(5, on$price_wedge.center_high * 1.3))
  expect_equal(on$price_wedge_ft.center_high, pmin(5, seq(0.5, 4, length.out = 99)[idx]))
  expect_equal(on$price_wedge_ft.other_paid, pmax(0.1, on$price_wedge.other_paid * 0.7))
  expect_equal(sum(grepl('uses the scaled wedge', out)), 2)
})



test_that('cost matrices use the wedge for the hours of each child\'s care', {
  pu <- tibble(hh_id = 1:2, parent_unit_id = '1')
  for (pref in c('agi', 'magi')) {
    for (emp in c('none', 'pt', 'ft')) {
      pu[[paste0(pref, '.', emp)]] <- c(none = 2e4, pt = 3.5e4, ft = 5e4)[[emp]]
    }
  }
  P <- c(0, 5, 10, 6)
  pooled <- list(center_low = c(1, 2), center_high = c(1.5, 0.5), home = c(0, 1))
  by_h <- list(pt = list(center_low = c(1.2, 2.4), center_high = c(2, 0.7), home = c(0, 1.5)),
               ft = list(center_low = c(0.9, 1.8), center_high = c(1.4, 0.4), home = c(0, 0.8)))
  op_pooled <- c(1, 2)
  op_h <- list(pt = c(1.5, 3), ft = c(0.5, 1))

  for (n_children in 1:2) {
    catalog <- get_choice_catalog(n_children, cache = FALSE)
    run <- function(wedge_by_hours, op_by_hours) {
      compute_base_matrices(
        parent_units_df = pu, catalog = catalog, P = P, n_children = n_children,
        price_wedge.center_low = pooled$center_low, price_wedge.center_high = pooled$center_high,
        price_wedge.home = pooled$home,
        agi_matrix = build_employment_matrix(pu, catalog$employment_choice, 'agi'),
        magi_matrix = build_employment_matrix(pu, catalog$employment_choice, 'magi'),
        other_paid_cost = compute_other_paid_cost(catalog, n_children, op_pooled, 4, 1.1,
                                                  wedge_by_hours = op_by_hours),
        wedge_by_hours = wedge_by_hours
      )
    }
    off <- run(NULL, NULL)
    on  <- run(by_h, op_h)

    # Expected cost of each child, choice by choice, from the catalog
    expected <- function(k, hours_specific) {
      sector <- catalog[[paste0('child', k, '_market_sector_id')]]
      type   <- catalog[[paste0('child', k, '_ecec_type')]]
      hc     <- catalog[[paste0('child', k, '_hours_choice')]]
      hours  <- unname(HOURS_ANNUAL[hc])
      out <- matrix(0, 2, nrow(catalog))
      for (j in seq_len(nrow(catalog))) {
        if (hours[j] == 0) next
        key <- if (is.na(sector[j])) {
          if (type[j] == 'Other Paid') 'other_paid' else next
        } else c(NA, 'center_low', 'center_high', 'home')[sector[j]]
        if (is.na(key)) next
        if (key == 'other_paid') {
          w <- if (hours_specific) op_h[[hc[j]]] else op_pooled
          out[, j] <- w * hours[j] * 4 * 1.1
        } else {
          w <- if (hours_specific) by_h[[hc[j]]][[key]] else pooled[[key]]
          out[, j] <- w * hours[j] * P[sector[j]]
        }
      }
      out
    }
    expect_equal(off$child1_cost_matrix, expected(1, FALSE))
    expect_equal(on$child1_cost_matrix, expected(1, TRUE))
    if (n_children == 2) {
      expect_equal(off$child2_cost_matrix, expected(2, FALSE))
      expect_equal(on$child2_cost_matrix, expected(2, TRUE))
      expect_equal(on$gross_ecec_cost_matrix, expected(1, TRUE) + expected(2, TRUE))
      # A two-child choice with one child part-time and the other full-time
      # in high-priced centers pays each child's own wedge
      j <- which(catalog$child1_market_sector_id == 3 & catalog$child1_hours_choice == 'pt' &
                   catalog$child2_market_sector_id == 3 & catalog$child2_hours_choice == 'ft')[1]
      expect_equal(on$gross_ecec_cost_matrix[1, j], 2 * 500 * 10 + 1.4 * 2000 * 10)
    }
  }
})



test_that('get_hours_wedges() is NULL without the columns and stops on a partial set', {
  pu <- tibble(price_wedge.center_low = 1, price_wedge.center_high = 1, price_wedge.home = 1)
  expect_null(get_hours_wedges(pu))
  expect_null(get_hours_wedges(pu, 'other_paid'))
  pu$price_wedge_pt.home <- 1
  expect_error(get_hours_wedges(pu), 'only some')
  for (col in as.vector(outer(c('price_wedge_pt.', 'price_wedge_ft.'), names(PRICE_WEDGE_TYPES), paste0))) {
    pu[[col]] <- 2
  }
  w <- get_hours_wedges(pu)
  expect_equal(names(w), c('pt', 'ft'))
  expect_equal(names(w$ft), c('center_low', 'center_high', 'home'))
  expect_equal(get_hours_wedges(pu, 'other_paid'), list(pt = 2, ft = 2))
})
