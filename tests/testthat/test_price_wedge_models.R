# Tests for the per-type price-wedge models (PRICE_WEDGE_SPECS)

test_that('every care type has a known wedge spec', {
  expect_setequal(names(PRICE_WEDGE_SPECS),
                  c('center_low_price', 'center_high_price', 'home_price', 'other_paid_price'))
  for (s in PRICE_WEDGE_SPECS) expect_true(s$type %in% c('qrf', 'income3'))
})



test_that('income-tercile model returns its tercile row', {
  ql <- seq(0.01, 0.99, 0.01)
  m <- structure(list(breaks = PRICE_WEDGE_INCOME_BREAKS, quantile_levels = ql,
                      cell_quantiles = rbind(ql, ql + 1, ql + 2)),
                 class = 'wedge_cell_quantiles')
  df <- data.frame(income_pctile = c(1, 33, 34, 66, 67, 100))
  q <- predict_price_wedge_quantiles(m, df, ql)
  expect_equal(unname(q[, 50]), c(0.5, 0.5, 1.5, 1.5, 2.5, 2.5))
  expect_error(predict_price_wedge_quantiles(m, df, ql[-1]), 'different levels')
  expect_error(predict_price_wedge_quantiles(list(), df, ql), 'unknown wedge model')
})



test_that('wedge cache refuses models trained under other specs', {
  stale <- lapply(PRICE_WEDGE_SPECS, function(s) list(wedge_spec = list(type = 'qrf', min_original_per_leaf = 20, mtry = 4)))
  expect_error(compute_price_wedge_cache(NULL, NULL, NULL, stale), 'does not match PRICE_WEDGE_SPECS')
})
