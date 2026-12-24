#------------------------------------------------------------------------------
# test_load_price_models.R
#
# The price models travel with the interface: load_price_models() reads them
# from the run's estimation folder, accepts the code folder's cache only when
# it reproduces the interface's price_summary.csv, and stops otherwise.
#------------------------------------------------------------------------------

make_fake_price_models <- function(shift = 0) {
  # Stand-in for the 1a output: only summary_stats matters to these functions
  stat <- function(k) list(n = 100L + k, mean = 1 / 3 + k + shift, sd = sqrt(2) / (k + 1), q25 = 0.1 + 0.2 * k,
                           q50 = c(`50%` = pi / (k + 2)), q75 = exp(k) * 1.0000000001)
  list(
    center_low_price  = list(tag = 'low',   wedge_spec = PRICE_WEDGE_SPECS$center_low_price),
    center_high_price = list(tag = 'high',  wedge_spec = PRICE_WEDGE_SPECS$center_high_price),
    home_price        = list(tag = 'home',  wedge_spec = PRICE_WEDGE_SPECS$home_price),
    other_paid_price  = list(tag = 'other', wedge_spec = PRICE_WEDGE_SPECS$other_paid_price),
    summary_stats     = list(
      center_low_price = stat(0), center_high_price = stat(1), home_price = stat(2), other_paid_price = stat(3),
      supply_price_center_low  = c(`Low-Priced Center-Based` = 4.210777162862683),
      supply_price_center_high = c(`High-Priced Center-Based` = 9.253071675977406),
      supply_price_home        = c(`Home-Based` = 5.74110291011786),
      other_paid_base_price    = 9.18455979061807
    )
  )
}

make_fake_interface <- function(models, with_models = FALSE, with_summary = TRUE, year = 2024) {
  # An estimation folder as 1a leaves it (price_summary.csv written exactly as in 1a)
  estimation_dir <- file.path(tempfile('estimation_'))
  dir.create(file.path(estimation_dir, 'models'), recursive = TRUE)
  if (with_summary) {
    price_model_summary_table(models) %>%
      rename_with(~ paste0('base_price_', year), .cols = base_price) %>%
      write_csv(file.path(estimation_dir, 'models', 'price_summary.csv'))
  }
  if (with_models) saveRDS(models, get_price_model_interface_path(estimation_dir, year))
  estimation_dir
}

make_fake_cache <- function(models) {
  cache_path <- tempfile('price_qrf_models_', fileext = '.rds')
  saveRDS(models, cache_path)
  cache_path
}


test_that('the summary table is the one 1a used to build inline', {
  m <- make_fake_price_models()
  # Verbatim copy of the replaced block of 1a
  model_keys <- c('center_low_price', 'center_high_price', 'home_price', 'other_paid_price')
  base_price_keys <- c('supply_price_center_low', 'supply_price_center_high',
                       'supply_price_home', 'other_paid_base_price')
  base_year <- 2024
  old <- map_dfr(seq_along(model_keys), function(i) {
    s <- m$summary_stats[[model_keys[i]]]
    tibble(
      model = model_keys[i], n_obs = s$n, mean = s$mean, sd = s$sd,
      q25 = s$q25, q50 = s$q50, q75 = s$q75,
      base_price = m$summary_stats[[base_price_keys[i]]]
    ) %>%
      rename_with(~ paste0('base_price_', base_year), .cols = base_price)
  })
  new <- price_model_summary_table(m) %>% rename_with(~ paste0('base_price_', base_year), .cols = base_price)
  expect_identical(new, old)
})


test_that('a model file reproduces its own price_summary.csv exactly, and a different one does not', {
  m <- make_fake_price_models()
  est <- make_fake_interface(m)
  summary_path <- file.path(est, 'models', 'price_summary.csv')

  check <- check_price_models_against_summary(m, summary_path)
  expect_true(check$ok)
  expect_match(check$detail, '28 values equal')
  expect_match(check$detail, '0.0e+00', fixed = TRUE)   # the CSV text reads back as the same numbers

  # One mean differs in the tenth digit
  other <- make_fake_price_models(shift = 1e-10)
  check <- check_price_models_against_summary(other, summary_path)
  expect_false(check$ok)
  expect_match(check$detail, 'mean of ')

  # A different number of training rows
  other <- m
  other$summary_stats$home_price$n <- 103L
  expect_false(check_price_models_against_summary(other, summary_path)$ok)

  # A different base price
  other <- m
  other$summary_stats$other_paid_base_price <- 9.18
  check <- check_price_models_against_summary(other, summary_path)
  expect_false(check$ok)
  expect_match(check$detail, 'base_price of other_paid_price')

  # Not a model file
  expect_false(check_price_models_against_summary(list(a = 1), summary_path)$ok)
})


test_that('models stored in the interface are used and the cache is ignored', {
  m <- make_fake_price_models()
  est <- make_fake_interface(m, with_models = TRUE)
  stale_cache <- make_fake_cache(make_fake_price_models(shift = 0.5))

  expect_output(got <- load_price_models(2024, est, cache_path = stale_cache), 'read from the interface')
  expect_identical(got, m)

  # No cache at all: still fine
  expect_output(got <- load_price_models(2024, est, cache_path = tempfile()), 'read from the interface')
  expect_identical(got, m)
})


test_that('an interface whose models contradict its own summary stops the run', {
  m <- make_fake_price_models()
  est <- make_fake_interface(m)
  saveRDS(make_fake_price_models(shift = 0.5), get_price_model_interface_path(est, 2024))
  expect_error(load_price_models(2024, est, cache_path = tempfile()), 'do not match its own price_summary.csv')
})


test_that('an older interface accepts a matching cache, and then carries the models itself', {
  m <- make_fake_price_models()
  est <- make_fake_interface(m)                # no models in the interface
  cache_path <- make_fake_cache(m)
  interface_path <- get_price_model_interface_path(est, 2024)
  expect_false(file.exists(interface_path))

  expect_output(got <- load_price_models(2024, est, cache_path = cache_path), 'verified against')
  expect_identical(got, m)
  expect_true(file.exists(interface_path))
  expect_identical(unname(tools::md5sum(interface_path)), unname(tools::md5sum(cache_path)))

  # From now on the interface copy is read, whatever the cache holds
  saveRDS(make_fake_price_models(shift = 0.5), cache_path)
  expect_output(got <- load_price_models(2024, est, cache_path = cache_path), 'read from the interface')
  expect_identical(got, m)
})


test_that('an older interface refuses a cache of another processing run, and a missing cache', {
  m <- make_fake_price_models()
  est <- make_fake_interface(m)
  stale_cache <- make_fake_cache(make_fake_price_models(shift = 1e-9))

  expect_error(load_price_models(2024, est, cache_path = stale_cache), 'was not built with this interface')
  expect_false(file.exists(get_price_model_interface_path(est, 2024)))   # nothing copied

  expect_error(load_price_models(2024, est, cache_path = tempfile()), 'Price models not found')

  # Same training rows (the summary matches), other model specifications: refused as well
  other <- m
  other$center_high_price$wedge_spec <- list(type = 'qrf', min_original_per_leaf = 20, mtry = 4)
  expect_true(check_price_models_against_summary(other, file.path(est, 'models', 'price_summary.csv'))$ok)
  expect_error(load_price_models(2024, est, cache_path = make_fake_cache(other)),
               'different specifications.*center_high_price')
  expect_false(file.exists(get_price_model_interface_path(est, 2024)))
})


test_that('an interface with no record at all falls back to the cache with a warning', {
  m <- make_fake_price_models()
  est <- make_fake_interface(m, with_summary = FALSE)
  cache_path <- make_fake_cache(m)
  expect_warning(got <- load_price_models(2024, est, cache_path = cache_path), 'WITHOUT verification')
  expect_identical(got, m)
  expect_false(file.exists(get_price_model_interface_path(est, 2024)))
})
