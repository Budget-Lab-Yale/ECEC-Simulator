# summarise_tax_units(): the data.table tax-unit summary of 1b equals the
# grouped dplyr summarise it replaced, bit for bit



# The grouped summarise 1b ran before (one case_when / if_else / coalesce
# evaluation per tax unit), kept here as the reference
reference_tax_unit_summary <- function(acs) {
  # max() of no valid return status warns once per such unit (the value is
  # not used)
  suppressWarnings(acs %>%
    group_by(hh_id, tax_unit_id) %>%
    summarise(
      tax_unit_weight = mean(PERWT),
      filing_status = case_when(
        any(mars %in% 1:4) ~ as.numeric(max(mars[mars %in% 1:4])),
        any(MARST == 1)    ~ 2,
        sum(AGE < 18) > 0  ~ 4,
        T                  ~ 1
      ),
      n_dep_u13 = pmin(3, sum(AGE <= 12)),
      n_u18          = sum(AGE < 18),
      filer          = as.integer(any(coalesce(is_primary_or_spouse, 0L) == 1L)),
      magi           = first(magi),
      agi_wages      = first(agi_wages),
      acs_wages_box1 = first(acs_wages_box1),
      n_returns      = first(n_returns),
      premium_tier   = if_else(
        coalesce(first(n_returns), 0L) > 1L,
        sum(if_else(coalesce(is_primary_or_spouse, 0L) == 1L, premium_tier, 0)),
        first(premium_tier)
      ),
      .groups = 'drop'
    ))
}



make_tax_unit_persons <- function(seed, n_units = 3000, own_units = TRUE) {
  set.seed(seed)
  size <- sample(1:7, n_units, replace = TRUE, prob = c(0.45, 0.25, 0.12, 0.1, 0.05, 0.02, 0.01))
  unit <- rep(seq_len(n_units), size)
  n <- length(unit)
  hh <- ceiling(unit / 1.6)
  n_returns <- sample(c(1L, 1L, 1L, 2L, NA), n_units, replace = TRUE)
  acs <- tibble(
    hh_id                = hh,
    tax_unit_id          = hh * 100 + unit %% 7,
    # Weights that do not add up exactly in binary, so mean() rounding matters
    PERWT                = round(runif(n, 5, 400), 2),
    mars                 = sample(c(0L, 1L, 2L, 3L, 4L, NA), n, replace = TRUE),
    MARST                = sample(c(1L, 2L, 6L, NA), n, replace = TRUE, prob = c(0.4, 0.1, 0.45, 0.05)),
    AGE                  = sample(0:80, n, replace = TRUE),
    is_primary_or_spouse = sample(c(0L, 1L, NA), n, replace = TRUE),
    magi                 = round(rnorm(n, 6e4, 3e4), 2),
    agi_wages            = round(rnorm(n, 5e4, 3e4), 2),
    acs_wages_box1       = round(rnorm(n, 5e4, 3e4), 2),
    n_returns            = n_returns[unit],
    premium_tier         = sample(c(0, 1789.37, 4707.11, 7216.5, NA), n, replace = TRUE, prob = c(0.5, 0.2, 0.15, 0.13, 0.02))
  )
  if (!own_units) {
    # Crosswalks other than our own: no return-level values
    acs <- acs %>% mutate(mars = NA_integer_, n_returns = NA_integer_, premium_tier = NA_real_,
                          is_primary_or_spouse = NA_integer_, magi = NA_real_)
  }
  # Shuffled persons: units are not consecutive rows
  acs[sample(n), ]
}



test_that('summarise_tax_units equals the grouped summarise (own crosswalk)', {
  for (seed in 1:3) {
    acs <- make_tax_unit_persons(seed)
    expect_identical(summarise_tax_units(acs), reference_tax_unit_summary(acs))
  }
})



test_that('summarise_tax_units equals the grouped summarise (no return-level values, missing ages)', {
  acs <- make_tax_unit_persons(4, own_units = FALSE)
  expect_identical(summarise_tax_units(acs), reference_tax_unit_summary(acs))

  acs$AGE[sample(nrow(acs), 40)] <- NA
  expect_identical(summarise_tax_units(acs), reference_tax_unit_summary(acs))

  # Integer premium tiers and character unit ids
  acs2 <- make_tax_unit_persons(5) %>%
    mutate(premium_tier = as.integer(round(coalesce(premium_tier, 0))), tax_unit_id = paste0('u', tax_unit_id))
  expect_identical(summarise_tax_units(acs2), reference_tax_unit_summary(acs2))
})
