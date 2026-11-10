#------------------------------------------------------------------------------
# compute_income_pctiles.R
#
# Child-weighted household income percentile cutpoints for children under 5,
# used to build the income_pctile feature of the ECEC imputation models.
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



compute_income_pctiles <- function(children, households) {

  #----------------------------------------------------------------------------
  # Compute child-weighted income percentile cutpoints for children under 5.
  # Joins children to households, then calculates weighted quantiles (1-99)
  # of household income using child weights. A uniform jitter breaks ties,
  # so results depend on the RNG state.
  #
  # Params:
  #   - children (df): Children table with hh_id, age, child_weight columns
  #   - households (df): Households table with hh_id, income columns
  #
  # Returns: (num vec) 99-element named vector of income cutpoints
  #----------------------------------------------------------------------------

  children %>%
    left_join(households, by = 'hh_id') %>%
    filter(age < 5, income > 0) %>%
    reframe(
      income_pctile = Hmisc::wtd.quantile(
        x      = income + runif(nrow(.)),
        weight = child_weight,
        probs  = seq(0.01, 0.99, 0.01)
      )
    ) %>%
    deframe()
}
