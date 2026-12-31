get_employment_targets <- function(base_employment_rates, macro_projections, base_year, year) {

  #----------------------------------------------------------------------------
  # Employment targets of the targeting groups for one simulation year:
  #   target_g(year) = base rate_g x projected growth of the group's
  #                    employment rate from the data year to that year,
  # capped just below 1. The base rates are the data year's
  # (compute_base_employment_rates()), the same vector in every year. Called
  # by the single-process year loop (3b) and by SLURM year jobs (slurm.R), so
  # the two cannot aim at different targets.
  #
  # Params:
  #   - base_employment_rates (num vec): rates by group in the data year
  #   - macro_projections (df): macro projections (population weights for
  #       the growth factors)
  #   - base_year (int): data year the base rates and the growth start from
  #   - year (int): simulation year
  #
  # Returns: (num vec) target employment rate by group
  #----------------------------------------------------------------------------

  growth_factor <- get_employment_rate_growth_factor(
    macro_projections = macro_projections,
    base_year         = base_year,
    target_year       = year
  )

  pmin(base_employment_rates * growth_factor, 0.999999)
}
