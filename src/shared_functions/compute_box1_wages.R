#------------------------------------------------------------------------------
# compute_box1_wages.R
#
# Taxable (W-2 Box 1) wages of a caregiver and co-filing partner from gross
# wages, by John Iselin's Affordability-Index rule (see WAGE_BOX1_* in
# constants.R). Used by 1b to move AGI by change in taxable wages, not gross.
#------------------------------------------------------------------------------



compute_box1_wages <- function(gross_cg, gross_partner, premium_tier, acs_year) {

  #----------------------------------------------------------------------------
  # Box 1 wages of a caregiver plus co-filing partner (same return). Each
  # worker: gross / (1 + deferral rate of own gross-wage band). Return's health
  # premium tier, if any, charged once to higher-gross filer w/ wages,
  # capped at WAGE_BOX1_PREMIUM_CAP_SHARE of that filer's post-deferral wages
  # (AI wage_box1()). Coverage held as observed: tier fixed across work
  # choices, only payer, cap move w/ wages. Vectorized.
  #
  # Params:
  #   - gross_cg (num vec): caregiver's gross wages (>= 0)
  #   - gross_partner (num vec): co-filing partner's gross wages; 0 when no
  #       partner shares the caregiver's return
  #   - premium_tier (num vec): return's annual premium tier (0 = no premium)
  #   - acs_year (int): ACS base year, selects WAGE_BOX1_RATES table
  #
  # Returns: (num vec) return's Box 1 wages from these worker(s)
  #----------------------------------------------------------------------------

  rates <- WAGE_BOX1_RATES[[as.character(acs_year)]]
  if (is.null(rates)) {
    stop('compute_box1_wages: no WAGE_BOX1_RATES for ACS year ', acs_year,
         '. Add the SOI W-2 deferral rates for that year to constants.R.')
  }

  # Pre-deferral -> post-deferral wages, each worker in own band
  after_deferral <- function(g) {
    g <- pmax(coalesce(g, 0), 0)
    band <- pmax(findInterval(g, WAGE_BOX1_BAND_LOWER), 1L)
    if_else(g > 0, g / (1 + rates[band]), 0)
  }
  x_cg <- after_deferral(gross_cg)
  x_pt <- after_deferral(gross_partner)

  # Premium payer: higher-gross filer w/ wages (caregiver wins ties)
  cg_pays  <- coalesce(gross_cg, 0) >= coalesce(gross_partner, 0)
  x_payer  <- if_else(cg_pays, x_cg, x_pt)
  tier     <- pmax(coalesce(premium_tier, 0), 0)
  premium  <- if_else(x_payer > 0, pmin(tier, WAGE_BOX1_PREMIUM_CAP_SHARE * x_payer), 0)

  # Premium cannot push payer below zero (cap share < 1 ensures it)
  x_cg + x_pt - premium
}
