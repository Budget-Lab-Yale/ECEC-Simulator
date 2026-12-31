get_base_prices <- function(supply_params) {

  #----------------------------------------------------------------------------
  # Sector prices at which the supply side is at rest: labor cost at the
  # survey wages (grown by the year's nominal wage factor) plus the non-labor
  # residual (grown by the year's CPI factor). In the data year both factors
  # are 1 and these are the base prices the demand side is calibrated at
  # (2a computes the same prices from the supply file). Unpaid centers are
  # free.
  #
  # Params:
  #   - supply_params (list): L_req, M, w, delta_0 and, when present,
  #       nominal_wage_factor and cpi_factor (default 1)
  #
  # Returns: (num vec) Prices of the four market sectors (first is 0)
  #----------------------------------------------------------------------------

  wage_factor <- if (is.null(supply_params$nominal_wage_factor)) 1 else supply_params$nominal_wage_factor
  cpi_factor  <- if (is.null(supply_params$cpi_factor)) 1 else supply_params$cpi_factor
  unit_cost <- as.vector(get_labor_cost_matrix(supply_params) %*% (supply_params$w * wage_factor))
  prices <- unit_cost + supply_params$delta_0 * cpi_factor
  prices[1] <- 0
  prices
}
