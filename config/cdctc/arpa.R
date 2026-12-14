#------------------------------------------------------------------------------
# arpa.R - Child and dependent care credit
#
# American Rescue Plan (2021) credit, in 2026 dollars, indexed to chained CPI
# after: expenses up to $8,000 per child (two children), 50% rate falling to
# 20% over $125K of AGI and to zero over $400K, fully refundable.
#------------------------------------------------------------------------------


do_cdctc_policy <- function(expenses, state, tax_room, params) {

  #----------------------------------------------------------------------------
  # Params, returns: as baseline.R. params$inflation_2026 = chained CPI growth
  # from 2026 to the simulation year.
  #----------------------------------------------------------------------------

  law <- params$cdctc
  set <- function(x) rep(x, 4)

  law$exp_limit        <- set(round(8000 * params$inflation_2026))
  law$n_dep_limit      <- set(2)
  law$young_rate1      <- set(0.20)
  law$young_po_thresh1 <- set(round(400000 * params$inflation_2026))
  law$young_po_rate1   <- set(0.000005 / params$inflation_2026)
  law$young_rate2      <- set(0.30)
  law$young_po_thresh2 <- set(round(125000 * params$inflation_2026))
  law$young_po_rate2   <- set(0.000005 / params$inflation_2026)
  law$young_rate3      <- set(0)
  law$refundable       <- set(1)

  calc_cdctc(expenses, state, tax_room, law)
}
