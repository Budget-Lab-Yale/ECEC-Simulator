#------------------------------------------------------------------------------
# arpa.R - Child tax credit
#
# American Rescue Plan (2021) credit, in 2026 dollars, indexed to chained CPI
# after: $3,600 per child under 6, $3,000 per older child, fully refundable
# with no earnings requirement. Amount over $2,000 phases out over $150K of
# AGI joint, $112.5K head of household, $75K otherwise. Children 17 keep
# current law's $500 (2021 law covered them).
#------------------------------------------------------------------------------


do_ctc_policy <- function(returns, params, eitc) {

  #----------------------------------------------------------------------------
  # Params, returns: as baseline.R. params$inflation_2026 = chained CPI growth
  # from 2026 to the simulation year.
  #----------------------------------------------------------------------------

  law  <- params$ctc
  set  <- function(x) rep(x, 4)
  real <- function(x) round(x * params$inflation_2026)

  law$young_level  <- set(1)
  law$value_young1 <- set(real(2000))
  law$value_young2 <- set(real(1600))
  law$value_old1   <- set(real(2000))
  law$value_old2   <- set(real(1000))
  # single, joint, separate, head
  law$po_thresh2   <- real(c(75000, 150000, 75000, 112500))
  law$po_rate2     <- set(0.05)

  law$min_refund_level <- set(1)
  law$min_refund_young <- set(real(3600))
  law$min_refund_old   <- set(real(3000))
  law$max_refund_young <- set(Inf)
  law$max_refund_old   <- set(Inf)

  calc_ctc(returns, law, eitc)
}
