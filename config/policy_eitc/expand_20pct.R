#------------------------------------------------------------------------------
# expand_20pct.R - Earned income tax credit
#
# Current law with the credit 20% larger at every income: phase-in rates up
# 20%, so maximum credits up 20%, and phaseout rates up 20%, so it ends at the
# same income.
#------------------------------------------------------------------------------


do_eitc_policy <- function(returns, params) {

  #----------------------------------------------------------------------------
  # Params, returns: as baseline.R
  #----------------------------------------------------------------------------

  law <- params$eitc
  for (name in c(paste0('pi_rate_', 0:3), paste0('po_rate_', 0:3))) law[[name]] <- law[[name]] * 1.2

  calc_eitc(returns, law)
}
