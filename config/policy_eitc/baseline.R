#------------------------------------------------------------------------------
# baseline.R - Earned income tax credit
#
# Current law for the simulation year (tax shells' credit_params.csv).
#------------------------------------------------------------------------------


do_eitc_policy <- function(returns, params) {

  #----------------------------------------------------------------------------
  # Params:
  #   - returns (df): One row per return and work state (calc_eitc())
  #   - params (list): Year's law -- ctc, eitc, cdctc (load_credit_params())
  #
  # Returns: (num vec) refundable credit, one per row
  #----------------------------------------------------------------------------

  calc_eitc(returns, params$eitc)
}
