#------------------------------------------------------------------------------
# baseline.R - Child tax credit
#
# Current law for the simulation year (tax shells' credit_params.csv).
#------------------------------------------------------------------------------


do_ctc_policy <- function(returns, params, eitc) {

  #----------------------------------------------------------------------------
  # Params:
  #   - returns (df): One row per return and work state (calc_ctc())
  #   - params (list): Year's law -- ctc, eitc, cdctc (load_credit_params())
  #   - eitc (num vec): Earned income credit on the same rows
  #
  # Returns: (df) ctc_qc, ctc_odc, ctc_ref_cap, one row per return and work
  #   state, before the limit to tax liability (calc_ctc())
  #----------------------------------------------------------------------------

  calc_ctc(returns, params$ctc, eitc)
}
