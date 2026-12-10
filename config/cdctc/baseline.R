#------------------------------------------------------------------------------
# baseline.R - Child and dependent care credit
#
# Current law for the simulation year (tax shells' credit_params.csv), with
# the One Big Beautiful Bill Act's rates from 2026. Nonrefundable.
#------------------------------------------------------------------------------


do_cdctc_policy <- function(expenses, state, tax_room, params) {

  #----------------------------------------------------------------------------
  # Params:
  #   - expenses (matrix): n_units x n_choices care cost net of subsidies for
  #       children the return claims, choices of one work state
  #   - state (list): The return in that work state -- AGI, earnings limit,
  #       filer, filing status, children (calc_cdctc())
  #   - tax_room (num vec): Liability left for this credit
  #   - params (list): Year's law -- ctc, eitc, cdctc (load_credit_params())
  #
  # Returns: (list) nonref, ref -- n_units x n_choices matrices; 0 if none
  #----------------------------------------------------------------------------

  calc_cdctc(expenses, state, tax_room, params$cdctc)
}
