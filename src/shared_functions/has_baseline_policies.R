has_baseline_policies <- function(scenario_info, baseline_info) {

  #----------------------------------------------------------------------------
  # Whether a scenario's policies are all the baseline's. Its equilibrium is
  # then the baseline's, and solving again would only add the solver's rounding
  # (about 1e-7 dollars in prices) to every change from baseline.
  #
  # Params:
  #   - scenario_info, baseline_info (list): get_scenario_info()
  #
  # Returns: (logical)
  #----------------------------------------------------------------------------

  defaults <- c(
    policy_demand    = 'baseline',
    policy_supply    = 'baseline',
    policy_cdctc     = 'baseline',
    policy_ctc       = 'baseline',
    policy_eitc      = 'baseline',
    policy_tax       = 'baseline',
    policy_transfer  = 'baseline',
    employer_subsidy = 'none',
    wage_floor       = 'none'
  )
  name_of <- function(info, policy) {
    value <- info[[policy]]
    if (is.null(value) || is.na(value) || value == '') defaults[[policy]] else value
  }
  all(vapply(names(defaults), function(x) name_of(scenario_info, x) == name_of(baseline_info, x), logical(1)))
}
