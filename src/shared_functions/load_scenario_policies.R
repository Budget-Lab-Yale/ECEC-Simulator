#------------------------------------------------------------------------------
# load_scenario_policies.R
#
# A scenario's household policies, and the step that applies its tax policies
# to parent units before choices are evaluated.
#
# Called from: 2a, 3b, 3c, slurm.R
#------------------------------------------------------------------------------



load_scenario_policies <- function(scenario_info, credit_params) {

  #----------------------------------------------------------------------------
  # Loads a scenario's demand, transfer, tax and credit policies. Credit
  # policies are returned with the year's law filled in.
  #
  # Params:
  #   - scenario_info (list): Scenario configuration (get_scenario_info());
  #       missing policies -> baseline
  #   - credit_params (list): Year's credit law (load_credit_params())
  #
  # Returns: (list) demand, transfer, tax -- policy functions; eitc(returns),
  #   ctc(returns, eitc), cdctc(expenses, state, tax_room)
  #----------------------------------------------------------------------------

  if (is.null(credit_params)) stop('load_scenario_policies: no credit law given (load_tax_shells()$credit_params).')

  do_eitc_policy  <- load_policy('policy_eitc', scenario_info$policy_eitc %||% 'baseline', 'do_eitc_policy')
  do_ctc_policy   <- load_policy('policy_ctc', scenario_info$policy_ctc %||% 'baseline', 'do_ctc_policy')
  do_cdctc_policy <- load_cdctc_policy(scenario_info$policy_cdctc %||% 'baseline')

  list(
    demand   = load_demand_policy(scenario_info$equilibrium$policy_demand %||% 'baseline'),
    transfer = load_transfer_policy(scenario_info$policy_transfer),
    tax      = load_policy('policy_tax', scenario_info$policy_tax %||% 'baseline', 'do_tax_policy'),
    eitc     = function(returns) do_eitc_policy(returns, credit_params),
    ctc      = function(returns, eitc) do_ctc_policy(returns, credit_params, eitc),
    cdctc    = function(expenses, state, tax_room) do_cdctc_policy(expenses, state, tax_room, credit_params)
  )
}



apply_tax_policies <- function(parent_units_df, policies, n_children, year) {

  #----------------------------------------------------------------------------
  # Applies the tax policies that do not depend on care choices: policy_tax
  # (writes policy_tax_adj.{none,pt,ft}), EITC, and child tax credit before its
  # limit to liability. Starts from no policy, so units already carrying
  # another scenario's policies can be passed.
  #
  # Params:
  #   - parent_units_df (df): Parent units of one type
  #   - policies (list): load_scenario_policies()
  #   - n_children (int): 1 or 2
  #   - year (int): Simulation year
  #
  # Returns: (df) parent units with policy_tax_adj.*, r{slot}_{eitc, ctc_qc,
  #   ctc_odc, ctc_ref_cap}.{none,pt,ft} and eitc.{none,pt,ft}
  #----------------------------------------------------------------------------

  for (emp in EMPLOYMENT_CHOICES) parent_units_df[[paste0('policy_tax_adj.', emp)]] <- 0
  # Per-child refundable credits a tax policy declares (dollars paid for the
  # child in slot 1 / slot 2 of the row, the same in every work state; 0 =
  # none). The budget totals count them with each child's own weight
  # (child_credit_weight_adjustment(), 3d); the credit itself stays inside
  # policy_tax_adj. See config/policy_tax/child_ubi_1k.R
  for (slot in 1:2) parent_units_df[[paste0('policy_child_credit.', slot)]] <- 0
  parent_units_df <- policies$tax(parent_units_df, n_children = n_children, year = year)

  for (emp in EMPLOYMENT_CHOICES) {
    unit_eitc <- 0
    for (slot in tax_return_slots(parent_units_df)) {
      stub   <- paste0('r', slot, '_')
      static <- function(name) parent_units_df[[paste0(stub, name)]]
      state  <- function(name) parent_units_df[[paste0(stub, name, '.', emp)]]

      returns <- data.frame(
        filing_status    = static('filing_status'),
        dep_status       = static('dep_status'),
        age1             = static('age1'),
        age2             = static('age2'),
        n_dep_eitc       = static('n_dep_eitc'),
        n_dep_ctc_young  = static('n_dep_ctc_young'),
        n_dep_ctc_old    = static('n_dep_ctc_old'),
        n_dep_odc        = static('n_dep_odc'),
        dep_ssn_ok       = static('dep_ssn_ok'),
        agi              = state('agi'),
        earned_inc       = state('earned_inc'),
        inv_inc          = state('inv_inc'),
        liab_pr_ctc_base = state('liab_pr_ctc_base')
      )

      # Every return with filing_status > 0 claims what the tax code provides (100% takeup)
      eitc  <- policies$eitc(returns)
      ctc   <- policies$ctc(returns, eitc)
      if (any(!is.finite(eitc)) || any(!is.finite(as.matrix(ctc)))) {
        stop('apply_tax_policies: credits are not finite for return slot ', slot, ', work state ', emp,
             '. Check the scenario\'s policy_eitc, policy_ctc files.')
      }

      parent_units_df[[paste0(stub, 'eitc.', emp)]]        <- eitc
      parent_units_df[[paste0(stub, 'ctc_qc.', emp)]]      <- ctc$ctc_qc
      parent_units_df[[paste0(stub, 'ctc_odc.', emp)]]     <- ctc$ctc_odc
      parent_units_df[[paste0(stub, 'ctc_ref_cap.', emp)]] <- ctc$ctc_ref_cap
      unit_eitc <- unit_eitc + eitc
    }
    parent_units_df[[paste0('eitc.', emp)]] <- unit_eitc
  }

  parent_units_df
}
