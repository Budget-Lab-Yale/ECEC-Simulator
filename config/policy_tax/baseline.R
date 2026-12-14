#------------------------------------------------------------------------------
# baseline.R - Tax Policy
#
# Identity tax policy - no modification to taxes.
# This is the default policy when no tax policy is specified.
#------------------------------------------------------------------------------


do_tax_policy <- function(parent_units_df, n_children, year) {

  #----------------------------------------------------------------------------
  # Baseline tax policy: no modification. A tax policy writes a change in
  # household taxes to policy_tax_adj.{none,pt,ft} (zero on entry, negative =
  # credit). Changes to the child tax, earned income and child care credits
  # belong in config/policy_ctc, policy_eitc, cdctc instead.
  #
  # Params:
  #   - parent_units_df (tibble): Parent unit data with:
  #       - policy_tax_adj.{none,pt,ft}: Change in taxes by work state
  #       - agi.{none,pt,ft}: AGI by work state
  #       - earnings1.{emp}, earnings2.{emp}: Earnings per parent
  #       - n_children_original, child_age.1, child_age.2: Child info
  #       - married1, age1, age2: Parents
  #       - region: Geographic region
  #   - n_children (int): Effective number of children (1 or 2)
  #   - year (int): Simulation year
  #
  # Returns:
  #   parent_units_df unchanged
  #----------------------------------------------------------------------------

  return(parent_units_df)
}
