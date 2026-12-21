split_subsidy_by_cost <- function(subsidy_matrix, cost1, cost2) {

  #----------------------------------------------------------------------------
  # Splits a pair's total demand subsidy between its two children by each
  # child's share of a cost (subsidizable cost in the demand policies, gross
  # cost for policies that return only the pair total). Child 1 gets
  # total * share; child 2 the rest. 1/2 each where neither child has a cost.
  #
  # The two parts are built so that child1 + child2 == subsidy_matrix bit for
  # bit, not just up to rounding: child2 = t - fl(t * s) and child1 = t -
  # child2. For 0 <= fl(t * s) <= t, one of the two subtractions is exact
  # (Sterbenz), so child1 + child2 adds back to t exactly. Totals therefore
  # stay identical to a policy's pair total.
  #
  # Params:
  #   - subsidy_matrix (matrix): n_units x n_choices pair-total subsidy (>= 0)
  #   - cost1 (matrix): n_units x n_choices child 1 cost
  #   - cost2 (matrix): n_units x n_choices child 2 cost
  #
  # Returns: (list) child1, child2 -- n_units x n_choices subsidies by child
  #----------------------------------------------------------------------------

  cost <- cost1 + cost2
  share1 <- cost1 / cost
  share1[!(cost > 0)] <- 0.5

  child2 <- subsidy_matrix - subsidy_matrix * share1
  child1 <- subsidy_matrix - child2
  list(child1 = child1, child2 = child2)
}
