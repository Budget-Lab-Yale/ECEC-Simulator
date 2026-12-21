#------------------------------------------------------------------------------
# 3e_expected_only.R
#
# Expected-only mode (--expected-only): skips the Monte Carlo choice draws of
# 3c and computes the outputs that are linear in each household's choice
# probabilities exactly, as expectations over the probability matrices.
#
# In this mode run_scenario() (3c) returns one row per household (weights
# unchanged) with the budget items at their expected values (agi, taxes,
# subsidy, cdctc, ctc, eitc, transfer, net_income, gross_ecec_cost) and the
# primary caregiver's employment probabilities (p_emp_choice.{none,pt,ft}),
# plus result$choice_probs (n_units x n_choices per parent unit type) and
# result$expected_only = TRUE. There is no choice, employment_choice,
# ecec_type.* or ecec_hours.* column and no epsilon_id.
#
# The 3d accounting functions dispatch here on result$expected_only:
#   allocation, parental employment, budget effect (fiscal cost), budget by
#   child age, mechanical effect, expected child earnings (under the
#   additive LATEs). Outputs that are nonlinear in the choice (poverty,
#   distributional tables) or need the joint of baseline and policy draws
#   (switch counts, from -> to transitions) are not computed.
#
# Called from: 3c (collapse), 3d (accounting dispatch)
#------------------------------------------------------------------------------



stop_if_expected_only <- function(baseline_result, policy_result, what) {

  #----------------------------------------------------------------------------
  # Stops when an output that needs discrete choice draws is asked of
  # expected-only results (their rows hold expectations, not choices)
  #
  # Params:
  #   - baseline_result (list): Baseline simulation result
  #   - policy_result (list): Policy simulation result
  #   - what (chr): Output name for the error message
  #
  # Returns: nothing (stops on expected-only results)
  #----------------------------------------------------------------------------

  if (isTRUE(baseline_result$expected_only) || isTRUE(policy_result$expected_only)) {
    stop(what, ' needs discrete choice draws, but these results were simulated with ',
         '--expected-only. Rerun without --expected-only to produce it.')
  }
}



expected_only_note <- function() {

  #----------------------------------------------------------------------------
  # Text of the EXPECTED_ONLY.txt marker that 4a writes next to the totals of
  # an expected-only run
  #
  # Params: none
  #
  # Returns: (chr vec) Lines of the note
  #----------------------------------------------------------------------------

  c(
    'This run used --expected-only: no Monte Carlo choice draws.',
    '',
    'Exact expectations over the choice probabilities (same files and columns):',
    '  levels/ and deltas/ allocation.csv, parental_employment.csv, budget_effect.csv',
    '  (budget effect includes the mechanical effect), child_earnings_overall.csv,',
    '  child_earnings_by_quintile.csv, child_earnings_by_age.csv, fiscal_npv.csv,',
    '  fiscal_npv_by_quintile.csv (with --fiscal-npv).',
    '  Child earnings rank parents on expected baseline AGI (draw runs rank each',
    '  draw\'s AGI) and need additive LATE matrices.',
    '',
    'Not available (NA or not written):',
    '  poverty_impact.csv, distributional_impact.csv (nonlinear in the choice);',
    '  child_earnings_by_transition.csv and switcher counts and averages',
    '  (n_children_switched, pct_switched, avg_*_switchers, n_switchers), which need',
    '  the joint of baseline and policy draws.',
    '',
    'data/parent_units_*.csv hold one row per household with expected budget items',
    'and employment probabilities (p_emp_choice.*), not discrete choices.'
  )
}



get_pc_matrix <- function(pc, item) {

  #----------------------------------------------------------------------------
  # Looks up one budget matrix (n_units x n_choices) in policy components, as
  # extract_matrix_at_choices() does
  #
  # Params:
  #   - pc (list): compute_policy_components() (or 3c's kept subset)
  #   - item (chr): 'agi', 'taxes', 'gross_ecec_cost', 'subsidy', 'cdctc',
  #       'ctc', 'transfer', 'net_income', 'Y', or 'C'
  #
  # Returns: (dbl matrix) n_units x n_choices
  #----------------------------------------------------------------------------

  mat <- switch(item,
    agi             = pc$base$agi_matrix,
    gross_ecec_cost = pc$base$gross_ecec_cost_matrix,
    pc[[paste0(item, '_matrix')]]
  )
  if (is.null(mat)) {
    stop('get_pc_matrix: no matrix for "', item, '" in the policy components.')
  }
  mat
}



expected_at_probs <- function(p, mat) {

  #----------------------------------------------------------------------------
  # Expected value of a per-choice quantity for each household:
  # sum over choices of p[i, j] * mat[i, j]. Choices with zero probability
  # contribute nothing even where mat is not finite.
  #
  # Params:
  #   - p (dbl matrix): n_units x n_choices choice probabilities
  #   - mat (dbl matrix): n_units x n_choices values
  #
  # Returns: (dbl vec) n_units expectations
  #----------------------------------------------------------------------------

  stopifnot(identical(dim(p), dim(mat)))
  prod <- p * mat
  prod[p == 0] <- 0
  rowSums(prod)
}



get_employment_marginals <- function(p, n_children) {

  #----------------------------------------------------------------------------
  # Primary caregiver's employment probabilities from joint choice
  # probabilities
  #
  # Params:
  #   - p (dbl matrix): n_units x n_choices choice probabilities
  #   - n_children (int): 1 or 2 (choice catalog)
  #
  # Returns: (dbl matrix) n_units x 3, columns none, pt, ft
  #----------------------------------------------------------------------------

  emp <- get_choice_catalog(n_children)$employment_choice
  stopifnot(ncol(p) == length(emp))
  out <- sapply(EMPLOYMENT_CHOICES, function(e) rowSums(p[, emp == e, drop = FALSE]))
  matrix(out, nrow = nrow(p), dimnames = list(NULL, EMPLOYMENT_CHOICES))
}



get_child_care_marginals <- function(p, n_children, child_idx) {

  #----------------------------------------------------------------------------
  # One child's care probabilities (type x hours) from joint choice
  # probabilities
  #
  # Params:
  #   - p (dbl matrix): n_units x n_choices choice probabilities
  #   - n_children (int): 1 or 2 (choice catalog)
  #   - child_idx (int): Child index (1 or 2)
  #
  # Returns: (dbl matrix) n_units x nrow(CHILD_CARE_CHOICES), columns in
  #   CHILD_CARE_CHOICES order
  #----------------------------------------------------------------------------

  catalog <- get_choice_catalog(n_children)
  cell <- catalog[[paste0('child', child_idx, '_choice_id')]]
  stopifnot(ncol(p) == length(cell), !anyNA(cell))
  A <- matrix(0, length(cell), N_CHILD_CHOICES)
  A[cbind(seq_along(cell), cell)] <- 1
  p %*% A
}



get_child_type_marginals <- function(p, n_children, child_idx, types) {

  #----------------------------------------------------------------------------
  # One child's care type probabilities (summed over hours)
  #
  # Params:
  #   - p (dbl matrix): n_units x n_choices choice probabilities
  #   - n_children (int): 1 or 2 (choice catalog)
  #   - child_idx (int): Child index (1 or 2)
  #   - types (chr vec): Care types, column order of the result
  #
  # Returns: (dbl matrix) n_units x length(types)
  #----------------------------------------------------------------------------

  cells <- get_child_care_marginals(p, n_children, child_idx)
  type_of_cell <- match(CHILD_CARE_CHOICES$ecec_type, types)
  stopifnot(!anyNA(type_of_cell))
  A <- matrix(0, N_CHILD_CHOICES, length(types))
  A[cbind(seq_len(N_CHILD_CHOICES), type_of_cell)] <- 1
  out <- cells %*% A
  colnames(out) <- types
  out
}



expected_by_employment <- function(p_emp, df, stub) {

  #----------------------------------------------------------------------------
  # Expected value of a quantity that depends on the work state alone
  # ({stub}.none, {stub}.pt, {stub}.ft columns of df)
  #
  # Params:
  #   - p_emp (dbl matrix): n x 3 employment probabilities (none, pt, ft)
  #   - df (df): Rows matching p_emp, with {stub}.{none,pt,ft}
  #   - stub (chr): Column prefix (e.g. 'eitc', 'employer_payroll_tax')
  #
  # Returns: (dbl vec) Expectation per row
  #----------------------------------------------------------------------------

  cols <- paste0(stub, '.', EMPLOYMENT_CHOICES)
  if (!all(cols %in% names(df))) {
    stop('Expected-only accounting requires ', paste(cols, collapse = ', '),
         ' (prepare_parent_units()).')
  }
  vals <- as.matrix(as.data.frame(df)[, cols])
  prod <- p_emp * vals
  prod[p_emp == 0] <- 0
  rowSums(prod)
}



get_child_cell_rates <- function(rate_by_sector) {

  #----------------------------------------------------------------------------
  # Annual per-child amount of a per-hour, per-sector rate (supply or
  # employer subsidy) for each care choice, as compute_child_subsidies()
  # charges it: annual hours x sector rate, 0 outside the market sectors
  #
  # Params:
  #   - rate_by_sector (num vec): Rate per hour by sector, length 4
  #
  # Returns: (dbl vec) Amount per child for each row of CHILD_CARE_CHOICES
  #----------------------------------------------------------------------------

  sector <- SECTOR_MAPPING$sector_id[match(CHILD_CARE_CHOICES$ecec_type, SECTOR_MAPPING$ecec_type)]
  rate <- ifelse(is.na(sector), 0, rate_by_sector[sector])
  unname(HOURS_ANNUAL[CHILD_CARE_CHOICES$hours_choice]) * rate
}



collapse_to_expected_choices <- function(pu_df, choice_mats, n_children) {

  #----------------------------------------------------------------------------
  # Expected-only counterpart of 3c's collapse to discrete choices: one row
  # per household with each budget item at its expected value over the
  # choice probabilities, and the primary caregiver's employment
  # probabilities. Weights are unchanged.
  #
  # Params:
  #   - pu_df (df): Parent units of one type (one row per household)
  #   - choice_mats (list): 3c's final choice matrices for this type, with
  #       p (n_units x n_choices probabilities) and pc (budget matrices)
  #   - n_children (int): 1 or 2
  #
  # Returns: (df) pu_df with agi, taxes, gross_ecec_cost, subsidy, cdctc,
  #   ctc, eitc, transfer, net_income (expectations) and
  #   p_emp_choice.{none,pt,ft}
  #----------------------------------------------------------------------------

  p <- choice_mats$p
  pc <- choice_mats$pc
  if (is.null(p) || nrow(p) != nrow(pu_df)) {
    stop('collapse_to_expected_choices: choice probabilities missing or not one row per household.')
  }

  expected <- lapply(setNames(nm = c('agi', 'taxes', 'gross_ecec_cost', 'subsidy', 'cdctc',
                                     'ctc', 'transfer', 'net_income', 'Y', 'C')),
                     function(item) expected_at_probs(p, get_pc_matrix(pc, item)))

  # Accounting identities hold choice by choice, so in expectation too
  stopifnot(all(abs(expected$C - (expected$gross_ecec_cost - expected$subsidy - expected$cdctc)) < 1e-4))
  stopifnot(all(abs(expected$net_income - (expected$Y - expected$C)) < 1e-4))

  p_emp <- get_employment_marginals(p, n_children)

  pu_df %>%
    mutate(
      agi                  = expected$agi,
      taxes                = expected$taxes,
      gross_ecec_cost      = expected$gross_ecec_cost,
      subsidy              = expected$subsidy,
      cdctc                = expected$cdctc,
      ctc                  = expected$ctc,  # memo: already in taxes
      eitc                 = expected_by_employment(p_emp, pu_df, 'eitc'),  # memo: already in taxes
      transfer             = expected$transfer,
      net_income           = expected$net_income,
      p_emp_choice.none    = p_emp[, 'none'],
      p_emp_choice.pt      = p_emp[, 'pt'],
      p_emp_choice.ft      = p_emp[, 'ft']
    )
}



expand_by_employment_state <- function(result) {

  #----------------------------------------------------------------------------
  # Splits each household of expected-only results into its three employment
  # states, with weights scaled by the state's probability, so the
  # draw-based employment tables (which sum weights by employment_choice)
  # return expectations
  #
  # Params:
  #   - result (list): Expected-only simulation result
  #
  # Returns: (list) converged, parent_units (three rows per household with
  #   employment_choice), not marked expected-only
  #----------------------------------------------------------------------------

  weight_cols <- c('child_weight.1', 'child_weight.2', 'per_weight1', 'per_weight2',
                   'per_weight_pc', 'per_weight_pair')
  out <- list(converged = result$converged, parent_units = list())
  for (pu_name in PARENT_UNIT_NAMES) {
    pu_df <- result$parent_units[[pu_name]]
    if (is.null(pu_df) || nrow(pu_df) == 0) next
    prob_cols <- paste0('p_emp_choice.', EMPLOYMENT_CHOICES)
    stopifnot(all(prob_cols %in% names(pu_df)))
    out$parent_units[[pu_name]] <- bind_rows(lapply(EMPLOYMENT_CHOICES, function(e) {
      pr <- pu_df[[paste0('p_emp_choice.', e)]]
      df_e <- pu_df %>% mutate(employment_choice = e)
      for (w_col in intersect(weight_cols, names(df_e))) {
        df_e[[w_col]] <- df_e[[w_col]] * pr
      }
      df_e
    }))
  }
  out
}



aggregate_year_allocation_expected <- function(result, year) {

  #----------------------------------------------------------------------------
  # Expected-only counterpart of aggregate_year_allocation(): expected number
  # of children by age, care type and hours
  #
  # Params:
  #   - result (list): Expected-only simulation result
  #   - year (int): Simulation year for labeling
  #
  # Returns: (df) Same layout as aggregate_year_allocation()
  #----------------------------------------------------------------------------

  allocation_list <- list()
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    n_children <- PARENT_UNIT_N_CHILDREN[i]
    pu_df <- result$parent_units[[pu_name]]
    if (is.null(pu_df) || nrow(pu_df) == 0) next
    p <- result$choice_probs[[pu_name]]

    alloc_results <- list()
    for (child_idx in 1:n_children) {
      child_age_col <- paste0('child_age.', child_idx)
      child_weight_col <- paste0('child_weight.', child_idx)
      if (!all(c(child_age_col, child_weight_col) %in% names(pu_df))) next

      cells <- get_child_care_marginals(p, n_children, child_idx)
      age <- pu_df[[child_age_col]]
      ages <- sort(unique(age))
      sums <- rowsum(cells * pu_df[[child_weight_col]], match(age, ages))
      alloc_results[[child_idx]] <- tibble(
        child_age         = rep(ages, times = N_CHILD_CHOICES),
        ecec_choice       = rep(CHILD_CARE_CHOICES$ecec_type, each = length(ages)),
        ecec_hours_choice = rep(CHILD_CARE_CHOICES$hours_choice, each = length(ages)),
        value             = as.vector(sums)
      )
    }

    aggregated <- bind_rows(alloc_results)
    if (nrow(aggregated) == 0) next
    aggregated <- aggregated %>%
      group_by(child_age, ecec_choice, ecec_hours_choice) %>%
      summarise(value = sum(value), .groups = 'drop')

    # All ecec_type/hours combinations, as aggregate_year_allocation()
    allocation_list[[pu_name]] <- expand_grid(child_age = unique(aggregated$child_age), CHILD_CARE_CHOICES) %>%
      rename(ecec_choice = ecec_type, ecec_hours_choice = hours_choice) %>%
      left_join(aggregated, by = c('child_age', 'ecec_choice', 'ecec_hours_choice')) %>%
      mutate(value = replace_na(value, 0))
  }

  format_year_allocation(allocation_list, year)
}



expected_child_subsidies <- function(p, n_children, rate_by_sector) {

  #----------------------------------------------------------------------------
  # Expected annual per-hour sector subsidy (supply or employer) summed over
  # a family's children
  #
  # Params:
  #   - p (dbl matrix): n_units x n_choices choice probabilities
  #   - n_children (int): 1 or 2
  #   - rate_by_sector (num vec): Rate per hour by sector, length 4
  #
  # Returns: (dbl vec) Expected amount per household
  #----------------------------------------------------------------------------

  cell_rates <- get_child_cell_rates(rate_by_sector)
  total <- numeric(nrow(p))
  for (child_idx in 1:n_children) {
    total <- total + as.vector(get_child_care_marginals(p, n_children, child_idx) %*% cell_rates)
  }
  total
}



aggregate_fiscal_cost_expected <- function(parent_units_df, p, n_children,
                                           supply_subsidy = c(0, 0, 0, 0),
                                           employer_subsidy_rate = c(0, 0, 0, 0)) {

  #----------------------------------------------------------------------------
  # Expected-only counterpart of aggregate_fiscal_cost(): expected subsidy,
  # credit and tax totals of one parent unit type, with the same weights.
  # There is no sector or hours breakdown (one row; aggregate_year_fiscal_cost()
  # only reports the totals).
  #
  # Params:
  #   - parent_units_df (df): Expected-only parent units of one type
  #   - p (dbl matrix): n_units x n_choices choice probabilities
  #   - n_children (int): 1 or 2
  #   - supply_subsidy (num vec): Supply subsidy rate per sector, length 4
  #   - employer_subsidy_rate (num vec): Employer subsidy rate per sector, length 4
  #
  # Returns: (df) One row with aggregate_fiscal_cost()'s columns
  #----------------------------------------------------------------------------

  validate_cols(parent_units_df, c('subsidy', 'taxes', 'cdctc', 'ctc', 'eitc', 'transfer',
                                   'per_weight1', 'child_weight.1'), 'Expected fiscal aggregation')
  stopifnot(nrow(p) == nrow(parent_units_df))

  parent_unit_weight <- (parent_units_df$per_weight1 +
                           coalesce(parent_units_df$per_weight2, parent_units_df$per_weight1)) / 2
  # Child-additive items use the pair weight W/(m-1) (see get_pair_factor())
  pair_weight <- parent_unit_weight * get_pair_factor(parent_units_df)
  total_child_weight <- parent_units_df$child_weight.1 + coalesce(parent_units_df$child_weight.2, 0)
  p_emp <- get_employment_marginals(p, n_children)
  taxes_revenue <- parent_units_df$taxes + expected_by_employment(p_emp, parent_units_df, 'employer_payroll_tax')

  tibble(
    sector = 'All (expected)',
    hours_choice = NA_character_,
    demand_subsidy = sum(parent_units_df$subsidy * pair_weight),
    supply_subsidy = sum(expected_child_subsidies(p, n_children, supply_subsidy) * pair_weight),
    employer_subsidy = sum(expected_child_subsidies(p, n_children, employer_subsidy_rate) * pair_weight),
    cdctc_cost = sum(parent_units_df$cdctc * pair_weight),
    ctc_cost = sum(parent_units_df$ctc * parent_unit_weight),
    eitc_cost = sum(parent_units_df$eitc * parent_unit_weight),
    transfer_cost = sum(parent_units_df$transfer * parent_unit_weight),
    tax_revenue = sum(taxes_revenue * parent_unit_weight),
    n_parent_units_weighted = sum(parent_unit_weight),
    n_children_weighted = sum(total_child_weight)
  )
}



aggregate_year_fiscal_cost_by_age_expected <- function(result) {

  #----------------------------------------------------------------------------
  # Expected-only counterpart of aggregate_year_fiscal_cost_by_age()
  #
  # Params:
  #   - result (list): Expected-only simulation result with $supply_subsidy,
  #       $employer_subsidy, $L_req
  #
  # Returns: (df) child_age (0-4), demand_subsidy, supply_subsidy,
  #   employer_subsidy, cdctc_cost, transfer_cost, tax_revenue in raw dollars
  #----------------------------------------------------------------------------

  supply_subsidy <- if (!is.null(result$supply_subsidy)) result$supply_subsidy else c(0, 0, 0, 0)
  employer_subsidy_rate <- get_employer_subsidy_rate(result)
  cost_cols <- c('demand_subsidy', 'supply_subsidy', 'employer_subsidy', 'cdctc_cost',
                 'transfer_cost', 'tax_revenue')

  child_rows <- list()
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    n_children <- PARENT_UNIT_N_CHILDREN[i]
    pu_df <- result$parent_units[[pu_name]]
    if (is.null(pu_df) || nrow(pu_df) == 0) next
    p <- result$choice_probs[[pu_name]]

    parent_unit_weight <- (pu_df$per_weight1 + coalesce(pu_df$per_weight2, pu_df$per_weight1)) / 2
    pair_weight <- parent_unit_weight * get_pair_factor(pu_df)
    cost_share <- 1 / n_children
    p_emp <- get_employment_marginals(p, n_children)
    taxes_revenue <- pu_df$taxes + expected_by_employment(p_emp, pu_df, 'employer_payroll_tax')
    supply_cell <- get_child_cell_rates(supply_subsidy)
    employer_cell <- get_child_cell_rates(employer_subsidy_rate)

    for (cidx in 1:n_children) {
      cells <- get_child_care_marginals(p, n_children, cidx)
      child_rows[[paste0(pu_name, '_c', cidx)]] <- tibble(
        child_age = pu_df[[paste0('child_age.', cidx)]],
        demand_subsidy = pu_df$subsidy * cost_share * pair_weight,
        supply_subsidy = as.vector(cells %*% supply_cell) * pair_weight,
        employer_subsidy = as.vector(cells %*% employer_cell) * pair_weight,
        cdctc_cost = pu_df$cdctc * cost_share * pair_weight,
        transfer_cost = pu_df$transfer * cost_share * parent_unit_weight,
        tax_revenue = taxes_revenue * cost_share * parent_unit_weight
      )
    }
  }

  result_by_age <- bind_rows(child_rows)
  if (nrow(result_by_age) > 0) {
    result_by_age <- result_by_age %>%
      group_by(child_age) %>%
      summarise(across(all_of(cost_cols), ~ sum(., na.rm = TRUE)), .groups = 'drop')
  } else {
    result_by_age <- tibble(child_age = numeric())
  }

  tibble(child_age = 0:4) %>%
    left_join(result_by_age, by = 'child_age') %>%
    mutate(across(all_of(cost_cols), ~ coalesce(., 0)))
}



compute_mechanical_fiscal_effect_expected <- function(baseline_result, mech_pc_list,
                                                      policy_supply_subsidy, year,
                                                      employer_subsidy_rate = c(0, 0, 0, 0)) {

  #----------------------------------------------------------------------------
  # Expected-only counterpart of compute_mechanical_fiscal_effect(): the
  # policy's rules applied to the baseline choice probabilities at baseline
  # prices
  #
  # Params:
  #   - baseline_result (list): Expected-only baseline result
  #   - mech_pc_list (list): Scenario's rules at baseline prices
  #       (compute_household_components())
  #   - policy_supply_subsidy (num vec): Policy supply subsidy per sector
  #   - year (int): Simulation year for labeling
  #   - employer_subsidy_rate (num vec): Employer subsidy rate per sector
  #
  # Returns: (df) Same layout as compute_mechanical_fiscal_effect()
  #----------------------------------------------------------------------------

  fiscal_list <- list()
  tax_change_list <- list()

  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    n_children <- PARENT_UNIT_N_CHILDREN[i]
    baseline_pu <- baseline_result$parent_units[[pu_name]]
    if (is.null(baseline_pu) || nrow(baseline_pu) == 0) next

    p <- baseline_result$choice_probs[[pu_name]]
    pc <- mech_pc_list[[pu_name]]$pc
    unit_map <- mech_pc_list[[pu_name]]$unit_map
    # Expected-only rows are one per household, in the order of the matrices
    stopifnot(identical(unit_map$unit_idx, seq_len(nrow(baseline_pu))), nrow(p) == nrow(baseline_pu))

    parent_unit_weight <- (baseline_pu$per_weight1 + coalesce(baseline_pu$per_weight2, baseline_pu$per_weight1)) / 2
    pair_weight <- parent_unit_weight * get_pair_factor(baseline_pu)
    total_child_weight <- baseline_pu$child_weight.1 + coalesce(baseline_pu$child_weight.2, 0)

    fiscal_list[[pu_name]] <- tibble(
      demand_subsidy = sum(expected_at_probs(p, pc$subsidy_matrix) * pair_weight, na.rm = TRUE),
      supply_subsidy = sum(expected_child_subsidies(p, n_children, policy_supply_subsidy) * pair_weight, na.rm = TRUE),
      employer_subsidy = sum(expected_child_subsidies(p, n_children, employer_subsidy_rate) * pair_weight, na.rm = TRUE),
      cdctc_cost = sum(expected_at_probs(p, pc$cdctc_matrix) * pair_weight, na.rm = TRUE),
      transfer_cost = sum(expected_at_probs(p, pc$transfer_matrix) * parent_unit_weight, na.rm = TRUE),
      n_parent_units_weighted = sum(parent_unit_weight, na.rm = TRUE),
      n_children_weighted = sum(total_child_weight, na.rm = TRUE)
    )

    # Mechanical tax change: policy taxes - baseline taxes over baseline choices
    tax_change_list[[pu_name]] <- sum((expected_at_probs(p, pc$taxes_matrix) - baseline_pu$taxes) *
                                        parent_unit_weight, na.rm = TRUE)
  }

  combined <- bind_rows(fiscal_list)
  if (nrow(combined) == 0) {
    return(tibble())
  }

  format_mechanical_fiscal_effect(combined, sum(unlist(tax_change_list), na.rm = TRUE), year)
}



get_late_scores <- function(late_matrix) {

  #----------------------------------------------------------------------------
  # Per-type scores g of additive LATE matrices, L[x, y] = g(y) - g(x),
  # normalized to g = 0 for the first care type. Expected child earnings
  # effects need additivity: then a child's expected effect depends only on
  # its baseline and policy care type probabilities. Stops if a matrix is
  # not additive.
  #
  # Params:
  #   - late_matrix (df): load_late_matrix_long()
  #
  # Returns: (list) Named by age group; each a named dbl vec of g by care type
  #----------------------------------------------------------------------------

  types <- sort(unique(late_matrix$from.ecec_type))
  scores <- list()
  for (ag in unique(late_matrix$age_group)) {
    lm_ag <- late_matrix %>% filter(age_group == ag)
    L <- matrix(NA_real_, length(types), length(types), dimnames = list(types, types))
    L[cbind(match(lm_ag$from.ecec_type, types), match(lm_ag$to.ecec_type, types))] <- lm_ag$test_score.delta
    if (anyNA(L)) {
      stop('get_late_scores: LATE matrix for ', ag, ' does not cover every (from, to) pair of care types.')
    }
    g <- L[1, ]
    gap <- max(abs(L - outer(g, g, function(x, y) y - x)))
    if (gap > 1e-9) {
      stop('get_late_scores: LATE matrix for ', ag, ' is not additive (max |L[x,y] - (g(y) - g(x))| = ',
           signif(gap, 3), '). Expected child earnings need additive LATEs; rerun without ',
           '--expected-only to compute child earnings from draws.')
    }
    scores[[ag]] <- g
  }
  scores
}



calculate_child_earnings_expected <- function(baseline_result, policy_result, year,
                                              tax_data_path, macro_projections) {

  #----------------------------------------------------------------------------
  # Expected-only counterpart of calculate_child_earnings(). With additive
  # LATEs each child's expected test score effect is
  #   sum_t (P_policy(t) - P_baseline(t)) g(t)
  # over care types t. Parent rank comes from the household's expected
  # baseline AGI (draws rank each draw's AGI), so it is a fixed household
  # attribute. from/to care types are NA: switches need the joint of
  # baseline and policy draws.
  #
  # Params:
  #   - baseline_result (list): Expected-only baseline result
  #   - policy_result (list): Expected-only policy result
  #   - year (int): Simulation year
  #   - tax_data_path (chr): Path to Tax-Data tax_units files
  #   - macro_projections (df): Macro projection data with year and cpiu columns
  #
  # Returns: (df) Child-level microdata with calculate_child_earnings()'s
  #   columns used downstream (from/to types NA), or empty tibble
  #----------------------------------------------------------------------------

  if (!isTRUE(baseline_result$expected_only) || !isTRUE(policy_result$expected_only)) {
    stop('calculate_child_earnings_expected: baseline and policy must both be expected-only results.')
  }

  scores <- get_late_scores(load_late_matrix_long())
  types <- names(scores[[1]])

  households <- list()
  children <- list()
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    n_children <- PARENT_UNIT_N_CHILDREN[i]
    b <- baseline_result$parent_units[[pu_name]]
    pol <- policy_result$parent_units[[pu_name]]
    if (is.null(b) || nrow(b) == 0 || is.null(pol) || nrow(pol) == 0) next

    # Match policy rows to baseline households
    key_cols <- intersect(c('hh_id', 'parent_unit_id', 'pseudofamily_id'), names(b))
    row_pol <- match(do.call(paste, b[key_cols]), do.call(paste, pol[key_cols]))
    if (anyNA(row_pol) || anyDuplicated(row_pol) || nrow(pol) != nrow(b)) {
      stop('calculate_child_earnings_expected: baseline and policy hold different households (', pu_name, ').')
    }
    p_b <- baseline_result$choice_probs[[pu_name]]
    p_p <- policy_result$choice_probs[[pu_name]][row_pol, , drop = FALSE]

    hh_key <- paste(pu_name, seq_len(nrow(b)))
    households[[pu_name]] <- tibble(
      hh_key    = hh_key,
      agi       = b$agi,
      hh_weight = (b$per_weight1 + coalesce(b$per_weight2, b$per_weight1)) / 2
    )

    for (k in 1:n_children) {
      age <- b[[paste0('child_age.', k)]]
      age_group <- ifelse(age < 3, '<3yrs', '3-4yrs')
      G <- matrix(NA_real_, length(age), length(types))
      for (ag in names(scores)) {
        rows_ag <- which(age_group == ag)
        G[rows_ag, ] <- matrix(scores[[ag]], length(rows_ag), length(types), byrow = TRUE)
      }
      dP <- get_child_type_marginals(p_p, n_children, k, types) -
        get_child_type_marginals(p_b, n_children, k, types)
      children[[paste(pu_name, k)]] <- tibble(
        hh_key           = hh_key,
        hh_id            = b$hh_id,
        parent_unit_id   = as.character(b$parent_unit_id),
        pseudofamily_id  = if ('pseudofamily_id' %in% names(b)) b$pseudofamily_id else NA_integer_,
        child_index      = as.character(k),
        child_age        = age,
        child_weight     = b[[paste0('child_weight.', k)]],
        age_group        = age_group,
        from.ecec_type   = NA_character_,
        to.ecec_type     = NA_character_,
        test_score.delta = rowSums(dP * G)
      ) %>%
        filter(!is.na(child_age) | !is.na(child_weight))
    }
  }

  households <- bind_rows(households)
  if (nrow(households) == 0) {
    return(tibble())
  }

  # Parent ranks among parents of 0-4 on expected baseline AGI, with the
  # percentile breaks of calculate_child_earnings()
  agi_breaks <- c(-Inf,
                  unique(wtd.quantile(x = households$agi,
                                      weights = households$hh_weight,
                                      probs = 1:99/100)),
                  Inf)
  households <- households %>%
    mutate(parent_rank = cut(x = agi, breaks = agi_breaks, labels = F))

  bind_rows(children) %>%
    left_join(households, by = 'hh_key') %>%
    select(-hh_key) %>%
    left_join(get_age27_earnings_by_rank(year, tax_data_path, macro_projections),
              by = c('child_age', 'parent_rank')) %>%
    mutate(
      # Chetty et al. (2011) 1sd test scores -> 13.1% later-in-life earnings
      child_earnings.pct_change = test_score.delta * .131,
      child_earnings.delta  = child_earnings.baseline * child_earnings.pct_change,
      child_earnings.policy = child_earnings.baseline + child_earnings.delta
    ) %>%
    mutate(
      year    = year,
      .before = 1
    )
}
