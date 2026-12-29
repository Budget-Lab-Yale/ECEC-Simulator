#------------------------------------------------------------------------------
# 3c_run_scenario.R
#
# Single scenario execution: load policies, solve equilibrium, expand with
# Gumbel shocks, collapse to discrete choices.
# Primary function: run_scenario()
#
# File-scope functions (called from outside this file):
#   - write_price_deltas(), compute_base_matrices()
#   - build_employment_matrix(), compute_other_paid_cost()
#   - compute_group_employment_rate()
#   - crra_utility(), compute_V_crra()
#   - compute_base_utility_matrix(), probs_from_base_utility(),
#     get_demand_prob_matrix()
#------------------------------------------------------------------------------



compute_group_employment_rate <- function(P, group, parent_units_list, demand_params,
                                          employment_shifts, policies, cpi_growth_factor) {

  #----------------------------------------------------------------------------
  # Computes weighted employment rate for a single demographic group at given
  # prices P and employment shifts.
  #
  # Params:
  #   - P (num vec): Price vector (length 4, one per market sector)
  #   - group (chr): Demographic group identifier (e.g. pc_group value)
  #   - parent_units_list (list): Named list of parent unit dataframes by type,
  #       after apply_tax_policies()
  #   - demand_params (list): Demand model parameters by parent unit type
  #   - employment_shifts (num vec): Named vector of employment shifts by group
  #   - policies (list): load_scenario_policies()
  #   - cpi_growth_factor (dbl): CPI growth factor for price scaling
  #
  # Returns: (dbl) Weighted employment rate for the group (scalar)
  #----------------------------------------------------------------------------

  total_emp_weighted <- 0
  total_weight <- 0

  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    n_children <- PARENT_UNIT_N_CHILDREN[i]
    pu_df <- parent_units_list[[pu_name]]

    if (is.null(pu_df) || nrow(pu_df) == 0) next

    # Filter to group
    group_mask <- pu_df$pc_group == group
    if (!any(group_mask)) next

    pu_group <- pu_df[group_mask, , drop = FALSE]

    # Get probability matrix with employment shifts applied
    p_matrix <- get_demand_prob_matrix(
      P = P,
      parent_units_df = pu_group,
      n_children = n_children,
      demand_params = demand_params,
      pu_name = pu_name,
      policies = policies,
      cpi_growth_factor = cpi_growth_factor,
      employment_shifts = employment_shifts
    )

    # Get working choice mask
    working_mask <- get_working_choice_mask(n_children)

    # Sum probabilities of working choices for each unit
    emp_probs <- rowSums(p_matrix[, working_mask, drop = FALSE])

    # Weight by primary caregiver weight
    weights <- if ('per_weight_pc' %in% names(pu_group)) {
      replace_na(pu_group$per_weight_pc, 0)
    } else {
      if_else(pu_group$primary_caregiver == 1, replace_na(pu_group$per_weight1, 0), replace_na(pu_group$per_weight2, 0))
    }

    total_emp_weighted <- total_emp_weighted + sum(emp_probs * weights)
    total_weight <- total_weight + sum(weights)
  }

  if (total_weight <= 0) {
    return(0)
  }

  total_emp_weighted / total_weight
}



#------------------------------------------------------------------------------
# SUPPLY MODEL
#------------------------------------------------------------------------------


compute_supply_residuals <- function(P, Qd, supply_params, policy_supply = identity) {

  #----------------------------------------------------------------------------
  # Computes supply-side residuals for equilibrium targeting.
  # Equilibrium condition: P_supply - c(Qd) = delta_0 * cpi_factor.
  #
  # Params:
  #   - P (num vec): Price vector (length 4, one per market sector)
  #   - Qd (num vec): Quantity demanded by sector (length 4, hours)
  #   - supply_params (list): Supply model parameters (L_req, w, L, e, delta_0,
  #       cpi_factor, nominal_wage_factor, wage_floor, employer_subsidy)
  #   - policy_supply (fn): Supply policy function mapping P to P_supply
  #
  # Returns: (list) delta_gap, actual_delta, target_delta, w, w_market,
  #   floor_binding, L, unit_cost, Qd
  #----------------------------------------------------------------------------


  # -- Step 1: Apply policy to get supplier prices ----

  P_supply <- policy_supply(P)

  if (any(!is.finite(P_supply))) {
    stop('compute_supply_residuals: policy_supply produced non-finite P_supply.')
  }
  if (any(!is.finite(Qd)) || any(Qd < 0)) {
    stop('compute_supply_residuals: Qd contains non-finite or negative values.')
  }


  # -- Step 2: Labor demand and wages ----

  # Labor demand by sector and type (4 x 2 matrix)
  L_by_sector <- supply_params$L_req * Qd

  # Total labor demand by type (length 2)
  L <- colSums(L_by_sector)

  # Market-clearing wages: w = w_0 * nominal_wage_factor * (L / L_0)^(1/eta)
  # Compute in log space to reduce overflow risk when Qd/weights are extreme.
  if (any(!is.finite(supply_params$w)) || any(supply_params$w <= 0) ||
      !is.finite(supply_params$nominal_wage_factor) || supply_params$nominal_wage_factor <= 0 ||
      any(!is.finite(supply_params$L)) || any(supply_params$L <= 0) ||
      any(!is.finite(supply_params$e)) || any(supply_params$e <= 0)) {
    stop('compute_supply_residuals: invalid supply parameters (non-finite or non-positive).')
  }

  ratio <- L / supply_params$L
  ratio <- pmax(ratio, 1e-12)

  MAX_WAGE_PER_HOUR <- 1e6
  log_w_market <- log(supply_params$w) +
                  log(supply_params$nominal_wage_factor) +
                  (1 / supply_params$e) * log(ratio)
  if (any(!is.finite(log_w_market))) {
    stop('compute_supply_residuals: non-finite log_w_market (check L/L0, elasticities).')
  }
  if (any(log_w_market > log(MAX_WAGE_PER_HOUR))) {
    stop('compute_supply_residuals: implied wage exceeds $', MAX_WAGE_PER_HOUR,
         '/hour. This typically indicates extreme weights/demand (wage overflow).')
  }
  w_market <- exp(log_w_market)


  # -- Step 2b: Apply wage floor (if defined) ----

  # Check if wage floor policy is active
  if (!is.null(supply_params$wage_floor)) {
    # Wage floor adjusted for nominal wage growth (keeps floor in current dollars)
    # Base values are in 2019 dollars
    adjusted_floor <- supply_params$wage_floor * supply_params$nominal_wage_factor

    # Apply floor: actual wage is max of market wage and floor
    w <- pmax(w_market, adjusted_floor)

    # Track whether floor is binding (for diagnostics)
    floor_binding <- w_market < adjusted_floor
  } else {
    # No wage floor - market wages apply
    w <- w_market
    floor_binding <- c(FALSE, FALSE)
  }


  # -- Step 2c: Apply employer subsidy (if defined) ----
  #
  # Subsidy reduces effective labor cost for employers (workers still receive w).
  # This flows through to lower unit costs -> lower equilibrium prices -> higher demand.
  # Fiscal cost = hours * L_req * subsidy_rate (computed in fiscal_cost.R)
  #
  # Subsidy base = payroll (L_req, worker hours); unit cost = labor cost
  # (L_req * M, see get_labor_cost_matrix()) -- 25% payroll credit pays 25%
  # of wages, not of benefits (Anna, 2026-11-23).
  #
  # NOTE: supply_params$employer_subsidy is assumed to already be in current-year
  # dollars (same units as w), and is applied only to supply_params$employer_subsidy_sectors.

  LC <- get_labor_cost_matrix(supply_params)

  if (!is.null(supply_params$employer_subsidy_pct)) {
    # Percentage-based subsidy: pct of payroll
    pct <- supply_params$employer_subsidy_pct
    employer_subsidy_sectors <- supply_params$employer_subsidy_sectors
    if (is.null(employer_subsidy_sectors)) {
      employer_subsidy_sectors <- seq_len(nrow(supply_params$L_req))
    }

    unit_cost_unsubsidized <- as.vector(LC %*% w)
    unit_cost_subsidized <- unit_cost_unsubsidized - as.vector(supply_params$L_req %*% (w * pct))
    unit_cost <- unit_cost_unsubsidized
    unit_cost[employer_subsidy_sectors] <- unit_cost_subsidized[employer_subsidy_sectors]
  } else if (!is.null(supply_params$employer_subsidy)) {
    # Dollar-based subsidy: effective wage = w - subsidy (floored at 0.01)
    # IMPORTANT: supply_params$employer_subsidy is assumed to be in CURRENT-YEAR
    # dollars (same units as w). Scaling from base-year is handled upstream.

    employer_subsidy_sectors <- supply_params$employer_subsidy_sectors
    if (is.null(employer_subsidy_sectors)) {
      employer_subsidy_sectors <- seq_len(nrow(supply_params$L_req))
    }

    # Subsidy per worker hour, capped so effective wage stays >= 0.01
    subsidy_eff <- pmin(supply_params$employer_subsidy, w - 0.01)

    # Apply subsidy only to covered sectors; uncovered sectors use unsubsidized wages.
    unit_cost_unsubsidized <- as.vector(LC %*% w)
    unit_cost_subsidized <- unit_cost_unsubsidized - as.vector(supply_params$L_req %*% subsidy_eff)
    unit_cost <- unit_cost_unsubsidized
    unit_cost[employer_subsidy_sectors] <- unit_cost_subsidized[employer_subsidy_sectors]
  } else {
    unit_cost <- as.vector(LC %*% w)
  }


  # -- Step 3: Unit cost ----

  # Unit labor cost by sector: c[s] = sum_l (L_req[s,l] * M[s,l] * w_l), with optional
  # employer subsidy applied only to covered sectors (see Step 2c).


  # -- Step 4: Per-unit residual revenue ----

  # Actual per-unit residual revenue: P_supply - c
  actual_delta <- P_supply - unit_cost

  # Target per-unit residual revenue: delta_0 * cpi_factor (exogenous, grows with CPI)
  target_delta <- supply_params$delta_0 * supply_params$cpi_factor

  # Gap (should be zero at equilibrium)
  delta_gap <- actual_delta - target_delta


  return(list(
    actual_delta  = actual_delta,
    target_delta  = target_delta,
    delta_gap     = delta_gap,
    w             = w,
    w_market      = w_market,
    floor_binding = floor_binding,
    L             = L,
    unit_cost     = unit_cost,
    Qd            = Qd
  ))
}



#------------------------------------------------------------------------------
# DEMAND MODEL: p = exp(alpha + V) / Z where V = beta * u(NI)
#------------------------------------------------------------------------------



crra_utility <- function(c, rho) {

  #----------------------------------------------------------------------------
  # Computes CRRA (constant relative risk aversion) utility. Returns log(c)
  # when rho is approximately 1, otherwise c^(1-rho) / (1-rho). Floors c at 1.
  #
  # Params:
  #   - c (num vec): Consumption values (floored at 1 to avoid log(0))
  #   - rho (dbl): Risk aversion parameter (1 = log utility)
  #
  # Returns: (num vec) CRRA utility values
  #----------------------------------------------------------------------------

  c <- pmax(c, 1)
  if (abs(rho - 1) < 1e-6) {
    return(log(c))
  }
  (c^(1 - rho)) / (1 - rho)
}



compute_V_crra <- function(consumption, beta, rho) {

  #----------------------------------------------------------------------------
  # Computes deterministic utility V = beta * u(consumption) using CRRA.
  #
  # Params:
  #   - consumption (num vec): Net income or consumption values
  #   - beta (dbl): Scale parameter for utility
  #   - rho (dbl): CRRA risk aversion parameter
  #
  # Returns: (num vec) Scaled CRRA utility values
  #----------------------------------------------------------------------------

  beta * crra_utility(consumption, rho)
}



match_alpha_to_parent_units <- function(parent_units_df, type_params) {

  #----------------------------------------------------------------------------
  # Matches calibrated alpha rows to parent_units_df on
  # (hh_id, parent_unit_id, pseudofamily_id) and prepends the zero reference
  # column for choice 1. Stops on duplicate keys or unmatched households.
  #
  # Params:
  #   - parent_units_df (df): Parent units dataframe for a single type
  #   - type_params (list): Demand parameters for this type (alpha, row_ids)
  #
  # Returns: (dbl matrix) n_units x n_choices alpha matrix, first column 0
  #----------------------------------------------------------------------------

  alpha <- type_params$alpha
  row_ids <- type_params$row_ids
  n_rows <- nrow(parent_units_df)

  # Join keys as character, one string per row (separator never in an id)
  make_keys <- function(df) {
    pseudofamily_id <- if ('pseudofamily_id' %in% names(df)) df[['pseudofamily_id']] else rep(1L, nrow(df))
    paste(as.character(df[['hh_id']]),
          as.character(df[['parent_unit_id']]),
          as.character(pseudofamily_id),
          sep = '\037')
  }
  alpha_keys <- make_keys(row_ids)
  pu_keys <- make_keys(parent_units_df)

  # Validate key uniqueness to avoid ambiguous matches
  if (anyDuplicated(alpha_keys) > 0) {
    stop('match_alpha_to_parent_units: alpha row_ids contain duplicate keys. ',
         'This would create an ambiguous match.')
  }
  if (anyDuplicated(pu_keys) > 0) {
    stop('match_alpha_to_parent_units: parent_units_df contains duplicate keys. ',
         'This indicates duplicated rows for (hh_id, parent_unit_id, pseudofamily_id).')
  }

  # Find the alpha row for each parent unit
  alpha_idx <- match(pu_keys, alpha_keys)

  n_unmatched <- sum(is.na(alpha_idx))
  if (n_unmatched > 0) {
    stop(sprintf(
      'match_alpha_to_parent_units: %d of %d rows have no matching alpha. ',
      n_unmatched, n_rows
    ), 'Check that calibration data covers all simulation households.')
  }

  # Nested logit (redesigned calibration): per-row care preferences, employment
  # preferences and family structure, in parent_units_df row order
  if (!is.null(type_params$nested)) {
    nd <- type_params$nested
    m <- nd$m[alpha_idx]
    big <- which(m >= 3)
    p_care_ref <- NULL
    if (length(big) > 0) {
      ref_pos <- match(alpha_idx[big], nd$big_rows)
      stopifnot(!anyNA(ref_pos))
      p_care_ref <- nd$p_care_ref[ref_pos, , drop = FALSE]
    }
    big_units <- if (length(big) > 0) {
      parent_units_df[big, intersect(c('hh_id', 'parent_unit_id', 'child_id.1', 'child_id.2'),
                                     names(parent_units_df)), drop = FALSE]
    } else NULL
    return(list(
      model      = 'nested_logit',
      lambda     = type_params$lambda,
      care_alpha = nd$care_alpha[alpha_idx, , drop = FALSE],
      a_emp      = nd$a_emp[alpha_idx, , drop = FALSE],
      m          = m,
      fixed_emp  = nd$fixed_emp[alpha_idx],
      family_id  = paste(parent_units_df[['hh_id']], parent_units_df[['parent_unit_id']], sep = '_'),
      big        = big,
      p_care_ref = p_care_ref,
      big_units  = big_units,
      budget_index = if (length(big) > 0) prepare_budget_term_index(big_units) else NULL
    ))
  }

  # Reorder alpha to parent_units_df row order and prepend the choice-1 zero column
  cbind(0, alpha[alpha_idx, , drop = FALSE])
}



is_nested_demand <- function(alpha_full) {

  #----------------------------------------------------------------------------
  # TRUE when match_alpha_to_parent_units() returned nested-logit inputs.
  #
  # Params:
  #   - alpha_full (matrix or list): match_alpha_to_parent_units() output
  #
  # Returns: (logical)
  #----------------------------------------------------------------------------

  is.list(alpha_full) && identical(alpha_full$model, 'nested_logit')
}



prepare_budget_term_index <- function(big_units) {

  #----------------------------------------------------------------------------
  # Row groups nested_budget_term() needs, built once per set of parent units
  # instead of on every solver evaluation: which pair rows hold each child of
  # a 3+ child family, and which children each family has. Groups and their
  # order are those of expected_child_oop() and budget_term_B() (the
  # calibration's functions), so the term comes out bit for bit the same.
  #
  # Params:
  #   - big_units (df): pair rows of 3+ child families -- hh_id,
  #       parent_unit_id, child_id.1, child_id.2
  #
  # Returns: (list) child_rows (list: for each child, its positions in the
  #   stacked vector c(child 1 of every row, child 2 of every row), in that
  #   order), family_children (list: for each family, its children as
  #   positions in child_rows, in the order budget_term_B() sums them),
  #   row_family, row_child1, row_child2 (int vecs over pair rows)
  #----------------------------------------------------------------------------

  n <- nrow(big_units)

  # One row per (pair row, child slot), slot 1 rows first: the order in which
  # expected_child_oop() stacks them within a work state
  stacked <- tibble(
    hh_id          = rep(big_units$hh_id, 2),
    parent_unit_id = rep(big_units$parent_unit_id, 2),
    child_id       = c(big_units[['child_id.1']], big_units[['child_id.2']]),
    pos            = seq_len(2 * n)
  )

  # Children in dplyr's group order, each with its rows in stacked order
  children <- stacked %>%
    group_by(hh_id, parent_unit_id, child_id) %>%
    summarise(rows = list(pos), .groups = 'drop') %>%
    mutate(child_pos = row_number())

  # Families in dplyr's group order, each with its children in that order
  families <- children %>%
    group_by(hh_id, parent_unit_id) %>%
    summarise(children = list(child_pos), .groups = 'drop')

  child_of_pos <- integer(2 * n)
  child_of_pos[unlist(children$rows)] <- rep(children$child_pos, lengths(children$rows))
  family_of_child <- rep(seq_len(nrow(families)), lengths(families$children))
  stopifnot(identical(unlist(families$children), children$child_pos))

  list(
    child_rows      = children$rows,
    family_children = families$children,
    row_family      = family_of_child[child_of_pos[seq_len(n)]],
    row_child1      = child_of_pos[seq_len(n)],
    row_child2      = child_of_pos[n + seq_len(n)]
  )
}



nested_budget_term <- function(pc, n_children, alpha_full) {

  #----------------------------------------------------------------------------
  # Budget term of 3+ child families at the prices and policies of pc: for
  # each pair row and nest, the expected out-of-pocket cost of the family's
  # other under-5 children, with their care distributions within each nest
  # held at the calibrated ones (p_care_ref) and their costs at the current
  # prices (calibration redesign memo 2.5; deterministic, no fixed point).
  #
  # Same arithmetic, in the same order, as expected_child_oop() followed by
  # budget_term_B() on these rows (a unit test holds the two identical), but
  # the solver calls this on every evaluation, so it works on the 3+ child
  # rows only and takes the family and child groups from
  # prepare_budget_term_index() instead of rebuilding them from ids.
  #
  # Params:
  #   - pc (list): compute_policy_components() for these rows
  #   - n_children (int): Number of children (1 or 2)
  #   - alpha_full (list): match_alpha_to_parent_units() nested output
  #
  # Returns: (dbl matrix) length(big) x n_choices term to subtract from net
  #   income on the big rows, or NULL when there are none
  #----------------------------------------------------------------------------

  big <- alpha_full$big
  if (length(big) == 0 || n_children == 1) return(NULL)
  index <- alpha_full$budget_index
  if (is.null(index)) index <- prepare_budget_term_index(alpha_full$big_units)

  # Out-of-pocket cost by child, on the 3+ child rows only
  rows_of <- function(mat) if (is.null(mat)) NULL else mat[big, , drop = FALSE]
  oop <- child_oop_matrices(
    list(
      C_matrix              = rows_of(pc$C_matrix),
      base                  = list(child1_cost_matrix = rows_of(pc$base$child1_cost_matrix),
                                   child2_cost_matrix = rows_of(pc$base$child2_cost_matrix)),
      subsidy_child1_matrix = rows_of(pc$subsidy_child1_matrix),
      subsidy_child2_matrix = rows_of(pc$subsidy_child2_matrix)
    ),
    n_children
  )

  states <- c('none', 'pt', 'ft')
  employment_choices <- get_choice_catalog(n_children)$employment_choice
  P_ref <- alpha_full$p_care_ref
  B <- matrix(0, length(big), 3, dimnames = list(NULL, states))
  for (k in seq_along(states)) {
    cols <- employment_choices == states[k]

    # Expected cost of the child in each slot of each pair row
    eoop_rows <- c(rowSums(P_ref[, cols, drop = FALSE] * oop$child1[, cols, drop = FALSE]),
                   rowSums(P_ref[, cols, drop = FALSE] * oop$child2[, cols, drop = FALSE]))

    # A child's expected cost: mean over the pairs it is in. A family's total:
    # sum over its children
    eoop_child <- vapply(index$child_rows, function(rows) mean(eoop_rows[rows]), numeric(1))
    total <- vapply(index$family_children, function(children) sum(eoop_child[children]), numeric(1))

    B[, k] <- total[index$row_family] - eoop_child[index$row_child1] -
      coalesce(eoop_child[index$row_child2], 0)
  }

  emp <- match(employment_choices, states)
  B[, emp, drop = FALSE]
}



compute_base_utility_matrix <- function(P, parent_units_df, n_children, demand_params,
                                        pu_name, policies, cpi_growth_factor = 1.0,
                                        policy_fixed = NULL, alpha_full = NULL, pc = NULL) {

  #----------------------------------------------------------------------------
  # Returns the utility of net income by choice, V = beta * u(NI), before any
  # employment shifts. NI is each choice's net income at prices P, deflated to
  # 2019 dollars. This is the only part of the demand probabilities that
  # depends on prices, so a caller that needs probabilities at the same P
  # more than once can compute it once and pass it to probs_from_base_utility().
  #
  # Params:
  #   - P (num vec): Price vector (length 4, one per market sector)
  #   - parent_units_df (df): Parent units dataframe for a single type, after
  #       apply_tax_policies()
  #   - n_children (int): Number of children (1 or 2)
  #   - demand_params (list): Demand model parameters by parent unit type
  #   - pu_name (chr): Parent unit type name (e.g. 'c1_p1')
  #   - policies (list): load_scenario_policies()
  #   - cpi_growth_factor (dbl): CPI growth factor for price scaling
  #   - policy_fixed (list): prepare_policy_fixed_cache() for exactly these
  #       rows and policies, or NULL to build it here
  #   - alpha_full (matrix or list): match_alpha_to_parent_units() for these
  #       rows; with the nested logit, the budget term of 3+ child families
  #       is taken off their net income (NULL: no budget term)
  #   - pc (list): compute_policy_components() at P for these rows, when the
  #       caller already has it; NULL to compute it here
  #
  # Returns: (dbl matrix) n_units x n_choices utility matrix
  #----------------------------------------------------------------------------

  # Extract type-specific demand parameters
  type_params <- demand_params[[pu_name]]
  beta <- type_params$beta
  rho <- type_params$rho

  if (is.null(pc)) {
    pc <- compute_policy_components(parent_units_df, P, n_children, demand_params, policies,
                                     cpi_growth_factor, fixed = policy_fixed)
  }
  NI_policy <- pc$net_income_matrix

  if (any(!is.finite(NI_policy))) {
    for (part in c('subsidy_matrix', 'taxes_matrix', 'cdctc_matrix', 'transfer_matrix')) {
      if (any(!is.finite(pc[[part]]))) stop('compute_base_utility_matrix: non-finite ', part, ' (', pu_name, ').')
    }
    stop('compute_base_utility_matrix: non-finite net income from AGI, MAGI or care cost (', pu_name, ').')
  }

  # Compute V = beta * u(NI) in REAL 2019 dollars.
  # beta/rho are calibrated on 2019-dollar net income; without deflation,
  # nominal income growth would mechanically change behavior over time.
  cpi_factor_2019 <- parent_units_df[['cpi_factor_2019']]
  if (is.null(cpi_factor_2019)) {
    cpi_factor_2019 <- 1.0
  } else {
    cpi_factor_2019 <- unique(cpi_factor_2019)
    if (length(cpi_factor_2019) != 1 || !is.finite(cpi_factor_2019) || cpi_factor_2019 <= 0) {
      stop('compute_base_utility_matrix: invalid cpi_factor_2019 (must be a single positive finite value) for ', pu_name, '.')
    }
  }

  # Nested logit: 3+ child families' pair rows pay the other children's
  # expected costs too (budget term B, as in calibration)
  if (is_nested_demand(alpha_full)) {
    B <- nested_budget_term(pc, n_children, alpha_full)
    if (!is.null(B)) {
      NI_policy[alpha_full$big, ] <- NI_policy[alpha_full$big, , drop = FALSE] - B
    }
  }

  NI_real_2019 <- NI_policy / cpi_factor_2019
  V_matrix <- compute_V_crra(NI_real_2019, beta, rho)

  if (any(!is.finite(V_matrix))) {
    stop('compute_base_utility_matrix: non-finite V_matrix from CRRA utility (', pu_name, ').')
  }

  V_matrix
}



probs_from_base_utility <- function(V_base_matrix, alpha_full, n_children,
                                    employment_shifts = NULL, group_rows = NULL,
                                    return_parts = FALSE) {

  #----------------------------------------------------------------------------
  # Demand probabilities p = exp(alpha + V) / Z from the utility of net income
  # at some prices, after adding each group's employment shift to the utility
  # of the working choices.
  #
  # Params:
  #   - V_base_matrix (dbl matrix): compute_base_utility_matrix(), n_units x
  #       n_choices. R copies it on the first change, so the caller's is
  #       untouched
  #   - alpha_full (dbl matrix): match_alpha_to_parent_units() for the same rows
  #   - n_children (int): Number of children (1 or 2)
  #   - employment_shifts (num vec): Shifts named by group, or NULL for none
  #   - group_rows (list): Row indices of each group in these rows, named by
  #       group. A group with no entry gets no shift (a type with no pc_group)
  #   - return_parts (logical): nested logit only; also return U, the
  #       shifted employment preferences and inclusive values (for the draws)
  #
  # Returns: (matrix) n_units x n_choices probability matrix; with
  #   return_parts, list(p, U, a_emp, I)
  #----------------------------------------------------------------------------

  # Nested logit: U = care preferences + V within nests, employment shifts on
  # the working nests' preferences (same odds scaling as the flat logit)
  if (is_nested_demand(alpha_full)) {
    a_emp <- alpha_full$a_emp
    if (!is.null(employment_shifts) && any(employment_shifts != 0)) {
      for (g in names(employment_shifts)) {
        rows_g <- group_rows[[g]]
        if (employment_shifts[g] != 0 && length(rows_g) > 0) {
          a_emp[rows_g, c('pt', 'ft')] <- a_emp[rows_g, c('pt', 'ft')] + employment_shifts[g]
        }
      }
    }
    U <- alpha_full$care_alpha + V_base_matrix
    probs <- compute_nested_probs(U, a_emp, alpha_full$lambda,
                                  get_choice_catalog(n_children)$employment_choice,
                                  family_id = alpha_full$family_id, m = alpha_full$m,
                                  fixed_emp = alpha_full$fixed_emp)
    if (return_parts) {
      return(list(p = probs$p, U = U, a_emp = a_emp, I = probs$I))
    }
    return(probs$p)
  }

  V_matrix <- V_base_matrix

  if (!is.null(employment_shifts) && any(employment_shifts != 0)) {
    working_mask <- get_working_choice_mask(n_children)
    for (g in names(employment_shifts)) {
      if (employment_shifts[g] != 0) {
        rows_g <- group_rows[[g]]
        if (length(rows_g) > 0) {
          V_matrix[rows_g, working_mask] <- V_matrix[rows_g, working_mask] + employment_shifts[g]
        }
      }
    }
  }

  compute_probs_from_alpha(alpha_full, V_matrix)
}



get_demand_prob_matrix <- function(P, parent_units_df, n_children, demand_params,
                                   pu_name, policies, cpi_growth_factor, employment_shifts) {

  #----------------------------------------------------------------------------
  # Demand probabilities for parent units that run_scenario() has not
  # prepared (employment-rate diagnostics on one group's units): matches alpha
  # to the rows, builds the budgets at P, finds each group's rows, then calls
  # probs_from_base_utility().
  #
  # Params:
  #   - P (num vec): Price vector (length 4, one per market sector)
  #   - parent_units_df (df): Parent units dataframe for a single type, after
  #       apply_tax_policies()
  #   - n_children (int): Number of children (1 or 2)
  #   - demand_params (list): Demand model parameters by parent unit type
  #   - pu_name (chr): Parent unit type name (e.g. 'c1_p1')
  #   - policies (list): load_scenario_policies()
  #   - cpi_growth_factor (dbl): CPI growth factor for price scaling
  #   - employment_shifts (num vec): Shifts named by group, or NULL for none
  #
  # Returns: (matrix) n_units x n_choices probability matrix
  #----------------------------------------------------------------------------

  type_params <- demand_params[[pu_name]]
  if (is.null(type_params$alpha) && is.null(type_params$nested)) {
    stop('get_demand_prob_matrix: alpha matrix not found for ', pu_name, '. ',
         'Re-run calibration to generate alpha matrices.')
  }

  alpha_full <- match_alpha_to_parent_units(parent_units_df, type_params)
  V_matrix <- compute_base_utility_matrix(P, parent_units_df, n_children, demand_params,
                                          pu_name, policies, cpi_growth_factor,
                                          alpha_full = alpha_full)
  group_rows <- lapply(setNames(nm = names(employment_shifts)),
                       function(g) which(parent_units_df$pc_group == g))

  probs_from_base_utility(V_matrix, alpha_full, n_children, employment_shifts, group_rows)
}



build_employment_matrix <- function(parent_units_df, employment_choices, col_prefix) {

  #----------------------------------------------------------------------------
  # Builds an n_units x n_choices matrix from employment-choice columns:
  # {col_prefix}.none / .pt / .ft go to the choices of that work state.
  #
  # Params:
  #   - parent_units_df (df): Parent units dataframe for a single type
  #   - employment_choices (chr vec): Work state of each choice
  #       (catalog$employment_choice)
  #   - col_prefix (chr): Column prefix (e.g. 'agi', 'magi')
  #
  # Returns: (matrix) n_units x n_choices matrix of values
  #----------------------------------------------------------------------------

  mat <- matrix(NA_real_, nrow = nrow(parent_units_df), ncol = length(employment_choices))
  for (emp in c('none', 'pt', 'ft')) {
    mask <- employment_choices == emp
    mat[, mask] <- parent_units_df[[paste0(col_prefix, '.', emp)]]
  }
  mat
}



compute_other_paid_cost <- function(catalog, n_children, price_wedge.other_paid,
                                    other_paid_base_price, cpi_growth_factor,
                                    wedge_by_hours = NULL) {

  #----------------------------------------------------------------------------
  # Cost of Other Paid care (not a market sector: its price is the
  # calibration-year base price grown with the CPI, not an equilibrium price)
  # for the choices that use it, by child. Keeps V_sim's Other Paid costs in
  # line with V_cal's. Does not depend on market prices, so
  # prepare_policy_fixed_cache() computes it once.
  #
  # Params:
  #   - catalog (df): Choice catalog with sector/hours/type columns
  #   - n_children (int): Number of children (1 or 2)
  #   - price_wedge.other_paid (num vec): Price wedge for Other Paid care
  #   - other_paid_base_price (dbl): Base price for Other Paid sector (or NULL)
  #   - cpi_growth_factor (dbl): CPI growth factor for Other Paid price scaling
  #   - wedge_by_hours (list or NULL): pt and ft, Other Paid wedges for
  #       part-time and full-time care (--wedge-by-hours); NULL = the one
  #       wedge above at any hours
  #
  # Returns: (list) child1, child2 -- each NULL or list(cols, cost), cost an
  #   n_units x length(cols) matrix; an empty list when there is no Other
  #   Paid price
  #----------------------------------------------------------------------------

  other_paid_cost <- list()
  if (!(!is.null(other_paid_base_price) && !is.null(price_wedge.other_paid) &&
        !is.na(other_paid_base_price) && other_paid_base_price > 0)) {
    return(other_paid_cost)
  }

  # Scale base price by CPI growth from calibration year to simulation year
  other_paid_price <- other_paid_base_price * cpi_growth_factor

  # Other Paid choices: no market sector, ecec_type 'Other Paid', some hours
  for (k in seq_len(n_children)) {
    sector    <- catalog[[paste0('child', k, '_market_sector_id')]]
    ecec_type <- catalog[[paste0('child', k, '_ecec_type')]]
    hours     <- unname(HOURS_ANNUAL[catalog[[paste0('child', k, '_hours_choice')]]])
    op_cols   <- which(is.na(sector) & ecec_type == 'Other Paid' & hours > 0)
    if (length(op_cols) > 0) {
      cost <- tcrossprod(price_wedge.other_paid, hours[op_cols] * other_paid_price)
      if (!is.null(wedge_by_hours)) {
        # Each child's wedge is the one for the hours of that child's care
        hours_choice <- catalog[[paste0('child', k, '_hours_choice')]][op_cols]
        for (h in c('pt', 'ft')) {
          sel <- which(hours_choice == h)
          if (length(sel) > 0) {
            cost[, sel] <- tcrossprod(wedge_by_hours[[h]], hours[op_cols[sel]] * other_paid_price)
          }
        }
      }
      other_paid_cost[[paste0('child', k)]] <- list(cols = op_cols, cost = cost)
    }
  }
  other_paid_cost
}



compute_base_matrices <- function(parent_units_df, catalog, P, n_children,
                                   price_wedge.center_low,
                                   price_wedge.center_high,
                                   price_wedge.home,
                                   agi_matrix,
                                   magi_matrix,
                                   other_paid_cost,
                                   wedge_by_hours = NULL) {

  #----------------------------------------------------------------------------
  # Computes base matrices (agi, magi, gross_ecec_cost, per-child costs) from
  # parent unit data and prices. First step in compute_policy_components().
  # The parts that do not depend on prices come in already computed
  # (prepare_policy_fixed_cache()); the market-sector costs are computed here.
  #
  # Params:
  #   - parent_units_df (df): Parent units dataframe for a single type
  #   - catalog (df): Choice catalog with sector/hours/type columns
  #   - P (num vec): Price vector (length 4, one per market sector)
  #   - n_children (int): Number of children (1 or 2)
  #   - price_wedge.center_low (num vec): Price wedge for low-priced centers
  #   - price_wedge.center_high (num vec): Price wedge for high-priced centers
  #   - price_wedge.home (num vec): Price wedge for home-based care (can be 0)
  #   - agi_matrix (matrix): build_employment_matrix() of 'agi' for these rows
  #   - magi_matrix (matrix): Same for 'magi'
  #   - other_paid_cost (list): compute_other_paid_cost() for these rows
  #   - wedge_by_hours (list or NULL): get_hours_wedges(); pt and ft, each a
  #       list of wedge vectors center_low, center_high, home for part-time
  #       and full-time care (--wedge-by-hours). NULL = the three wedges
  #       above at any hours
  #
  # Returns: (list) agi_matrix, magi_matrix, gross_ecec_cost_matrix,
  #   child1_cost_matrix, child2_cost_matrix
  #----------------------------------------------------------------------------

  n_choices <- nrow(catalog)
  n_units <- nrow(parent_units_df)

  # Build hours lookup: hours_choice -> annual hours
  hours_annual <- HOURS_ANNUAL

  employment_choices <- catalog$employment_choice

  #--------------------------
  # Build gross_ecec_cost matrix with unit-level price heterogeneity
  # Also build per-child cost matrices: a return's child care credit counts
  # only the children it claims
  #--------------------------

  child1_cost_matrix <- matrix(0, nrow = n_units, ncol = n_choices)
  child2_cost_matrix <- matrix(0, nrow = n_units, ncol = n_choices)

  child1_sector <- catalog$child1_market_sector_id
  child1_hours <- unname(hours_annual[catalog$child1_hours_choice])

  # Price wedge vectors by sector (length n_units)
  wedge_by_sector <- list(
    `1` = rep(1, n_units),
    `2` = price_wedge.center_low,
    `3` = price_wedge.center_high,
    `4` = price_wedge.home
  )

  # Hours-specific wedges (--wedge-by-hours): each child's wedge is the one
  # for the hours of that child's care
  wedge_by_sector_hours <- NULL
  if (!is.null(wedge_by_hours)) {
    wedge_by_sector_hours <- lapply(c(pt = 'pt', ft = 'ft'), function(h) {
      list(`1` = rep(1, n_units), `2` = wedge_by_hours[[h]]$center_low,
           `3` = wedge_by_hours[[h]]$center_high, `4` = wedge_by_hours[[h]]$home)
    })
  }
  fill_hours_cost <- function(cost_matrix, sector, hours, hours_choice) {
    for (sector_id in 1:4) {
      if (P[sector_id] == 0) next
      for (h in c('pt', 'ft')) {
        cols <- which(sector == sector_id & hours > 0 & hours_choice == h)
        if (length(cols) == 0) next
        wedge <- wedge_by_sector_hours[[h]][[as.character(sector_id)]]
        cost_matrix[, cols] <- tcrossprod(wedge, hours[cols] * P[sector_id])
      }
    }
    cost_matrix
  }

  for (sector_id in 1:4) {
    if (P[sector_id] == 0) next
    cols <- which(child1_sector == sector_id & child1_hours > 0)
    if (length(cols) == 0) next
    wedge <- wedge_by_sector[[as.character(sector_id)]]
    child1_cost_matrix[, cols] <- tcrossprod(wedge, child1_hours[cols] * P[sector_id])
  }
  if (!is.null(wedge_by_hours)) {
    child1_cost_matrix <- fill_hours_cost(child1_cost_matrix, child1_sector, child1_hours,
                                          catalog$child1_hours_choice)
  }

  if (n_children == 2) {
    child2_sector <- catalog$child2_market_sector_id
    child2_hours <- unname(hours_annual[catalog$child2_hours_choice])

    for (sector_id in 1:4) {
      if (P[sector_id] == 0) next
      cols <- which(child2_sector == sector_id & child2_hours > 0)
      if (length(cols) == 0) next
      wedge <- wedge_by_sector[[as.character(sector_id)]]
      child2_cost_matrix[, cols] <- tcrossprod(wedge, child2_hours[cols] * P[sector_id])
    }
    if (!is.null(wedge_by_hours)) {
      child2_cost_matrix <- fill_hours_cost(child2_cost_matrix, child2_sector, child2_hours,
                                            catalog$child2_hours_choice)
    }
  }

  #--------------------------
  # Other Paid: non-market sector with exogenous price (scaled by CPI), in
  # columns no market sector uses
  #--------------------------

  if (!is.null(other_paid_cost$child1)) {
    child1_cost_matrix[, other_paid_cost$child1$cols] <- other_paid_cost$child1$cost
  }
  if (n_children == 2 && !is.null(other_paid_cost$child2)) {
    child2_cost_matrix[, other_paid_cost$child2$cols] <- other_paid_cost$child2$cost
  }

  gross_ecec_cost_matrix <- if (n_children == 2) {
    child1_cost_matrix + child2_cost_matrix
  } else {
    child1_cost_matrix
  }

  # -- Assertions: catch silent data bugs in base matrices ----

  # Price wedges must actually vary across households (catches vector recycling bug:
  # if ifelse() or similar returns a scalar, tcrossprod broadcasts it identically
  # to all rows, making every household pay the same price). Only asserted for
  # non-trivial unit counts: employment-targeting group solves call this on
  # small demographic subgroups (a few units in small-state/sample runs), where
  # identical price wedges are legitimate -- e.g. pseudofamily splits of one household
  if (n_units > 30) {
    for (wedge_name in c('center_low', 'center_high', 'home')) {
      w <- get(paste0('price_wedge.', wedge_name))
      if (!isTRUE(sd(w) > 0)) {
        stop('compute_base_matrices: price_wedge.', wedge_name,
             ' does not vary across households.\n',
             '  n_units=', n_units, ', n_children=', n_children,
             ', n_NA=', sum(is.na(w)),
             ', n_unique=', length(unique(w)),
             ', range=[', paste(signif(suppressWarnings(range(w, na.rm = TRUE)), 6),
                                collapse = ', '), ']')
      }
    }
  }

  # AGI must differ across employment choices (if agi.none == agi.ft for everyone,
  # employment choice columns are being built from the wrong source column)
  if (n_units > 1) {
    none_cols <- which(employment_choices == 'none')
    ft_cols <- which(employment_choices == 'ft')
    if (length(none_cols) > 0 && length(ft_cols) > 0) {
      # At least some households should have different AGI for none vs ft
      agi_diff <- agi_matrix[, ft_cols[1]] - agi_matrix[, none_cols[1]]
      stopifnot(any(agi_diff != 0))
    }
  }

  return(list(
    agi_matrix = agi_matrix,
    magi_matrix = magi_matrix,
    gross_ecec_cost_matrix = gross_ecec_cost_matrix,
    child1_cost_matrix = child1_cost_matrix,
    child2_cost_matrix = child2_cost_matrix
  ))
}



write_price_deltas <- function(baseline_result, result, year, scenario_info) {

  #----------------------------------------------------------------------------
  # Writes price deltas between baseline and counterfactual to disk.
  #
  # Params:
  #   - baseline_result (list): Baseline scenario result with $prices
  #   - result (list): Counterfactual scenario result with $prices
  #   - year (int): Simulation year
  #   - scenario_info (list): Scenario configuration with $paths$output
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  output_dir <- file.path(scenario_info$paths$output, 'models', 'equilibrium')
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

  price_delta_df <- tibble(
    sector               = c('Unpaid Center-Based', 'Low-Priced Center-Based',
                             'High-Priced Center-Based', 'Home-Based'),
    baseline_price       = baseline_result$prices,
    counterfactual_price = result$prices,
    delta                = result$prices - baseline_result$prices
  )

  fwrite(
    price_delta_df,
    file.path(output_dir, paste0('price_deltas_', year, '.csv')),
    na = 'NA'
  )
}



get_sector_hours_matrices <- function(n_children) {

  #--------------------------------------------------------------------------
  # Returns cached matrices mapping choices to sector-hours (H1, H2) for
  # demand aggregation. Caches result in .choice_cache environment.
  #
  # Params:
  #   - n_children (int): Number of children (1 or 2)
  #
  # Returns: (list) H1 (and H2 if n_children == 2), each n_choices x 4
  #--------------------------------------------------------------------------

  cache_key <- paste0('sector_hours_', n_children)

  if (exists(cache_key, envir = .choice_cache)) {
    return(get(cache_key, envir = .choice_cache))
  }

  catalog <- get_choice_catalog(n_children)
  n_choices <- nrow(catalog)

  hours_annual <- HOURS_ANNUAL

  H1 <- matrix(0, nrow = n_choices, ncol = 4)
  for (k in 1:n_choices) {
    sector <- catalog$child1_market_sector_id[k]
    if (!is.na(sector)) H1[k, sector] <- hours_annual[catalog$child1_hours_choice[k]]
  }

  if (n_children == 1) {
    result <- list(H1 = H1)
  } else {
    H2 <- matrix(0, nrow = n_choices, ncol = 4)
    for (k in 1:n_choices) {
      sector <- catalog$child2_market_sector_id[k]
      if (!is.na(sector)) H2[k, sector] <- hours_annual[catalog$child2_hours_choice[k]]
    }
    result <- list(H1 = H1, H2 = H2)
  }

  assign(cache_key, result, envir = .choice_cache)
  return(result)
}



run_scenario <- function(scenario_info, supply_params, demand_params, parent_units_list,
                         year, initial_prices, fail_on_non_convergence = TRUE,
                         n_draws_per_record = 100, year_seed = NULL,
                         macro_projections = NULL,
                         target_employment_rates = NULL,
                         baseline_employment_shifts = NULL,
                         credit_params,
                         solved_prices = NULL,
                         expected_only = FALSE,
                         demand_only = FALSE) {

  #----------------------------------------------------------------------------
  # Runs a single scenario (baseline or counterfactual) for one year. Loads
  # policies, solves equilibrium, expands with Gumbel shocks, collapses to
  # discrete choices, and writes outputs.
  #
  # Params:
  #   - scenario_info (list): Scenario configuration (id, paths, policies, etc.)
  #   - supply_params (list): Supply model parameters (L_req, w, L, e, delta_0)
  #   - demand_params (list): Demand model parameters by parent unit type
  #   - parent_units_list (list): Named list of parent unit dataframes by type
  #   - year (int): Simulation year
  #   - initial_prices (num vec): Initial price guess (length 4, or NULL)
  #   - fail_on_non_convergence (logical): Stop on non-convergence if TRUE
  #   - n_draws_per_record (int): Number of Gumbel draws per household
  #   - year_seed (int): Random seed for reproducibility (or NULL)
  #   - macro_projections (df): Macro projection data for growth factors
  #   - target_employment_rates (num vec): Target rates by group (or NULL)
  #   - baseline_employment_shifts (num vec): Fixed shifts for policy runs
  #   - credit_params (list): Year's credit law (load_tax_shells())
  #   - solved_prices (num vec): Equilibrium prices already known, used instead
  #       of solving (scenario with the baseline's policies), or NULL
  #   - expected_only (logical): Skip the choice draws; keep one row per
  #       household with expected budget items and the choice probabilities
  #       (collapse_to_expected_choices(), 3e)
  #   - demand_only (logical): Only evaluate demand at solved_prices, with the
  #       employment shifts that apply there, and return it with the labor it
  #       needs (compute_reference_labor()). Nothing is solved, drawn or
  #       written
  #
  # Returns: (list) prices, parent_units, Qd, w, L, actual_delta, target_delta,
  #   converged, max_abs_delta_gap_paid, value, optim_result,
  #   employment_shifts, target_employment_rates, supply_subsidy; with
  #   expected_only, also choice_probs and expected_only = TRUE; with
  #   demand_only, only prices, Qd, L and employment_shifts
  #----------------------------------------------------------------------------


  #============================================================================
  # Local helper functions (called multiple times or used as callbacks)
  #============================================================================



  emp_prob_with_shift <- function(emp0, delta) {

    #--------------------------------------------------------------------------
    # Computes shifted employment probability using logistic transformation.
    # Maps baseline probability emp0 through exp(delta) scaling in odds space.
    #
    # Params:
    #   - emp0 (num vec): Baseline employment probabilities (clamped to (0,1))
    #   - delta (dbl): Shift parameter in log-odds space
    #
    # Returns: (num vec) Shifted employment probabilities
    #--------------------------------------------------------------------------

    emp0 <- pmin(pmax(emp0, 1e-12), 1 - 1e-12)
    t <- exp(delta)
    (t * emp0) / ((1 - emp0) + t * emp0)
  }



  compute_base_utility_list <- function(P_prices) {

    #--------------------------------------------------------------------------
    # Computes base choice utility (before employment shifts) at P_prices for
    # every non-empty parent unit type, so solving employment shifts and
    # computing demand at the same prices share one budget evaluation.
    #
    # Params:
    #   - P_prices (num vec): Price vector (length 4)
    #
    # Returns: (list) Utility matrices by type name; types with no rows absent
    #--------------------------------------------------------------------------

    V_base_list <- list()
    for (i_v in seq_along(PARENT_UNIT_NAMES)) {
      pu_name_v <- PARENT_UNIT_NAMES[i_v]
      pu_df_v <- parent_units_list[[pu_name_v]]
      if (is.null(pu_df_v) || nrow(pu_df_v) == 0) next
      V_base_list[[pu_name_v]] <- compute_base_utility_matrix(
        P                 = P_prices,
        parent_units_df   = pu_df_v,
        n_children        = PARENT_UNIT_N_CHILDREN[i_v],
        demand_params     = demand_params,
        pu_name           = pu_name_v,
        policies          = policies,
        cpi_growth_factor = supply_params$cpi_factor,
        policy_fixed      = policy_fixed_list[[pu_name_v]],
        alpha_full        = alpha_full_list[[pu_name_v]]
      )
    }
    V_base_list
  }



  compute_emp0_by_type <- function(V_base_list) {

    #--------------------------------------------------------------------------
    # Each row's probability of working with no employment shift, by parent
    # unit type, from base utilities.
    #
    # Params:
    #   - V_base_list (list): compute_base_utility_list() at the prices solved for
    #
    # Returns: (list) num vec over rows by type name; types with no rows or no
    #   pc_group absent
    #--------------------------------------------------------------------------

    emp0_by_type <- list()
    for (i_emp in seq_along(PARENT_UNIT_NAMES)) {
      pu_name_emp <- PARENT_UNIT_NAMES[i_emp]
      n_children_emp <- PARENT_UNIT_N_CHILDREN[i_emp]
      pu_df_emp <- parent_units_list[[pu_name_emp]]

      if (is.null(pu_df_emp) || nrow(pu_df_emp) == 0) next
      if (!('pc_group' %in% names(pu_df_emp))) next

      p0_matrix <- probs_from_base_utility(V_base_list[[pu_name_emp]], alpha_full_list[[pu_name_emp]],
                                           n_children_emp)

      working_mask_emp <- get_working_choice_mask(n_children_emp)
      emp0_by_type[[pu_name_emp]] <- rowSums(p0_matrix[, working_mask_emp, drop = FALSE])
    }
    emp0_by_type
  }



  build_emp0_cache <- function(emp0_by_type) {

    #--------------------------------------------------------------------------
    # Builds cache of baseline employment probabilities by demographic group.
    # Iterates over all parent unit types and aggregates emp0 and weights.
    #
    # Params:
    #   - emp0_by_type (list): compute_emp0_by_type(), or the same vectors
    #       from the solver workers
    #
    # Returns: (list) Named list by group, each with emp0 and weight vectors
    #--------------------------------------------------------------------------

    emp0_cache <- lapply(EMPLOYMENT_TARGETING_GROUPS, function(.) list(emp0 = numeric(0), weight = numeric(0)))
    names(emp0_cache) <- EMPLOYMENT_TARGETING_GROUPS

    for (i_emp in seq_along(PARENT_UNIT_NAMES)) {
      pu_name_emp <- PARENT_UNIT_NAMES[i_emp]
      pu_df_emp <- parent_units_list[[pu_name_emp]]

      if (is.null(pu_df_emp) || nrow(pu_df_emp) == 0) next
      if (!('pc_group' %in% names(pu_df_emp))) next

      emp0_vec <- emp0_by_type[[pu_name_emp]]
      stopifnot(length(emp0_vec) == nrow(pu_df_emp))

      weights_emp <- if ('per_weight_pc' %in% names(pu_df_emp)) {
        replace_na(pu_df_emp$per_weight_pc, 0)
      } else {
        if_else(pu_df_emp$primary_caregiver == 1, replace_na(pu_df_emp$per_weight1, 0), replace_na(pu_df_emp$per_weight2, 0))
      }

      for (g in EMPLOYMENT_TARGETING_GROUPS) {
        idx <- group_rows_list[[pu_name_emp]][[g]]
        if (length(idx) == 0) next
        emp0_cache[[g]]$emp0 <- c(emp0_cache[[g]]$emp0, emp0_vec[idx])
        emp0_cache[[g]]$weight <- c(emp0_cache[[g]]$weight, weights_emp[idx])
      }
    }
    emp0_cache
  }



  solve_employment_shifts <- function(emp0_by_type) {

    #--------------------------------------------------------------------------
    # Solves employment shifts for all demographic groups from each row's
    # probability of working with no shift. Builds emp0 cache then solves each
    # group independently via uniroot.
    #
    # Params:
    #   - emp0_by_type (list): compute_emp0_by_type() at the prices solved
    #       for, or the same vectors from the solver workers
    #
    # Returns: (num vec) Named vector of employment shifts by group
    #--------------------------------------------------------------------------

    shifts <- setNames(rep(0, length(EMPLOYMENT_TARGETING_GROUPS)), EMPLOYMENT_TARGETING_GROUPS)
    emp0_cache <- build_emp0_cache(emp0_by_type)
    for (g in EMPLOYMENT_TARGETING_GROUPS) {
      if (is.na(target_employment_rates[g]) || target_employment_rates[g] <= 0) next
      shifts[g] <- solve_group_employment_shift(
        group = g,
        target_rate = target_employment_rates[g],
        emp0_cache = emp0_cache,
        tol = 1e-5
      )
    }
    shifts
  }



  solve_group_employment_shift <- function(group, target_rate, emp0_cache,
                                           bounds = c(-10, 10), tol = 1e-5) {

    #--------------------------------------------------------------------------
    # Solves for employment shift delta_g such that E_g(delta_g) = target_g
    # using uniroot. Returns 0 if group is empty or root not found.
    #
    # Params:
    #   - group (chr): Demographic group identifier
    #   - target_rate (dbl): Target employment rate for this group
    #   - emp0_cache (list): Precomputed baseline emp0/weight by group
    #   - bounds (num vec): Initial search bounds for uniroot (length 2)
    #   - tol (dbl): Tolerance for uniroot convergence
    #
    # Returns: (dbl) Employment shift delta (0 if unsolvable)
    #--------------------------------------------------------------------------

    # If group empty (or zero weight), do nothing.
    group_cache <- emp0_cache[[group]]
    if (is.null(group_cache) ||
        length(group_cache$emp0) == 0 ||
        sum(group_cache$weight, na.rm = TRUE) <= 0) {
      return(0)
    }

    emp0 <- group_cache$emp0
    w <- group_cache$weight
    sum_w <- sum(w)

    objective <- function(delta) {

      #------------------------------------------------------------------------
      # Objective for uniroot: E_g(delta) - target = 0. Computes weighted
      # employment rate at shifted delta minus target rate.
      #
      # Params:
      #   - delta (dbl): Employment shift in log-odds space
      #
      # Returns: (dbl) Difference between shifted employment rate and target
      #------------------------------------------------------------------------

      emp <- emp_prob_with_shift(emp0, delta)
      (sum(emp * w) / sum_w) - target_rate
    }

    # Check if bounds bracket the root
    f_lower <- objective(bounds[1])
    f_upper <- objective(bounds[2])

    if (!is.finite(f_lower) || !is.finite(f_upper)) {
      warning(sprintf('solve_group_employment_shift: non-finite values at bounds for group %s', group))
      return(0)
    }

    if (f_lower * f_upper > 0) {
      # Root not bracketed - try expanding bounds
      expanded_bounds <- c(-20, 20)
      f_lower <- objective(expanded_bounds[1])
      f_upper <- objective(expanded_bounds[2])

      if (f_lower * f_upper > 0) {
        warning(sprintf(
          'solve_group_employment_shift: root not bracketed for group %s (f_lower=%.4f, f_upper=%.4f)',
          group, f_lower, f_upper
        ))
        return(0)
      }
      bounds <- expanded_bounds
    }

    # Solve using uniroot
    result <- tryCatch(
      uniroot(objective, interval = bounds, f.lower = f_lower, f.upper = f_upper, tol = tol),
      error = function(e) {
        warning(sprintf('solve_group_employment_shift: uniroot failed for group %s: %s', group, e$message))
        list(root = 0)
      }
    )

    result$root
  }



  get_total_demand <- function(P, pu_name, n_children, employment_shifts, V_base_matrix = NULL) {

    #--------------------------------------------------------------------------
    # Aggregates demand by market sector using Qd = colSums(W * (p %*% H)).
    # Returns total demand hours for the 4 market sectors. Uses the type's
    # rows, matched alpha, fixed budget parts and group rows prepared once by
    # run_scenario().
    #
    # Params:
    #   - P (num vec): Price vector (length 4)
    #   - pu_name (chr): Parent unit type name (e.g. 'c1_p1')
    #   - n_children (int): Number of children (1 or 2)
    #   - employment_shifts (num vec): Shifts named by group, or NULL for none
    #   - V_base_matrix (dbl matrix): compute_base_utility_matrix() at P for
    #       this type, when the baseline employment-shift solve already
    #       computed it; NULL to compute it here
    #
    # Returns: (num vec) Demand hours by sector (length 4)
    #--------------------------------------------------------------------------

    parent_units_df <- parent_units_list[[pu_name]]

    # Get precomputed sector-hours matrices
    sector_hours <- get_sector_hours_matrices(n_children)

    if (is.null(V_base_matrix)) {
      V_base_matrix <- compute_base_utility_matrix(P, parent_units_df, n_children, demand_params,
                                                   pu_name, policies, supply_params$cpi_factor,
                                                   policy_fixed = policy_fixed_list[[pu_name]],
                                                   alpha_full = alpha_full_list[[pu_name]])
    }
    p_matrix <- probs_from_base_utility(V_base_matrix, alpha_full_list[[pu_name]], n_children,
                                        employment_shifts, group_rows_list[[pu_name]])

    # Child 1: probability * hours, weighted by child_weight.1, summed by sector
    W1 <- parent_units_df[['child_weight.1']]
    if (any(!is.finite(W1))) {
      stop('get_total_demand: non-finite child_weight.1 encountered (', pu_name, ').')
    }
    Qd <- colSums(W1 * (p_matrix %*% sector_hours$H1))

    # Child 2 (if applicable)
    if (n_children == 2) {
      W2 <- parent_units_df[['child_weight.2']]
      if (any(!is.finite(W2))) {
        stop('get_total_demand: non-finite child_weight.2 encountered (', pu_name, ').')
      }
      Qd <- Qd + colSums(W2 * (p_matrix %*% sector_hours$H2))
    }

    return(Qd)
  }



  compute_total_demand <- function(P, check = FALSE, set_stage = function(stage) NULL) {

    #--------------------------------------------------------------------------
    # Quantity demanded by market sector at prices P, summed over parent unit
    # types, with the employment shifts that apply there: solved at P when
    # targeting (baseline), the baseline's when given (policy runs), none
    # otherwise. Base utility at P is built once and shared by the shift solve
    # and the demand.
    #
    # With solver workers (solver_parallel is set) the per-row work runs on
    # them, on the same functions; the shifts are solved and the rows' sector
    # hours are summed here, in the original row order.
    #
    # Params:
    #   - P (num vec): Price vector (length 4)
    #   - check (logical): Stop on non-finite or negative demand of a type
    #   - set_stage (fn): Called with a label before each step (error messages)
    #
    # Returns: (list) Qd (num vec, length 4), employment_shifts (named num
    #   vec, or NULL without targeting)
    #--------------------------------------------------------------------------

    employment_shifts <- NULL
    V_base_list <- NULL
    demand_parts <- NULL
    solve_shifts <- !is.null(target_employment_rates) && is.null(baseline_employment_shifts)
    if (!is.null(target_employment_rates) && !is.null(baseline_employment_shifts)) {
      employment_shifts <- baseline_employment_shifts
    }

    if (is.null(solver_parallel)) {
      if (solve_shifts) {
        set_stage('employment_targeting')
        V_base_list <- compute_base_utility_list(P)
        employment_shifts <- solve_employment_shifts(compute_emp0_by_type(V_base_list))
      }
    } else {
      if (solve_shifts) {
        set_stage('employment_targeting')
        emp0_by_type <- solver_parallel_eval(solver_parallel$cl, solver_parallel$rows, solver_parallel$n_rows,
                                             P, phase = 'emp0')
        employment_shifts <- solve_employment_shifts(emp0_by_type)
      }
      set_stage('demand:workers')
      demand_parts <- solver_parallel_eval(solver_parallel$cl, solver_parallel$rows, solver_parallel$n_rows,
                                           P, phase = 'demand', employment_shifts = employment_shifts,
                                           reuse_V = solve_shifts)
    }

    Qd <- rep(0, 4)
    for (i in seq_along(PARENT_UNIT_NAMES)) {
      pu_name <- PARENT_UNIT_NAMES[i]
      n_children <- PARENT_UNIT_N_CHILDREN[i]
      if (nrow(parent_units_list[[pu_name]]) > 0) {
        set_stage(paste0('demand:', pu_name))
        if (is.null(demand_parts)) {
          Qd_i <- get_total_demand(P, pu_name, n_children, employment_shifts, V_base_list[[pu_name]])
        } else {
          # The sums get_total_demand() takes, over the rows the workers returned
          part <- demand_parts[[pu_name]]
          Qd_i <- colSums(part$child1)
          if (n_children == 2) Qd_i <- Qd_i + colSums(part$child2)
        }
        if (check && (any(!is.finite(Qd_i)) || any(Qd_i < 0))) {
          stop('Non-finite or negative Qd returned by get_total_demand().')
        }
        Qd <- Qd + Qd_i
      }
    }

    list(Qd = Qd, employment_shifts = employment_shifts)
  }



  equilibrium_objective <- function(P3, year = NA_integer_, supply_params, parent_units_list,
                                    policy_supply = identity,
                                    target_employment_rates = NULL,
                                    baseline_employment_shifts = NULL) {

    #--------------------------------------------------------------------------
    # Objective for L-BFGS-B equilibrium solver: sum of squared supply-demand
    # delta gaps on the 3 paid sectors. Solves employment shifts at each
    # evaluation (baseline) or uses fixed shifts (policy).
    #
    # Params:
    #   - P3 (num vec): Prices for 3 paid sectors (P[2:4])
    #   - year (int): Simulation year (for error messages)
    #   - supply_params (list): Supply model parameters
    #   - parent_units_list (list): Named list of parent unit dataframes
    #   - policy_supply (fn): Supply policy function
    #   - target_employment_rates (num vec): Target rates by group (or NULL)
    #   - baseline_employment_shifts (num vec): Fixed shifts for policy runs
    #
    # Returns: (dbl) Sum of squared delta gaps (scalar objective value)
    #--------------------------------------------------------------------------

    # Reconstruct full price vector (P[1] = 0 for unpaid sector)
    P <- c(0, P3)

    stage <- 'start'

    tryCatch({
      # Quantity demanded at P, with employment shifts if targeting is
      # enabled: baseline solves for shifts at the current prices P, while
      # policy runs hold baseline_employment_shifts fixed
      demand <- compute_total_demand(P, check = TRUE, set_stage = function(s) stage <<- s)
      Qd <- demand$Qd

      stage <- 'aggregate:Qd'
      if (any(!is.finite(Qd)) || any(Qd < 0)) {
        stop('Aggregated Qd is non-finite or negative.')
      }

      # Compute supply-side residual revenues (applies supply policy internally)
      stage <- 'supply:residuals'
      supply_result <- compute_supply_residuals(P, Qd, supply_params, policy_supply)
      delta_gap_paid <- supply_result$delta_gap[2:4]

      if (any(!is.finite(delta_gap_paid))) {
        stop('Supply residuals produced non-finite delta_gap.')
      }

      stage <- 'objective:sum_squares'
      value <- sum(delta_gap_paid^2)
      if (!is.finite(value)) {
        stop('Objective value is non-finite (sum of squared delta gaps).')
      }

      value
    }, error = function(e) {
      stop(
        paste0(
          'equilibrium_objective failed (year=', year,
          ', P=[', paste(signif(P, 8), collapse = ', '), ']',
          ', stage=', stage, '): ',
          conditionMessage(e)
        ),
        call. = FALSE
      )
    })
  }


  equilibrium_gaps <- function(P3) {

    #--------------------------------------------------------------------------
    # The three paid sectors' delta gaps at prices P3, for the Newton price
    # solver (--price-solver newton): the quantities whose squares
    # equilibrium_objective() sums, from the same demand and supply functions.
    #
    # Params:
    #   - P3 (num vec): Prices for 3 paid sectors (P[2:4])
    #
    # Returns: (num vec) delta gaps of the 3 paid sectors ($/hour)
    #--------------------------------------------------------------------------

    P <- c(0, P3)
    demand <- compute_total_demand(P, check = TRUE)
    compute_supply_residuals(P, demand$Qd, supply_params, do_supply_policy)$delta_gap[2:4]
  }


  #============================================================================
  # Main body of run_scenario()
  #============================================================================

  # Load policy functions (isolated environments to avoid global namespace pollution)
  policies         <- load_scenario_policies(scenario_info, credit_params)
  supply_policy    <- load_supply_policy(scenario_info$equilibrium$policy_supply)
  do_supply_policy <- supply_policy$do_supply_policy
  supply_subsidy   <- supply_policy$supply_subsidy

  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    n_children_eff <- PARENT_UNIT_N_CHILDREN[i]
    pu_df <- parent_units_list[[pu_name]]
    if (is.null(pu_df)) {
      stop(
        'simulate_single_year: parent_units_list is missing "', pu_name, '". ',
        'This likely indicates an upstream data build issue.'
      )
    }
    parent_units_list[[pu_name]] <- apply_tax_policies(
      pu_df,
      policies   = policies,
      n_children = n_children_eff,
      year       = year
    )
  }

  # Precompute everything that does not depend on market prices before L-BFGS-B
  # runs (matched alphas, price-independent tax/income matrices, and group row
  # indices). Parent-unit row order stays fixed through the solve, so reusing
  # these avoids repeating the same setup on every optimizer evaluation.
  alpha_full_list <- list()
  policy_fixed_list <- list()
  group_rows_list <- list()
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    pu_df <- parent_units_list[[pu_name]]
    if (nrow(pu_df) == 0) next

    type_params <- demand_params[[pu_name]]
    if (is.null(type_params$alpha) && is.null(type_params$nested)) {
      stop('run_scenario: alpha matrix not found for ', pu_name, '. ',
           'Re-run calibration to generate alpha matrices.')
    }
    alpha_full_list[[pu_name]] <- match_alpha_to_parent_units(pu_df, type_params)
    policy_fixed_list[[pu_name]] <- prepare_policy_fixed_cache(
      parent_units_df   = pu_df,
      n_children        = PARENT_UNIT_N_CHILDREN[i],
      demand_params     = demand_params,
      policies          = policies,
      cpi_growth_factor = supply_params$cpi_factor
    )
    if ('pc_group' %in% names(pu_df)) {
      group_rows_list[[pu_name]] <- setNames(
        lapply(EMPLOYMENT_TARGETING_GROUPS, function(g) which(pu_df$pc_group == g)),
        EMPLOYMENT_TARGETING_GROUPS
      )
    }
  }

  # Solver workers (more than one CPU): each gets a share of every type's
  # rows and builds its own fixed budget parts; NULL = evaluate demand here
  solver_parallel <- NULL
  solver_cl <- if (is.null(solved_prices) && length(alpha_full_list) > 0) get_solver_cluster()
  if (!is.null(solver_cl)) {
    solver_parallel <- list(
      cl     = solver_cl,
      rows   = solver_parallel_setup(
        cl                 = solver_cl,
        parent_units_list  = parent_units_list,
        alpha_full_list    = alpha_full_list,
        n_children_by_type = setNames(as.list(PARENT_UNIT_N_CHILDREN), PARENT_UNIT_NAMES),
        demand_params      = demand_params,
        policies           = policies,
        cpi_growth_factor  = supply_params$cpi_factor
      ),
      n_rows = lapply(parent_units_list[names(alpha_full_list)], nrow)
    )
  }

  # Demand at given prices only (reference labor quantity): the demand the
  # price solver evaluates, and the labor it needs as compute_supply_residuals()
  # counts it
  if (demand_only) {
    if (is.null(solved_prices)) stop('run_scenario: demand_only needs solved_prices.')
    demand <- compute_total_demand(solved_prices, check = TRUE)
    return(list(
      prices            = solved_prices,
      Qd                = demand$Qd,
      L                 = colSums(supply_params$L_req * demand$Qd),
      employment_shifts = demand$employment_shifts
    ))
  }

  # Apply wage floor config
  if (isTRUE(scenario_info$wage_floor_config$enabled)) {
    supply_params$wage_floor <- scenario_info$wage_floor_config$floor
  }

  # Apply employer subsidy config
  if (isTRUE(scenario_info$employer_subsidy_config$enabled)) {
    config <- scenario_info$employer_subsidy_config
    if (config$type == 'percentage') {
      # Percentage-based: subsidy is a fraction of equilibrium wages
      supply_params$employer_subsidy_pct <- config$rate
      supply_params$employer_subsidy_sectors <- config$covered_sectors
    } else {
      # Dollar-based: convert from base-year to current-year dollars
      subsidy_base_year <- config$base_year %||% 2019
      if (is.null(macro_projections) && subsidy_base_year != 2019) {
        stop(paste0(
          'Employer subsidy scaling requires macro_projections when base_year != 2019. ',
          'Got base_year=', subsidy_base_year, ' for scenario ', scenario_info$id, '.'
        ))
      }
      subsidy_growth_factor <- if (is.null(macro_projections)) {
        supply_params$nominal_wage_factor
      } else {
        get_hourly_wage_growth_factor(macro_projections, subsidy_base_year, year)
      }
      supply_params$employer_subsidy <- config$subsidy * subsidy_growth_factor
      supply_params$employer_subsidy_sectors <- config$covered_sectors
    }
  }

  # Write scenario supply parameters to YAML file for initial state
  {
    supply_dir <- file.path(scenario_info$paths$output, 'supply')
    dir.create(supply_dir, recursive = T, showWarnings = F)

    {
      sectors <- c('unpaid_center_based', 'low_price_center_based',
                   'high_price_center_based', 'home_based')

      labor_requirements <- list()
      per_unit_residual <- list()
      for (i_sp in seq_along(sectors)) {
        labor_requirements[[sectors[i_sp]]] <- list(
          no_ba = supply_params$L_req[i_sp, 1],
          ba    = supply_params$L_req[i_sp, 2]
        )
        per_unit_residual[[sectors[i_sp]]] <- supply_params$delta_0[i_sp]
      }

      yaml_data <- list(
        labor_requirements = labor_requirements,
        wages = list(no_ba = supply_params$w[1], ba = supply_params$w[2]),
        labor_supply = list(no_ba = supply_params$L[1], ba = supply_params$L[2]),
        elasticities = list(no_ba = supply_params$e[1], ba = supply_params$e[2]),
        per_unit_residual = per_unit_residual
      )
    }

    yaml_data$year <- year
    if (!is.null(supply_params$M)) yaml_data$labor_cost_multipliers <- setNames(lapply(seq_along(sectors), function(i) list(no_ba = supply_params$M[i, 1], ba = supply_params$M[i, 2])), sectors)

    supply_dir %>%
      file.path(paste0('supply_', year, '.yaml')) %>%
      write_yaml(yaml_data, ., precision = 15)
  }

  # Solve for equilibrium prices using optimization
  {
    # Default initial prices if not provided (from constants.R)
    eq_initial_prices <- initial_prices
    if (is.null(eq_initial_prices)) {
      eq_initial_prices <- INITIAL_PRICES
    }
    solver_method <- 'L-BFGS-B'

    # Optimize only over P[2:4] (3 paid sectors)
    # P[1] (Unpaid Center-Based) is structurally fixed at 0
    if (!is.null(solved_prices)) {
      cat('  Same policies as baseline: baseline prices used, no solve\n')
      optim_result <- list(par = solved_prices[2:4], value = NA_real_, convergence = 0,
                           counts = c('function' = 0L, 'gradient' = 0L),
                           message = 'Not solved: same policies as baseline, baseline prices used')
    } else {
      solve_start <- Sys.time()
      optim_result <- NULL

      # Optional Newton solver on the three gaps (--price-solver newton). If
      # it does not reach its tolerance, L-BFGS-B solves from its best prices
      if (identical(get_price_solver(), 'newton')) {
        newton_result <- solve_prices_newton(
          gap_fn = equilibrium_gaps,
          start  = eq_initial_prices[2:4],
          lower  = rep(PRICE_LOWER_BOUND, 3),
          upper  = rep(PRICE_UPPER_BOUND, 3)
        )
        if (newton_result$convergence == 0) {
          optim_result <- newton_result[c('par', 'value', 'convergence', 'counts', 'message')]
          solver_method <- 'Newton-Broyden'
        } else {
          cat('  Newton price solver stopped after ', newton_result$counts[['function']], ' evaluations (',
              newton_result$message, '; largest gap $', signif(max(abs(newton_result$gap)), 3),
              '/hour): solving with L-BFGS-B from its prices\n', sep = '')
          eq_initial_prices <- c(0, newton_result$par)
        }
      }

      if (is.null(optim_result)) optim_result <- optim(
        par               = eq_initial_prices[2:4],
        fn                = equilibrium_objective,
        method            = 'L-BFGS-B',
        lower             = rep(PRICE_LOWER_BOUND, 3),
        upper             = rep(PRICE_UPPER_BOUND, 3),
        control           = list(factr = OPTIMIZER_TOLERANCE),
        year              = year,
        supply_params     = supply_params,
        parent_units_list = parent_units_list,
        policy_supply     = do_supply_policy,
        target_employment_rates = target_employment_rates,
        baseline_employment_shifts = baseline_employment_shifts
      )
      cat(sprintf('  Equilibrium solve: %.1f s (%d objective and %d gradient evaluations)\n',
                  as.numeric(difftime(Sys.time(), solve_start, units = 'secs')),
                  optim_result$counts[['function']], optim_result$counts[['gradient']]))
    }

    # Check both optimizer convergence AND residual gap quality
    converged_optimizer <- optim_result$convergence == 0
    residual_acceptable <- FALSE
    max_abs_delta_gap_paid <- NA_real_

    # Also check if objective is near-zero (can happen if we start at the solution)
    # L-BFGS-B may return non-zero codes (e.g., 52 = ABNORMAL_TERMINATION_IN_LNSRCH)
    # when starting at the solution because line search can't find an improving direction
    OBJECTIVE_NEAR_ZERO_THRESHOLD <- 1e-10
    objective_near_zero <- is.finite(optim_result$value) && optim_result$value < OBJECTIVE_NEAR_ZERO_THRESHOLD

    # Compute residual gap quality at the candidate solution.
    # We use the per-hour gap in the equilibrium condition, which is directly
    # interpretable in $/hour.
    # Check residuals if optimizer converged OR if objective is near-zero
    P_candidate <- NULL
    Qd_candidate <- NULL
    supply_candidate <- NULL

    # Track employment shifts for return value
    final_employment_shifts <- NULL

    # Per-type budget and log-probability matrices at equilibrium prices,
    # filled when a solution is found and read by the discrete-choice collapse
    final_choice_matrices <- list()

    if (converged_optimizer || objective_near_zero) {
      # Prepend 0 for unpaid sector
      P_candidate <- c(0, optim_result$par)

      # Demand at candidate prices, with the employment shifts at those
      # prices if targeting is enabled (this must match what the optimizer
      # was doing)
      demand_candidate <- compute_total_demand(P_candidate)
      final_employment_shifts <- demand_candidate$employment_shifts
      Qd_candidate <- demand_candidate$Qd
      rm(demand_candidate)

      # The workers' rows are not needed past the solve
      if (!is.null(solver_parallel)) solver_parallel_release(solver_parallel$cl)

      # Compute supply-side residual gaps at candidate solution
      supply_candidate <- compute_supply_residuals(P_candidate, Qd_candidate, supply_params, do_supply_policy)
      delta_gap_paid <- supply_candidate$delta_gap[2:4]
      max_abs_delta_gap_paid <- max(abs(delta_gap_paid))

      residual_acceptable <- is.finite(max_abs_delta_gap_paid) &&
                             max_abs_delta_gap_paid <= EQUILIBRIUM_MAX_ABS_DELTA_GAP
    }

    # True convergence requires residual_acceptable AND either:
    #   - optimizer converged (code 0), OR
    #   - objective is near-zero (started at solution)
    solution_found <- (converged_optimizer || objective_near_zero) && residual_acceptable

    if (solution_found) {

      # Equilibrium successfully solved (details in solver diagnostics file)

      P_eq <- P_candidate
      Qd_final <- Qd_candidate
      supply_final <- supply_candidate

      # Compute equilibrium budgets and choice log-probabilities once per unique
      # household and keep them on the side as n_units x n_choices matrices.
      # Keeping 1x matrices instead of bolting up to 675 wide choice columns
      # onto every Gumbel draw keeps memory small; the collapse step looks up
      # each draw's chosen column by (household_row, choice).
      for (i in seq_along(PARENT_UNIT_NAMES)) {
        pu_name <- PARENT_UNIT_NAMES[i]
        n_children <- PARENT_UNIT_N_CHILDREN[i]
        if (nrow(parent_units_list[[pu_name]]) > 0) {

          # Compute demand using alpha-based structural model
          {
            pc <- compute_policy_components(parent_units_list[[pu_name]], P_eq, n_children, demand_params,
                                             policies, supply_params$cpi_factor,
                                             fixed = policy_fixed_list[[pu_name]])

            type_params <- demand_params[[pu_name]]

            if (is.null(type_params$beta)) {
              stop(paste0(
                'Missing demand parameters for type ', pu_name, '. ',
                'Required: beta and rho'
              ))
            }

            # V = beta * u(NI) in real calibration-year dollars (incl. the
            # nested logit's budget term for 3+ child families)
            V_utility <- compute_base_utility_matrix(P_eq, parent_units_list[[pu_name]], n_children,
                                                     demand_params, pu_name, policies,
                                                     supply_params$cpi_factor,
                                                     alpha_full = alpha_full_list[[pu_name]], pc = pc)
            nested <- is_nested_demand(alpha_full_list[[pu_name]])

            # Probabilities with employment shifts, alpha matched to these rows
            # once after apply_tax_policies(). Nested logit: keep U, shifted
            # employment preferences and inclusive values for the draws
            parts <- probs_from_base_utility(V_utility, alpha_full_list[[pu_name]], n_children,
                                             final_employment_shifts, group_rows_list[[pu_name]],
                                             return_parts = nested)
            p_matrix <- if (nested) parts$p else parts

            # -- Assertions: probability validity ----
            # Rows must sum to 1 (catches bugs in softmax normalization or
            # alpha matrix misalignment where wrong rows get matched)
            stopifnot(all(abs(rowSums(p_matrix) - 1.0) < 1e-10))

            # Probabilities should vary across households (if all rows identical,
            # alpha matching may have assigned the same alpha to everyone)
            if (nrow(p_matrix) > 1) {
              stopifnot(sd(p_matrix[, 1]) > 0)
            }

            # For discrete choice simulation with Gumbel shocks:
            # argmax(V + epsilon) has same distribution as drawing from p
            # when V = log(p) (up to an additive constant). The nested logit
            # draws from its own utilities instead (draw_nested_choices())
            V_log_matrix <- if (nested) NULL else log(pmax(p_matrix, LOG_PROB_FLOOR))

            # Keep only the budget matrices the collapse reads, in the list
            # layout extract_matrix_at_choices() expects, plus log probabilities
            final_choice_matrices[[pu_name]] <- list(
              pc = list(
                base = list(
                  agi_matrix             = pc$base$agi_matrix,
                  gross_ecec_cost_matrix = pc$base$gross_ecec_cost_matrix
                ),
                taxes_matrix      = pc$taxes_matrix,
                subsidy_matrix    = pc$subsidy_matrix,
                # By child, for the budget totals on children's weights
                subsidy_child1_matrix = pc$subsidy_child1_matrix,
                subsidy_child2_matrix = pc$subsidy_child2_matrix,
                cdctc_matrix      = pc$cdctc_matrix,
                ctc_matrix        = pc$ctc_matrix,
                transfer_matrix   = pc$transfer_matrix,
                net_income_matrix = pc$net_income_matrix,
                Y_matrix          = pc$Y_matrix,
                C_matrix          = pc$C_matrix
              ),
              V_log = V_log_matrix,
              nested = if (nested) {
                af <- alpha_full_list[[pu_name]]
                list(U = parts$U, a_emp = parts$a_emp, I = parts$I, lambda = af$lambda,
                     m = af$m, fixed_emp = af$fixed_emp, family_id = af$family_id)
              } else NULL
            )

            # Expected-only mode collapses on the probabilities themselves
            if (expected_only) final_choice_matrices[[pu_name]]$p <- p_matrix

            rm(pc, V_utility, p_matrix, V_log_matrix, parts)
          }
        }
      }

    } else if ((converged_optimizer || objective_near_zero) && !residual_acceptable) {
      # Optimizer converged but equilibrium not satisfied
      cat('  WARNING: Equilibrium not satisfied (see solver diagnostics)\n')

      P_eq         <- NULL
      Qd_final     <- NULL
      for (pu_name in PARENT_UNIT_NAMES) {
        parent_units_list[[pu_name]] <- NULL
      }
      supply_final <- list(w = NULL, L = NULL, actual_delta = NULL, target_delta = NULL)

    } else {
      # Optimizer failed to converge
      cat('  WARNING: Optimization failed (code:', optim_result$convergence, ')\n')

      P_eq         <- NULL
      Qd_final     <- NULL
      for (pu_name in PARENT_UNIT_NAMES) {
        parent_units_list[[pu_name]] <- NULL
      }
      supply_final <- list(w = NULL, L = NULL, actual_delta = NULL, target_delta = NULL)
    }

    # Count this equilibrium for the run's metadata file (completion record)
    note_equilibrium_solve(
      scenario_id = scenario_info$id,
      year        = year,
      converged   = solution_found,
      solved      = is.null(solved_prices),
      fallback    = is.null(solved_prices) && identical(get_price_solver(), 'newton') &&
        identical(solver_method, 'L-BFGS-B')
    )

    # Matched alpha and the fixed budget parts are not needed past this point:
    # the solver closures and the equilibrium block above were their last readers
    rm(alpha_full_list, policy_fixed_list)

    result_list <- list(
      prices       = P_eq,
      parent_units = parent_units_list,
      Qd           = Qd_final,
      w            = supply_final$w,
      L            = supply_final$L,
      actual_delta = supply_final$actual_delta,
      target_delta = supply_final$target_delta,
      converged    = solution_found,
      max_abs_delta_gap_paid = max_abs_delta_gap_paid,
      value        = optim_result$value,
      optim_result = optim_result,
      employment_shifts = final_employment_shifts,
      target_employment_rates = target_employment_rates
    )

    # Write solver diagnostics
    {
      output_dir <- file.path(scenario_info$paths$output, 'models', 'equilibrium')
      dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

      output_file <- file.path(output_dir, paste0('solver_results_', year, '.txt'))

      sink(output_file)

      cat('================================================================================\n')
      cat('EQUILIBRIUM SOLVER DIAGNOSTICS\n')
      cat('================================================================================\n')
      cat('Year:', year, '\n')
      cat('Timestamp:', format(Sys.time(), '%Y-%m-%d %H:%M:%S'), '\n')
      cat('Method:', solver_method, '\n')
      cat('Nominal wage factor:', round(supply_params$nominal_wage_factor, 4), '\n')
      cat('CPI factor:', round(supply_params$cpi_factor, 4), '\n')
      cat('\n')

      # Data summary
      cat('--------------------------------------------------------------------------------\n')
      cat('DATA SUMMARY\n')
      cat('--------------------------------------------------------------------------------\n')
      total_units <- 0
      for (i_diag in seq_along(PARENT_UNIT_NAMES)) {
        pu_name_diag <- PARENT_UNIT_NAMES[i_diag]
        pu_df_diag <- parent_units_list[[pu_name_diag]]
        n_rows_diag <- if (!is.null(pu_df_diag)) nrow(pu_df_diag) else 0
        cat(sprintf('%-12s: %d\n', pu_name_diag, n_rows_diag))
        total_units <- total_units + n_rows_diag
      }
      cat('Total parent units:', total_units, '\n')
      cat('\n')

      # Convergence status
      cat('--------------------------------------------------------------------------------\n')
      cat('CONVERGENCE STATUS\n')
      cat('--------------------------------------------------------------------------------\n')
      cat('Converged:', result_list$converged, '\n')
      cat('Final objective (SSE of delta_gap, paid sectors):', sprintf('%.6e', result_list$value), '\n')
      if (is.finite(result_list$max_abs_delta_gap_paid)) {
        cat('Max |delta_gap| (paid sectors): $', sprintf('%.6f', result_list$max_abs_delta_gap_paid),
            '/hour (tolerance $', sprintf('%.2f', EQUILIBRIUM_MAX_ABS_DELTA_GAP), '/hour)\n', sep = '')
      }

      if (!is.null(result_list$optim_result)) {
        cat('Convergence code:', result_list$optim_result$convergence, '\n')
        if (!is.null(result_list$optim_result$message)) {
          cat('Message:', result_list$optim_result$message, '\n')
        }
        cat('Function evaluations:', result_list$optim_result$counts['function'], '\n')
        cat('Gradient evaluations:', result_list$optim_result$counts['gradient'], '\n')
      }
      cat('\n')

      category_names <- c('Unpaid Center-Based', 'Low-Priced Center-Based',
                          'High-Priced Center-Based', 'Home-Based')
      labor_names <- c('No BA', 'BA+')

      print_section <- function(title, data, null_msg, header_fmt, row_fmt, sep_width,
                                row_data_fn, footer_fn = NULL) {

        #----------------------------------------------------------------------
        # Prints a titled diagnostic table section to the sink output.
        # Handles NULL data with a fallback message.
        #
        # Params:
        #   - title (chr): Section title
        #   - data (any): Data to display (NULL triggers null_msg)
        #   - null_msg (chr): Message when data is NULL
        #   - header_fmt (list): sprintf format args for header row
        #   - row_fmt (any): Unused (kept for interface consistency)
        #   - sep_width (int): Width of separator line
        #   - row_data_fn (fn): Function(i) returning sprintf args for row i
        #   - footer_fn (fn): Optional footer function (or NULL)
        #
        # Returns: nothing (side effects only)
        #----------------------------------------------------------------------

        cat('--------------------------------------------------------------------------------\n')
        cat(title, '\n')
        cat('--------------------------------------------------------------------------------\n')
        if (is.null(data)) {
          cat(null_msg, '\n')
        } else {
          cat(do.call(sprintf, header_fmt), '\n')
          cat(strrep('-', sep_width), '\n')
          for (i_sec in seq_along(data)) {
            cat(do.call(sprintf, row_data_fn(i_sec)), '\n')
          }
          if (!is.null(footer_fn)) footer_fn()
        }
        cat('\n')
      }

      final_prices <- result_list$prices
      if (is.null(final_prices)) final_prices <- eq_initial_prices

      print_section('PRICES (Market)', final_prices, 'Prices not available',
        header_fmt   = list('%-30s %12s %12s %12s', 'Category', 'Initial', 'Final', 'Change'),
        row_fmt      = NULL, sep_width = 70,
        row_data_fn  = function(i_sec) list('%-30s %12.4f %12.4f %12.4f',
          category_names[i_sec], eq_initial_prices[i_sec], final_prices[i_sec],
          final_prices[i_sec] - eq_initial_prices[i_sec]))

      print_section('WAGES', result_list$w, 'Wages not available (solver did not converge)',
        header_fmt   = list('%-20s %12s %12s', 'Labor Type', 'NSECE 2019', 'Equilibrium'),
        row_fmt      = NULL, sep_width = 50,
        row_data_fn  = function(i_sec) list('%-20s %12.4f %12.4f',
          labor_names[i_sec], supply_params$w[i_sec], result_list$w[i_sec]))

      print_section('QUANTITIES DEMANDED', result_list$Qd, 'Quantities not available (solver did not converge)',
        header_fmt   = list('%-30s %20s', 'Category', 'Qd (hours)'),
        row_fmt      = NULL, sep_width = 55,
        row_data_fn  = function(i_sec) list('%-30s %20s',
          category_names[i_sec], format(round(result_list$Qd[i_sec]), big.mark = ',')),
        footer_fn    = function() cat(sprintf('%-30s %20s\n', 'Total',
          format(round(sum(result_list$Qd)), big.mark = ','))))

      print_section('PER-UNIT RESIDUAL REVENUE (Equilibrium Condition)',
        result_list$actual_delta, 'Residual revenue not available (solver did not converge)',
        header_fmt   = list('%-30s %15s %15s %15s', 'Category', 'Actual', 'Target', 'Gap'),
        row_fmt      = NULL, sep_width = 80,
        row_data_fn  = function(i_sec) list('%-30s %15.4f %15.4f %15.4f',
          category_names[i_sec], result_list$actual_delta[i_sec], result_list$target_delta[i_sec],
          result_list$actual_delta[i_sec] - result_list$target_delta[i_sec]))

      print_section('LABOR DEMAND', result_list$L, 'Labor demand not available (solver did not converge)',
        header_fmt   = list('%-20s %20s %20s', 'Labor Type', 'NSECE 2019', 'Equilibrium'),
        row_fmt      = NULL, sep_width = 65,
        row_data_fn  = function(i_sec) list('%-20s %20s %20s',
          labor_names[i_sec], format(round(supply_params$L[i_sec]), big.mark = ','),
          format(round(result_list$L[i_sec]), big.mark = ',')))

      # Solution quality
      cat('--------------------------------------------------------------------------------\n')
      cat('SOLUTION QUALITY\n')
      cat('--------------------------------------------------------------------------------\n')

      if (isTRUE(result_list$converged)) {
        cat('PASS: max |delta_gap| <= $', sprintf('%.2f', EQUILIBRIUM_MAX_ABS_DELTA_GAP), '/hour\n', sep = '')
      } else if (is.finite(result_list$max_abs_delta_gap_paid)) {
        cat('FAILED: max |delta_gap| = $', sprintf('%.4f', result_list$max_abs_delta_gap_paid),
            '/hour (tolerance $', sprintf('%.2f', EQUILIBRIUM_MAX_ABS_DELTA_GAP), '/hour)\n', sep = '')
      } else {
        cat('FAILED: Solver did not converge\n')
      }

      cat('\n')
      cat('================================================================================\n')

      sink()
    }

    result <- result_list
  }

  result$supply_subsidy <- supply_subsidy

  if (isTRUE(scenario_info$employer_subsidy_config$enabled)) {
    if (!is.null(supply_params$employer_subsidy_pct)) {
      # Percentage-based: compute dollar equivalent from equilibrium wages
      pct <- supply_params$employer_subsidy_pct
      result$employer_subsidy <- result$w * pct
      result$employer_subsidy_sectors <- supply_params$employer_subsidy_sectors
      result$L_req <- supply_params$L_req
    } else {
      result$employer_subsidy <- supply_params$employer_subsidy
      result$employer_subsidy_sectors <- supply_params$employer_subsidy_sectors
      result$L_req <- supply_params$L_req
    }
  }

  if (result$converged) {
    # Expand with Gumbel epsilon shocks then collapse to discrete choices
    for (i in seq_along(PARENT_UNIT_NAMES)) {
      pu_name <- PARENT_UNIT_NAMES[i]
      n_children <- PARENT_UNIT_N_CHILDREN[i]

      if (!is.null(result$parent_units[[pu_name]]) &&
          nrow(result$parent_units[[pu_name]]) > 0) {

        # Same seed for baseline and counterfactual ensures clean comparisons
        seed_for_pu <- if (!is.null(year_seed)) year_seed + i else NULL

        # Expected-only mode: no draws; expected budget items, one row per
        # household, and the choice probabilities for the accounting (3e)
        if (expected_only) {
          result$parent_units[[pu_name]] <- collapse_to_expected_choices(
            result$parent_units[[pu_name]], final_choice_matrices[[pu_name]], n_children)
          result$choice_probs[[pu_name]] <- final_choice_matrices[[pu_name]]$p
          final_choice_matrices[[pu_name]] <- NULL
          next
        }

        # Budget and log-probability matrices for this type, one row per household
        choice_mats <- final_choice_matrices[[pu_name]]

        # Expand households by draw and pick each draw's choice under
        # Gumbel-distributed epsilon shocks
        {
          df_expand <- result$parent_units[[pu_name]]

          if (nrow(df_expand) > 0) {
            n_choices <- if (n_children == 1) N_CHOICES_1_CHILD else N_CHOICES_2_CHILD
            n_units <- nrow(df_expand)

            # Set seed if provided (for reproducibility within year)
            if (!is.null(seed_for_pu)) {
              set.seed(seed_for_pu)
            }

            # Replicate each household n_draws_per_record times. Per-choice
            # budgets stay 1x in choice_mats; unit_row maps each draw back to
            # its household row.
            unit_row <- rep(seq_len(n_units), each = n_draws_per_record)
            df_expanded <- df_expand %>%
              slice(unit_row) %>%
              mutate(epsilon_id = rep(1:n_draws_per_record, times = n_units)) %>%
              relocate(epsilon_id, .after = parent_unit_id)
            n_total <- nrow(df_expanded)
            stopifnot(length(unit_row) == n_total)

            # Stream Gumbel(0,1) shocks one choice column at a time and track
            # the running argmax instead of allocating an n_total x n_choices
            # shock matrix (up to 675 columns). Drawing in choice order keeps
            # RAM tiny while consuming the exact same RNG sequence across
            # scenarios (Common Random Numbers); strict '>' breaks ties toward
            # the lower choice index.
            if (!is.null(choice_mats$nested)) {
              # Nested logit: Cardell shocks (draw_nested_choices()); care
              # shocks stream by column from the same RNG state as the flat
              # loop, nest shocks from their own seeded stream; one
              # employment draw per (3+ child family, draw)
              nm <- choice_mats$nested
              choices <- draw_nested_choices(
                U = nm$U, a_emp = nm$a_emp, lambda = nm$lambda, I = nm$I,
                employment_choices = get_choice_catalog(n_children)$employment_choice,
                unit_row = unit_row,
                family_draw = paste(nm$family_id[unit_row], df_expanded$epsilon_id, sep = '#'),
                m = nm$m, fixed_emp = nm$fixed_emp,
                eta_seed = (if (is.null(seed_for_pu)) 0L else seed_for_pu) + NESTED_ETA_SEED_OFFSET
              )
              rm(nm)
            } else {
              V_log <- choice_mats$V_log
              best_util <- rep(-Inf, n_total)
              choices <- integer(n_total)
              for (col_j in seq_len(n_choices)) {
                eps_j <- -log(-log(runif(n_total)))
                util_j <- V_log[unit_row, col_j] + eps_j
                # Most columns improve only a small share of draws; sparse integer
                # indices avoid scanning full logical masks for both updates.
                better <- which(util_j > best_util)
                if (length(better) > 0L) {
                  best_util[better] <- util_j[better]
                  choices[better] <- col_j
                }
              }
              rm(V_log, best_util, eps_j, util_j, better)
            }

            # Adjust ALL weights to preserve aggregates (divide by n_draws_per_record)
            stopifnot('child_weight.1' %in% names(df_expanded))
            weight_cols <- c('child_weight.1', 'child_weight.2',
                             'per_weight1', 'per_weight2', 'per_weight_pc', 'per_weight_pair')
            for (w_col in intersect(weight_cols, names(df_expanded))) {
              df_expanded[[w_col]] <- df_expanded[[w_col]] / n_draws_per_record
            }

            # -- Assertions: weight conservation through Gumbel expansion ----
            # Total weight must be preserved (each record is replicated n_draws
            # times with weight divided by n_draws — the sum should be unchanged).
            # Catches: wrong division order, dividing some weight cols but not
            # others, or accidentally dividing twice.
            original_total_w1 <- sum(df_expand$child_weight.1)
            expanded_total_w1 <- sum(df_expanded$child_weight.1)
            stopifnot(abs(original_total_w1 - expanded_total_w1) / max(original_total_w1, 1) < 1e-6)

            # Only check child_weight.2 for 2-child families. For 1-child (c1)
            # families the child_weight.2 column exists but is entirely NA (no
            # second child), so sum() would be NA and the check would spuriously
            # fail. This mirrors get_total_demand, which only touches
            # child_weight.2 when n_children == 2.
            if (n_children == 2 && 'child_weight.2' %in% names(df_expanded)) {
              original_total_w2 <- sum(df_expand$child_weight.2)
              expanded_total_w2 <- sum(df_expanded$child_weight.2)
              stopifnot(abs(original_total_w2 - expanded_total_w2) / max(original_total_w2, 1) < 1e-6)
            }

            result$parent_units[[pu_name]] <- df_expanded
            rm(df_expand, df_expanded)
          }
        }

        # Collapse to the chosen option's scalar values
        {
          parent_units_df <- result$parent_units[[pu_name]]

          # Decode choice indices to human-readable columns
          {
            catalog <- get_choice_catalog(n_children)

            decoded <- tibble(
              employment_choice = catalog$employment_choice[choices],
              ecec_type.1 = catalog$child1_ecec_type[choices],
              ecec_hours.1 = catalog$child1_hours_choice[choices]
            )

            if (n_children == 2) {
              decoded <- decoded %>%
                mutate(
                  ecec_type.2 = catalog$child2_ecec_type[choices],
                  ecec_hours.2 = catalog$child2_hours_choice[choices]
                )
            }
          }

          # Step 3: Extract scalar values for selected choice, reading each
          # draw's household row (unit_row) of the budget matrices
          pc_sel <- choice_mats$pc
          agi <- extract_matrix_at_choices(pc_sel, 'agi', unit_row, choices)
          taxes <- extract_matrix_at_choices(pc_sel, 'taxes', unit_row, choices)
          gross_ecec_cost <- extract_matrix_at_choices(pc_sel, 'gross_ecec_cost', unit_row, choices)
          subsidy <- extract_matrix_at_choices(pc_sel, 'subsidy', unit_row, choices)
          # Demand subsidy of each child (the budget totals sum it with the
          # child's own weight); the two add up to the row's subsidy
          subsidy_by_child <- list(
            extract_matrix_at_choices(pc_sel, 'subsidy_child1', unit_row, choices),
            if (n_children == 2) extract_matrix_at_choices(pc_sel, 'subsidy_child2', unit_row, choices) else 0
          )
          stopifnot(all(abs(subsidy - (subsidy_by_child[[1]] + subsidy_by_child[[2]])) < 1e-4))
          cdctc <- extract_matrix_at_choices(pc_sel, 'cdctc', unit_row, choices)
          ctc <- extract_matrix_at_choices(pc_sel, 'ctc', unit_row, choices)
          transfer <- extract_matrix_at_choices(pc_sel, 'transfer', unit_row, choices)
          net_income <- extract_matrix_at_choices(pc_sel, 'net_income', unit_row, choices)

          # -- Assertions: extraction correctness ----
          # Accounting identity must survive extraction (catches extracting
          # from the wrong matrix, or choices indexing the wrong row)
          # (income is MAGI, not extracted agi, since 2026-12-04 -- check via Y, C)
          Y_sel <- extract_matrix_at_choices(pc_sel, 'Y', unit_row, choices)
          C_sel <- extract_matrix_at_choices(pc_sel, 'C', unit_row, choices)
          stopifnot(all(abs(C_sel - (gross_ecec_cost - subsidy - cdctc)) < 1e-4))
          stopifnot(all(abs(net_income - (Y_sel - C_sel)) < 1e-4))

          # Earned income credit: depends on work state alone
          eitc <- case_when(
            decoded$employment_choice == 'none' ~ parent_units_df$eitc.none,
            decoded$employment_choice == 'pt'   ~ parent_units_df$eitc.pt,
            decoded$employment_choice == 'ft'   ~ parent_units_df$eitc.ft
          )

          # Build result dataframe with chosen scalar values
          collapsed <- parent_units_df %>%
            mutate(
              choice            = choices,
              agi               = agi,
              taxes             = taxes,
              gross_ecec_cost   = gross_ecec_cost,
              subsidy           = subsidy,
              subsidy.1         = subsidy_by_child[[1]],
              subsidy.2         = subsidy_by_child[[2]],
              cdctc             = cdctc,
              ctc               = ctc,   # memo: already in taxes
              eitc              = eitc,  # memo: already in taxes
              transfer          = transfer,
              net_income        = net_income,
              employment_choice = decoded$employment_choice,
              ecec_type.1       = decoded$ecec_type.1,
              ecec_hours.1      = decoded$ecec_hours.1
            )

          # Add child 2 columns if applicable
          if (n_children == 2) {
            collapsed <- collapsed %>%
              mutate(
                ecec_type.2  = decoded$ecec_type.2,
                ecec_hours.2 = decoded$ecec_hours.2
              )
          }

          result$parent_units[[pu_name]] <- collapsed
          rm(parent_units_df, collapsed, decoded, pc_sel, choice_mats, unit_row, choices)
          final_choice_matrices[[pu_name]] <- NULL
        }
      }
    }

    if (expected_only) {
      result$expected_only <- TRUE
    }

    # Write supply parameters with equilibrium prices and wages (reusing initial yaml_data)
    {
      yaml_data$equilibrium_prices <- setNames(
        as.list(result$prices),
        sectors
      )

      # Equilibrium wages (needed by --baseline-interface reuse when a
      # counterfactual applies a percentage employer subsidy)
      if (!is.null(result$w)) {
        yaml_data$equilibrium_wages <- list(no_ba = result$w[1], ba = result$w[2])
      }

      # Full precision so --baseline-interface reuse reproduces the run
      # (default 8-digit rounding perturbs warm starts and boundary
      # classifications like SPM poverty)
      supply_dir %>%
        file.path(paste0('supply_', year, '.yaml')) %>%
        write_yaml(yaml_data, ., precision = 15)
    }

    # Write simulation results to disk
    {
      output_dir <- file.path(scenario_info$paths$output, 'data')
      dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

      stripped_parent_units <- list()
      for (pu_name in PARENT_UNIT_NAMES) {
        pu_df <- result$parent_units[[pu_name]]
        if (!is.null(pu_df) && nrow(pu_df) > 0) {

          # Remove simulation variables before writing
          {
            # Return-level tax inputs can be had from tax shells
            cols_to_remove <- c(intersect(names(pu_df), SIMULATION_VARIABLE_COLS),
                                grep('^r[0-9]+_', names(pu_df), value = TRUE))
            if (length(cols_to_remove) > 0) {
              pu_df <- pu_df %>%
                select(-all_of(cols_to_remove))
            }
          }
          stripped_parent_units[[pu_name]] <- pu_df

          fwrite(
            pu_df,
            file.path(output_dir, paste0('parent_units_', pu_name, '_', year, '.csv')),
            na = 'NA'
          )
        }
      }

      # Baseline also gets an exact binary copy for --baseline-interface reuse:
      # CSV doubles do not round-trip exactly (~1e-11 errors), which flips
      # boundary classifications like SPM poverty in downstream comparisons
      # (not for expected-only results, which hold expectations, not draws)
      if (scenario_info$id == 'baseline' && length(stripped_parent_units) > 0 && !expected_only) {
        saveRDS(
          stripped_parent_units,
          file.path(output_dir, paste0('parent_units_', year, '.rds'))
        )

        # Exact prices, wages and employment shifts for the same reuse: the
        # 15 digits of supply_<year>.yaml and employment_targeting_<year>.csv
        # are off in the last bits, enough to move a zero mechanical effect
        # off zero (gain/loss shares in the distributional table)
        saveRDS(
          list(prices = result$prices, w = result$w,
               employment_shifts = result$employment_shifts,
               # Rule for weights this baseline was solved under; -b refuses
               # a baseline made under another (check_baseline_weight_rule())
               weight_rule = SIM_WEIGHT_RULE),
          file.path(output_dir, paste0('baseline_equilibrium_', year, '.rds'))
        )
      }
    }
  } else {
    # Non-convergence handling
    cat('  ERROR: Equilibrium solver did not converge!\n')
    cat('  Scenario:', scenario_info$id, '\n')
    cat('  Year:', year, '\n')
    cat('  Convergence code:', result$optim_result$convergence, '\n')
    if (!is.null(result$optim_result$message)) {
      cat('  Message:', result$optim_result$message, '\n')
    }
    cat('  Final objective value:', result$value, '\n')
    cat('  Check solver diagnostics at:\n')
    cat('    ', file.path(scenario_info$paths$output, 'models', 'equilibrium',
                          paste0('solver_results_', year, '.txt')), '\n')

    if (fail_on_non_convergence) {
      stop('Equilibrium solver failed to converge. ',
           'Set fail_on_non_convergence = FALSE to continue despite non-convergence, ',
           'or check solver diagnostics for debugging.')
    } else {
      cat('  Continuing despite non-convergence (fail_on_non_convergence = FALSE).\n')
      cat('  Results for this year/scenario will be incomplete.\n')
    }
  }

  return(result)
}
