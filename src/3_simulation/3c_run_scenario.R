#------------------------------------------------------------------------------
# 3c_run_scenario.R
#
# Single scenario execution: load policies, solve equilibrium, expand with
# Gumbel shocks, collapse to discrete choices.
# Primary function: run_scenario()
#
# File-scope functions (called from outside this file):
#   - write_price_deltas(), compute_base_matrices(), build_final_components()
#   - build_employment_matrix(), compute_other_paid_cost() (also called by
#     prepare_policy_fixed_cache())
#   - compute_group_employment_rate()
#   - crra_utility(), compute_V_crra()
#   - compute_base_utility_matrix(), get_demand_prob_matrix(): utility of net
#     income at given prices, then demand probabilities from it. The baseline
#     solver computes the utility once per price vector and shares it between
#     the employment-shift solve and the demand at those prices.
# The discrete-choice collapse reads chosen values straight from the budget
# matrices with extract_matrix_at_choices() (3d), one row per household,
# rather than from per-choice columns on the expanded draws.
#
# match_alpha_to_parent_units() is file-scope so get_demand_prob_matrix() can
# fall back to it; run_scenario() calls it once per type.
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



match_alpha_to_parent_units <- function(parent_units_df, type_params, n_children) {

  #----------------------------------------------------------------------------
  # Matches the calibrated alpha rows to the rows of parent_units_df on
  # (hh_id, parent_unit_id, pseudofamily_id) and returns the full alpha matrix
  # in parent_units_df row order, with the zero column for choice 1 already
  # prepended. A missing pseudofamily_id on either side is taken to be 1.
  # Stops on duplicate keys on either side or on a parent unit with no alpha.
  #
  # Params:
  #   - parent_units_df (df): Parent units dataframe for a single type
  #   - type_params (list): Demand parameters for this type (alpha, row_ids)
  #   - n_children (int): Number of children (1 or 2)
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

  # Reorder alpha to parent_units_df row order and prepend the choice-1 zero column
  cbind(0, alpha[alpha_idx, , drop = FALSE])
}



compute_base_utility_matrix <- function(P, parent_units_df, n_children, demand_params,
                                        pu_name, policies, cpi_growth_factor = 1.0,
                                        policy_fixed = NULL) {

  #----------------------------------------------------------------------------
  # Returns the utility of net income by choice, V = beta * u(NI), before any
  # employment shifts. NI is each choice's net income at prices P, deflated to
  # 2019 dollars. This is the only part of the demand probabilities that
  # depends on prices, so a caller that needs probabilities at the same P
  # more than once can compute it once and pass it to get_demand_prob_matrix().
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
  #
  # Returns: (dbl matrix) n_units x n_choices utility matrix
  #----------------------------------------------------------------------------

  # Extract type-specific demand parameters
  type_params <- demand_params[[pu_name]]
  beta <- type_params$beta
  rho <- type_params$rho

  pc <- compute_policy_components(parent_units_df, P, n_children, demand_params, policies,
                                   cpi_growth_factor, choice_columns = FALSE, fixed = policy_fixed)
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

  NI_real_2019 <- NI_policy / cpi_factor_2019
  V_matrix <- compute_V_crra(NI_real_2019, beta, rho)

  if (any(!is.finite(V_matrix))) {
    stop('compute_base_utility_matrix: non-finite V_matrix from CRRA utility (', pu_name, ').')
  }

  V_matrix
}



get_demand_prob_matrix <- function(P, parent_units_df, n_children, demand_params,
                                   pu_name = NULL, policies,
                                   cpi_growth_factor = 1.0, employment_shifts = NULL,
                                   alpha_full = NULL, policy_fixed = NULL,
                                   V_base_matrix = NULL, group_rows = NULL) {

  #----------------------------------------------------------------------------
  # Returns probability matrix using alpha-based model: p = exp(alpha + V) / Z.
  # Optionally applies employment_shifts to working choices.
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
  #   - employment_shifts (num vec): Named vector of shifts by group (or NULL)
  #   - alpha_full (dbl matrix): match_alpha_to_parent_units() for exactly
  #       these rows, or NULL to match here
  #   - policy_fixed (list): prepare_policy_fixed_cache() for exactly these
  #       rows and policies, or NULL to build it here
  #   - V_base_matrix (dbl matrix): compute_base_utility_matrix() at P for
  #       exactly these rows, or NULL to compute it here
  #   - group_rows (list): Row indices of each pc_group in these rows, named
  #       by group, or NULL to find them here
  #
  # Returns: (matrix) n_units x n_choices probability matrix
  #----------------------------------------------------------------------------

  # Extract type-specific demand parameters
  type_params <- demand_params[[pu_name]]

  # Validate alpha is available (required for alpha-based model)
  if (is.null(type_params$alpha)) {
    stop('get_demand_prob_matrix: alpha matrix not found for ', pu_name, '. ',
         'Re-run calibration to generate alpha matrices.')
  }

  # ALPHA-BASED MODEL: p = exp(alpha + V) / Z
  # This applies to both baseline and counterfactual scenarios

  # Utility of net income at P, unless the caller already computed it. R
  # copies the matrix on the first change below, so the caller's is untouched
  V_matrix <- V_base_matrix
  if (is.null(V_matrix)) {
    V_matrix <- compute_base_utility_matrix(P, parent_units_df, n_children, demand_params,
                                            pu_name, policies, cpi_growth_factor,
                                            policy_fixed = policy_fixed)
  }

  # Apply employment shifts if provided (for employment targeting)
  # Adds group-specific delta to working choices for each demographic group
  if (!is.null(employment_shifts) && any(employment_shifts != 0)) {
    working_mask <- get_working_choice_mask(n_children)
    pc_group <- parent_units_df$pc_group

    for (g in names(employment_shifts)) {
      if (employment_shifts[g] != 0) {
        rows_g <- group_rows[[g]]
        if (is.null(rows_g)) rows_g <- which(pc_group == g)
        if (length(rows_g) > 0) {
          V_matrix[rows_g, working_mask] <- V_matrix[rows_g, working_mask] + employment_shifts[g]
        }
      }
    }
  }

  # Match alpha rows to parent_units_df rows, unless the caller already did
  if (is.null(alpha_full)) {
    alpha_full <- match_alpha_to_parent_units(parent_units_df, type_params, n_children)
  }

  # Compute probabilities: p = exp(alpha + V) / Z
  compute_probs_from_alpha(alpha_full, V_matrix, includes_ref_col = TRUE)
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



compute_other_paid_cost <- function(catalog, n_children, price_wedge.other_paid = NULL,
                                    other_paid_base_price = NULL, cpi_growth_factor = 1.0) {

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
      other_paid_cost[[paste0('child', k)]] <- list(
        cols = op_cols,
        cost = tcrossprod(price_wedge.other_paid, hours[op_cols] * other_paid_price)
      )
    }
  }
  other_paid_cost
}



compute_base_matrices <- function(parent_units_df, catalog, P, n_children,
                                   price_wedge.center_low,
                                   price_wedge.center_high,
                                   price_wedge.home,
                                   price_wedge.other_paid = NULL,
                                   other_paid_base_price = NULL,
                                   cpi_growth_factor = 1.0,
                                   agi_matrix = NULL,
                                   magi_matrix = NULL,
                                   other_paid_cost = NULL) {

  #----------------------------------------------------------------------------
  # Computes base matrices (agi, magi, gross_ecec_cost, per-child costs) from
  # parent unit data and prices. First step in compute_policy_components().
  # The parts that do not depend on prices can be passed in already computed
  # (prepare_policy_fixed_cache()); the price-dependent costs are always
  # computed here.
  #
  # Params:
  #   - parent_units_df (df): Parent units dataframe for a single type
  #   - catalog (df): Choice catalog with sector/hours/type columns
  #   - P (num vec): Price vector (length 4, one per market sector)
  #   - n_children (int): Number of children (1 or 2)
  #   - price_wedge.center_low (num vec): Price wedge for low-priced centers
  #   - price_wedge.center_high (num vec): Price wedge for high-priced centers
  #   - price_wedge.home (num vec): Price wedge for paid home-based care
  #   - price_wedge.other_paid (num vec): Price wedge for Other Paid care
  #   - other_paid_base_price (dbl): Base price for Other Paid sector (or NULL)
  #   - cpi_growth_factor (dbl): CPI growth factor for Other Paid price scaling
  #   - agi_matrix (matrix or NULL): build_employment_matrix() of 'agi' for
  #       these rows, or NULL to build it here
  #   - magi_matrix (matrix or NULL): Same for 'magi'
  #   - other_paid_cost (list or NULL): compute_other_paid_cost() for these
  #       rows, or NULL to compute it here
  #
  # Returns: (list) agi_matrix, magi_matrix, gross_ecec_cost_matrix,
  #   child1_cost_matrix, child2_cost_matrix
  #----------------------------------------------------------------------------

  n_choices <- nrow(catalog)
  n_units <- nrow(parent_units_df)

  # Build hours lookup: hours_choice -> annual hours
  hours_annual <- HOURS_ANNUAL

  employment_choices <- catalog$employment_choice

  # demand policy income tests; utility
  if (is.null(agi_matrix))  agi_matrix  <- build_employment_matrix(parent_units_df, employment_choices, 'agi')
  if (is.null(magi_matrix)) magi_matrix <- build_employment_matrix(parent_units_df, employment_choices, 'magi')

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

  for (sector_id in 1:4) {
    if (P[sector_id] == 0) next
    cols <- which(child1_sector == sector_id & child1_hours > 0)
    if (length(cols) == 0) next
    wedge <- wedge_by_sector[[as.character(sector_id)]]
    child1_cost_matrix[, cols] <- tcrossprod(wedge, child1_hours[cols] * P[sector_id])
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
  }

  #--------------------------
  # Other Paid: non-market sector with exogenous price (scaled by CPI), in
  # columns no market sector uses
  #--------------------------

  if (is.null(other_paid_cost)) {
    other_paid_cost <- compute_other_paid_cost(catalog, n_children, price_wedge.other_paid,
                                               other_paid_base_price, cpi_growth_factor)
  }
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



build_final_components <- function(pc) {

  #----------------------------------------------------------------------------
  # Budget matrices as one data frame with a column per choice.
  #
  # Params:
  #   - pc (list): compute_policy_components() matrices
  #
  # Returns: (df) Tibble with agi.k, taxes.k, gross_ecec_cost.k, subsidy.k,
  #   cdctc.k, ctc.k, transfer.k, net_income.k, Y.k, C.k for each choice k.
  #   ctc.k is a memo: already in taxes.k
  #----------------------------------------------------------------------------

  matrices <- list(
    agi             = pc$base$agi_matrix,
    taxes           = pc$taxes_matrix,
    gross_ecec_cost = pc$base$gross_ecec_cost_matrix,
    subsidy         = pc$subsidy_matrix,
    cdctc           = pc$cdctc_matrix,
    ctc             = pc$ctc_matrix,
    transfer        = pc$transfer_matrix,
    net_income      = pc$net_income_matrix,
    Y               = pc$Y_matrix,
    C               = pc$C_matrix
  )

  bind_cols(lapply(names(matrices), function(name) {
    mat <- matrices[[name]]
    colnames(mat) <- paste0(name, '.', seq_len(ncol(mat)))
    as_tibble(mat)
  }))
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
                             'High-Priced Center-Based', 'Paid Home-Based'),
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



run_scenario <- function(scenario_info, supply_params, demand_params, parent_units_list,
                         year, initial_prices, fail_on_non_convergence = TRUE,
                         n_draws_per_record = 100, year_seed = NULL,
                         macro_projections = NULL,
                         target_employment_rates = NULL,
                         baseline_employment_shifts = NULL,
                         credit_params,
                         solved_prices = NULL) {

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
  #
  # Returns: (list) prices, parent_units, Qd, w, L, actual_delta, target_delta,
  #   converged, max_abs_delta_gap_paid, value, optim_result,
  #   employment_shifts, target_employment_rates, supply_subsidy
  #----------------------------------------------------------------------------


  #============================================================================
  # Local helper functions (called multiple times or used as callbacks)
  #============================================================================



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
    # Computes compute_base_utility_matrix() at P_prices for every parent unit
    # type with rows, so the employment-shift solve and the demand that
    # follows it at the same prices share one budget and utility calculation.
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
        policy_fixed      = policy_fixed_list[[pu_name_v]]
      )
    }
    V_base_list
  }



  build_emp0_cache <- function(P_prices, V_base_list = NULL) {

    #--------------------------------------------------------------------------
    # Builds cache of baseline employment probabilities by demographic group.
    # Iterates over all parent unit types and aggregates emp0 and weights.
    #
    # Params:
    #   - P_prices (num vec): Price vector (length 4)
    #   - V_base_list (list): compute_base_utility_list() at P_prices, or NULL
    #       to compute each type's utility here
    #
    # Returns: (list) Named list by group, each with emp0 and weight vectors
    #--------------------------------------------------------------------------

    emp0_cache <- lapply(EMPLOYMENT_TARGETING_GROUPS, function(.) list(emp0 = numeric(0), weight = numeric(0)))
    names(emp0_cache) <- EMPLOYMENT_TARGETING_GROUPS

    for (i_emp in seq_along(PARENT_UNIT_NAMES)) {
      pu_name_emp <- PARENT_UNIT_NAMES[i_emp]
      n_children_emp <- PARENT_UNIT_N_CHILDREN[i_emp]
      pu_df_emp <- parent_units_list[[pu_name_emp]]

      if (is.null(pu_df_emp) || nrow(pu_df_emp) == 0) next
      if (!('pc_group' %in% names(pu_df_emp))) next

      p0_matrix <- get_demand_prob_matrix(
        P = P_prices,
        parent_units_df = pu_df_emp,
        n_children = n_children_emp,
        demand_params = demand_params,
        pu_name = pu_name_emp,
        policies = policies,
        cpi_growth_factor = supply_params$cpi_factor,
        employment_shifts = NULL,
        alpha_full = alpha_full_list[[pu_name_emp]],
        policy_fixed = policy_fixed_list[[pu_name_emp]],
        V_base_matrix = V_base_list[[pu_name_emp]]
      )

      working_mask_emp <- get_working_choice_mask(n_children_emp)
      emp0_vec <- rowSums(p0_matrix[, working_mask_emp, drop = FALSE])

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



  solve_employment_shifts <- function(P_prices, V_base_list = NULL) {

    #--------------------------------------------------------------------------
    # Solves employment shifts for all demographic groups at given prices.
    # Builds emp0 cache then solves each group independently via uniroot.
    #
    # Params:
    #   - P_prices (num vec): Price vector (length 4)
    #   - V_base_list (list): compute_base_utility_list() at P_prices, or NULL
    #
    # Returns: (num vec) Named vector of employment shifts by group
    #--------------------------------------------------------------------------

    shifts <- setNames(rep(0, length(EMPLOYMENT_TARGETING_GROUPS)), EMPLOYMENT_TARGETING_GROUPS)
    emp0_cache <- build_emp0_cache(P_prices, V_base_list)
    for (g in EMPLOYMENT_TARGETING_GROUPS) {
      if (is.na(target_employment_rates[g]) || target_employment_rates[g] <= 0) next
      shifts[g] <- solve_group_employment_shift(
        P = P_prices,
        group = g,
        target_rate = target_employment_rates[g],
        parent_units_list = parent_units_list,
        emp0_cache = emp0_cache,
        tol = 1e-5
      )
    }
    shifts
  }



  solve_group_employment_shift <- function(P, group, target_rate, parent_units_list,
                                           emp0_cache,
                                           bounds = c(-10, 10), tol = 1e-5) {

    #--------------------------------------------------------------------------
    # Solves for employment shift delta_g such that E_g(delta_g) = target_g
    # using uniroot. Returns 0 if group is empty or root not found.
    #
    # Params:
    #   - P (num vec): Price vector (length 4)
    #   - group (chr): Demographic group identifier
    #   - target_rate (dbl): Target employment rate for this group
    #   - parent_units_list (list): Named list of parent unit dataframes
    #   - emp0_cache (list): Precomputed baseline emp0/weight by group
    #   - bounds (num vec): Initial search bounds for uniroot (length 2)
    #   - tol (dbl): Tolerance for uniroot convergence
    #
    # Returns: (dbl) Employment shift delta (0 if unsolvable)
    #--------------------------------------------------------------------------

    # If group empty (or zero weight), do nothing.
    if (is.null(emp0_cache[[group]]) ||
        length(emp0_cache[[group]]$emp0) == 0 ||
        sum(emp0_cache[[group]]$weight, na.rm = TRUE) <= 0) {
      return(0)
    }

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

      emp0 <- emp0_cache[[group]]$emp0
      w <- emp0_cache[[group]]$weight
      emp <- emp_prob_with_shift(emp0, delta)
      (sum(emp * w) / sum(w)) - target_rate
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
      uniroot(objective, interval = bounds, tol = tol),
      error = function(e) {
        warning(sprintf('solve_group_employment_shift: uniroot failed for group %s: %s', group, e$message))
        list(root = 0)
      }
    )

    result$root
  }



  get_total_demand <- function(P, parent_units_df, n_children, demand_params = NULL,
                               pu_name = NULL, cpi_growth_factor = 1.0, employment_shifts = NULL,
                               alpha_full = NULL, policy_fixed = NULL,
                               V_base_matrix = NULL, group_rows = NULL) {

    #--------------------------------------------------------------------------
    # Aggregates demand by market sector using Qd = colSums(W * (p %*% H)).
    # Returns total demand hours for the 4 market sectors.
    #
    # Params:
    #   - P (num vec): Price vector (length 4)
    #   - parent_units_df (df): Parent units dataframe for a single type
    #   - n_children (int): Number of children (1 or 2)
    #   - demand_params (list): Demand model parameters by parent unit type
    #   - pu_name (chr): Parent unit type name (e.g. 'c1_p1')
    #   - cpi_growth_factor (dbl): CPI growth factor for price scaling
    #   - employment_shifts (num vec): Named vector of shifts by group (or NULL)
    #   - alpha_full (dbl matrix): Matched alpha for these rows, or NULL
    #   - policy_fixed (list): prepare_policy_fixed_cache() for these rows, or NULL
    #   - V_base_matrix (dbl matrix): compute_base_utility_matrix() at P for
    #       these rows, or NULL
    #   - group_rows (list): Row indices of each pc_group in these rows, or NULL
    #
    # Returns: (num vec) Demand hours by sector (length 4)
    #--------------------------------------------------------------------------

    # Get precomputed sector-hours matrices
    sector_hours <- get_sector_hours_matrices(n_children)
    n_choices <- nrow(sector_hours$H1)

    # Compute probability matrix directly
    p_matrix <- get_demand_prob_matrix(P, parent_units_df, n_children, demand_params,
                                       pu_name, policies,
                                       cpi_growth_factor = cpi_growth_factor,
                                       employment_shifts = employment_shifts,
                                       alpha_full = alpha_full,
                                       policy_fixed = policy_fixed,
                                       V_base_matrix = V_base_matrix,
                                       group_rows = group_rows)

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



  equilibrium_objective <- function(P3, year = NA_integer_, supply_params, demand_params, parent_units_list,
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
    #   - demand_params (list): Demand model parameters by parent unit type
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
      # Compute employment shifts if targeting is enabled
      # For baseline: solve for shifts at current P (nested optimization)
      # For policy: use fixed baseline_employment_shifts
      # When solving, utility at P is computed once and shared by the solve
      # and the demand below; otherwise V_base_list stays NULL and demand
      # computes it per type
      employment_shifts <- NULL
      V_base_list <- NULL
      if (!is.null(target_employment_rates)) {
        if (!is.null(baseline_employment_shifts)) {
          employment_shifts <- baseline_employment_shifts
        } else {
          stage <- 'employment_targeting'
          V_base_list <- compute_base_utility_list(P)
          employment_shifts <- solve_employment_shifts(P, V_base_list)
        }
      }

      # Compute quantity demanded (sum over all 6 parent unit types)
      Qd <- rep(0, 4)
      for (i in seq_along(PARENT_UNIT_NAMES)) {
        pu_name <- PARENT_UNIT_NAMES[i]
        n_children <- PARENT_UNIT_N_CHILDREN[i]
        if (nrow(parent_units_list[[pu_name]]) > 0) {
          stage <- paste0('demand:', pu_name)
          Qd_i <- get_total_demand(
            P, parent_units_list[[pu_name]], n_children,
            demand_params, pu_name,
            cpi_growth_factor = supply_params$cpi_factor,
            employment_shifts = employment_shifts,
            alpha_full = alpha_full_list[[pu_name]],
            policy_fixed = policy_fixed_list[[pu_name]],
            V_base_matrix = V_base_list[[pu_name]],
            group_rows = group_rows_list[[pu_name]]
          )
          if (any(!is.finite(Qd_i)) || any(Qd_i < 0)) {
            stop('Non-finite or negative Qd returned by get_total_demand().')
          }
          Qd <- Qd + Qd_i
        }
      }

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

  # Match alpha rows to parent units once per type. Rows of parent_units_list
  # keep this order for the rest of run_scenario(), so the solver and the final
  # block reuse these matrices. Types with no rows or no alpha stay NULL, and
  # get_demand_prob_matrix() then matches (or raises its usual error) itself.
  alpha_full_list <- list()
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    pu_df <- parent_units_list[[pu_name]]
    type_params <- demand_params[[pu_name]]
    if (nrow(pu_df) > 0 && !is.null(type_params$alpha)) {
      alpha_full_list[[pu_name]] <- match_alpha_to_parent_units(pu_df, type_params, PARENT_UNIT_N_CHILDREN[i])
    }
  }

  # Budget parts that do not depend on prices (AGI and MAGI by choice, taxes
  # before the child care credit, transfers, each return's tax inputs), once
  # per type for this scenario's policies. Same row-order contract as
  # alpha_full_list; types with no rows stay NULL
  policy_fixed_list <- list()
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    pu_df <- parent_units_list[[pu_name]]
    if (nrow(pu_df) > 0) {
      policy_fixed_list[[pu_name]] <- prepare_policy_fixed_cache(
        parent_units_df   = pu_df,
        n_children        = PARENT_UNIT_N_CHILDREN[i],
        demand_params     = demand_params,
        policies          = policies,
        cpi_growth_factor = supply_params$cpi_factor
      )
    }
  }

  # Row indices of each employment-targeting group, once per type, so the
  # employment shifts do not search pc_group on every demand evaluation. Same
  # row-order contract as alpha_full_list; types with no rows or no pc_group
  # stay NULL. Empty groups are kept as integer(0)
  group_rows_list <- list()
  for (pu_name in PARENT_UNIT_NAMES) {
    pu_df <- parent_units_list[[pu_name]]
    if (nrow(pu_df) > 0 && 'pc_group' %in% names(pu_df)) {
      group_rows_list[[pu_name]] <- setNames(
        lapply(EMPLOYMENT_TARGETING_GROUPS, function(g) which(pu_df$pc_group == g)),
        EMPLOYMENT_TARGETING_GROUPS
      )
    }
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
                   'high_price_center_based', 'paid_home_based')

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

    # Optimize only over P[2:4] (3 paid sectors)
    # P[1] (Unpaid Center-Based) is structurally fixed at 0
    if (!is.null(solved_prices)) {
      cat('  Same policies as baseline: baseline prices used, no solve\n')
      optim_result <- list(par = solved_prices[2:4], value = NA_real_, convergence = 0,
                           counts = c('function' = 0L, 'gradient' = 0L),
                           message = 'Not solved: same policies as baseline, baseline prices used')
    } else {
      optim_result <- optim(
        par               = eq_initial_prices[2:4],
        fn                = equilibrium_objective,
        method            = 'L-BFGS-B',
        lower             = rep(PRICE_LOWER_BOUND, 3),
        upper             = rep(PRICE_UPPER_BOUND, 3),
        control           = list(factr = OPTIMIZER_TOLERANCE),
        year              = year,
        supply_params     = supply_params,
        demand_params     = demand_params,
        parent_units_list = parent_units_list,
        policy_supply     = do_supply_policy,
        target_employment_rates = target_employment_rates,
        baseline_employment_shifts = baseline_employment_shifts
      )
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

      # Compute employment shifts at final prices (if targeting enabled),
      # sharing utility at P_candidate with the demand below as the objective does
      V_base_list <- NULL
      if (!is.null(target_employment_rates)) {
        if (!is.null(baseline_employment_shifts)) {
          final_employment_shifts <- baseline_employment_shifts
        } else {
          V_base_list <- compute_base_utility_list(P_candidate)
          final_employment_shifts <- solve_employment_shifts(P_candidate, V_base_list)
        }
      }

      # Compute demand at candidate prices WITH employment shifts
      # (This must match what the optimizer was doing)
      Qd_candidate <- rep(0, 4)
      for (i in seq_along(PARENT_UNIT_NAMES)) {
        pu_name <- PARENT_UNIT_NAMES[i]
        n_children <- PARENT_UNIT_N_CHILDREN[i]
        if (nrow(parent_units_list[[pu_name]]) > 0) {
          Qd_candidate <- Qd_candidate + get_total_demand(P_candidate, parent_units_list[[pu_name]], n_children,
                                                          demand_params, pu_name,
                                                          cpi_growth_factor = supply_params$cpi_factor,
                                                          employment_shifts = final_employment_shifts,
                                                          alpha_full = alpha_full_list[[pu_name]],
                                                          policy_fixed = policy_fixed_list[[pu_name]],
                                                          V_base_matrix = V_base_list[[pu_name]],
                                                          group_rows = group_rows_list[[pu_name]])
        }
      }

      # Free the utility matrices before the final block computes full budgets
      rm(V_base_list)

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

      # Compute equilibrium budgets and choice utilities (including employment
      # shifts) for each type. These stay as n_units x n_choices matrices in
      # final_choice_matrices, one row per household; the discrete-choice
      # collapse below reads them by row index rather than from per-choice
      # columns copied onto every draw.
      for (i in seq_along(PARENT_UNIT_NAMES)) {
        pu_name <- PARENT_UNIT_NAMES[i]
        n_children <- PARENT_UNIT_N_CHILDREN[i]
        if (nrow(parent_units_list[[pu_name]]) > 0) {

          # Compute demand using alpha-based structural model
          {
            catalog <- get_choice_catalog(n_children)
            n_units <- nrow(parent_units_list[[pu_name]])

            # Remove any existing component columns to avoid duplicates
            parent_units_clean <- parent_units_list[[pu_name]] %>%
              select(-matches('^(agi|taxes|gross_ecec_cost|subsidy|cdctc|ctc|transfer|net_income|Y|C|V|p)\\.[0-9]+$'))

            # Same rows as the solver used (only per-choice columns dropped)
            pc <- compute_policy_components(parent_units_clean, P_eq, n_children, demand_params,
                                             policies, supply_params$cpi_factor,
                                             choice_columns = FALSE,
                                             fixed = policy_fixed_list[[pu_name]])

            type_params <- demand_params[[pu_name]]

            if (is.null(type_params$beta)) {
              stop(paste0(
                'Missing demand parameters for type ', pu_name, '. ',
                'Required: beta and rho'
              ))
            }

            beta <- type_params$beta
            rho <- type_params$rho

            if (is.null(type_params$alpha)) {
              stop('get_demand: alpha matrix not found for ', pu_name, '. ',
                   'Re-run calibration to generate alpha matrices.')
            }

            NI_policy <- pc$net_income_matrix

            # Compute V = beta * u(NI) in REAL 2019 dollars
            cpi_factor_2019 <- parent_units_list[[pu_name]][['cpi_factor_2019']]
            if (is.null(cpi_factor_2019)) {
              cpi_factor_2019 <- 1.0
            } else {
              cpi_factor_2019 <- unique(cpi_factor_2019)
              if (length(cpi_factor_2019) != 1 || !is.finite(cpi_factor_2019) || cpi_factor_2019 <= 0) {
                stop('get_demand: invalid cpi_factor_2019 (must be a single positive finite value) for ', pu_name, '.')
              }
            }

            NI_real_2019 <- NI_policy / cpi_factor_2019
            V_utility <- compute_V_crra(NI_real_2019, beta, rho)

            # Apply employment shifts if provided (for employment targeting)
            if (!is.null(final_employment_shifts) && any(final_employment_shifts != 0)) {
              working_mask <- get_working_choice_mask(n_children)
              pc_group <- parent_units_list[[pu_name]]$pc_group

              for (g in names(final_employment_shifts)) {
                if (final_employment_shifts[g] != 0) {
                  rows_g <- group_rows_list[[pu_name]][[g]]
                  if (is.null(rows_g)) rows_g <- which(pc_group == g)
                  if (length(rows_g) > 0) {
                    V_utility[rows_g, working_mask] <- V_utility[rows_g, working_mask] + final_employment_shifts[g]
                  }
                }
              }
            }

            # Compute probabilities: p = exp(alpha + V) / Z, with alpha
            # matched to these rows once after apply_tax_policies()
            p_matrix <- compute_probs_from_alpha(alpha_full_list[[pu_name]], V_utility,
                                                 includes_ref_col = TRUE)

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
            # when V = log(p) (up to an additive constant)
            V_log_matrix <- log(pmax(p_matrix, LOG_PROB_FLOOR))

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
                cdctc_matrix      = pc$cdctc_matrix,
                ctc_matrix        = pc$ctc_matrix,
                transfer_matrix   = pc$transfer_matrix,
                net_income_matrix = pc$net_income_matrix,
                Y_matrix          = pc$Y_matrix,
                C_matrix          = pc$C_matrix
              ),
              V_log = V_log_matrix
            )

            parent_units_list[[pu_name]] <- parent_units_clean
            rm(pc, NI_policy, NI_real_2019, V_utility, p_matrix, V_log_matrix, parent_units_clean)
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
      cat('Method:', 'L-BFGS-B', '\n')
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
                          'High-Priced Center-Based', 'Paid Home-Based')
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

        # Defragment heap before large Gumbel expansion allocations
        gc()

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

            # Expand dataframe by n_draws_per_record. Only household columns are
            # copied; the per-choice budgets stay in choice_mats, one row per
            # household, and unit_row maps each draw back to its household row
            df_expanded <- df_expand %>%
              slice(rep(1:n(), each = n_draws_per_record)) %>%
              mutate(epsilon_id = rep(1:n_draws_per_record, times = n_units)) %>%
              relocate(epsilon_id, .after = parent_unit_id)
            n_total <- nrow(df_expanded)
            unit_row <- rep(seq_len(n_units), each = n_draws_per_record)
            stopifnot(length(unit_row) == n_total)

            # Choice = argmax over choices of log(p) + Gumbel(0,1) shock. Shocks
            # are drawn one choice at a time, choice 1 first, with one runif()
            # call of n_total values per choice -- the same order of random
            # numbers as when every shock was stored as an epsilon.k column --
            # and the running best is kept instead of storing the shocks. A
            # later choice wins only if strictly greater, so ties go to the
            # lower choice number as before
            V_log <- choice_mats$V_log
            best_util <- rep(-Inf, n_total)
            choices <- integer(n_total)
            for (col_j in seq_len(n_choices)) {
              eps_j <- -log(-log(runif(n_total)))
              util_j <- V_log[unit_row, col_j] + eps_j
              better <- util_j > best_util
              best_util[better] <- util_j[better]
              choices[better] <- col_j
            }
            rm(V_log, best_util, eps_j, util_j, better)

            # Adjust ALL weights to preserve aggregates (divide by n_draws_per_record)
            df_expanded <- df_expanded %>%
              mutate(
                child_weight.1 = child_weight.1 / n_draws_per_record
              )

            if ('child_weight.2' %in% names(df_expanded)) {
              df_expanded <- df_expanded %>%
                mutate(child_weight.2 = child_weight.2 / n_draws_per_record)
            }

            if ('per_weight1' %in% names(df_expanded)) {
              df_expanded <- df_expanded %>%
                mutate(per_weight1 = per_weight1 / n_draws_per_record)
            }

            if ('per_weight2' %in% names(df_expanded)) {
              df_expanded <- df_expanded %>%
                mutate(per_weight2 = per_weight2 / n_draws_per_record)
            }

            if ('per_weight_pc' %in% names(df_expanded)) {
              df_expanded <- df_expanded %>%
                mutate(per_weight_pc = per_weight_pc / n_draws_per_record)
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

          # Step 4: Identify columns to keep (non-wide columns)
          wide_prefixes <- c('u', 'p', 'V', 'epsilon', 'agi', 'taxes', 'gross_ecec_cost', 'subsidy', 'cdctc', 'ctc', 'transfer', 'net_income', 'Y', 'C')
          wide_pattern <- paste0('^(', paste(wide_prefixes, collapse = '|'), ')\\.\\d+$')

          cols_to_keep <- names(parent_units_df)[!grepl(wide_pattern, names(parent_units_df))]

          # Build result dataframe
          collapsed <- parent_units_df %>%
            select(all_of(cols_to_keep)) %>%
            mutate(
              choice            = choices,
              agi               = agi,
              taxes             = taxes,
              gross_ecec_cost   = gross_ecec_cost,
              subsidy           = subsidy,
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

        # Compact heap between parent unit types to reduce fragmentation
        gc()
      }
    }

    # Write supply parameters with equilibrium prices
    {
      supply_dir <- file.path(scenario_info$paths$output, 'supply')
      dir.create(supply_dir, recursive = T, showWarnings = F)

      {
        sectors <- c('unpaid_center_based', 'low_price_center_based',
                     'high_price_center_based', 'paid_home_based')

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
            # Return-level tax inputs (r1_*, r2_*) can be had from tax shells
            cols_to_remove <- c(intersect(names(pu_df), SIMULATION_VARIABLE_COLS),
                                grep('^r[12]_', names(pu_df), value = TRUE))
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
      if (scenario_info$id == 'baseline' && length(stripped_parent_units) > 0) {
        saveRDS(
          stripped_parent_units,
          file.path(output_dir, paste0('parent_units_', year, '.rds'))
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
