#------------------------------------------------------------------------------
# rationing.R
#
# Offer-state machinery for quantity-limited (rationed) public programs.
#
# A rationed demand policy limits program slots by paid sector. Offers are
# drawn PER ELIGIBLE CHILD, per rationed sector, as independent Bernoulli
# draws with sector-specific offer rates r. The equilibrium treats offer
# rates as additional equilibrium objects: r is solved (nested inside each
# price evaluation) so expected program take-up equals the slot count, or
# r = 1 with slack when the program is undersubscribed.
#
# Structure used here:
#   - State-conditional choice probabilities p_s do not depend on r -- only
#     mixture weights w_s(r) do. Per price vector, per-state aggregates
#     (Qd_s, takeup_s) are computed once; solving r is a cheap root-find on
#     them.
#   - Budgets are column-local: choice column k under state s depends only on
#     whether child 1 holds an offer for the sector it uses in column k (same
#     for child 2). At most 4 offer variants ('00', '10', '01', '11') of
#     compute_policy_components() are needed; every state assembles
#     column-wise from them. Taxes, CTC, CDCTC all vary by variant (credits
#     stack on each return), AGI, gross cost, transfers do not.
#   - Households partition by eligibility pattern: ineligible units face one
#     state, one-eligible-child units 2^|R| states, both-eligible units 4^|R|
#     (R = sectors with slots).
#   - Discrete stage, accounting: a "rationed pc" (make_rationed_pc()) holds
#     the variants plus each draw's offers. extract_matrix_at_choices() reads
#     it like an ordinary compute_policy_components() result.
#
# Take-up counts weighted CHILDREN (slot = child): a child uses a slot in
# sector j iff it holds an offer for j and enrolls in j (pt or ft).
#
# Called from: 3c (run_scenario solve, discrete stage), 3d (mechanical,
# distributional, poverty accounting), compute_group_employment_rate()
#------------------------------------------------------------------------------



get_rationing_slots <- function(rationing, year) {

  #----------------------------------------------------------------------------
  # Slot vector for a simulation year from rationing metadata. Slots may be a
  # numeric vector (constant across years) or a function of year (slot
  # schedule, e.g. program ramp).
  #
  # Params:
  #   - rationing (list): Rationing metadata from policy file with $slots
  #   - year (int): Simulation year
  #
  # Returns: (num vec) Length-4 slot counts by market sector (sector 1 must
  #   be 0 -- only paid sectors 2:4 can be rationed)
  #----------------------------------------------------------------------------

  slots <- rationing$slots
  if (is.function(slots)) {
    slots <- slots(year)
  }

  if (!is.numeric(slots) || length(slots) != 4 || any(!is.finite(slots)) || any(slots < 0)) {
    stop('get_rationing_slots: rationing$slots must resolve to a non-negative ',
         'numeric vector of length 4 (by market sector).')
  }
  if (slots[1] != 0) {
    stop('get_rationing_slots: sector 1 (Unpaid Center-Based) cannot be rationed; ',
         'slots[1] must be 0.')
  }

  unname(slots)
}



all_offer_subsets <- function(sectors) {

  #----------------------------------------------------------------------------
  # All subsets of a sector vector (possible offer sets for one eligible
  # child).
  #
  # Params:
  #   - sectors (int vec): Rationed sector ids (possibly empty)
  #
  # Returns: (list) All subsets, each an integer vector (includes empty set)
  #----------------------------------------------------------------------------

  n <- length(sectors)
  if (n == 0) return(list(integer(0)))

  flags <- expand.grid(rep(list(c(FALSE, TRUE)), n))
  lapply(seq_len(nrow(flags)), function(i) sectors[unlist(flags[i, ])])
}



offer_state_weight <- function(r, k, m) {

  #----------------------------------------------------------------------------
  # Mixture weight of an offer state: prod_j r_j^k_j * (1 - r_j)^m_j, k_j =
  # eligible children holding an offer for sector j in this state, m_j =
  # eligible children without one. Sectors with k = m = 0 give factor 1
  # (0^0 = 1 in R).
  #
  # Params:
  #   - r (num vec): Length-4 offer rates by sector
  #   - k (int vec): Length-4 offer counts for this state
  #   - m (int vec): Length-4 no-offer counts for this state
  #
  # Returns: (dbl) State probability given offer rates
  #----------------------------------------------------------------------------

  prod(r^k * (1 - r)^m)
}



get_program_eligibility <- function(demand_policy, parent_units_df, n_children) {

  #----------------------------------------------------------------------------
  # Program (lottery) eligibility per child from policy's
  # is_child_program_eligible(). NA counts as ineligible.
  #
  # Params:
  #   - demand_policy (list): load_demand_policy() object of rationed policy
  #   - parent_units_df (df): Parent units of one type
  #   - n_children (int): 1 or 2
  #
  # Returns: (list) elig1, elig2 (lgl vecs, nrow(parent_units_df); elig2 all
  #   FALSE for one-child units)
  #----------------------------------------------------------------------------

  flag <- function(child_idx) {
    e <- as.logical(demand_policy$is_child_program_eligible(parent_units_df, child_idx))
    e[is.na(e)] <- FALSE
    e
  }

  list(
    elig1 = flag(1),
    elig2 = if (n_children == 2) flag(2) else rep(FALSE, nrow(parent_units_df))
  )
}



prepare_rationing_inputs <- function(parent_units_df, n_children, pu_name, demand_params,
                                     policies, cpi_growth_factor,
                                     alpha = NULL, fixed = NULL, group_rows = NULL) {

  #----------------------------------------------------------------------------
  # Price-independent inputs of offer-state evaluation for one type: matched
  # alpha, fixed budget parts, employment-group rows, program eligibility.
  # run_scenario() passes the alpha, fixed, group rows it already built;
  # other callers leave them NULL and they are built here.
  #
  # Params:
  #   - parent_units_df (df): Parent units of one type, after
  #       apply_tax_policies()
  #   - n_children (int): 1 or 2
  #   - pu_name (chr): Parent unit type name
  #   - demand_params (list): Demand parameters by type
  #   - policies (list): load_scenario_policies() of rationed scenario
  #   - cpi_growth_factor (dbl): CPI growth factor
  #   - alpha (matrix or NULL): match_alpha_to_parent_units() for these rows
  #   - fixed (list or NULL): prepare_policy_fixed_cache() for these rows
  #   - group_rows (list or NULL): Row indices by employment group
  #
  # Returns: (list) alpha, fixed, group_rows, elig (get_program_eligibility())
  #----------------------------------------------------------------------------

  if (is.null(group_rows)) {
    group_rows <- setNames(
      lapply(EMPLOYMENT_TARGETING_GROUPS, function(g) which(parent_units_df$pc_group == g)),
      EMPLOYMENT_TARGETING_GROUPS
    )
  }

  list(
    alpha      = alpha %||% match_alpha_to_parent_units(parent_units_df, demand_params[[pu_name]]),
    fixed      = fixed %||% prepare_policy_fixed_cache(parent_units_df, n_children, demand_params,
                                                       policies, cpi_growth_factor),
    group_rows = group_rows,
    elig       = get_program_eligibility(policies$demand_policy, parent_units_df, n_children)
  )
}



compute_offer_variants <- function(P, parent_units_df, n_children, demand_params, policies,
                                   cpi_growth_factor, elig, fixed = NULL) {

  #----------------------------------------------------------------------------
  # compute_policy_components() under each reachable offer variant: '00' (no
  # offer), '10' (child 1 offered every rationed sector), '01' (child 2),
  # '11' (both). Variants run on all rows -- policy applies per-child
  # eligibility itself, so ineligible rows' variants equal '00'. Base
  # matrices (offer-independent) computed once, shared.
  #
  # Params:
  #   - P (num vec): Prices (length 4)
  #   - parent_units_df (df): Parent units of one type, after
  #       apply_tax_policies()
  #   - n_children (int): 1 or 2
  #   - demand_params (list): Demand parameters by type
  #   - policies (list): load_scenario_policies() of rationed scenario
  #   - cpi_growth_factor (dbl): CPI growth factor
  #   - elig (list): get_program_eligibility() for these rows
  #   - fixed (list or NULL): prepare_policy_fixed_cache() for these rows
  #
  # Returns: (list) compute_policy_components() results keyed by variant
  #----------------------------------------------------------------------------

  flags <- list('00' = c(FALSE, FALSE))
  if (any(elig$elig1)) flags[['10']] <- c(TRUE, FALSE)
  if (any(elig$elig2)) flags[['01']] <- c(FALSE, TRUE)
  if (any(elig$elig1 & elig$elig2)) flags[['11']] <- c(TRUE, TRUE)

  if (is.null(fixed)) {
    fixed <- prepare_policy_fixed_cache(parent_units_df, n_children, demand_params,
                                        policies, cpi_growth_factor)
  }

  base <- NULL
  variants <- list()
  for (key in names(flags)) {
    pc <- compute_policy_components(parent_units_df, P, n_children, demand_params, policies,
                                    cpi_growth_factor, fixed = fixed,
                                    offered1 = flags[[key]][1], offered2 = flags[[key]][2],
                                    base = base)
    base <- pc$base
    variants[[key]] <- pc
  }
  variants
}



compute_variant_utilities <- function(P, parent_units_df, n_children, pu_name, demand_params,
                                      policies, cpi_growth_factor, employment_shifts, prep,
                                      variants = NULL) {

  #----------------------------------------------------------------------------
  # Utility of net income, employment shifts added, under each offer variant.
  #
  # Params:
  #   - P (num vec): Prices (length 4)
  #   - parent_units_df (df): Parent units of one type
  #   - n_children (int): 1 or 2
  #   - pu_name (chr): Parent unit type name
  #   - demand_params (list): Demand parameters by type
  #   - policies (list): load_scenario_policies() of rationed scenario
  #   - cpi_growth_factor (dbl): CPI growth factor
  #   - employment_shifts (num vec or NULL): Shifts by employment group
  #   - prep (list): prepare_rationing_inputs() for these rows
  #   - variants (list or NULL): compute_offer_variants() at P when caller
  #       already has it, else computed here
  #
  # Returns: (list) n_units x n_choices utility matrices keyed by variant
  #----------------------------------------------------------------------------

  if (is.null(variants)) {
    variants <- compute_offer_variants(P, parent_units_df, n_children, demand_params, policies,
                                       cpi_growth_factor, prep$elig, prep$fixed)
  }
  lapply(variants, function(pc) {
    V <- utility_from_net_income(pc$net_income_matrix, parent_units_df, demand_params[[pu_name]], pu_name)
    apply_employment_shifts(V, n_children, employment_shifts, prep$group_rows)
  })
}



iterate_offer_states <- function(P, pu_df, n_children, pu_name, demand_params, policies,
                                 cpi_growth_factor, employment_shifts, rationed_sectors,
                                 callback, prep = NULL) {

  #----------------------------------------------------------------------------
  # Core iterator: partitions one type's parent units by eligibility pattern,
  # enumerates offer states, assembles each state's utility column-wise from
  # offer-variant utilities, computes state-conditional choice probabilities,
  # calls callback once per (subgroup, state).
  #
  # Params:
  #   - P (num vec): Prices (length 4)
  #   - pu_df (df): Parent units of one type, after apply_tax_policies()
  #   - n_children (int): 1 or 2
  #   - pu_name (chr): Parent unit type name
  #   - demand_params (list): Demand parameters by type
  #   - policies (list): load_scenario_policies() of rationed scenario
  #   - cpi_growth_factor (dbl): CPI growth factor
  #   - employment_shifts (num vec or NULL): Fixed employment shifts
  #   - rationed_sectors (int vec): Sector ids with slots > 0 (may be empty)
  #   - callback (fn): callback(idx, p_s, k_j, m_j, s1, s2, e1, e2) -- idx
  #       pu_df rows of subgroup, p_s state-conditional probabilities for
  #       those rows, k_j/m_j length-4 weight exponents, s1/s2 offer sets,
  #       e1/e2 subgroup eligibility flags
  #   - prep (list or NULL): prepare_rationing_inputs() for pu_df
  #
  # Returns: nothing (side effects via callback only)
  #----------------------------------------------------------------------------

  if (is.null(prep)) {
    prep <- prepare_rationing_inputs(pu_df, n_children, pu_name, demand_params, policies,
                                     cpi_growth_factor)
  }

  catalog <- get_choice_catalog(n_children)
  j1 <- catalog$child1_market_sector_id
  j2 <- if (n_children == 2) catalog$child2_market_sector_id else NULL

  V_var <- compute_variant_utilities(P, pu_df, n_children, pu_name, demand_params, policies,
                                     cpi_growth_factor, employment_shifts, prep)

  pattern <- as.integer(prep$elig$elig1) + 2L * as.integer(prep$elig$elig2)

  for (pat in sort(unique(pattern))) {
    idx <- which(pattern == pat)
    e1 <- pat %in% c(1L, 3L)
    e2 <- pat %in% c(2L, 3L)
    alpha_sub <- prep$alpha[idx, , drop = FALSE]

    # Offer states for this eligibility pattern
    s1_sets <- if (e1) all_offer_subsets(rationed_sectors) else list(integer(0))
    s2_sets <- if (e2) all_offer_subsets(rationed_sectors) else list(integer(0))

    for (s1 in s1_sets) {
      # Column-wise: child 1 holds offer for sector used in column k
      a_k <- e1 & !is.na(j1) & (j1 %in% s1)

      for (s2 in s2_sets) {
        b_k <- if (e2) !is.na(j2) & (j2 %in% s2) else rep(FALSE, nrow(catalog))

        # State utility, column-wise from variants
        V_s <- V_var[['00']][idx, , drop = FALSE]
        if (e1 && any(a_k & !b_k)) V_s[, a_k & !b_k] <- V_var[['10']][idx, a_k & !b_k, drop = FALSE]
        if (e2 && any(!a_k & b_k)) V_s[, !a_k & b_k] <- V_var[['01']][idx, !a_k & b_k, drop = FALSE]
        if (e1 && e2 && any(a_k & b_k)) V_s[, a_k & b_k] <- V_var[['11']][idx, a_k & b_k, drop = FALSE]

        p_s <- compute_probs_from_alpha(alpha_sub, V_s)

        # Mixture weight exponents by sector
        k_j <- rep(0L, 4)
        m_j <- rep(0L, 4)
        n_elig <- as.integer(e1) + as.integer(e2)
        for (j in rationed_sectors) {
          k_j[j] <- as.integer(e1 && (j %in% s1)) + as.integer(e2 && (j %in% s2))
          m_j[j] <- n_elig - k_j[j]
        }

        callback(idx, p_s, k_j, m_j, s1, s2, e1, e2)
      }
    }
  }

  invisible(NULL)
}



compute_offer_state_aggregates <- function(P, parent_units_list, demand_params, policies,
                                           cpi_growth_factor, employment_shifts,
                                           rationed_sectors, prep_list = NULL) {

  #----------------------------------------------------------------------------
  # Per-offer-state demand, take-up aggregates at prices P over all types.
  # All the nested offer-rate solve needs: total demand, take-up are
  # polynomials in r given these.
  #
  # Params:
  #   - P (num vec): Prices (length 4)
  #   - parent_units_list (list): Parent units by type, after
  #       apply_tax_policies()
  #   - demand_params (list): Demand parameters by type
  #   - policies (list): load_scenario_policies() of rationed scenario
  #   - cpi_growth_factor (dbl): CPI growth factor
  #   - employment_shifts (num vec or NULL): Fixed employment shifts
  #   - rationed_sectors (int vec): Sector ids with slots > 0
  #   - prep_list (list or NULL): prepare_rationing_inputs() by type
  #
  # Returns: (list) base_Qd (length-4 demand hours from weight-1 states:
  #   ineligible subgroups, or all states when nothing rationed); states (per
  #   lottery-relevant state: Qd hours, takeup weighted children, k/m
  #   exponents, each length 4)
  #----------------------------------------------------------------------------

  base_Qd <- rep(0, 4)
  states <- list()

  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    n_children <- PARENT_UNIT_N_CHILDREN[i]
    pu_df <- parent_units_list[[pu_name]]
    if (is.null(pu_df) || nrow(pu_df) == 0) next

    catalog <- get_choice_catalog(n_children)
    sector_hours <- get_sector_hours_matrices(n_children)
    j1 <- catalog$child1_market_sector_id
    j2 <- if (n_children == 2) catalog$child2_market_sector_id else NULL

    W1_all <- pu_df[['child_weight.1']]
    if (any(!is.finite(W1_all))) {
      stop('compute_offer_state_aggregates: non-finite child_weight.1 (', pu_name, ').')
    }
    W2_all <- if (n_children == 2) pu_df[['child_weight.2']] else NULL
    if (n_children == 2 && any(!is.finite(W2_all))) {
      stop('compute_offer_state_aggregates: non-finite child_weight.2 (', pu_name, ').')
    }

    iterate_offer_states(
      P, pu_df, n_children, pu_name, demand_params, policies, cpi_growth_factor,
      employment_shifts, rationed_sectors,
      prep = prep_list[[pu_name]],
      callback = function(idx, p_s, k_j, m_j, s1, s2, e1, e2) {

        W1 <- W1_all[idx]
        Qd_s <- colSums(W1 * (p_s %*% sector_hours$H1))
        if (n_children == 2) {
          Qd_s <- Qd_s + colSums(W2_all[idx] * (p_s %*% sector_hours$H2))
        }

        # Degenerate state (no lottery variation): weight 1
        if (all(k_j == 0L) && all(m_j == 0L)) {
          base_Qd <<- base_Qd + Qd_s
          return(invisible(NULL))
        }

        # Take-up: offered children enrolling in offered sector (child count)
        takeup_s <- rep(0, 4)
        for (j in rationed_sectors) {
          if (e1 && (j %in% s1)) {
            cols_j <- which(!is.na(j1) & j1 == j)
            takeup_s[j] <- takeup_s[j] + sum(W1 * rowSums(p_s[, cols_j, drop = FALSE]))
          }
          if (e2 && (j %in% s2)) {
            cols_j2 <- which(!is.na(j2) & j2 == j)
            takeup_s[j] <- takeup_s[j] + sum(W2_all[idx] * rowSums(p_s[, cols_j2, drop = FALSE]))
          }
        }

        states[[length(states) + 1L]] <<- list(Qd = Qd_s, takeup = takeup_s, k = k_j, m = m_j)
        invisible(NULL)
      }
    )
  }

  list(base_Qd = base_Qd, states = states)
}



rationed_takeup_at <- function(states, r) {

  #----------------------------------------------------------------------------
  # Expected program take-up by sector at offer rates r: mixture-weighted sum
  # of per-state take-up.
  #
  # Params:
  #   - states (list): compute_offer_state_aggregates()$states
  #   - r (num vec): Length-4 offer rates
  #
  # Returns: (num vec) Length-4 expected take-up (weighted children)
  #----------------------------------------------------------------------------

  takeup <- rep(0, 4)
  for (s in states) {
    takeup <- takeup + offer_state_weight(r, s$k, s$m) * s$takeup
  }
  takeup
}



solve_offer_rates <- function(states, slots, rationed_sectors, r_start = NULL,
                              tol = 1e-9, max_iter = 200) {

  #----------------------------------------------------------------------------
  # Offer rates r with expected take-up = slots in each rationed sector,
  # subject to complementarity: if undersubscribed even at r_j = 1, corner
  # r_j = 1 holds with slack.
  #
  # Take-up in j increases in r_j, weakly decreases in other sectors' rates
  # (offer competition) -- projected Gauss-Seidel with scalar root-find per
  # sector converges.
  #
  # Params:
  #   - states (list): compute_offer_state_aggregates()$states
  #   - slots (num vec): Length-4 slot counts
  #   - rationed_sectors (int vec): Sector ids with slots > 0
  #   - r_start (num vec or NULL): Warm-start rates (length 4)
  #   - tol (dbl): uniroot tolerance on r
  #   - max_iter (int): Max Gauss-Seidel sweeps
  #
  # Returns: (num vec) Length-4 offer rates (0 for non-rationed sectors)
  #----------------------------------------------------------------------------

  r <- rep(0, 4)
  if (length(rationed_sectors) == 0) {
    return(r)
  }

  # No lottery-relevant states (no eligible families): all offers extended,
  # zero take-up, corner with full slack
  if (length(states) == 0) {
    r[rationed_sectors] <- 1
    return(r)
  }

  r[rationed_sectors] <- if (!is.null(r_start)) {
    pmin(pmax(r_start[rationed_sectors], 0), 1)
  } else {
    0.5
  }

  for (iter in seq_len(max_iter)) {
    r_prev <- r

    for (j in rationed_sectors) {
      gap_j <- function(rj) {
        rr <- r
        rr[j] <- rj
        rationed_takeup_at(states, rr)[j] - slots[j]
      }

      if (gap_j(1) <= 0) {
        # Undersubscribed: every eligible child holds offer, slots have slack
        r[j] <- 1
      } else {
        # gap_j(0) = -slots_j < 0, gap_j(1) > 0: root bracketed in (0, 1)
        r[j] <- uniroot(gap_j, interval = c(0, 1), tol = tol)$root
      }
    }

    if (max(abs(r - r_prev)) < 1e-10) break
  }

  r
}



solve_rationed_equilibrium_demand <- function(P, parent_units_list, demand_params, policies,
                                              cpi_growth_factor, employment_shifts, slots,
                                              r_start = NULL, prep_list = NULL) {

  #----------------------------------------------------------------------------
  # Aggregate demand under quantity-limited program at prices P: per-state
  # aggregates, offer-rate solve, mixture demand. Rationed replacement for
  # per-type get_total_demand() loop in equilibrium objective.
  #
  # Params:
  #   - P (num vec): Prices (length 4)
  #   - parent_units_list (list): Parent units by type, after
  #       apply_tax_policies()
  #   - demand_params (list): Demand parameters by type
  #   - policies (list): load_scenario_policies() of rationed scenario
  #   - cpi_growth_factor (dbl): CPI growth factor
  #   - employment_shifts (num vec or NULL): Fixed employment shifts
  #   - slots (num vec): Length-4 slot counts for this year
  #   - r_start (num vec or NULL): Warm-start offer rates
  #   - prep_list (list or NULL): prepare_rationing_inputs() by type
  #
  # Returns: (list) Qd (length-4 demand hours at solved rates), offer_rates,
  #   takeup (expected, weighted children), rationed_sectors
  #----------------------------------------------------------------------------

  rationed_sectors <- which(slots > 0)

  aggs <- compute_offer_state_aggregates(P, parent_units_list, demand_params, policies,
                                         cpi_growth_factor, employment_shifts,
                                         rationed_sectors, prep_list)

  r <- solve_offer_rates(aggs$states, slots, rationed_sectors, r_start = r_start)

  Qd <- aggs$base_Qd
  takeup <- rep(0, 4)
  for (s in aggs$states) {
    w_s <- offer_state_weight(r, s$k, s$m)
    Qd <- Qd + w_s * s$Qd
    takeup <- takeup + w_s * s$takeup
  }

  if (any(!is.finite(Qd)) || any(Qd < 0)) {
    stop('solve_rationed_equilibrium_demand: non-finite or negative mixture Qd.')
  }

  list(Qd = Qd, offer_rates = r, takeup = takeup, rationed_sectors = rationed_sectors)
}



get_rationed_prob_matrix <- function(P, parent_units_df, n_children, demand_params, pu_name,
                                     policies, cpi_growth_factor, employment_shifts,
                                     offer_rates, rationed_sectors) {

  #----------------------------------------------------------------------------
  # Expected (offer-mixture) choice probabilities for one type at given offer
  # rates: p_bar = sum_s w_s(r) * p_s. Linear aggregates (sector demand,
  # employment rates) are exact functions of p_bar -- offer-aware
  # replacement for get_demand_prob_matrix() in diagnostics.
  #
  # Params:
  #   - P (num vec): Prices (length 4)
  #   - parent_units_df (df): Parent units of one type, after
  #       apply_tax_policies()
  #   - n_children (int): 1 or 2
  #   - demand_params (list): Demand parameters by type
  #   - pu_name (chr): Parent unit type name
  #   - policies (list): load_scenario_policies() of rationed scenario
  #   - cpi_growth_factor (dbl): CPI growth factor
  #   - employment_shifts (num vec or NULL): Fixed employment shifts
  #   - offer_rates (num vec): Length-4 equilibrium offer rates
  #   - rationed_sectors (int vec): Sector ids with slots > 0
  #
  # Returns: (matrix) n_units x n_choices expected probabilities
  #----------------------------------------------------------------------------

  n_choices <- if (n_children == 1) N_CHOICES_1_CHILD else N_CHOICES_2_CHILD
  p_bar <- matrix(0, nrow = nrow(parent_units_df), ncol = n_choices)

  iterate_offer_states(
    P, parent_units_df, n_children, pu_name, demand_params, policies, cpi_growth_factor,
    employment_shifts, rationed_sectors,
    callback = function(idx, p_s, k_j, m_j, s1, s2, e1, e2) {
      p_bar[idx, ] <<- p_bar[idx, ] + offer_state_weight(offer_rates, k_j, m_j) * p_s
      invisible(NULL)
    }
  )

  # Mixture of probability distributions: rows sum to 1
  stopifnot(all(abs(rowSums(p_bar) - 1.0) < 1e-8))

  p_bar
}



draw_program_offers <- function(elig1, elig2, n_children, offer_rates, rationed_sectors,
                                offer_seed = NULL) {

  #----------------------------------------------------------------------------
  # Per-child, per-sector program offers for each draw, from own RNG stream
  # (seeded apart from Gumbel shocks -- epsilon draws stay aligned with
  # baseline). Draws for every record, then masks by eligibility, so draw
  # count does not depend on eligibility.
  #
  # Params:
  #   - elig1, elig2 (lgl vec): Eligibility of each draw's child 1, child 2
  #   - n_children (int): 1 or 2
  #   - offer_rates (num vec): Length-4 equilibrium offer rates
  #   - rationed_sectors (int vec): Sector ids with slots > 0
  #   - offer_seed (int or NULL): Seed of offer stream
  #
  # Returns: (list) offers1, offers2 (int matrices, n_draws x 4, 1 = offer)
  #----------------------------------------------------------------------------

  if (!is.null(offer_seed)) {
    set.seed(offer_seed)
  }

  n <- length(elig1)
  offers1 <- matrix(0L, nrow = n, ncol = 4)
  offers2 <- matrix(0L, nrow = n, ncol = 4)
  for (j in rationed_sectors) {
    offers1[, j] <- as.integer(runif(n) < offer_rates[j]) * as.integer(elig1)
    if (n_children == 2) {
      offers2[, j] <- as.integer(runif(n) < offer_rates[j]) * as.integer(elig2)
    }
  }

  list(offers1 = offers1, offers2 = offers2)
}



get_policy_offer_draws <- function(baseline_pu, policy_pu, n_children, rationed_sectors) {

  #----------------------------------------------------------------------------
  # Policy run's offer draws matched onto baseline draws by household and
  # epsilon draw. Mechanical, distributional, poverty accounting evaluate
  # policy rules with SAME lottery draws as behavioral run.
  #
  # Params:
  #   - baseline_pu (df): Baseline collapsed parent units (with epsilon_id)
  #   - policy_pu (df): Policy collapsed parent units with offer_child*.j
  #   - n_children (int): 1 or 2
  #   - rationed_sectors (int vec): Sector ids with slots > 0
  #
  # Returns: (list) offers1, offers2 (int matrices, nrow(baseline_pu) x 4,
  #   baseline row order)
  #----------------------------------------------------------------------------

  join_keys <- c('hh_id', 'parent_unit_id', 'pseudofamily_id', 'epsilon_id')
  join_keys <- intersect(join_keys, names(baseline_pu))
  offer_cols <- c(paste0('offer_child1.', rationed_sectors),
                  if (n_children == 2) paste0('offer_child2.', rationed_sectors))

  missing_cols <- setdiff(c(join_keys, offer_cols), names(policy_pu))
  if (length(missing_cols) > 0) {
    stop('get_policy_offer_draws: policy result is missing columns: ',
         paste(missing_cols, collapse = ', '))
  }

  offers_df <- baseline_pu %>%
    select(all_of(join_keys)) %>%
    left_join(policy_pu %>% select(all_of(c(join_keys, offer_cols))), by = join_keys)

  stopifnot(nrow(offers_df) == nrow(baseline_pu))
  if (anyNA(as.matrix(offers_df[, offer_cols]))) {
    stop('get_policy_offer_draws: baseline records without matching policy offer ',
         'draws (join on ', paste(join_keys, collapse = ', '), ' failed).')
  }

  offers1 <- matrix(0L, nrow = nrow(offers_df), ncol = 4)
  offers2 <- matrix(0L, nrow = nrow(offers_df), ncol = 4)
  for (j in rationed_sectors) {
    offers1[, j] <- as.integer(offers_df[[paste0('offer_child1.', j)]])
    if (n_children == 2) offers2[, j] <- as.integer(offers_df[[paste0('offer_child2.', j)]])
  }

  list(offers1 = offers1, offers2 = offers2)
}



make_rationed_pc <- function(variants, offers, n_children) {

  #----------------------------------------------------------------------------
  # Rationed stand-in for one compute_policy_components() result: offer
  # variants plus each draw's offers. extract_matrix_at_choices() reads each
  # draw's value from variant matching offers held at chosen sectors.
  #
  # Params:
  #   - variants (list): compute_offer_variants() (or slimmed copies)
  #   - offers (list): offers1, offers2 (n_draws x 4) -- draw_program_offers()
  #       or get_policy_offer_draws()
  #   - n_children (int): 1 or 2
  #
  # Returns: (list) variants, offers1, offers2, n_children
  #----------------------------------------------------------------------------

  list(variants = variants, offers1 = offers$offers1, offers2 = offers$offers2,
       n_children = n_children)
}



offer_status_at_choices <- function(rationed_pc, choices) {

  #----------------------------------------------------------------------------
  # Whether each draw's child 1, child 2 holds an offer for sector of its
  # chosen care. Non-rationed sectors carry no offers (0 columns).
  #
  # Params:
  #   - rationed_pc (list): make_rationed_pc()
  #   - choices (int vec): Choice of each draw (length n_draws)
  #
  # Returns: (list) offered1, offered2 (lgl vecs, length n_draws)
  #----------------------------------------------------------------------------

  if (length(choices) != nrow(rationed_pc$offers1)) {
    stop('offer_status_at_choices: ', length(choices), ' choices for ',
         nrow(rationed_pc$offers1), ' offer draws.')
  }
  catalog <- get_choice_catalog(rationed_pc$n_children)

  held <- function(offers, sector) {
    out <- rep(FALSE, length(sector))
    ok <- which(!is.na(sector))
    out[ok] <- offers[cbind(ok, sector[ok])] == 1L
    out
  }

  list(
    offered1 = held(rationed_pc$offers1, catalog$child1_market_sector_id[choices]),
    offered2 = if (rationed_pc$n_children == 2) {
      held(rationed_pc$offers2, catalog$child2_market_sector_id[choices])
    } else {
      rep(FALSE, length(choices))
    }
  )
}



extract_rationed_at_choices <- function(rationed_pc, column_prefix, unit_idx, choices) {

  #----------------------------------------------------------------------------
  # Each draw's budget item at its choice, from offer variant matching offers
  # held at chosen sectors. Called by extract_matrix_at_choices().
  #
  # Params:
  #   - rationed_pc (list): make_rationed_pc()
  #   - column_prefix (chr): Budget item (see extract_matrix_at_choices())
  #   - unit_idx (int vec): Household row of each draw
  #   - choices (int vec): Choice of each draw
  #
  # Returns: (num vec) Value at chosen option, one per draw
  #----------------------------------------------------------------------------

  status <- offer_status_at_choices(rationed_pc, choices)
  key <- paste0(as.integer(status$offered1), as.integer(status$offered2))

  out <- extract_matrix_at_choices(rationed_pc$variants[['00']], column_prefix, unit_idx, choices)
  for (k in setdiff(unique(key), '00')) {
    pc_k <- rationed_pc$variants[[k]]
    if (is.null(pc_k)) {
      stop('extract_rationed_at_choices: draws hold offer variant ', k,
           ' that was not computed. Check is_child_program_eligible() against offer draws.')
    }
    m <- which(key == k)
    out[m] <- extract_matrix_at_choices(pc_k, column_prefix, unit_idx[m], choices[m])
  }
  out
}



rationed_choice_argmax <- function(alpha, V_variants, offers, unit_row, n_children) {

  #----------------------------------------------------------------------------
  # Discrete choice under rationed policy: argmax over alpha + V_state +
  # Gumbel shock, V_state assembled per draw and column from offer variants.
  # Streams shocks one column at a time, in choice order, same as unrationed
  # collapse in run_scenario() -- caller sets seed first, so draws match
  # baseline (common random numbers). argmax(alpha + V + eps) differs from
  # argmax(log p + eps) by row constant only: same choice distribution.
  #
  # Params:
  #   - alpha (matrix): n_units x n_choices matched alpha (zero column first)
  #   - V_variants (list): compute_variant_utilities() (n_units x n_choices)
  #   - offers (list): offers1, offers2 (n_draws x 4)
  #   - unit_row (int vec): Household row of each draw
  #   - n_children (int): 1 or 2
  #
  # Returns: (int vec) Choice of each draw
  #----------------------------------------------------------------------------

  catalog <- get_choice_catalog(n_children)
  j1 <- catalog$child1_market_sector_id
  j2 <- if (n_children == 2) catalog$child2_market_sector_id else NULL
  n_total <- length(unit_row)
  no_offer <- rep(FALSE, n_total)

  best_util <- rep(-Inf, n_total)
  choices <- integer(n_total)
  for (k in seq_len(nrow(catalog))) {
    a_k <- if (!is.na(j1[k])) offers$offers1[, j1[k]] == 1L else no_offer
    b_k <- if (n_children == 2 && !is.na(j2[k])) offers$offers2[, j2[k]] == 1L else no_offer

    # State-conditional utility of column k, by draw
    v_k <- V_variants[['00']][unit_row, k]
    m <- which(a_k & !b_k)
    if (length(m) > 0) v_k[m] <- V_variants[['10']][unit_row[m], k]
    m <- which(!a_k & b_k)
    if (length(m) > 0) v_k[m] <- V_variants[['01']][unit_row[m], k]
    m <- which(a_k & b_k)
    if (length(m) > 0) v_k[m] <- V_variants[['11']][unit_row[m], k]

    eps_k <- -log(-log(runif(n_total)))
    util_k <- alpha[unit_row, k] + v_k + eps_k
    better <- which(util_k > best_util)
    if (length(better) > 0L) {
      best_util[better] <- util_k[better]
      choices[better] <- k
    }
  }

  choices
}



write_rationing_diagnostics <- function(result, mechanical_effect, scenario_info, year) {

  #----------------------------------------------------------------------------
  # Writes models/equilibrium/rationing_<year>.csv for rationed scenario:
  # slots, offer rates, expected, realized, mechanical take-up side by side
  # (guards against reading mechanical line as full program cost). No-op for
  # unrationed scenarios.
  #
  # Params:
  #   - result (list): run_scenario() result of the scenario
  #   - mechanical_effect (df): compute_mechanical_fiscal_effect() (may be
  #       empty)
  #   - scenario_info (list): Scenario configuration (output path)
  #   - year (int): Simulation year
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  if (is.null(result$program_slots)) return(invisible(NULL))

  sectors <- which(result$program_slots > 0)
  mech_cols <- paste0('mechanical_program_takeup_s', sectors)
  mech_available <- nrow(mechanical_effect) > 0 && all(mech_cols %in% names(mechanical_effect))
  at <- function(x) if (is.null(x)) NA_real_ else x[sectors]

  diag_df <- tibble(
    year              = year,
    sector            = SECTOR_MAPPING$ecec_type[sectors],
    sector_id         = sectors,
    slots             = result$program_slots[sectors],
    offer_rate        = at(result$offer_rates),
    expected_takeup   = at(result$program_takeup),
    realized_takeup   = at(result$program_takeup_realized),
    mechanical_takeup = if (mech_available) as.numeric(unlist(mechanical_effect[1, mech_cols])) else NA_real_
  )

  diag_dir <- file.path(scenario_info$paths$output, 'models', 'equilibrium')
  dir.create(diag_dir, showWarnings = FALSE, recursive = TRUE)
  fwrite(diag_df, file.path(diag_dir, paste0('rationing_', year, '.csv')), na = 'NA')
  invisible(NULL)
}
