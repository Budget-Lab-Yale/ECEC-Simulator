compute_policy_components <- function(parent_units_df, P, n_children, demand_params, policies,
                                       cpi_growth_factor = 1.0, fixed = NULL) {

  #----------------------------------------------------------------------------
  # A household's budget under every choice: base matrices -> demand subsidy ->
  # taxes and child care credit -> cash transfers -> income, care cost. The
  # one place this arithmetic is done -- calibration, equilibrium solve, and
  # all output accounting call it.
  #
  #   taxes = federal income and payroll tax less child tax and earned income
  #           credits. The child care credit is NOT in taxes
  #   C  = gross care cost - subsidy - child care credit
  #   Y  = MAGI - taxes + transfer
  #   NI = Y - C
  #
  # The parts that do not depend on prices (AGI and MAGI by choice, taxes
  # before the child care credit, cash transfers, each return's tax inputs)
  # come from prepare_policy_fixed_cache(). The equilibrium solver builds that
  # once per type and scenario and passes it in; other callers leave fixed
  # NULL and it is built here, so every caller runs the same arithmetic.
  #
  # Params:
  #   - parent_units_df (df): Parent units after apply_tax_policies(), with
  #       price_wedge.* columns
  #   - P (num vec): Sector prices
  #   - n_children (int): 1 or 2
  #   - demand_params (list): Demand parameters (must have other_paid_base_price)
  #   - policies (list): load_scenario_policies()
  #   - cpi_growth_factor (dbl): CPI adjustment factor
  #   - fixed (list or NULL): prepare_policy_fixed_cache() for exactly these
  #       rows, in this order, and these policies; NULL to build it here
  #
  # Returns: (list) base; matrices subsidy_matrix (pair total),
  #   subsidy_child1_matrix and subsidy_child2_matrix (by child; child 2 NULL
  #   for one-child units), taxes_matrix, cdctc_matrix, ctc_matrix,
  #   transfer_matrix, Y_matrix, C_matrix, net_income_matrix
  #----------------------------------------------------------------------------

  if (is.null(fixed)) {
    fixed <- prepare_policy_fixed_cache(parent_units_df, n_children, demand_params, policies, cpi_growth_factor)
  } else if (fixed$n_units != nrow(parent_units_df) || fixed$n_children != n_children ||
             !identical(fixed$cpi_growth_factor, cpi_growth_factor) ||
             !identical(fixed$other_paid_base_price, demand_params$other_paid_base_price)) {
    stop('compute_policy_components: the fixed cache was built for other parent units, ',
         'children count, CPI factor or Other Paid price. Rebuild it with prepare_policy_fixed_cache().')
  }
  catalog <- fixed$catalog

  base <- compute_base_matrices(
    parent_units_df = parent_units_df,
    catalog = catalog,
    P = P,
    n_children = n_children,
    price_wedge.center_low = parent_units_df$price_wedge.center_low,
    price_wedge.center_high = parent_units_df$price_wedge.center_high,
    price_wedge.home = parent_units_df$price_wedge.home,
    agi_matrix = fixed$agi_matrix,
    magi_matrix = fixed$magi_matrix,
    other_paid_cost = fixed$other_paid_cost,
    wedge_by_hours = get_hours_wedges(parent_units_df)
  )

  # Pre-care taxes (cdctc = 0) by work state for demand policies that accept taxes_matrix
  pre_care <- fixed$pre_care

  # Demand policies test income on AGI -- legal concept, used by stylized
  # Murray-Kaine, BBBA (Harris, 2026-12-10; MAGI test of 2026-12-04
  # reverted). Utility income stays MAGI. Policies return the subsidy by
  # child (list(child1, child2)) or, the older interface, the pair total
  demand_out <- policies$demand(
    parent_units_df = parent_units_df,
    catalog = catalog,
    P = P,
    n_children = n_children,
    agi_matrix = base$agi_matrix,
    taxes_matrix = pre_care$taxes_matrix,
    gross_ecec_cost_matrix = base$gross_ecec_cost_matrix,
    child1_cost_matrix = base$child1_cost_matrix,
    child2_cost_matrix = base$child2_cost_matrix
  )
  subsidy <- demand_subsidy_by_child(demand_out, base, n_children)
  subsidy_matrix <- subsidy$total

  tax <- compute_tax_matrices(base, subsidy, policies$cdctc, pre_care, fixed$tax_slots)

  # Choice-dependent cash transfers (do not depend on prices)
  transfer_matrix <- fixed$transfer_matrix

  # -- Assertions: policy outputs have correct shape ----
  # Policy functions receive and return matrices. If a policy accidentally returns
  # a vector (length n_units) instead of a matrix (n_units x n_choices), R will
  # silently recycle it. If it returns a scalar, same problem but worse.
  n_units <- nrow(parent_units_df)
  n_choices <- nrow(catalog)
  stopifnot(identical(dim(subsidy_matrix), c(n_units, n_choices)))
  if (n_children == 2) {
    stopifnot(identical(dim(subsidy$child1), c(n_units, n_choices)),
              identical(dim(subsidy$child2), c(n_units, n_choices)))
  }
  stopifnot(identical(dim(transfer_matrix), c(n_units, n_choices)))

  # If a policy is active (non-zero subsidies exist), they should vary across
  # households (catches the ifelse() scalar-broadcast bug)
  if (n_units > 1 && any(subsidy_matrix > 0)) {
    nonzero_col <- which(colSums(subsidy_matrix) > 0)[1]
    if (!is.na(nonzero_col)) {
      stopifnot(sd(subsidy_matrix[subsidy_matrix[, nonzero_col] > 0, nonzero_col]) > 0 ||
                sum(subsidy_matrix[, nonzero_col] > 0) <= 1)
    }
  }

  # Transfers are cash, so part of income; the child care credit offsets the
  # cost of care
  Y_matrix <- base$magi_matrix - tax$taxes_matrix + transfer_matrix
  C_matrix <- base$gross_ecec_cost_matrix - subsidy_matrix - tax$cdctc_matrix

  list(
    base = base,
    subsidy_matrix = subsidy_matrix,
    subsidy_child1_matrix = subsidy$child1,
    subsidy_child2_matrix = subsidy$child2,
    taxes_matrix = tax$taxes_matrix,
    cdctc_matrix = tax$cdctc_matrix,
    ctc_matrix = tax$ctc_matrix,
    transfer_matrix = transfer_matrix,
    Y_matrix = Y_matrix,
    C_matrix = C_matrix,
    net_income_matrix = Y_matrix - C_matrix
  )
}



demand_subsidy_by_child <- function(demand_out, base, n_children) {

  #----------------------------------------------------------------------------
  # Reads a demand policy's output into the pair total and the subsidy by
  # child. Two forms are accepted:
  #   - list(child1 = , child2 = ): the subsidy of each child (child2 NULL or
  #     zero for one-child units). The total is child1 + child2. All policies
  #     in config/policy_demand/ return this form.
  #   - a matrix: the pair total (the interface before Dec 2026). It is split
  #     between the children by their shares of gross cost, which is right
  #     only for subsidies proportional to cost; a note says so once per
  #     session.
  #
  # Params:
  #   - demand_out (list or matrix): do_demand_policy() output
  #   - base (list): compute_base_matrices() (child1/child2_cost_matrix)
  #   - n_children (int): 1 or 2
  #
  # Returns: (list) total, child1, child2 -- n_units x n_choices matrices
  #   (child2 NULL for one-child units)
  #----------------------------------------------------------------------------

  if (is.list(demand_out) && !is.data.frame(demand_out)) {
    if (!('child1' %in% names(demand_out)) || !is.matrix(demand_out$child1)) {
      stop('do_demand_policy() returned a list without a child1 matrix. Return ',
           'list(child1 = , child2 = ) (subsidy by child) or one matrix (pair total).')
    }
    child1 <- demand_out$child1
    child2 <- demand_out$child2
    if (n_children == 1) {
      if (!is.null(child2) && any(child2 != 0)) {
        stop('do_demand_policy() returned a non-zero child2 subsidy for one-child units.')
      }
      return(list(total = child1, child1 = child1, child2 = NULL))
    }
    if (!is.matrix(child2) || !identical(dim(child2), dim(child1))) {
      stop('do_demand_policy() returned no child2 matrix (or one of another size) for ',
           'two-child units. Return list(child1 = , child2 = ) with both n_units x n_choices.')
    }
    return(list(total = child1 + child2, child1 = child1, child2 = child2))
  }

  if (!is.matrix(demand_out)) {
    stop('do_demand_policy() must return list(child1 = , child2 = ) or a matrix, not a ',
         class(demand_out)[1], '.')
  }

  # Pair total only: split by gross-cost share (approach A)
  if (n_children == 1) {
    return(list(total = demand_out, child1 = demand_out, child2 = NULL))
  }
  if (!isTRUE(.demand_subsidy_notes$matrix_shown)) {
    cat('Note: the demand policy returns only the pair-total subsidy; it is split between',
        'the two children by their shares of gross cost. Return list(child1 = , child2 = )',
        'for subsidies that differ by child (age, sector).\n')
    .demand_subsidy_notes$matrix_shown <- TRUE
  }
  by_child <- split_subsidy_by_cost(demand_out, base$child1_cost_matrix, base$child2_cost_matrix)
  list(total = demand_out, child1 = by_child$child1, child2 = by_child$child2)
}



# Session flags for one-time notes in demand_subsidy_by_child()
.demand_subsidy_notes <- new.env()



child_oop_matrices <- function(pc, n_children) {

  #----------------------------------------------------------------------------
  # Splits each choice's out-of-pocket care cost (C = gross - subsidy -
  # CDCTC, per pseudofamily) between the two children (approach B, Dec
  # 2026): child k pays its gross cost, less its own demand subsidy, less
  # its part of the child care credit. The credit is split by each child's
  # share of net-of-subsidy expenses n_k = max(gross_k - subsidy_k, 0), the
  # expenses the credit is computed on, so
  #
  #   OOP_k = n_k / (n_1 + n_2) * C = gross_k - subsidy_k - n_k / (n_1 + n_2) * CDCTC
  #
  # whenever no child's subsidy exceeds its cost (true of every policy in
  # config/policy_demand/). With zero subsidies (calibration) n_k = gross_k
  # and this is bit for bit the earlier gross-cost-share split (approach A).
  # Used for the budget term of 3+ child families and the center-only price
  # perturbation of the calibration (calibration redesign memo, 2.7).
  #
  # Known limitations:
  #   - The credit is split at the pair level by expense shares. A pair whose
  #     children are claimed on two returns with different credit rates (or
  #     one child on no return) gets the pair's credit split by expenses,
  #     not each return's credit assigned to its own child.
  #   - Credits of 3+ child families are computed per pair of children (each
  #     pair row's own returns and expenses), as everywhere in the model.
  #   - Family-level copays are allocated between children by the demand
  #     policy (see each file in config/policy_demand/).
  #
  # Params:
  #   - pc (list): compute_policy_components() output (C_matrix, base child
  #       costs, subsidy_child1/2_matrix; missing subsidies count as zero)
  #   - n_children (int): Number of children (1 or 2)
  #
  # Returns: (list) child1, child2 -- n_units x n_choices out-of-pocket cost
  #   by child (child2 NULL for one-child units); child1 + child2 = C
  #----------------------------------------------------------------------------

  C <- pc$C_matrix
  if (n_children == 1) {
    return(list(child1 = C, child2 = NULL))
  }

  # Each child's net-of-subsidy expenses
  n1 <- pc$base$child1_cost_matrix
  n2 <- pc$base$child2_cost_matrix
  if (!is.null(pc$subsidy_child1_matrix)) n1 <- pmax(n1 - pc$subsidy_child1_matrix, 0)
  if (!is.null(pc$subsidy_child2_matrix)) n2 <- pmax(n2 - pc$subsidy_child2_matrix, 0)
  n <- n1 + n2

  # Share of child 1; 1/2 when neither child has expenses left
  s1 <- ifelse(n > 0, n1 / pmax(n, 1e-9), 0.5)
  list(child1 = s1 * C, child2 = (1 - s1) * C)
}



prepare_policy_fixed_cache <- function(parent_units_df, n_children, demand_params, policies,
                                       cpi_growth_factor = 1.0) {

  #----------------------------------------------------------------------------
  # Precomputes everything in compute_policy_components() that does not depend
  # on market prices: AGI/MAGI matrices, exogenous Other Paid care costs,
  # pre-care taxes/CTC, cash transfers, and per-return tax inputs. Built once
  # per parent unit type before the solver runs so L-BFGS-B only recomputes
  # price-dependent care costs, subsidies, and CDCTC on each evaluation.
  # Tied to this exact row order and policy set; rebuild if either changes.
  #
  # Params:
  #   - parent_units_df (df): Parent units after apply_tax_policies(), with
  #       price_wedge.* columns
  #   - n_children (int): 1 or 2
  #   - demand_params (list): Demand parameters (must have other_paid_base_price)
  #   - policies (list): load_scenario_policies()
  #   - cpi_growth_factor (dbl): CPI adjustment factor
  #
  # Returns: (list) n_units, n_children, cpi_growth_factor,
  #   other_paid_base_price, catalog, agi_matrix, magi_matrix, other_paid_cost,
  #   pre_care, tax_slots, transfer_matrix
  #----------------------------------------------------------------------------

  catalog <- get_choice_catalog(n_children)
  employment_choices <- catalog$employment_choice

  pre_care <- compute_pre_care_taxes(parent_units_df, catalog)

  list(
    n_units               = nrow(parent_units_df),
    n_children            = n_children,
    cpi_growth_factor     = cpi_growth_factor,
    other_paid_base_price = demand_params$other_paid_base_price,
    catalog               = catalog,
    agi_matrix            = build_employment_matrix(parent_units_df, employment_choices, 'agi'),
    magi_matrix           = build_employment_matrix(parent_units_df, employment_choices, 'magi'),
    other_paid_cost       = compute_other_paid_cost(
      catalog                = catalog,
      n_children             = n_children,
      price_wedge.other_paid = parent_units_df$price_wedge.other_paid,
      other_paid_base_price  = demand_params$other_paid_base_price,
      cpi_growth_factor      = cpi_growth_factor,
      wedge_by_hours         = get_hours_wedges(parent_units_df, 'other_paid')
    ),
    pre_care              = pre_care,
    tax_slots             = prepare_tax_slots(parent_units_df, catalog, n_children, pre_care),
    transfer_matrix       = policies$transfer(
      parent_units_df = parent_units_df,
      catalog         = catalog,
      n_children      = n_children
    )
  )
}



compute_pre_care_taxes <- function(parent_units_df, catalog) {

  #----------------------------------------------------------------------------
  # Taxes and child tax credit before any child care credit (cdctc_nonref = 0),
  # evaluated once per (work state, return slot) and broadcast to choices.
  # Shared by demand policy calls (taxes_matrix) and compute_tax_matrices().
  #
  # Params:
  #   - parent_units_df (df): Parent units after apply_tax_policies()
  #   - catalog (df): Choice catalog
  #
  # Returns: (list) taxes_matrix, ctc_matrix, plain (per emp x slot vectors)
  #----------------------------------------------------------------------------

  n_units   <- nrow(parent_units_df)
  n_choices <- nrow(catalog)
  if (!('r1_ctc_qc.none' %in% names(parent_units_df))) {
    stop('compute_policy_components: parent units have no credits yet. Run apply_tax_policies() first.')
  }

  taxes_matrix <- ctc_matrix <- matrix(0, nrow = n_units, ncol = n_choices)
  plain <- list()

  for (emp in EMPLOYMENT_CHOICES) {
    cols <- which(catalog$employment_choice == emp)
    unit_tax <- parent_units_df[[paste0('payroll_tax.', emp)]] + parent_units_df[[paste0('policy_tax_adj.', emp)]]
    unit_ctc <- numeric(n_units)
    plain[[emp]] <- list()

    for (slot in tax_return_slots(parent_units_df)) {
      static <- function(name) parent_units_df[[paste0('r', slot, '_', name)]]
      state  <- function(name) parent_units_df[[paste0('r', slot, '_', name, '.', emp)]]
      if (all(static('filing_status') == 0)) next

      credits <- stack_credits(
        liab_bc           = state('liab_bc'),
        nonref_before_ctc = state('nonref_before_ctc'),
        nonref_after_ctc  = state('nonref_after_ctc'),
        cdctc_nonref      = 0,
        ctc_qc            = state('ctc_qc'),
        ctc_odc           = state('ctc_odc'),
        ctc_ref_cap       = state('ctc_ref_cap')
      )
      ctc <- credits$ctc_nonref + credits$ctc_ref
      tax <- state('liab_bc') + state('liab_other') - state('eitc') - credits$nonref_used - ctc
      plain[[emp]][[slot]] <- list(ctc = ctc, tax = tax)
      unit_tax <- unit_tax + tax
      unit_ctc <- unit_ctc + ctc
    }

    taxes_matrix[, cols] <- unit_tax
    ctc_matrix[, cols]   <- unit_ctc
  }

  list(taxes_matrix = taxes_matrix, ctc_matrix = ctc_matrix, plain = plain)
}



prepare_tax_slots <- function(parent_units_df, catalog, n_children, pre_care) {

  #----------------------------------------------------------------------------
  # Extracts and packs each (work state, tax-return slot) slice of tax inputs
  # once so compute_tax_matrices() does not re-slice parent_units_df on every
  # price evaluation. Only keeps slots where at least one return claims a child
  # (and can therefore claim CDCTC).
  #
  # Also precomputes room_before_cdctc, ctc_total, and shortcut_ok in the same
  # arithmetic order as stack_credits(), letting compute_tax_matrices() skip
  # stack_credits() for returns with plenty of tax liability.
  #
  # Params:
  #   - parent_units_df (df): Parent units after apply_tax_policies()
  #   - catalog (df): Choice catalog
  #   - n_children (int): 1 or 2
  #   - pre_care (list): compute_pre_care_taxes()
  #
  # Returns: (list) one entry per work state and slot with cols, rows, parts
  #   (for two-child units: by child, positions in rows of returns claiming
  #   only that child), state and tax_room (calc_cdctc() inputs), the
  #   stack_credits() inputs, liab_other, eitc, plain_tax, plain_ctc,
  #   room_before_cdctc, ctc_total, shortcut_ok -- vectors over rows
  #----------------------------------------------------------------------------

  tax_slots <- list()

  # Return slot claiming each child (0 = none of the unit's returns)
  child_slot <- lapply(seq_len(n_children), function(k) parent_units_df[[paste0('child_slot.', k)]])

  for (emp in EMPLOYMENT_CHOICES) {
    cols <- which(catalog$employment_choice == emp)

    for (slot in tax_return_slots(parent_units_df)) {
      static <- function(name) parent_units_df[[paste0('r', slot, '_', name)]]
      state  <- function(name) parent_units_df[[paste0('r', slot, '_', name, '.', emp)]]
      if (all(static('filing_status') == 0)) next

      # Returns that claim a child
      claims <- Reduce(`+`, lapply(child_slot, function(x) as.integer(x == slot)))
      rows   <- which(claims > 0 & static('filing_status') > 0)
      if (length(rows) == 0) next

      # Return claims one of unit's two children: positions in rows, by child
      parts <- list()
      if (n_children == 2) {
        for (k in 1:2) {
          part <- which(claims[rows] == 1 & child_slot[[k]][rows] == slot)
          if (length(part) > 0) parts[[k]] <- part
        }
      }

      plain <- pre_care$plain[[emp]][[slot]]

      liab_bc           <- state('liab_bc')[rows]
      nonref_before_ctc <- state('nonref_before_ctc')[rows]
      nonref_after_ctc  <- state('nonref_after_ctc')[rows]
      ctc_qc            <- state('ctc_qc')[rows]
      ctc_odc           <- state('ctc_odc')[rows]
      plain_tax         <- plain$tax[rows]
      plain_ctc         <- plain$ctc[rows]
      ctc_total         <- ctc_qc + ctc_odc

      tax_slots[[length(tax_slots) + 1]] <- list(
        cols              = cols,
        rows              = rows,
        parts             = parts,
        state             = list(
          agi           = state('agi')[rows],
          earned_limit  = state('earned_limit')[rows],
          filing_status = static('filing_status')[rows],
          # Count the unit's modeled children under 5 claimed on this return
          n_children    = claims[rows]
        ),
        tax_room          = pmax(state('liab_bc') - state('nonref_before_cdctc'), 0)[rows],
        liab_bc           = liab_bc,
        nonref_before_ctc = nonref_before_ctc,
        nonref_after_ctc  = nonref_after_ctc,
        ctc_qc            = ctc_qc,
        ctc_odc           = ctc_odc,
        ctc_ref_cap       = state('ctc_ref_cap')[rows],
        liab_other        = state('liab_other')[rows],
        eitc              = state('eitc')[rows],
        plain_tax         = plain_tax,
        plain_ctc         = plain_ctc,
        # Precomputed in stack_credits()'s exact subtraction order for the
        # liability-headroom check in compute_tax_matrices()
        room_before_cdctc = liab_bc - nonref_before_ctc,
        ctc_total         = ctc_total,
        # Finite, non-negative credit inputs, finite taxes without the credit
        shortcut_ok       = is.finite(liab_bc) & is.finite(nonref_before_ctc) & is.finite(nonref_after_ctc) &
                            is.finite(ctc_total) & is.finite(plain_tax) & is.finite(plain_ctc) &
                            nonref_before_ctc >= 0 & nonref_after_ctc >= 0 & ctc_qc >= 0 & ctc_odc >= 0
      )
    }
  }

  tax_slots
}



compute_tax_matrices <- function(base, subsidy, policy_cdctc, pre_care, tax_slots) {

  #----------------------------------------------------------------------------
  # Taxes, child care credit, child tax credit under every choice. Works on
  # each of a unit's returns, then adds them up. Within one work state only
  # the child care credit depends on the care choice; where it uses up
  # liability, the child tax credit and the credits after it are recomputed.
  #
  # Most families have enough tax liability that their nonrefundable CDCTC
  # cannot crowd out CTC or other downstream credits. We test each return's
  # largest CDCTC across choices against three headroom inequalities (matching
  # stack_credits()'s exact subtraction order) and only re-run stack_credits()
  # for returns where liability is tight; everyone else keeps pre_care taxes/CTC.
  #
  # A return that claims one of a unit's two children counts that child's
  # share of the pair's net-of-subsidy expenses, the share computed from
  # each child's own cost less its own subsidy (approach B). With zero
  # subsidies this is the child's share of gross cost, as before.
  #
  # Params:
  #   - base (list): compute_base_matrices()
  #   - subsidy (list): demand_subsidy_by_child() -- total, child1, child2
  #       (n_units x n_choices care subsidies)
  #   - policy_cdctc (fn): Child care credit (load_scenario_policies()$cdctc)
  #   - pre_care (list): compute_pre_care_taxes()
  #   - tax_slots (list): prepare_tax_slots() for the same parent units
  #
  # Returns: (list) taxes_matrix, cdctc_matrix, ctc_matrix
  #----------------------------------------------------------------------------

  taxes_matrix <- pre_care$taxes_matrix
  ctc_matrix   <- pre_care$ctc_matrix
  cdctc_matrix <- matrix(0, nrow = nrow(taxes_matrix), ncol = ncol(taxes_matrix))
  gross        <- base$gross_ecec_cost_matrix
  subsidy_matrix <- subsidy$total

  # Care cost net of subsidy, floored at 0 (skip subtraction when subsidies are all 0)
  no_subsidy <- length(subsidy_matrix) > 0 && isTRUE(all(range(subsidy_matrix) == 0))
  net_cost <- if (!no_subsidy) {
    pmax(gross - subsidy_matrix, 0)
  } else if (isTRUE(min(gross) >= 0)) {
    gross
  } else {
    pmax(gross, 0)
  }

  for (ts in tax_slots) {
    rows <- ts$rows
    cols <- ts$cols

    expenses <- net_cost[rows, cols, drop = FALSE]

    # Return claims one of unit's two children: that child's share of the
    # net-of-subsidy expenses (gross cost share when there are no subsidies)
    for (k in seq_along(ts$parts)) {
      part <- ts$parts[[k]]
      if (is.null(part)) next
      r <- rows[part]
      if (no_subsidy) {
        child_cost <- if (k == 1) base$child1_cost_matrix else base$child2_cost_matrix
        share <- child_cost[r, cols, drop = FALSE] / pmax(gross[r, cols, drop = FALSE], 1e-9)
      } else {
        n1 <- pmax(base$child1_cost_matrix[r, cols, drop = FALSE] - subsidy$child1[r, cols, drop = FALSE], 0)
        n2 <- pmax(base$child2_cost_matrix[r, cols, drop = FALSE] - subsidy$child2[r, cols, drop = FALSE], 0)
        share <- (if (k == 1) n1 else n2) / pmax(n1 + n2, 1e-9)
      }
      expenses[part, ] <- expenses[part, , drop = FALSE] * share
    }

    credit <- policy_cdctc(
      expenses = expenses,
      state    = ts$state,
      tax_room = ts$tax_room
    )
    stopifnot(identical(dim(credit$nonref + credit$ref), c(length(rows), length(cols))))
    cdctc_matrix[rows, cols] <- cdctc_matrix[rows, cols] + credit$nonref + credit$ref

    # Where a nonrefundable credit used liability, less is left for others
    if (!is.matrix(credit$nonref)) next
    nonref <- credit$nonref

    if (isTRUE(min(nonref) >= 0)) {
      # Largest nonrefundable CDCTC across choices for each return (no NAs here)
      row_max <- matrixStats::rowMaxs(nonref)

      # Most families have enough tax liability that even their largest CDCTC
      # (c_max) cannot crowd out CTC or other nonrefundable credits. Check all
      # three headroom inequalities in stack_credits()'s exact subtraction order
      # and only re-run stack_credits() where liability is tight.
      used <- which(row_max > 0)
      c_max <- row_max[used]
      room  <- ts$room_before_cdctc[used] - c_max
      unchanged <- ts$shortcut_ok[used] &
                   room >= ts$ctc_total[used] &
                   room - ts$ctc_total[used] >= ts$nonref_after_ctc[used] &
                   ts$liab_bc[used] - c_max >= ts$nonref_before_ctc[used]
      redo <- used[!unchanged]
    } else {
      redo <- which(rowSums(nonref) > 0)
    }
    if (length(redo) == 0) next

    # Income tax on these returns given their child care credit
    credits <- stack_credits(
      liab_bc           = ts$liab_bc[redo],
      nonref_before_ctc = ts$nonref_before_ctc[redo],
      nonref_after_ctc  = ts$nonref_after_ctc[redo],
      cdctc_nonref      = nonref[redo, , drop = FALSE],
      ctc_qc            = ts$ctc_qc[redo],
      ctc_odc           = ts$ctc_odc[redo],
      ctc_ref_cap       = ts$ctc_ref_cap[redo]
    )
    ctc <- credits$ctc_nonref + credits$ctc_ref
    tax <- ts$liab_bc[redo] + ts$liab_other[redo] - ts$eitc[redo] - credits$nonref_used - ctc

    taxes_matrix[rows[redo], cols] <- taxes_matrix[rows[redo], cols] + (tax - ts$plain_tax[redo])
    ctc_matrix[rows[redo], cols]   <- ctc_matrix[rows[redo], cols] + (ctc - ts$plain_ctc[redo])
  }

  list(taxes_matrix = taxes_matrix, cdctc_matrix = cdctc_matrix, ctc_matrix = ctc_matrix)
}
