compute_policy_components <- function(parent_units_df, P, n_children, demand_params, policies,
                                       cpi_growth_factor = 1.0, choice_columns = TRUE) {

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
  # Params:
  #   - parent_units_df (df): Parent units after apply_tax_policies(), with
  #       price_wedge.* columns
  #   - P (num vec): Sector prices
  #   - n_children (int): 1 or 2
  #   - demand_params (list): Demand parameters (must have other_paid_base_price)
  #   - policies (list): load_scenario_policies()
  #   - cpi_growth_factor (dbl): CPI adjustment factor
  #   - choice_columns (logical): Also return $components, the matrices as one
  #       data frame with a column per choice (solver does not need it)
  #
  # Returns: (list) base; matrices subsidy_matrix, taxes_matrix, cdctc_matrix,
  #   ctc_matrix, transfer_matrix, Y_matrix, C_matrix, net_income_matrix;
  #   components (df)
  #----------------------------------------------------------------------------

  catalog <- get_choice_catalog(n_children)

  base <- compute_base_matrices(
    parent_units_df = parent_units_df,
    catalog = catalog,
    P = P,
    n_children = n_children,
    price_wedge.center_low = parent_units_df$price_wedge.center_low,
    price_wedge.center_high = parent_units_df$price_wedge.center_high,
    price_wedge.home = parent_units_df$price_wedge.home,
    price_wedge.other_paid = parent_units_df$price_wedge.other_paid,
    other_paid_base_price = demand_params$other_paid_base_price,
    cpi_growth_factor = cpi_growth_factor
  )

  # Pre-care taxes (cdctc = 0) by work state for demand policies that accept taxes_matrix
  pre_care <- compute_pre_care_taxes(parent_units_df, catalog)

  # Demand policies test income on AGI -- legal concept, used by stylized
  # Murray-Kaine, BBBA (Harris, 2026-12-10; MAGI test of 2026-12-04
  # reverted). Utility income stays MAGI
  subsidy_matrix <- policies$demand(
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

  tax <- compute_tax_matrices(parent_units_df, catalog, n_children, base, subsidy_matrix, policies$cdctc, pre_care)

  # Choice-dependent cash transfers
  transfer_matrix <- policies$transfer(
    parent_units_df = parent_units_df,
    catalog = catalog,
    n_children = n_children
  )

  # -- Assertions: policy outputs have correct shape ----
  # Policy functions receive and return matrices. If a policy accidentally returns
  # a vector (length n_units) instead of a matrix (n_units x n_choices), R will
  # silently recycle it. If it returns a scalar, same problem but worse.
  n_units <- nrow(parent_units_df)
  n_choices <- nrow(catalog)
  stopifnot(identical(dim(subsidy_matrix), c(n_units, n_choices)))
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

  result <- list(
    base = base,
    subsidy_matrix = subsidy_matrix,
    taxes_matrix = tax$taxes_matrix,
    cdctc_matrix = tax$cdctc_matrix,
    ctc_matrix = tax$ctc_matrix,
    transfer_matrix = transfer_matrix,
    Y_matrix = Y_matrix,
    C_matrix = C_matrix,
    net_income_matrix = Y_matrix - C_matrix
  )
  if (choice_columns) result$components <- build_final_components(result)
  result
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

    for (slot in 1:2) {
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



compute_tax_matrices <- function(parent_units_df, catalog, n_children, base, subsidy_matrix, policy_cdctc,
                                 pre_care = NULL) {

  #----------------------------------------------------------------------------
  # Taxes, child care credit, child tax credit under every choice. Works on
  # each of a unit's returns, then adds them up. Within one work state only
  # the child care credit depends on the care choice; where it uses up
  # liability, the child tax credit and the credits after it are recomputed.
  #
  # Params:
  #   - parent_units_df (df): Parent units after apply_tax_policies()
  #   - catalog (df): Choice catalog
  #   - n_children (int): 1 or 2
  #   - base (list): compute_base_matrices()
  #   - subsidy_matrix (matrix): n_units x n_choices care subsidies
  #   - policy_cdctc (fn): Child care credit (load_scenario_policies()$cdctc)
  #   - pre_care (list or NULL): Pre-care result from compute_pre_care_taxes()
  #
  # Returns: (list) taxes_matrix, cdctc_matrix, ctc_matrix
  #----------------------------------------------------------------------------

  n_units   <- nrow(parent_units_df)
  n_choices <- nrow(catalog)
  if (is.null(pre_care)) pre_care <- compute_pre_care_taxes(parent_units_df, catalog)

  taxes_matrix <- pre_care$taxes_matrix
  ctc_matrix   <- pre_care$ctc_matrix
  cdctc_matrix <- matrix(0, nrow = n_units, ncol = n_choices)
  gross    <- base$gross_ecec_cost_matrix
  net_cost <- pmax(gross - subsidy_matrix, 0)

  # Return slot claiming each child (0 = none of the unit's returns)
  child_slot <- lapply(seq_len(n_children), function(k) parent_units_df[[paste0('child_slot.', k)]])

  for (emp in EMPLOYMENT_CHOICES) {
    cols <- which(catalog$employment_choice == emp)

    for (slot in 1:2) {
      static <- function(name) parent_units_df[[paste0('r', slot, '_', name)]]
      state  <- function(name) parent_units_df[[paste0('r', slot, '_', name, '.', emp)]]
      if (all(static('filing_status') == 0)) next

      # Income tax on this return given its child care credit, for `rows`
      income_tax <- function(rows, cdctc_nonref) {
        credits <- stack_credits(
          liab_bc           = state('liab_bc')[rows],
          nonref_before_ctc = state('nonref_before_ctc')[rows],
          nonref_after_ctc  = state('nonref_after_ctc')[rows],
          cdctc_nonref      = cdctc_nonref,
          ctc_qc            = state('ctc_qc')[rows],
          ctc_odc           = state('ctc_odc')[rows],
          ctc_ref_cap       = state('ctc_ref_cap')[rows]
        )
        ctc <- credits$ctc_nonref + credits$ctc_ref
        list(
          ctc = ctc,
          tax = state('liab_bc')[rows] + state('liab_other')[rows] - state('eitc')[rows] - credits$nonref_used - ctc
        )
      }

      plain <- pre_care$plain[[emp]][[slot]]

      # With it: returns that claim a child and file
      claims  <- Reduce(`+`, lapply(child_slot, function(x) as.integer(x == slot)))
      rows    <- which(claims > 0 & state('filer') > 0 & static('filing_status') > 0)
      if (length(rows) == 0) next

      expenses <- net_cost[rows, cols, drop = FALSE]
      if (n_children == 2) {
        # Return claims one of unit's two children: that child's share of cost
        for (k in 1:2) {
          part <- which(claims[rows] == 1 & child_slot[[k]][rows] == slot)
          if (length(part) == 0) next
          child_cost <- if (k == 1) base$child1_cost_matrix else base$child2_cost_matrix
          total <- gross[rows[part], cols, drop = FALSE]
          share <- child_cost[rows[part], cols, drop = FALSE] / pmax(total, 1e-9)
          expenses[part, ] <- expenses[part, , drop = FALSE] * share
        }
      }

      credit <- policy_cdctc(
        expenses = expenses,
        state = list(
          agi           = state('agi')[rows],
          earned_limit  = state('earned_limit')[rows],
          filer         = state('filer')[rows],
          filing_status = static('filing_status')[rows],
          # Count the unit's modeled children under 5 claimed on this return
          n_children    = claims[rows]
        ),
        tax_room = pmax(state('liab_bc') - state('nonref_before_cdctc'), 0)[rows]
      )
      stopifnot(identical(dim(credit$nonref + credit$ref), c(length(rows), length(cols))))
      cdctc_matrix[rows, cols] <- cdctc_matrix[rows, cols] + credit$nonref + credit$ref

      # Where a nonrefundable credit used liability, less is left for others
      if (is.matrix(credit$nonref)) {
        used <- which(rowSums(credit$nonref) > 0)
        if (length(used) > 0) {
          with_cdctc <- income_tax(rows[used], credit$nonref[used, , drop = FALSE])
          taxes_matrix[rows[used], cols] <- taxes_matrix[rows[used], cols] + (with_cdctc$tax - plain$tax[rows[used]])
          ctc_matrix[rows[used], cols]   <- ctc_matrix[rows[used], cols] + (with_cdctc$ctc - plain$ctc[rows[used]])
        }
      }
    }
  }

  list(taxes_matrix = taxes_matrix, cdctc_matrix = cdctc_matrix, ctc_matrix = ctc_matrix)
}
