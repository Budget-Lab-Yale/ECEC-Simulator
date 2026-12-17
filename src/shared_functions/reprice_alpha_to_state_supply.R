#------------------------------------------------------------------------------
# reprice_alpha_to_state_supply.R
#
# State runs (env var ECEC_STATE_ALPHA_PRICE, read in config.R; default 'state';
# 'national' = off). Rebuilds a state's stored alpha at
# state's own 2019 supply prices before demand re-anchoring.
#
# Problem: calibration (2a) builds alpha = log p0 - V at NATIONAL supply
# prices (national NSECE yaml). State run prices care at state wages +
# staffing (config/state/supply/<ST>_<year>.yaml), and demand re-anchoring
# (adjust_alpha_for_state.R) shifts stored alpha using p0 only, so state's
# base-year model sits at national prices while state supply sits at state
# prices -- first simulated year jumps by state-vs-national price gap.
#
# Fix: alpha_state = log p0 - V_state, V_state = V at state base-year supply
# prices (state staffing %*% wages + residual; at base year labor = L_0, so
# equilibrium price = supply price). Wedge, p0, beta, rho unchanged. Net
# income at both price sets from compute_policy_components() on base-year
# units with calibration-year tax shells, baseline policies -- care cost,
# child care credit, credit stacking all move with price. Stored alpha is
# normalised to choice 1, so
#   alpha_state[, j] = alpha[, j] + dV[, j] - dV[, 1],  dV = V_nat - V_state.
#
# Check: net income rebuilt at national prices must equal calibration's
# Y.k - C.k (estimation/data/calibration_<type>_<year>.csv; skipped for
# sub-state geographies: own wedges). Identity check:
# softmax(alpha_state + V_state) = p0. Frozen-base-year check
# (check_state_base_year()): after re-anchoring, sector hours at state V equal
# demand adjustment's sector hours -- base-year labor L_0.
#
# Called from: 3a (initialize_simulation, state contexts)
#------------------------------------------------------------------------------



get_state_alpha_price_mode <- function() {

  #----------------------------------------------------------------------------
  # Active mode -- global state_alpha_price_mode (config.R), else env var
  # ECEC_STATE_ALPHA_PRICE, else 'state'.
  #
  # Returns: (chr) 'state' (default) | 'national' (off: alpha at national prices)
  #----------------------------------------------------------------------------

  m <- if (exists('state_alpha_price_mode', envir = globalenv())) {
    get('state_alpha_price_mode', envir = globalenv())
  } else {
    Sys.getenv('ECEC_STATE_ALPHA_PRICE', 'state')
  }
  if (identical(m, '')) m <- 'state'
  if (!m %in% c('national', 'state')) {
    stop('ECEC_STATE_ALPHA_PRICE = "', m, '" unknown. Use state (default) or national.')
  }
  m
}



state_base_supply_prices <- function(supply_params) {

  #----------------------------------------------------------------------------
  # Base-year supply prices by sector, as calibration (2a) builds them: unit
  # labor cost (get_labor_cost_matrix() %*% w -- staffing x Stanford labor
  # cost multipliers, M absent -> staffing alone) + per-unit residual
  # (delta_0); sector 1 (unpaid center) = 0.
  #
  # Params:
  #   - supply_params (list): L_req (4 x 2), optional M (4 x 2), w (2),
  #       delta_0 (4, NA = no residual) -- parse_supply_params_yaml(), 3a
  #
  # Returns: (num vec) length 4, SECTOR_MAPPING order
  #----------------------------------------------------------------------------

  unit_costs <- as.vector(get_labor_cost_matrix(supply_params) %*% supply_params$w)
  delta_0 <- supply_params$delta_0
  delta_0[is.na(delta_0)] <- 0
  P <- unit_costs + delta_0
  P[1] <- 0
  P
}



reprice_alpha_rows <- function(alpha, p0, beta, rho, NI_nat, NI_state, label = '') {

  #----------------------------------------------------------------------------
  # Alpha update for one type's rows: alpha_state[, j] = alpha[, j] + dV[, j]
  # - dV[, 1], dV = V_nat - V_state (stored alpha normalised to choice 1).
  # Stops when softmax(alpha_state + V_state) misses p0.
  #
  # Params:
  #   - alpha (matrix): stored alpha rows (n x K-1)
  #   - p0 (matrix): base-year probabilities (n x K)
  #   - beta, rho (dbl): demand parameters (2a, full precision)
  #   - NI_nat, NI_state (matrix): net income at national, state prices (n x K)
  #   - label (chr): label for messages
  #
  # Returns: (list) alpha (n x K-1), V_state (n x K), dV (n x K), id_err (dbl)
  #----------------------------------------------------------------------------

  V_state <- compute_V_crra(NI_state, beta, rho)
  dV <- compute_V_crra(NI_nat, beta, rho) - V_state
  alpha_new <- alpha + dV[, -1, drop = FALSE] - dV[, 1]
  id_err <- max(abs(compute_probs_from_alpha(alpha_new, V_state) - p0))
  if (id_err > 1e-6) {
    stop(label, ': repriced alpha does not reproduce p0 at state prices (max gap ',
         signif(id_err, 3), ').')
  }
  list(alpha = alpha_new, V_state = V_state, dV = dV, id_err = id_err)
}



calibration_net_income <- function(calibration_data_dir, pu_type, calibration_year,
                                   row_ids, K, label = '') {

  #----------------------------------------------------------------------------
  # Calibration's net income Y.k - C.k (estimation/data/calibration_<type>_
  # <year>.csv) in row_ids order. Stops on missing file, missing rows.
  #
  # Params:
  #   - calibration_data_dir (chr): estimation/data
  #   - pu_type (chr): 'c1' | 'c2plus'
  #   - calibration_year (int): calibration year
  #   - row_ids (df): hh_id, parent_unit_id, optional pseudofamily_id
  #   - K (int): choices
  #   - label (chr): label for messages
  #
  # Returns: (matrix) n x K net income
  #----------------------------------------------------------------------------

  csv_path <- file.path(calibration_data_dir, paste0('calibration_', pu_type, '_', calibration_year, '.csv'))
  if (!file.exists(csv_path)) {
    stop('ECEC_STATE_ALPHA_PRICE=state: ', csv_path, ' missing. The check of the state-price ',
         'alpha needs the calibration data (Y, C by choice) of the interface.')
  }
  y_cols <- paste0('Y.', seq_len(K))
  c_cols <- paste0('C.', seq_len(K))
  cal <- as.data.frame(data.table::fread(csv_path, select = c(names(row_ids), y_cols, c_cols)))
  ci <- match(row_key(row_ids), row_key(cal))
  if (anyNA(ci)) {
    stop(label, ': ', sum(is.na(ci)), ' alpha rows missing from ', basename(csv_path), '.')
  }
  as.matrix(cal[ci, y_cols]) - as.matrix(cal[ci, c_cols])
}



row_key <- function(df) {

  # hh|pu|pseudofamily key; pseudofamily 1 when column absent
  pf <- if ('pseudofamily_id' %in% names(df)) df[['pseudofamily_id']] else rep(1L, nrow(df))
  paste(df[['hh_id']], df[['parent_unit_id']], pf, sep = '|')
}



reprice_alpha_to_supply <- function(alpha_data_by_type, units_by_type, policies,
                                    P_nat, P_state, other_paid_base_price,
                                    calibration_year, calibration_data_dir = NULL,
                                    state_postal = '') {

  #----------------------------------------------------------------------------
  # Rebuilds one geography's alpha at its own base-year supply prices (see
  # header). Rows of the geography only. Net income at each price set comes
  # from compute_policy_components() -- same budget as calibration: care
  # prices move care cost, the child care credit, and through credit
  # stacking the taxes.
  #
  # Params:
  #   - alpha_data_by_type (list): per pu type, alpha rds contents (alpha, p0,
  #       child_weights, row_ids, beta, rho)
  #   - units_by_type (list): prepare_parent_units() of geography's base-year
  #       households (calibration-year tax shells, geography's wedge rows)
  #   - policies (list): baseline policies, as 2a (load_scenario_policies())
  #   - P_nat (num vec): national supply prices, length 4, calibration's
  #   - P_state (num vec): state supply prices, length 4
  #   - other_paid_base_price (dbl): national Other Paid base price
  #   - calibration_year (int): calibration year
  #   - calibration_data_dir (chr or NULL): estimation/data -- check rebuilt
  #       net income at national prices against calibration's Y - C. NULL
  #       skips check (sub-state geographies on own wedges)
  #   - state_postal (chr): label for messages
  #
  # Returns: (list) alpha_data_by_type (geography rows, repriced alpha),
  #   V_by_type (V at state prices), diagnostics (df per type)
  #----------------------------------------------------------------------------

  out <- list()
  V_by_type <- list()
  diag <- list()
  dp <- list(other_paid_base_price = other_paid_base_price)

  for (pu_type in names(alpha_data_by_type)) {
    ad <- alpha_data_by_type[[pu_type]]
    units <- units_by_type[[pu_type]]
    n_children <- PARENT_UNIT_N_CHILDREN[match(pu_type, PARENT_UNIT_NAMES)]
    K <- nrow(get_choice_catalog(n_children))
    label <- paste('State', state_postal, pu_type)
    in_state <- ad$row_ids$hh_id %in% units$hh_id
    if (!any(in_state)) next
    rid <- ad$row_ids[in_state, , drop = FALSE]

    # Geography's base-year units in alpha row order
    idx <- match(row_key(rid), row_key(units))
    if (anyNA(idx)) {
      stop(label, ': ', sum(is.na(idx)), ' alpha rows have no base-year parent unit. ',
           'Tax shells or ACS data do not match the calibration.')
    }
    units <- apply_tax_policies(units[idx, , drop = FALSE], policies, n_children, calibration_year)
    fixed <- prepare_policy_fixed_cache(units, n_children, dp, policies)
    NI_nat   <- compute_policy_components(units, P_nat, n_children, dp, policies, fixed = fixed)$net_income_matrix
    NI_state <- compute_policy_components(units, P_state, n_children, dp, policies, fixed = fixed)$net_income_matrix

    # Rebuilt net income at national prices = calibration's Y - C
    ni_err <- NA_real_
    if (!is.null(calibration_data_dir)) {
      NI_cal <- calibration_net_income(calibration_data_dir, pu_type, calibration_year, rid, K, label)
      ni_err <- max(abs(NI_nat - NI_cal) / pmax(1, abs(NI_cal)))
      if (!is.finite(ni_err) || ni_err > 1e-6) {
        stop(label, ': net income rebuilt at national prices differs from calibration (max ',
             'relative gap ', signif(ni_err, 3), '). Wedge rows, tax shells, or national supply ',
             'prices do not match the interface.')
      }
    }

    p0 <- ad$p0[in_state, , drop = FALSE]
    rr <- reprice_alpha_rows(ad$alpha[in_state, , drop = FALSE], p0, ad$beta, ad$rho,
                             NI_nat, NI_state, label)

    out[[pu_type]] <- list(alpha = rr$alpha, p0 = p0,
                           child_weights = ad$child_weights[in_state, , drop = FALSE],
                           row_ids = rid, beta = ad$beta, rho = ad$rho)
    V_by_type[[pu_type]] <- rr$V_state
    diag[[pu_type]] <- data.frame(type = pu_type, units = nrow(rr$alpha),
                                  max_abs_dV = max(abs(rr$dV)), mean_abs_dV = mean(abs(rr$dV)),
                                  ni_check_error = ni_err, identity_error = rr$id_err)
  }

  list(alpha_data_by_type = out, V_by_type = V_by_type, diagnostics = do.call(rbind, diag))
}



check_state_base_year <- function(alpha_by_type, V_by_type, alpha_data_by_type,
                                  expected_sector_hours, state_postal = '', tol = 1e-6) {

  #----------------------------------------------------------------------------
  # Frozen-base-year check after re-anchoring: base-year choice probabilities
  # at state V and re-anchored alpha give sector hours equal to the demand
  # adjustment's sector hours (the base-year labor L_0 uses). Stops on a gap.
  #
  # Params:
  #   - alpha_by_type (list): re-anchored alpha (adjust_alpha_for_state())
  #   - V_by_type (list): V at state prices (reprice_alpha_to_supply())
  #   - alpha_data_by_type (list): repriced alpha data (child weights)
  #   - expected_sector_hours (num vec): demand adjustment's sector_hours
  #   - state_postal (chr): label
  #   - tol (dbl): relative tolerance
  #
  # Returns: (num) max relative gap over sectors, invisibly
  #----------------------------------------------------------------------------

  hours <- rep(0, length(expected_sector_hours))
  for (pu_type in names(V_by_type)) {
    n_children <- PARENT_UNIT_N_CHILDREN[match(pu_type, PARENT_UNIT_NAMES)]
    sh <- get_sector_hours_matrices(n_children)
    P <- compute_probs_from_alpha(alpha_by_type[[pu_type]], V_by_type[[pu_type]])
    w <- alpha_data_by_type[[pu_type]]$child_weights
    h <- crossprod(w[['child_weight.1']], P) %*% sh$H1
    if (n_children == 2) h <- h + crossprod(w[['child_weight.2']], P) %*% sh$H2
    hours <- hours + as.vector(h)
  }
  gap <- max(abs(hours - expected_sector_hours) / pmax(1, abs(expected_sector_hours)))
  cat(sprintf('  Frozen base year (%s): sector hours at state prices vs re-anchored hours, max relative gap %.2e\n',
              state_postal, gap))
  if (!is.finite(gap) || gap > tol) {
    stop('State ', state_postal, ': base-year sector hours at state prices differ from the ',
         're-anchored hours (max relative gap ', signif(gap, 3), ').')
  }
  invisible(gap)
}
