#------------------------------------------------------------------------------
# run_calibration_redesign.R
#
# The redesigned demand calibration (docs/calibration_redesign_memo.md):
# builds the inner-loop data, initializes the 3+ family budget term from the
# imputed care probabilities, searches (beta, rho, lambda) for the three
# target elasticities with frozen tree structures, updates the budget term
# from the fitted model, refits at the solution, and writes the outputs.
#
# Called from: 2a (run_calibration), when the ACS enrollment tables are in
#   the care-choice chain's format (one p_enrollment / p_joint column)
#------------------------------------------------------------------------------



run_calibration_redesign <- function(processed_acs, tax_shells, tax_shell_id, price_wedge_cache,
                                     supply_prices, other_paid_base_price, policies, calib_year,
                                     output_dir, data_dir, start = NULL, targets = NULL,
                                     control = list(), max_evals = 60, b_rounds = 1,
                                     data_only = FALSE, fixed_lambda = NULL, use_grid = FALSE) {

  #----------------------------------------------------------------------------
  # Runs the redesigned calibration and writes its outputs.
  #
  # Params:
  #   - processed_acs (list): ACS tables (households, household_members,
  #       parent_units, children, enrollment, enrollment_joint)
  #   - tax_shells (list): load_tax_shells() for the calibration year
  #   - tax_shell_id (chr): validate_tax_shells() id, recorded in the output
  #   - price_wedge_cache (df): compute_price_wedge_cache() output
  #   - supply_prices (num vec): baseline prices by sector
  #   - other_paid_base_price (dbl): Other Paid base price
  #   - policies (list): baseline policies (load_scenario_policies())
  #   - calib_year (int): calibration (ACS base) year
  #   - output_dir (chr): estimation output folder (demand params, model)
  #   - data_dir (chr): estimation data folder (diagnostics)
  #   - start (num vec): named beta, rho, lambda reference point; NULL =
  #       CALIB_DEFAULT_START (or the coarse grid when use_grid)
  #   - targets (num vec): named center_participation (or center_hours, the
  #       hours option of target (a)), employment_cost, hours_income, in
  #       that order; NULL = defaults from constants.R
  #   - control (list): fit_calibration_inner() control
  #   - max_evals (int): outer-loop evaluations
  #   - b_rounds (int): budget-term updates from the fitted model
  #   - data_only (logical): save the inner-loop data and stop (diagnostics,
  #       e.g. tests/debug_calib_target_b.R)
  #   - fixed_lambda (dbl): hold lambda fixed (NULL = estimate it)
  #   - use_grid (logical): with start NULL, pick the reference point from a
  #       coarse constants-only grid instead of CALIB_DEFAULT_START
  #
  # Returns: (list) outer-loop result (invisible)
  #----------------------------------------------------------------------------

  if (is.null(targets)) {
    targets <- c(center_participation = DEFAULT_CARE_ELASTICITY_TARGET,
                 employment_cost      = DEFAULT_CARE_COST_ELASTICITY_TARGET,
                 hours_income         = DEFAULT_INCOME_ELASTICITY_TARGET)
  }
  stopifnot(length(targets) == 3,
            names(targets)[1] %in% c('center_participation', 'center_hours'),
            identical(names(targets)[2:3], c('employment_cost', 'hours_income')))
  if (!is.null(fixed_lambda) && !(fixed_lambda > 0 && fixed_lambda <= 1)) {
    stop('run_calibration_redesign: fixed lambda must be in (0, 1].')
  }
  cat('Calibration redesign: targets', paste(names(targets), round(targets, 3), sep = ' = ', collapse = ', '), '\n')

  # Parent units with budgets' inputs (pseudofamily rows for 3+ families)
  parent_units_by_type <- prepare_parent_units(
    parent_units       = tibble(processed_acs$parent_units),
    children           = tibble(processed_acs$children),
    households         = tibble(processed_acs$households),
    tax_shells         = tax_shells,
    cached_price_wedge = price_wedge_cache
  )

  # Child features: the imputation's features (income left out by the
  # calibration's feature list)
  acs_income_pctiles <- compute_income_pctiles(processed_acs$children, processed_acs$households)
  child_features <- build_ecec_features(
    children          = processed_acs$children,
    parent_units      = processed_acs$parent_units,
    households        = processed_acs$households,
    household_members = processed_acs$household_members,
    enrollment        = NULL,
    income_pctiles    = acs_income_pctiles,
    source_label      = 'ACS (calibration)',
    is_nsece          = FALSE
  )

  budget_fn <- function(units, n_children) {
    units %>%
      apply_tax_policies(policies, n_children, calib_year) %>%
      compute_policy_components(supply_prices, n_children,
                                list(other_paid_base_price = other_paid_base_price), policies)
  }

  data <- build_calibration_inner_data(parent_units_by_type, child_features,
                                       processed_acs$enrollment, processed_acs$enrollment_joint,
                                       budget_fn)

  # Budget term of 3+ child families, initialized from the imputed care
  # probabilities (observed nest, applied to every nest)
  label_P <- lapply(data, function(d) {
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    P <- matrix(0, nrow(d$NI), ncol(d$NI))
    for (e in c('none', 'pt', 'ft')) P[, catalog$employment_choice == e] <- d$labels
    P
  })
  data <- apply_budget_term(data, budget_term_B(data, expected_child_oop(data, label_P)))

  # Inner-loop data, for diagnostics outside the calibration run
  data_path <- file.path(data_dir, paste0('calibration_inner_data_', calib_year, '.rds'))
  saveRDS(data, data_path)
  cat('  Calibration inner-loop data saved to', data_path, '\n')
  if (data_only) {
    return(invisible(NULL))
  }

  # Reference point: given, the default, or a coarse constants-only grid
  if (is.null(start) && !use_grid) {
    start <- CALIB_DEFAULT_START
    if (!is.null(fixed_lambda)) start[['lambda']] <- fixed_lambda
    cat('Calibration redesign: default reference point (CALIB_DEFAULT_START)\n')
  }
  if (is.null(start)) {
    cat('Calibration redesign: choosing a reference point (constants-only fits)\n')
    grid <- expand.grid(beta = c(1e-4, 1e-3, 1e-2, 1e-1), rho = c(0.05, 0.1),
                        lambda = if (is.null(fixed_lambda)) 0.5 else fixed_lambda)
    ctl0 <- modifyList(control, list(max_rounds = 0))
    errs <- sapply(seq_len(nrow(grid)), function(g) {
      f <- fit_calibration_inner(data, grid$beta[g], grid$rho[g], grid$lambda[g], control = ctl0)
      el <- calib_elasticities(f, data, margins = f$margins)
      got <- unlist(el[names(targets)])
      cat(sprintf('  beta %.0e rho %.2f: (a) %.3f (b) %.3f (c) %.3f\n', grid$beta[g], grid$rho[g], got[1], got[2], got[3]))
      sum(((got - targets) / targets)^2)
    })
    start <- unlist(grid[which.min(errs), ])
  }

  result <- calibrate_outer(data, targets, start, control = control, max_evals = max_evals,
                            fixed_lambda = fixed_lambda)

  # Budget term from the fitted model's care probabilities, then refit
  for (r in seq_len(b_rounds)) {
    cat('Calibration redesign: budget-term update', r, '\n')
    pred <- predict_calibration_inner(result$fit, data, margins = result$fit$margins)
    P <- lapply(setdiff(names(pred), 'margins'), function(t) pred[[t]]$probs$p_care_given_emp)
    names(P) <- setdiff(names(pred), 'margins')
    data <- apply_budget_term(data, budget_term_B(data, expected_child_oop(data, P)))
    p <- result$par
    result$fit <- fit_calibration_inner(data, p[['beta']], p[['rho']], p[['lambda']], control = control)
    result$elasticities <- calib_elasticities(result$fit, data, margins = result$fit$margins)
  }

  # Outputs
  el <- result$elasticities
  params <- list(
    year = as.numeric(calib_year), tax_shells = tax_shell_id, model = 'nested_logit',
    beta = unname(result$par[['beta']]), rho = unname(result$par[['rho']]),
    lambda = unname(result$par[['lambda']]),
    targets = as.list(targets),
    lambda_fixed = !is.null(fixed_lambda),
    achieved = list(center_participation = el$center_participation, center_hours = el$center_hours,
                    employment_cost = el$employment_cost, hours_income = el$hours_income)
  )
  yaml::write_yaml(params, file.path(output_dir, paste0('demand_params_', calib_year, '.yaml')), precision = 15)
  model <- result$fit
  model$margins <- NULL
  saveRDS(model, file.path(output_dir, paste0('calibration_model_', calib_year, '.rds')))
  # Per-row demand inputs for the simulation (3a/3c), same file names as the
  # old per-unit alpha matrices so interface copies (-C) carry them
  rows <- export_nested_demand(result$fit, data)
  for (type in names(rows)) {
    saveRDS(rows[[type]], file.path(output_dir, paste0('alpha_', type, '_', calib_year, '.rds')))
  }
  readr::write_csv(result$trace, file.path(data_dir, paste0('calibration_outer_trace_', calib_year, '.csv')))
  diag <- calib_inner_diagnostics(predict_calibration_inner(result$fit, data, margins = result$fit$margins), data)
  saveRDS(list(diagnostics = diag, exactness = result$fit$exactness, elasticities = el[c('center_participation', 'center_hours', 'employment_cost', 'hours_income', 'levels')],
               care_tv = result$fit$care$tv, care_stop = result$fit$care$stop_reason,
               flat_income_share = result$fit$flat_income_share),
          file.path(data_dir, paste0('calibration_diagnostics_', calib_year, '.rds')))
  cat(sprintf('Calibration redesign: beta %.4g rho %.4f lambda %.3f | (a) %.3f (b) %.3f (c) %.3f\n',
              params$beta, params$rho, params$lambda, el$center_participation, el$employment_cost,
              el$hours_income))
  invisible(result)
}
